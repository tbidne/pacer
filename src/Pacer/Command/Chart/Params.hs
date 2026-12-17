{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Chart parameters.
module Pacer.Command.Chart.Params
  ( -- * Types
    ChartParams (..),
    ChartParamsArgs,
    ChartParamsFinal,
    ActivitiesType (..),

    -- * Functions
    evolvePhase,

    -- * Type families
    ActivityLabelsPathsF,
    ActivityPathsF,
    BuildDirF,
    MPathF,
    PathF,
  )
where

import Data.Functor.Identity (Identity (Identity))
import Data.Sequence qualified as Seq
import Data.Sequence.NonEmpty qualified as NESeq
import Data.Set qualified as Set
import Effectful.FileSystem.PathReader.Dynamic qualified as PR
import FileSystem.Path qualified as Path
import GHC.TypeError qualified as TE
import GHC.TypeLits (ErrorMessage (ShowType, (:<>:)), TypeError)
import Pacer.Class.FromAlt
  ( FromAlt (Alt1, toAlt1),
    (<+<|>+>),
  )
import Pacer.Configuration.Config (Config, ConfigWithPath)
import Pacer.Configuration.Env.Types (CachedPaths, LogEnv, getCachedXdgConfigPath)
import Pacer.Configuration.Env.Types qualified as Types
import Pacer.Configuration.Phase
  ( ConfigPhase (ConfigPhaseArgs, ConfigPhaseFinal),
    ConfigPhaseF,
  )
import Pacer.Exception
  ( ChartFileMissingE
      ( MkChartFileMissingE,
        cliDataDir,
        configDataDir,
        currentDir,
        expectedExts,
        expectedFiles,
        xdgDir
      ),
  )
import Pacer.Prelude
import Pacer.Utils.FileSearch
  ( DirNotExistsStrategy (DirNotExistsFail),
    DirNotFoundE (MkDirNotFoundE),
    FileAliases (MkFileAliases),
    FileNotFoundE (MkFileNotFoundE),
    FileSearch (SearchFileAliases, SearchFileInfix),
    FileSearchStrategy (MkFileSearchStrategy),
  )
import Pacer.Utils.FileSearch qualified as Utils.FileSearch
import System.OsPath qualified as OsP
import System.OsPath qualified as OsPath

-- | The type of activities file.
data ActivitiesType
  = -- | Default activities type, activities.json.
    ActivitiesDefault
  | -- | Garmin activities type, activities.csv.
    ActivitiesGarmin
  deriving stock (Eq, Show)

instance Display ActivitiesType where
  displayBuilder = \case
    ActivitiesDefault -> "default (json)"
    ActivitiesGarmin -> "garmin (csv)"

type BuildDirF :: ConfigPhase -> Type
type family BuildDirF p where
  BuildDirF ConfigPhaseArgs = Maybe OsPath
  BuildDirF ConfigPhaseFinal = Path Abs Dir

-- See NOTE: [User Path]

type PathF :: ConfigPhase -> Type -> Type
type family PathF p t where
  PathF ConfigPhaseArgs _ = Maybe OsPath
  PathF ConfigPhaseFinal File = Path Abs File
  PathF ConfigPhaseFinal Dir = Unit
  PathF ConfigPhaseFinal t =
    TypeError
      ( TE.Text "Type '"
          :<>: ShowType t
          :<>: TE.Text "' invalid for PathF."
      )

type MPathF :: ConfigPhase -> Type -> Type
type family MPathF p t where
  MPathF ConfigPhaseArgs _ = Maybe OsPath
  MPathF ConfigPhaseFinal File = Maybe (Path Abs File)
  MPathF ConfigPhaseFinal Dir = Unit
  MPathF ConfigPhaseFinal t =
    TypeError
      ( TE.Text "Type '"
          :<>: ShowType t
          :<>: TE.Text "' invalid for MPathF."
      )

type ActivityLabelsPathsF :: ConfigPhase -> Type
type family ActivityLabelsPathsF p where
  ActivityLabelsPathsF ConfigPhaseArgs = Seq OsPath
  ActivityLabelsPathsF ConfigPhaseFinal = Seq (Path Abs File)

type ActivityPathsF :: ConfigPhase -> Type
type family ActivityPathsF p where
  ActivityPathsF ConfigPhaseArgs = Seq OsPath
  ActivityPathsF ConfigPhaseFinal = NESeq (Path Abs File)

-- | Chart params.
type ChartParams :: ConfigPhase -> Type
data ChartParams p = MkChartParams
  { -- | Optional path to activity labels file.
    activityLabelsPath :: ActivityLabelsPathsF p,
    -- | Optional path to activities file.
    activityPaths :: ActivityPathsF p,
    -- | Build directory.
    buildDir :: BuildDirF p,
    -- | If true, copies clean install of web dir.
    cleanInstall :: Bool,
    -- | Optional path to chart-requests.json.
    chartRequestsPath :: PathF p File,
    -- | Optional path to directory with activities file and chart-requests.json.
    dataDir :: PathF p Dir,
    -- | If true, stops the build after generating the intermediate json
    -- file.
    json :: Bool,
    -- | Port the server runs on.
    port :: ConfigPhaseF p Word16
  }

type ChartParamsArgs = ChartParams ConfigPhaseArgs

type ChartParamsFinal = ChartParams ConfigPhaseFinal

makeFieldLabelsNoPrefix ''ChartParams

deriving stock instance
  ( Eq (ActivityLabelsPathsF p),
    Eq (ActivityPathsF p),
    Eq (BuildDirF p),
    Eq (ConfigPhaseF p Word16),
    Eq (MPathF p File),
    Eq (PathF p Dir),
    Eq (PathF p File)
  ) =>
  Eq (ChartParams p)

deriving stock instance
  ( Show (ActivityLabelsPathsF p),
    Show (ActivityPathsF p),
    Show (BuildDirF p),
    Show (ConfigPhaseF p Word16),
    Show (MPathF p File),
    Show (PathF p Dir),
    Show (PathF p File)
  ) =>
  Show (ChartParams p)

-- | Evolve chart params' phase.
evolvePhase ::
  forall env k es.
  ( HasCallStack,
    LoggerNS env k es,
    PathReader :> es,
    Reader LogEnv :> es,
    State CachedPaths :> es
  ) =>
  ChartParamsArgs ->
  Maybe ConfigWithPath ->
  Eff es ChartParamsFinal
evolvePhase @env @_ @es params mConfigWithPath = do
  (chartRequestsPath, activityLabelsPath, activityPaths) <-
    getChartInputs @env params mConfigWithPath

  -- This is _mostly_ unnecessary, as most logic verifies file existence.
  -- The json config doesn't in all cases though, and we should probably
  -- keep this out of paranoia, in any case.
  assertExists chartRequestsPath
  for_ activityPaths assertExists
  for_ activityLabelsPath assertExists

  buildDir <-
    case params ^. #buildDir of
      Just d -> do
        -- --build-dir exists, parse absolute or resolve relative to cwd
        cwdPath <- Types.getCachedCurrentDirectory
        customBuildDir cwdPath d
      Nothing -> case mConfigWithPath of
        Just t ->
          case preview (#config % #chartConfig %? #buildDir % _Just) t of
            -- config.build-dir exists, parse absolute or resolve relative to
            -- config path.
            Just d -> customBuildDir (t ^. #dirPath) d
            -- otherwise use default, cwd/build
            Nothing -> defaultBuildDir
        Nothing -> defaultBuildDir

  let port = fromMaybe 3000 (params ^. #port)

  pure
    $ MkChartParams
      { activityLabelsPath,
        activityPaths,
        buildDir,
        cleanInstall = params ^. #cleanInstall,
        chartRequestsPath,
        dataDir = (),
        json = params ^. #json,
        port
      }
  where
    defaultBuildDir :: Eff es (Path Abs Dir)
    defaultBuildDir = do
      cwdPath <- Types.getCachedCurrentDirectory
      pure $ cwdPath <</>> [reldir|build|]

    customBuildDir :: Path Abs Dir -> OsPath -> Eff es (Path Abs Dir)
    customBuildDir absDir =
      handleUnknownPath
        @DirNotFoundE
        Nothing
        absDir
        Path.parseAbsDir
        Path.parseRelDir

type ChartInputs =
  Tuple3
    -- chart-requests
    (Path Abs File)
    -- activity-labels
    (Seq (Path Abs File))
    -- activity-paths
    (NESeq (Path Abs File))

getChartInputs ::
  forall env k es.
  ( HasCallStack,
    LoggerNS env k es,
    PathReader :> es,
    Reader LogEnv :> es,
    State CachedPaths :> es
  ) =>
  ChartParamsArgs ->
  Maybe ConfigWithPath ->
  Eff es ChartInputs
getChartInputs @env params mConfigWithPath = do
  Identity chartRequestsPath <-
    resolveRequiredChartInput
      @Maybe
      @env
      params
      mConfigWithPath
      "chart-requests"
      chartRequestsSearch
      (params ^. #chartRequestsPath)
      (#chartConfig %? #chartRequestsPath)

  activityPaths <-
    resolveRequiredChartInput
      @Seq
      @env
      params
      mConfigWithPath
      "activities"
      activitiesSearch
      (params ^. #activityPaths)
      (#chartConfig %? #activityPaths)

  -- Activity-labels search is tied to activityPaths search, hence this is
  -- different.
  activityLabelsPath <- resolveActivityLabels @env params activityPaths

  pure (chartRequestsPath, activityLabelsPath, activityPaths)

-- | Like 'resolveChartInput', except throws an exception if that path
-- is not determined. Similarly, does not check actual file existence.
resolveRequiredChartInput ::
  forall f env k es.
  ( FromAlt f,
    HasCallStack,
    LoggerNS env k es,
    PathReader :> es,
    Reader LogEnv :> es,
    State CachedPaths :> es,
    Traversable f
  ) =>
  ChartParamsArgs ->
  Maybe ConfigWithPath ->
  -- Text description
  Text ->
  -- Expected file_name(s) e.g. activities file
  FileSearch ->
  -- Maybe file.
  f OsPath ->
  -- Config selector.
  AffineTraversal' Config (f OsPath) ->
  -- Returned path.
  Eff es (Alt1 f (Path Abs File))
resolveRequiredChartInput @_ @env params mConfigWithPath desc fileNames mInputOsPath = do
  resolveChartInput' >=> throwIfMissing'
  where
    resolveChartInput' =
      resolveChartInput @_ @env params mConfigWithPath desc fileNames mInputOsPath
    throwIfMissing' = throwIfMissing params mConfigWithPath fileNames

-- | Uses CLI, (possible) Config, and XDG to resolve a chart input path. Note
-- that this does _NOT_ guarantee that the path actually exists. This merely
-- reduces the entire configuration into the path(s) to be used. For
-- instance, if the user supplies a path on the CLI config, resolveChartInput
-- will return that path (without checking existence) as the CLI has the
-- highest priority.
--
-- The 'FromAlt' / 'Traversable' instances allow us to be polymorphic over
-- multiplicity. For instance, we want at most one file for chart-requests,
-- so f is specialized to 'Maybe'. On the other hand, activities allows multiple
-- files (e.g. activities.json and activities.csv), so f is 'List'.
--
-- Returns 'empty' (per 'Alternative') if no explicit paths were given and
-- we do not find any "expected" paths as a fallback.
resolveChartInput ::
  forall f env k es.
  ( FromAlt f,
    HasCallStack,
    LoggerNS env k es,
    PathReader :> es,
    Reader LogEnv :> es,
    State CachedPaths :> es,
    Traversable f
  ) =>
  ChartParamsArgs ->
  Maybe ConfigWithPath ->
  -- Text description
  Text ->
  -- Expected file_name(s) e.g. activities file(s)
  FileSearch ->
  -- Maybe file.
  f OsPath ->
  -- Config selector.
  AffineTraversal' Config (f OsPath) ->
  -- Path, if we were given one or found an expected one.
  Eff es (f (Path Abs File))
resolveChartInput @_ @env params mConfigWithPath desc fileNames mInputOsPath configSel = do
  -- When resolving a particular chart path, we try, in order:
  --
  -- 1. Cli file paths e.g. --chart-requests.
  -- 2. Cli dir e.g. --data
  -- 3. Current directory.
  -- 4. Config path.
  -- 5. Xdg dir.
  Utils.FileSearch.resolveFilePath
    @_
    @env
    desc
    fileNames
    [ Utils.FileSearch.findFilePath mInputOsPath,
      Utils.FileSearch.findDirectoryPath @_ @env $ params ^. #dataDir,
      Utils.FileSearch.findCurrentDirectoryPath @_ @env,
      findConfigPath @_ @env configSel mConfigWithPath,
      Utils.FileSearch.findXdgPath @_ @env
    ]

-- | Searches for activity-labels files.
resolveActivityLabels ::
  forall env k es.
  ( HasCallStack,
    LoggerNS env k es,
    PathReader :> es,
    Reader LogEnv :> es
  ) =>
  ChartParamsArgs ->
  -- | Activity paths.
  NESeq (Path Abs File) ->
  Eff es (Seq (Path Abs File))
resolveActivityLabels @env @_ @es params activityPaths = do
  -- Activity labels has a different search. Because these are always tied to
  -- activities files, it does not make sense to search for these
  -- independently. Hence our usual strategy is to find the activities files,
  -- then for each directory d w/ an activities files, conduct the activity
  -- labels search there.
  --
  -- The one exception is to allow a CLI arg to override the search.
  Utils.FileSearch.resolveFilePath
    @_
    @env
    "activity-labels"
    activityLabelsSearch
    [ Utils.FileSearch.findFilePath (params ^. #activityLabelsPath),
      searchActivityDirs
    ]
  where
    searchActivityDirs :: FileSearchStrategy Seq es
    searchActivityDirs = MkFileSearchStrategy $ \fileNames -> do
      results <- for dirSearches $ \search -> do
        (search ^. #unFileSearchStrategy) fileNames

      pure $ join results

    dirSearches :: Seq (FileSearchStrategy Seq es)
    dirSearches =
      activityDirs <&> \dir -> do
        Utils.FileSearch.findDirectoryPath @Seq @env @_ @es (Just dir)

    -- Eliminate duplicates so we do not run duplicate searches.
    activityDirs :: Seq OsPath
    activityDirs =
      Seq.fromList
        . Set.toList
        . Set.fromList
        . toList
        . NESeq.toSeq
        . fmap (OsP.takeDirectory . toOsPath)
        $ activityPaths

findConfigPath ::
  forall f env k es.
  ( FromAlt f,
    HasCallStack,
    LoggerNS env k es,
    PathReader :> es,
    Reader LogEnv :> es,
    Traversable f
  ) =>
  -- | Config selector.
  AffineTraversal' Config (f OsPath) ->
  -- | Maybe config.
  Maybe ConfigWithPath ->
  FileSearchStrategy f es
-- 1. Config does not exist. Nothing to do, just return empty.
findConfigPath _ Nothing = mempty
-- 2. Config exists, check it.
findConfigPath @f @env @_ @es configSel (Just configWithPath) = MkFileSearchStrategy $ \fileNames ->
  addNamespace @env "findConfigPath" $ do
    case preview (#config % configSel) configWithPath of
      -- 2. Config.paths field exists.
      Just mPath ->
        -- 2.1. Config.paths is non-empty, use it.
        -- 2.2. Config.paths exists but is empty, try config data dir.
        tryConfigPaths mPath <+<|>+> tryConfigDataDir fileNames
      -- 3. Config.paths does not exist, try config data dir.
      Nothing -> tryConfigDataDir fileNames
  where
    configDataSel :: AffineTraversal' ConfigWithPath OsPath
    configDataSel = #config % #chartConfig %? #dataDir % _Just

    tryConfigPaths :: f OsPath -> Eff es (f (Path Abs File))
    tryConfigPaths mPath =
      for mPath
        $ handleUnknownPath
          (Just (MkFileNotFoundE, PR.doesFileExist))
          (configWithPath ^. #dirPath)
          Path.parseAbsFile
          Path.parseRelFile

    tryConfigDataDir fileNames = case preview configDataSel configWithPath of
      Just dataDir -> do
        configDataDirPath <-
          handleUnknownPath
            (Just (MkDirNotFoundE, PR.doesDirectoryExist))
            (configWithPath ^. #dirPath)
            Path.parseAbsDir
            Path.parseRelDir
            dataDir
        Utils.FileSearch.directorySearch @_ @env fileNames DirNotExistsFail configDataDirPath
      Nothing -> pure empty

chartRequestsSearch :: FileSearch
chartRequestsSearch =
  SearchFileAliases
    $ MkFileAliases aliases exts
  where
    aliases =
      [ [relfile|chart-requests|],
        [relfile|chart_requests|]
      ]
    exts =
      Set.fromList
        [ [osp|.json|],
          [osp|.jsonc|]
        ]

activitiesSearch :: FileSearch
activitiesSearch = SearchFileInfix [relfile|activities|] exts
  where
    exts =
      [ [osp|.csv|],
        [osp|.json|],
        [osp|.jsonc|]
      ]

activityLabelsSearch :: FileSearch
activityLabelsSearch = SearchFileAliases $ MkFileAliases aliases exts
  where
    aliases =
      [ [relfile|activity-labels|],
        [relfile|activity_labels|]
      ]
    exts =
      Set.fromList
        [ [osp|.json|],
          [osp|.jsonc|]
        ]

-- Handles an unknown (wrt. absolute/relative) path, resolving any
-- relative paths. Polymorphic over file/dir path.
handleUnknownPath ::
  forall e t es.
  ( Exception e,
    HasCallStack
  ) =>
  -- | Lifts to an exception. If Nothing, we do not test for existence e.g.
  -- the build dir does not have to already exist. For other parts, though,
  -- the paths must exist, hence we throw the exception.
  Maybe (Tuple2 (OsPath -> e) (OsPath -> Eff es Bool)) ->
  -- Containing dir for relative paths.
  Path Abs Dir ->
  -- Absolute parser.
  ((HasCallStack) => OsPath -> Eff es (Path Abs t)) ->
  -- Relative parser.
  ((HasCallStack) => OsPath -> Eff es (Path Rel t)) ->
  -- Path to resolve
  OsPath ->
  Eff es (Path Abs t)
handleUnknownPath mToEx parentDir absParser relParser otherPath = do
  p <-
    if OsPath.isAbsolute otherPath
      -- Path is absolute, just parse it.
      then absParser otherPath
      -- Path is relative, parse and combine with parentDir.
      else do
        relFile <- relParser otherPath
        pure $ parentDir <</>> relFile

  for_ mToEx $ \(toEx, existsFn) -> do
    let osPath = toOsPath p
    exists <- existsFn osPath
    unless exists $ throwM $ toEx osPath

  pure p

assertExists :: (HasCallStack, PathReader :> es) => Path b t -> Eff es Unit
assertExists p = do
  let p' = toOsPath p
  exists <- PR.doesFileExist p'
  unless exists $ throwM (MkFileNotFoundE p')

throwIfMissing ::
  ( FromAlt f,
    HasCallStack,
    PathReader :> es,
    State CachedPaths :> es
  ) =>
  ChartParamsArgs ->
  Maybe ConfigWithPath ->
  FileSearch ->
  f a ->
  Eff es (Alt1 f a)
throwIfMissing params mConfigWithPath fileNames mVal = case toAlt1 mVal of
  Just ps -> pure ps
  Nothing -> do
    xdgDir <- getCachedXdgConfigPath
    currentDir <- Types.getCachedCurrentDirectory
    throwM
      $ MkChartFileMissingE
        { cliDataDir = params ^. #dataDir,
          expectedFiles = fileNames',
          expectedExts = exts,
          configDataDir =
            mConfigWithPath ^? (_Just % #config % #chartConfig %? #dataDir % _Just),
          currentDir,
          xdgDir
        }
  where
    (fileNames', exts) = Utils.FileSearch.searchFilesToList fileNames
