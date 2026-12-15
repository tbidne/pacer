{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Pacer.Driver
  ( -- * Main
    runApp,

    -- * Logger
    runLogger,

    -- * Exceptions
    displayInnerMatchKnown,
    knownExceptions,

    -- * Misc
    Env,
    getEnv,
  )
where

import Control.Exception (SomeException (SomeException))
import Control.Exception.Annotation.Utils (ExceptionProxy (MkExceptionProxy))
import Control.Exception.Annotation.Utils qualified as Ex.Ann.Utils
import Data.Set qualified as Set
import Effectful.Logger.Dynamic (LogLevel (LevelInfo), Logger (LoggerLog))
import Effectful.Logger.Dynamic qualified as Logger
import Effectful.Logger.Namespace
  ( LocStrategy (LocNone, LocPartial),
    LogFormatter
      ( MkLogFormatter,
        locStrategy,
        newline,
        threadLabel,
        timezone
      ),
  )
import Effectful.Logger.Namespace qualified as LoggerNS
import Effectful.Terminal.Dynamic (putBinary)
import FileSystem.Path qualified as Path
import Pacer.Command
  ( Command (Chart, Convert, Cs, Derive, Nsm, Scale, VDot),
    CommandPhaseArgs,
  )
import Pacer.Command qualified as Command
import Pacer.Command.Chart qualified as Chart
import Pacer.Command.Chart.Data.Activity (ActivityDatetimeOverlapE)
import Pacer.Command.Chart.Server (Server)
import Pacer.Command.Convert qualified as Convert
import Pacer.Command.Cs qualified as Cs
import Pacer.Command.Derive qualified as Derive
import Pacer.Command.Nsm qualified as Nsm
import Pacer.Command.Scale qualified as Scale
import Pacer.Command.VDot qualified as VDot
import Pacer.Configuration.Args (parserInfo)
import Pacer.Configuration.Config (ConfigWithPath (MkConfigWithPath))
import Pacer.Configuration.Env qualified as Env
import Pacer.Configuration.Env.Types
  ( CachedPaths (MkCachedPaths, currentDirectory, xdgConfigPath),
    LogEnv (MkLogEnv, level, namespace, verbosity),
  )
import Pacer.Configuration.Logging
  ( LogLevelParam (LogNone, LogSome),
    LogVerbosity (LogV0, LogV1),
  )
import Pacer.Exception qualified as PacerEx
import Pacer.Prelude
import Pacer.Utils.FileSearch
  ( FileAliases (MkFileAliases),
    FileSearch (SearchFileAliases),
  )
import Pacer.Utils.FileSearch qualified as Utils.FileSearch
import Pacer.Utils.Json qualified as Json
import System.OsPath qualified as FP

runApp ::
  ( HasCallStack,
    Concurrent :> es,
    FileReader :> es,
    FileWriter :> es,
    Optparse :> es,
    PathReader :> es,
    PathWriter :> es,
    Server :> es,
    Terminal :> es,
    Time :> es
  ) =>
  Eff es Unit
runApp = withEnv runCommand

runCommand ::
  ( HasCallStack,
    Concurrent :> es,
    FileReader :> es,
    FileWriter :> es,
    PathReader :> es,
    PathWriter :> es,
    Server :> es,
    Terminal :> es,
    Time :> es
  ) =>
  Env ->
  Eff es Unit
runCommand (cmd, mConfig, cachedPaths, logEnv) = runner $ logAndRethrow $ do
  command <- Command.evolvePhase @LogEnv cmd mConfig
  case command of
    Chart params -> do
      let mChartConfig = preview (_Just % #config % #chartConfig % _Just) mConfig
      Chart.handle @LogEnv mChartConfig params
    Convert params -> Convert.handle params
    Cs params -> Cs.handle params
    Derive params -> Derive.handle params
    Nsm params -> Nsm.handle params
    Scale params -> Scale.handle params
    VDot params -> VDot.handle params
  where
    runner =
      evalState cachedPaths
        . runReader logEnv
        . runLogger

    logAndRethrow m =
      trySync m >>= \case
        Right x -> pure x
        Left err -> do
          $(Logger.logFatal) $ displayExceptiont err
          throwM err

withEnv ::
  ( Concurrent :> es,
    FileReader :> es,
    HasCallStack,
    PathReader :> es,
    Optparse :> es,
    Terminal :> es,
    Time :> es
  ) =>
  (Env -> Eff es a) ->
  Eff es a
withEnv onEnv = getEnv >>= onEnv

type Env =
  Tuple4
    -- Command to run, before evolution
    CommandPhaseArgs
    -- Possible config
    (Maybe ConfigWithPath)
    -- Cached paths
    CachedPaths
    -- Logging env
    LogEnv

getEnv ::
  ( Concurrent :> es,
    FileReader :> es,
    HasCallStack,
    PathReader :> es,
    Optparse :> es,
    Terminal :> es,
    Time :> es
  ) =>
  Eff es Env
getEnv = do
  -- NOTE: [Numeric Type]
  --
  -- We used to have a variable numeric type, to make changing it and
  -- experimenting easier. However, this was always Double, and our
  -- experiments with Rational and Fixed did not go anywhere.
  --
  -- Hence we monomorphisize it to Double, greatly simplifying the code.
  args <- execParser parserInfo

  -- Normally, we combine the Args' LogLevel with the json Config's LogLevel
  -- to create the LogEnv used throughout the program. However, we have a
  -- chicken-and-egg problem where the Config creation process potentially
  -- has logging too i.e. we need to log but don't have the merged config.
  --
  -- Therefore, we use the Args' LogLevel for Config creation, then use the
  -- combined version for everything else.
  let cfgLogLvl = case args ^. #logLevel of
        -- 1. User specifed no logging, turn it off.
        Just LogNone -> Nothing
        -- 2. User did not specify; default to info.
        Nothing -> Just LevelInfo
        -- 3. User specified something; use it.
        Just (LogSome lvl) -> Just lvl

      cfgLogVerbosity = fromMaybe mempty (args ^. #logVerbosity)

  -- Get Config and xdg config dir, if necessary.
  (cachedPaths, mConfig) <- case args ^. #command of
    -- Because the config (currently) only affects the chart command,
    -- searching for it is pointless for other commands, hence skip it.
    --
    -- 1. Chart command, try to find command.
    Chart {} -> configRunner cfgLogLvl cfgLogVerbosity $ do
      let cachedPaths =
            MkCachedPaths
              { currentDirectory = Nothing,
                xdgConfigPath = Nothing
              }

      -- Resolve config path, get cached paths.
      (mPath, cachedPaths') <-
        runState cachedPaths
          $ Utils.FileSearch.resolveFilePath
            @Maybe
            @LogEnv
            "config"
            configSearchFiles
            [ -- Unlike the other files, we do _not_ search the data directory,
              -- because that partially comes from the config file, so it's
              -- a chicken-and-egg problem. Finding and parsing the config file
              -- should be wholly independent of the chart command's arguments,
              -- hence it cannot rely on data directory.
              Utils.FileSearch.findFilePath (args ^. #configPath),
              Utils.FileSearch.findCurrentDirectoryPath @_ @LogEnv,
              Utils.FileSearch.findXdgPath @_ @LogEnv
            ]

      mConfigWithPath <- case mPath of
        Just path -> do
          config <- Json.readDecodeJson path
          absConfigDir <- Path.parseAbsDir $ FP.takeDirectory (toOsPath path)
          let configWithPath = MkConfigWithPath absConfigDir config
          pure $ Just configWithPath
        Nothing -> pure Nothing

      pure (cachedPaths', mConfigWithPath)

    -- 2. Non-chart command, skip config.
    _ -> pure (mempty, Nothing)

  let logEnv =
        set' #namespace "main"
          $ Env.mkLogEnv args (mConfig <&> view #config)

  pure (args ^. #command, mConfig, cachedPaths, logEnv)
  where
    configRunner cfgLogLvl verbosity =
      runReader (configLogEnv cfgLogLvl verbosity)
        . runLogger

    configLogEnv level verbosity =
      MkLogEnv
        { level,
          namespace = "config",
          verbosity
        }

    configSearchFiles = SearchFileAliases configAliases
    configAliases =
      MkFileAliases
        [[relfile|config|]]
        exts
    exts =
      Set.fromList
        [ [osp|.json|],
          [osp|.jsonc|]
        ]

runLogger ::
  ( HasCallStack,
    Concurrent :> es,
    Reader LogEnv :> es,
    Terminal :> es,
    Time :> es
  ) =>
  Eff (Logger : es) a ->
  Eff es a
runLogger = interpret_ $ \case
  LoggerLog loc _logSrc lvl msg -> do
    logEnv <- ask @LogEnv
    mLogLevel <- asks @LogEnv (view #level)
    case mLogLevel of
      Nothing -> pure ()
      Just level -> do
        Logger.guardLevel level lvl $ do
          let locStrategy = case logEnv ^. #verbosity of
                LogV0 -> LocNone
                LogV1 -> LocPartial loc

          formatted <- LoggerNS.formatLog @LogEnv (fmt locStrategy) lvl msg
          putBinary $ LoggerNS.logStrToBs formatted
    where
      fmt locStrategy =
        MkLogFormatter
          { locStrategy,
            newline = True,
            threadLabel = False,
            timezone = False
          }

displayInnerMatchKnown :: (Exception e) => e -> String
displayInnerMatchKnown e =
  if Ex.Ann.Utils.matchesException knownExceptions e
    then case toException e of
      SomeException innerEx -> displayException innerEx
    else displayException e

knownExceptions :: List ExceptionProxy
knownExceptions =
  [ MkExceptionProxy @Json.AesonE,
    MkExceptionProxy @PacerEx.ChartFileMissingE,
    MkExceptionProxy @PacerEx.CommandConvertE,
    MkExceptionProxy @PacerEx.CommandDeriveE,
    MkExceptionProxy @PacerEx.CommandScaleE,
    MkExceptionProxy @PacerEx.CommandVDotE,
    MkExceptionProxy @PacerEx.CreateChartE,
    MkExceptionProxy @Utils.FileSearch.DirNotFoundE,
    MkExceptionProxy @Utils.FileSearch.FileNotFoundE,
    MkExceptionProxy @PacerEx.GarminE,
    MkExceptionProxy @ActivityDatetimeOverlapE
  ]
