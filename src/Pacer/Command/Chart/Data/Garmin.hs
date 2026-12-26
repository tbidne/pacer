{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Pacer.Command.Chart.Data.Garmin
  ( -- * Types
    GarminAct (..),

    -- * Functions
    readActivitiesCsv,

    -- * Misc
    getActivitiesType,
  )
where

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.Csv (NamedRecord, Parser, (.:))
import Data.Csv qualified as Csv
import Data.Csv.Streaming (Records (Cons, Nil))
import Data.Csv.Streaming qualified as CsvS
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time.Format qualified as Format
import Effectful.Logger.Dynamic qualified as Logger
import FileSystem.OsPath (decodeLenient)
import FileSystem.UTF8 (decodeUtf8Lenient)
import Pacer.Class.FromAlt (asum1)
import Pacer.Class.Parser qualified as P
import Pacer.Command.Chart.Data.Activity
  ( Activity (MkActivity),
    SomeActivities,
    SomeActivity (MkSomeActivity),
  )
import Pacer.Command.Chart.Data.Activity qualified as Activity
import Pacer.Command.Chart.Data.Activity.ActivityType
  ( ActivityType (MkActivityType),
  )
import Pacer.Command.Chart.Data.Expr (FilterExpr)
import Pacer.Command.Chart.Data.Expr qualified as Expr
import Pacer.Command.Chart.Data.Time.Timestamp (Timestamp)
import Pacer.Command.Chart.Data.Time.Timestamp qualified as TS
import Pacer.Command.Chart.Params
  ( ActivitiesType (ActivitiesDefault, ActivitiesGarmin),
  )
import Pacer.Data.Distance
  ( Distance (MkDistance),
    DistanceNND,
    DistancePD,
    DistanceUnit (Foot),
  )
import Pacer.Data.Distance qualified as Distance
import Pacer.Data.Distance.Units
  ( DistanceUnit (Kilometer, Meter, Mile),
    SDistanceUnit (SFoot, SKilometer, SMeter, SMile),
  )
import Pacer.Data.Distance.Units qualified as DistanceU
import Pacer.Data.Duration (DurationPD)
import Pacer.Exception
  ( GarminE
      ( GarminDecode,
        GarminFeet,
        GarminMeters,
        GarminOther
      ),
  )
import Pacer.Prelude
import Pacer.Utils qualified as Utils
import Pacer.Utils.Show qualified as Utils.Show
import System.OsPath qualified as OsPath
import Text.Megaparsec qualified as MP
import Text.Megaparsec.Char qualified as MPC

data GarminAct d = MkGarminAct
  { ascent :: Maybe (DistanceNND d),
    atype :: ActivityType,
    datetime :: Timestamp,
    descent :: Maybe (DistanceNND d),
    distance :: DistancePD d,
    duration :: DurationPD,
    title :: Text,
    warnings :: List Text
  }
  deriving stock (Eq, Show)

makeFieldLabelsNoPrefix ''GarminAct

-- Example format:
--
-- Activity Type,Date,Favorite,Title,Distance,Calories,Time,Avg HR,Max HR,Aerobic TE,Avg Run Cadence,Max Run Cadence,Avg Pace,Best Pace,Total Ascent,Total Descent,Avg Stride Length,Avg Vertical Ratio,Avg Vertical Oscillation,Avg Ground Contact Time,Avg GAP,Normalized Power® (NP®),Training Stress Score®,Avg Power,Max Power,Steps,Total Reps,Total Sets,Decompression,Best Lap Time,Number of Laps,Moving Time,Elapsed Time,Min Elevation,Max Elevation
-- Running,2025-02-06 17:06:03,false,"Wellington Running","5.48","447","00:31:24","153","176","3.6","153","173","5:44","4:06","215","200","1.15","8.6","9.5","281","5:01","371","0.0","343","641","4,808","--","--","No","00:02:15.3","6","00:31:08","00:32:57","-4","190"

parseGarminRow ::
  forall (d :: DistanceUnit).
  (SingI d) =>
  List FilterExpr ->
  NamedRecord ->
  Parser (Maybe (GarminAct d))
parseGarminRow @d globalFilters r = do
  activityType <- MkActivityType <$> r .: "Activity Type"

  Expr.guardActivityType globalFilters activityType $ do
    title <- r .: "Title"
    datetime <- parseDatetime =<< r .: "Date"
    distance <- parseDistance activityType r

    (mAscentErr, ascent) <- parseAscentDescent @d "Total Ascent" r
    (mDescentErr, descent) <- parseAscentDescent @d "Total Descent" r
    let elevErrs = case (mAscentErr, mDescentErr) of
          (Nothing, Nothing) -> []
          (Just a, Nothing) -> [a]
          (Nothing, Just d) -> [d]
          (Just a, Just d) -> [a, d]

    -- NOTE: [Garmin Time]
    --
    -- First, note that the "Time" field has been renamed "Total Time"
    -- (henceforth referenced by the latter), some time around 2026.
    --
    -- Prefer "Moving Time", but fall back to others as needed. We used to
    -- prioritize "Elapsed Time" over "Total Time", however, this ended up
    -- being a problem for some data. For instance, I have some
    -- "Trail Running" and "Track Running" events with e.g.
    --
    --   - Moving Time: "No"
    --   - Total Time: "00:57:56"
    --   - Elapsed Time: "00:00:29.3"
    --
    -- So "Moving Time" is invalid, and "Elapsed Time" is way off. Hence
    -- "Total Time" is the better fallback. Note that the actual activities
    -- have normal looking values in the watch itself, so I'm not sure why
    -- the exported data is weird.
    --
    -- In any case, this is what we want to do when things go wrong.
    let timeFields = ["Moving Time", "Total Time", "Time", "Elapsed Time"]
    duration <-
      asum1 @NonEmpty $ (parseDuration <=< (.:) r) <$> timeFields

    ts <- TS.fromLocalTime datetime

    pure
      MkGarminAct
        { ascent,
          atype = activityType,
          datetime = ts,
          descent,
          distance,
          duration,
          title,
          warnings = elevErrs
        }
  where
    parseDatetime :: String -> Parser LocalTime
    parseDatetime = Format.parseTimeM False Format.defaultTimeLocale timeFmt

    parseDuration :: Text -> Parser DurationPD
    parseDuration = failErr . P.parseAllWith movingTimeParser

    movingTimeParser :: P.MParser DurationPD
    movingTimeParser = do
      h <- MP.takeP (Just "digits") 2
      MPC.char ':'
      m <- MP.takeP (Just "digits") 2
      MPC.char ':'

      -- The last bit might not be an integer e.g. 00:23:40.5 (40.5), so we
      -- take all, round it, then convert back to text for final parsing.
      --
      -- Kind of clumsy, but the alternative would be to give up rounding,
      -- so we do it this way.
      s <- P.parseDigits @Double
      let sTxt = showt $ round @_ @Int s

      failErr $ P.parseAll (h <> "h" <> m <> "m" <> sTxt <> "s")

    timeFmt = "%Y-%m-%d %H:%M:%S"

readActivitiesCsv ::
  forall env k es.
  ( HasCallStack,
    FileReader :> es,
    LoggerNS env k es
  ) =>
  DistanceUnit ->
  List FilterExpr ->
  Path Abs File ->
  Eff es SomeActivities
readActivitiesCsv @env @_ @es inputDistUnit globalFilters csvPath = addNamespace @env ns $ do
  -- 1. Read csv into bytestring.
  bs <- readCsv csvOsPath

  someActivitiesList <- case inputDistUnit of
    Foot -> throwM GarminFeet
    Meter -> throwM GarminMeters
    Kilometer -> bsToActivities Kilometer bs
    Mile -> bsToActivities Mile bs

  case Activity.mkSomeActivitiesFail someActivitiesList of
    Err err -> throwM $ GarminOther err
    Ok someActivities -> pure someActivities
  where
    csvOsPath = toOsPath csvPath
    bsToTxt = decodeUtf8Lenient . toStrictBS
    ns = Utils.Show.showtPath csvPath

    bsToActivities ::
      forall (d :: DistanceUnit) ->
      (SingI d) =>
      ByteString ->
      Eff es (List SomeActivity)
    bsToActivities d bs = do
      let parseFn = parseGarminRow @d globalFilters
      case CsvS.decodeByNameWithP parseFn opts (fromStrictBS bs) of
        Left err -> throwM $ GarminDecode err
        -- idx starts at 2 because of the header
        Right (_, rs) -> do
          (_, posErrs, acts) <- foldGarmin (2, [], []) rs

          unless (posErrs == mempty) $ do
            $(Logger.logWarn)
              $ Utils.Show.mkNonPosErrMsg
                "on line(s)"
                posErrs

          pure acts

    opts = Csv.defaultDecodeOptions

    toSomeActivity :: (SingI d) => GarminAct d -> SomeActivity
    toSomeActivity @d gr =
      MkSomeActivity (sing @d)
        $ MkActivity
          { ascent = fromMaybe zero $ gr ^. #ascent,
            atype = Just $ gr ^. #atype,
            datetime = gr ^. #datetime,
            descent = fromMaybe zero $ gr ^. #descent,
            distance = Distance.forceUnit $ gr ^. #distance,
            duration = gr ^. #duration,
            labels = Set.fromList [],
            title = Just $ gr ^. #title
          }

    foldGarmin ::
      forall d.
      (SingI d) =>
      GarminAcc ->
      Records (Maybe (GarminAct d)) ->
      Eff es GarminAcc
    foldGarmin @d (!idx, posErrs, activitiesList) = \case
      (Nil mErr leftover) -> do
        -- log leftover data
        unless (BSL.null leftover)
          $ $(Logger.logWarn)
          $ "Csv bytes leftover on line "
          <> showt idx
          <> ": "
          <> bsToTxt leftover

        posErrs' <- case mErr of
          Just err -> handleErr posErrs idx err
          Nothing -> pure posErrs

        pure (idx + 1, posErrs', activitiesList)
      Cons (Left err) rs -> do
        posErrs' <- handleErr posErrs idx err

        foldGarmin (idx + 1, posErrs', activitiesList) rs
      Cons (Right mr) rs -> case mr of
        Just r -> do
          -- Handle general warnings here.
          for_ (r ^. #warnings) (handleWarn idx)

          foldGarmin (idx + 1, posErrs, toSomeActivity @d r : activitiesList) rs
        Nothing ->
          foldGarmin (idx + 1, posErrs, activitiesList) rs

    -- Basically, handle known errors better than always printing out each
    -- one individually. At least for zero errors this is way too verbose.
    handleErr :: List Natural -> Natural -> String -> Eff es (List Natural)
    handleErr nonPosErrs idx err
      | Utils.isNonPosError errTxt = pure $ idx : nonPosErrs
      | otherwise = do
          $(Logger.logError)
            $ "Csv parse error on line "
            <> showt idx
            <> ": "
            <> errTxt
          pure nonPosErrs
      where
        errTxt = packText err

    handleWarn :: Natural -> Text -> Eff es Unit
    handleWarn idx err =
      $(Logger.logWarn)
        $ "Csv parse warning on line "
        <> showt idx
        <> ": "
        <> err

-- Index and parsed activities
type GarminAcc =
  Tuple3
    -- index
    Natural
    -- non-positive errors
    (List Natural)
    -- result
    (List SomeActivity)

-- heuristics to decide if we should decode csv or json.
getActivitiesType ::
  (Logger :> es) =>
  -- | Activities path.
  Path Abs File ->
  Eff es ActivitiesType
getActivitiesType activitiesPath = do
  if
    -- 1. Ends w/ .csv -> read garmin csv
    | activitiesExt == [osp|.csv|] -> pure ActivitiesGarmin
    -- 2. Ends w/ .json -> read custom json
    | activitiesExt == [osp|.json|] -> pure ActivitiesDefault
    | activitiesExt == [osp|.jsonc|] -> pure ActivitiesDefault
    -- 3. Name contains the strings 'garmin', assume csv
    | "garmin" `T.isInfixOf` activitiesBaseNameTxt -> pure ActivitiesGarmin
    -- 4. Otherwise default to json
    | otherwise -> do
        let msg =
              mconcat
                [ "Unknown file type: '",
                  packText $ decodeLenient activitiesOsPath,
                  "'. Guessing custom json format."
                ]
        $(Logger.logWarn) msg
        pure ActivitiesDefault
  where
    activitiesOsPath = toOsPath activitiesPath
    activitiesBaseName = OsPath.takeBaseName activitiesOsPath
    activitiesBaseNameTxt = T.toCaseFold $ packText $ decodeLenient activitiesBaseName
    activitiesExt = OsPath.takeExtension activitiesOsPath

-- | Parses the distance. Non-trivial as the units can apparently vary with
-- the activity type (ugh).
parseDistance ::
  forall d.
  (SingI d) =>
  ActivityType ->
  NamedRecord ->
  Parser (DistancePD d)
parseDistance @d actTy r = do
  distance <- parseX @PDouble =<< r .: "Distance"
  pure $ case actTy of
    -- "Track Running" appears to be in meters. Online research indicates this
    -- can be a function of a setting on the device (perhaps miles could be
    -- yards?), but there are complaints that it is meters for "miles users"
    -- too. Setting this to meters until we can figure out something
    -- smarter (optional setting in config?).
    "Track Running" ->
      DistanceU.convertDistance d $ MkDistance @Meter distance
    _ -> MkDistance distance

parseAscentDescent ::
  forall (d :: DistanceUnit).
  (SingI d) =>
  ByteString ->
  NamedRecord ->
  Parser (Tuple2 (Maybe Text) (Maybe (DistanceNND d)))
parseAscentDescent @d key r = do
  r .: key <&> \case
    -- Sometimes garmin stores these as '--'.
    "--" -> (Nothing, Nothing)
    other -> case P.parseAll @NNDouble other of
      -- We don't want failures to kill the entire parse, so no fail. Would
      -- be nice to log these.
      Err err ->
        let msg =
              mconcat
                [ "Error parsing elevation '",
                  decodeUtf8Lenient key,
                  "': ",
                  packText err
                ]
         in (Just msg, Nothing)
      Ok distance -> (Nothing,) $ Just $ case sing @d of
        SFoot -> DistanceU.convertDistance d $ MkDistance @Foot distance
        SMeter -> DistanceU.convertDistance d $ MkDistance @Meter distance
        SKilometer -> DistanceU.convertDistance d $ MkDistance @Meter distance
        SMile -> DistanceU.convertDistance d $ MkDistance @Foot distance

parseX :: forall x. (P.Parser x) => Text -> Parser x
parseX = P.parseAll >>> failErr

readCsv ::
  (FileReader :> es) =>
  OsPath ->
  Eff es ByteString
readCsv = fmap massageBs . readBinaryFile
  where
    -- Csv spec: https://datatracker.ietf.org/doc/html/rfc4180
    massageBs :: ByteString -> ByteString
    massageBs =
      BS.intercalate ","
        . fmap escapeDQuotes
        . BS.split commaW8

    -- According the spec, if double quotes appear in a field then the
    -- field should be surrounded in double quotes and the internal quotes
    -- should be doubled e.g.
    --
    --            "aaa","b""bb","ccc"
    --
    -- Garmin does not do this (classic), so we have to, or parsing will fail.
    escapeDQuotes :: ByteString -> ByteString
    escapeDQuotes bs = fromMaybe bs (mEscapeDQuotes bs)

    -- If a field starts and ends w/ dquotes, find/replace all internal
    -- dquotes with 2x dquotes.
    mEscapeDQuotes :: ByteString -> Maybe ByteString
    mEscapeDQuotes bs = do
      (cStart, r1) <- BS.uncons bs
      guard $ cStart == dquoteW8

      (inner, cEnd) <- BS.unsnoc r1
      guard $ cEnd == dquoteW8

      let escaped = replaceBs "\"" "\"\"" inner
      pure
        . BS.cons dquoteW8
        $ BS.snoc escaped dquoteW8

    commaW8 :: Word8
    commaW8 = 44

    dquoteW8 :: Word8
    dquoteW8 = 34

replaceBs :: ByteString -> ByteString -> ByteString -> ByteString
replaceBs needle replacement haystack =
  BS.intercalate replacement (splitOn needle haystack)

splitOn :: ByteString -> ByteString -> List ByteString
splitOn needle = go
  where
    l = BS.length needle
    breaker = BS.breakSubstring needle
    go s =
      let (pre, post) = breaker s
       in pre
            : if BS.null post
              then []
              else go (BS.drop l post)
