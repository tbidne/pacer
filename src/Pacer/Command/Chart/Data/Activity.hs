{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Pacer.Command.Chart.Data.Activity
  ( -- * Activity
    Activity (..),

    -- ** Functions
    derivePace,

    -- * SomeActivity
    SomeActivity (..),
    someActivityIso,
    someActivityApplyActivity,

    -- ** From JSON
    parseSomeActivityMaybeJson,

    -- ** Functions
    deriveSomePace,

    -- * SomeActivities
    SomeActivityKey (..),
    SomeActivities (..),

    -- ** From JSON
    parseSomeActivityListJson,
    readActivitiesJson,

    -- ** Construction
    mkSomeActivitiesFail,
    mkSomeActivities,
    ActivityDatetimeOverlapE (..),

    -- ** Elimination
    someActivitiesToNE,
    someActivitiesToList,

    -- ** Functions
    mapSomeActivities,
    mapAccumSomeActivities,
    unionSomeActivities,
  )
where

import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HMap
import Data.List.NonEmpty qualified as NE
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Set.NonEmpty qualified as NESet
import Data.Time.Relative qualified as RelTime
import Effectful.Logger.Dynamic qualified as Logger
import Pacer.Class.Parser qualified as P
import Pacer.Command.Chart.Data.Activity.ActivityLabel (Label)
import Pacer.Command.Chart.Data.Activity.ActivityType (ActivityType)
import Pacer.Command.Chart.Data.Expr (FilterExpr)
import Pacer.Command.Chart.Data.Expr qualified as Expr
import Pacer.Command.Chart.Data.Time.Timestamp (Timestamp)
import Pacer.Command.Chart.Data.Time.Timestamp qualified as TS
import Pacer.Command.Derive qualified as Derive
import Pacer.Data.Distance
  ( DistanceNND,
    DistancePD,
    DistanceUnit,
    HasDistance
      ( DistanceVal,
        HideDistance,
        distanceOf,
        distanceUnitOf,
        hideDistance
      ),
    SomeDistance (MkSomeDistance),
    SomeDistanceNND,
    SomeDistancePD,
  )
import Pacer.Data.Distance.Units
  ( ConvertDistance (ConvertedDistance, convertDistance_),
  )
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration (DurationPD)
import Pacer.Data.Pace (PacePD, SomePacePD)
import Pacer.Prelude
import Pacer.Utils qualified as Utils
import Pacer.Utils.Json
  ( AesonE (MkAesonE),
    JsonParser,
    JsonValue,
    ToJSON (toJSON),
    (.:),
    (.:?),
    (.:?:),
    (.=),
  )
import Pacer.Utils.Json qualified as Json
import Pacer.Utils.Show qualified as Show

-------------------------------------------------------------------------------
--                                 Activity                                  --
-------------------------------------------------------------------------------

-- | Type for activities.
type Activity :: DistanceUnit -> Type
data Activity dist = MkActivity
  { -- | Total ascent.
    ascent :: DistanceNND dist,
    -- | The type of the activity. This is only used in filtering, hence it
    -- is arguably redundant due to the existence of 'labels'. Its only
    -- justification is for interfacing with garmin (which has exactly one
    -- type), and though we could just parse that into labels, it is probably
    -- simpler to separate them.
    atype :: Maybe ActivityType,
    -- | The start time of the activity.
    datetime :: Timestamp,
    -- | Total descent.
    descent :: DistanceNND dist,
    -- | The activity's total distance.
    distance :: DistancePD dist,
    -- | The activity's total duration.
    duration :: DurationPD,
    -- | Optional labels.
    labels :: Set Label,
    -- | Optional title.
    title :: Maybe Text
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

makeFieldLabelsNoPrefix ''Activity

-------------------------------------------------------------------------------
--                                    Units                                  --
-------------------------------------------------------------------------------

instance (SingI dist) => ConvertDistance (Activity dist) where
  type ConvertedDistance (Activity dist) e = Activity e
  type ToConstraints (Activity dist) _ = CUnit

  convertDistance_ r =
    MkActivity
      { ascent = convertDistance_ $ r ^. #ascent,
        atype = r ^. #atype,
        datetime = r ^. #datetime,
        descent = convertDistance_ $ r ^. #descent,
        distance = convertDistance_ $ r ^. #distance,
        duration = r ^. #duration,
        labels = r ^. #labels,
        title = r ^. #title
      }

instance (SingI dist) => HasDistance (Activity dist) where
  type DistanceVal (Activity dist) = DistancePD dist
  type HideDistance (Activity dist) = SomeActivity

  distanceUnitOf :: forall e. (SingI e) => Activity e -> DistanceUnit
  distanceUnitOf @e _ = fromSingI @_ @e

  distanceOf = view #distance

  hideDistance :: (SingI e) => Activity e -> SomeActivity
  hideDistance @e = MkSomeActivity (sing @e)

-------------------------------------------------------------------------------
--                                    Misc                                   --
-------------------------------------------------------------------------------

-- | Derives the pace from a activity.
derivePace :: (SingI d) => Activity d -> PacePD d
derivePace r =
  Derive.derivePace
    (r ^. #distance)
    (r ^. #duration)

-------------------------------------------------------------------------------
--                                SomeActivity                               --
-------------------------------------------------------------------------------

-- | Existential quantifies an Activity's distance.
type SomeActivity :: Type
data SomeActivity where
  MkSomeActivity :: Sing d -> Activity d -> SomeActivity

-------------------------------------------------------------------------------
--                                Base Classes                               --
-------------------------------------------------------------------------------

instance NFData SomeActivity where
  rnf (MkSomeActivity s r) = s `deepseq` r `deepseq` ()

instance Eq SomeActivity where
  (==) = applySomeActivity2 (==)

instance Show SomeActivity where
  showsPrec i (MkSomeActivity s r) =
    showParen
      (i >= 11)
      ( showString "MkSomeActivity "
          . showsPrec 11 s
          . showSpace
          . withSingI s showsPrec 11 r
      )

instance
  ( k ~ A_Lens,
    x ~ Maybe ActivityType,
    y ~ Maybe ActivityType
  ) =>
  LabelOptic "atype" k SomeActivity SomeActivity x y
  where
  labelOptic =
    lens
      (\(MkSomeActivity _ a) -> a ^. #atype)
      (\(MkSomeActivity s a) b -> MkSomeActivity s (set' #atype b a))

instance
  ( k ~ A_Lens,
    x ~ Timestamp,
    y ~ Timestamp
  ) =>
  LabelOptic "datetime" k SomeActivity SomeActivity x y
  where
  labelOptic =
    lens
      (\(MkSomeActivity _ a) -> a ^. #datetime)
      (\(MkSomeActivity s a) b -> MkSomeActivity s (set' #datetime b a))

instance
  ( k ~ A_Lens,
    x ~ DurationPD,
    y ~ DurationPD
  ) =>
  LabelOptic "duration" k SomeActivity SomeActivity x y
  where
  labelOptic =
    lens
      (\(MkSomeActivity _ a) -> a ^. #duration)
      (\(MkSomeActivity s a) b -> MkSomeActivity s (set' #duration b a))

instance
  ( k ~ A_Lens,
    x ~ Set Label,
    y ~ Set Label
  ) =>
  LabelOptic "labels" k SomeActivity SomeActivity x y
  where
  labelOptic =
    lens
      (\(MkSomeActivity _ a) -> a ^. #labels)
      (\(MkSomeActivity s a) b -> MkSomeActivity s (set' #labels b a))

instance
  ( k ~ A_Lens,
    x ~ Maybe Text,
    y ~ Maybe Text
  ) =>
  LabelOptic "title" k SomeActivity SomeActivity x y
  where
  labelOptic =
    lens
      (\(MkSomeActivity _ a) -> a ^. #title)
      (\(MkSomeActivity s a) b -> MkSomeActivity s (set' #title b a))

-------------------------------------------------------------------------------
--                               Serialization                               --
-------------------------------------------------------------------------------

-- NOTE: The ToJSON test here is used entirely for logging. Consequently,
-- we do not have to care _too_ much about display e.g. the duration is
-- display as a "time string" (e.g. "5m30s") rather than our normal display,
-- (5:30). This is a round trip, though if we ever want to display it, we
-- should change it.

instance ToJSON SomeActivity where
  toJSON (MkSomeActivity sz r) =
    Json.object
      $ [ "ascent" .= withSingI sz display (r ^. #ascent),
          "datetime" .= (r ^. #datetime),
          "descent" .= withSingI sz display (r ^. #descent),
          "distance" .= withSingI sz display (r ^. #distance),
          "labels" .= (r ^. #labels),
          "time" .= durationTimeString
        ]
      ++ Json.encodeMaybes
        [ ("title", r ^. #title),
          ("type", view #unActivityType <$> r ^. #atype)
        ]
    where
      durationTimeString =
        RelTime.toString
          . RelTime.fromSeconds
          . floor
          $ r
          ^. (#duration % #unDuration % #unPositive)

-- | Parse SomeActivity. Returns Nothing if we are given some type filters
-- and the type does not match.
parseSomeActivityMaybeJson ::
  -- | Optional filters. Only applies type filters.
  List FilterExpr ->
  JsonValue ->
  JsonParser (Maybe SomeActivity)
parseSomeActivityMaybeJson globalFilters = Json.withObject "SomeActivity" $ \v -> do
  mAType <- v .:? "type"

  Expr.guardMActivityType globalFilters mAType $ do
    datetime <- v .: "datetime"

    someDistanceTxt <- v .: "distance"
    someDistance <- failErr . P.parseAll $ someDistanceTxt

    ascentTxt <- v .:? "ascent"
    ascentD <- for ascentTxt (failErr . P.parseAll @SomeDistanceNND)

    descentTxt <- v .:? "descent"
    descentD <- for descentTxt (failErr . P.parseAll @SomeDistanceNND)

    durationTxt <- v .: "time"
    duration <- failErr . P.parseAll $ durationTxt

    labels <- v .:?: "labels"
    title <- v .:? "title"

    Json.failUnknownFields
      "SomeActivity"
      [ "ascent",
        "datetime",
        "descent",
        "distance",
        "time",
        "labels",
        "title",
        "type"
      ]
      v

    pure $ case someDistance of
      MkSomeDistance @d s distance ->
        withSingI s
          $
          -- Convert ascent and descent into common units.
          let ascent = maybe zero (DistU.convertDistance d) ascentD
              descent = maybe zero (DistU.convertDistance d) descentD
           in MkSomeActivity s
                $ MkActivity
                  { ascent,
                    atype = mAType,
                    datetime,
                    descent,
                    distance,
                    duration,
                    labels,
                    title
                  }

-------------------------------------------------------------------------------
--                                    Units                                  --
-------------------------------------------------------------------------------

instance ConvertDistance SomeActivity where
  type ConvertedDistance SomeActivity e = Activity e
  type ToConstraints SomeActivity _ = CUnit

  convertDistance_ (MkSomeActivity s x) = withSingI s convertDistance_ x

instance HasDistance SomeActivity where
  type DistanceVal SomeActivity = SomeDistancePD
  type HideDistance SomeActivity = SomeActivity

  distanceUnitOf (MkSomeActivity s _) = fromSing s

  distanceOf (MkSomeActivity s r) = withSingI s $ hideDistance $ distanceOf r

  hideDistance = id

-------------------------------------------------------------------------------
--                                    Misc                                   --
-------------------------------------------------------------------------------

-- | Applies the function to the underlying activity.
someActivityApplyActivity :: (forall d. Activity d -> b) -> SomeActivity -> b
someActivityApplyActivity f (MkSomeActivity _ r) = f r

-- | 'Iso' between 'SomeActivity' and 'Activity'. Note that this converts the
-- underlying distance to the requested unit, hence the actual value _can_
-- change. Thus the isomorphism must be understood in terms of the
-- hypothetical equivalence class on distance units.
someActivityIso :: forall d. (SingI d) => Iso' SomeActivity (Activity d)
someActivityIso =
  iso
    (\(MkSomeActivity s r) -> withSingI s convertDistance_ r)
    hideDistance

-------------------------------------------------------------------------------
--                              SomeActivityKey                              --
-------------------------------------------------------------------------------

-- | Key for 'SomeActivities'. Eq/Ord use an equivalence class on the timestamp,
-- used to enforce that timestamps are unique.
newtype SomeActivityKey
  = MkSomeActivityKey {unSomeActivityKey :: SomeActivity}
  deriving stock (Generic, Show)
  deriving anyclass (NFData)

-------------------------------------------------------------------------------
--                                Base Classes                               --
-------------------------------------------------------------------------------

instance Eq SomeActivityKey where
  MkSomeActivityKey (MkSomeActivity _ r1)
    == MkSomeActivityKey (MkSomeActivity _ r2) =
      r1 ^. #datetime == r2 ^. #datetime

instance Ord SomeActivityKey where
  MkSomeActivityKey (MkSomeActivity _ r1)
    <= MkSomeActivityKey (MkSomeActivity _ r2) =
      r1 ^. #datetime <= r2 ^. #datetime

-------------------------------------------------------------------------------
--                                    Units                                  --
-------------------------------------------------------------------------------

instance HasDistance SomeActivityKey where
  type DistanceVal SomeActivityKey = SomeDistancePD
  type HideDistance SomeActivityKey = SomeActivityKey

  distanceUnitOf :: SomeActivityKey -> DistanceUnit
  distanceUnitOf (MkSomeActivityKey sr) = distanceUnitOf sr

  distanceOf :: SomeActivityKey -> SomeDistancePD
  distanceOf (MkSomeActivityKey sr) = distanceOf sr

  hideDistance = id

-------------------------------------------------------------------------------
--                               SomeActivities                              --
-------------------------------------------------------------------------------

-- | Holds multiple activities.
newtype SomeActivities
  = MkSomeActivities {unSomeActivities :: NESet SomeActivityKey}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

-------------------------------------------------------------------------------
--                                    Units                                  --
-------------------------------------------------------------------------------

instance HasDistance SomeActivities where
  type DistanceVal SomeActivities = SomeDistancePD
  type HideDistance SomeActivities = SomeActivities

  distanceUnitOf :: SomeActivities -> DistanceUnit
  distanceUnitOf (MkSomeActivities (SetToSeqNE (srk :<|| _))) =
    distanceUnitOf srk

  distanceOf :: SomeActivities -> SomeDistancePD
  distanceOf (MkSomeActivities (SetToSeqNE (srk :<|| _))) = distanceOf srk

  hideDistance = id

-------------------------------------------------------------------------------
--                               Serialization                               --
-------------------------------------------------------------------------------

-- | Parser for a json list of activities.
parseSomeActivityListJson ::
  -- | Global filters to apply to activity types.
  List FilterExpr ->
  -- | Json value to decode.
  JsonValue ->
  JsonParser (List (ResultDefault SomeActivity))
parseSomeActivityListJson globalFilters = Json.withObject "SomeActivities" $ \v -> do
  actMErrs <- Json.explicitParseField parseActs v "activities"

  let actErrs = foldl' elimNothing [] actMErrs

  Json.failUnknownFields "SomeActivities" ["activities"] v
  pure actErrs
  where
    -- Parses json into one of three values:
    --
    --   - Ok (Just act): Successful parse.
    --   - Ok Nothing: Successfully parsed a type that is filtered out.
    --   - Err err: Parser fail.
    parseAct :: JsonValue -> JsonParser (ResultDefault (Maybe SomeActivity))
    parseAct = pure . Json.parseResult (parseSomeActivityMaybeJson globalFilters)

    parseActs :: JsonValue -> JsonParser (List (ResultDefault (Maybe SomeActivity)))
    parseActs = Json.listParser parseAct

    elimNothing xs = \case
      Ok Nothing -> xs
      Ok (Just y) -> Ok y : xs
      Err e -> Err e : xs

type ParseAcc =
  Tuple3
    -- Successfully parsed activitites
    (List SomeActivity)
    -- List of indexes where we encountered a non-positive error, for later
    -- error reporting.
    (List Word8)
    -- Current index.
    Word8

-- | Attempts to decode a json(c) file to SomeActivities. The semantics are:
--
-- 1. Non-positive values are a non-fatal warning.
-- 3. Other individual activity errors are a non-fatal error.
-- 2. Overlaps are a fatal error.
readActivitiesJson ::
  forall env k es.
  ( HasCallStack,
    FileReader :> es,
    LoggerNS env k es
  ) =>
  List FilterExpr ->
  Path Abs File ->
  Eff es SomeActivities
readActivitiesJson @env @_ @es globalFilters activitiesPath = addNamespace @env ns $ do
  someActivitesList <-
    Json.readDecodeJsonP
      (parseSomeActivityListJson globalFilters)
      activitiesPath

  -- Iterate through results, collecting successes and non-positive errors.
  -- Other errors are logged as we encounter them.
  let f :: ParseAcc -> ResultDefault SomeActivity -> Eff es ParseAcc
      f (as, !es, !idx) = \case
        -- Success, add to acc and inc index.
        Ok a -> pure (a : as, es, idx + 1)
        -- Failure. if non-positive error, add to err acc. Otherwise log and
        -- continue.
        Err err -> do
          let errTxt = packText err
          if Utils.isNonPosError errTxt
            then pure (as, idx : es, idx + 1)
            else do
              $(Logger.logError)
                $ "Json parse error: "
                <> errTxt
              pure (as, es, idx + 1)

  (success, nonPosErrs, _) <-
    foldlM f ([], [], 1 :: Word8) someActivitesList

  -- print out a better message for non-positive errors.
  case nonPosErrs of
    [] -> pure ()
    errs@(_ : _) ->
      $(Logger.logWarn)
        $ Show.mkNonPosErrMsg
          "for activity(-ies)"
          errs

  -- Now make the activities e.g. handle overlaps.
  case mkSomeActivitiesFail success of
    Ok x -> pure x
    Err err -> throwM $ mkAesonE err
  where
    mkAesonE = MkAesonE (Just (toOsPath activitiesPath))
    ns = Show.showtPath activitiesPath

mkSomeActivitiesFail :: (MonadFail m) => List SomeActivity -> m SomeActivities
mkSomeActivitiesFail xs = case xs of
  [] -> fail "Received empty list"
  (y : ys) -> case mkSomeActivities (y :| ys) of
    Err err -> fail $ displayException err
    Ok x -> pure x

data ActivityDatetimeOverlapE = MkActivityDatetimeOverlapE
  { r1 :: Tuple2 (Maybe Text) Timestamp,
    r2 :: Tuple2 (Maybe Text) Timestamp
  }
  deriving stock (Show)

instance Exception ActivityDatetimeOverlapE where
  displayException (MkActivityDatetimeOverlapE x1 x2) =
    unpackText
      $ mconcat
        [ "Found overlapping timestamps\n - ",
          fmtTitle mTitle1,
          ": ",
          TS.fmtTimestamp ts1,
          "\n - ",
          fmtTitle mTitle2,
          ": ",
          TS.fmtTimestamp ts2
        ]
    where
      fmtTitle Nothing = "<no title>"
      fmtTitle (Just t) = t

      ((mTitle1, ts1), (mTitle2, ts2)) =
        if x1 <= x2
          then (x1, x2)
          else (x2, x1)

mkSomeActivities :: NonEmpty SomeActivity -> Result ActivityDatetimeOverlapE SomeActivities
mkSomeActivities (y@(MkSomeActivity _ r) :| ys) =
  bimap
    (uncurry MkActivityDatetimeOverlapE)
    (MkSomeActivities . fst)
    eDuplicate
  where
    -- The logic here is:
    --
    -- 1. Transform parsed @List -> NESet SomeActivityKey@
    -- 2. Simultaneously, accumulate a @Map Timestamp OverlapData@ to check
    --    for overlaps.
    --
    -- Why don't we just use the NESet to check for overlaps?
    --
    -- Because Timestamp's Ord will not detect the overlaps we want.
    -- For instance, the timestamps 2013-10-08 and 2013-10-08T12:14:30
    -- will compare non-equal (which we need for Eq/Ord to be lawful),
    -- but we want these to compare Eq for purposes of detecting
    -- overlaps. Thus we cannot rely solely on Timestamp's Ord for this, hence
    -- naive Set/Map etc. are out.
    --
    -- Instead, when given a timestamp @ts@, we @ts@ and all of it's
    -- "overlaps" to the Map. So for 2013-10-08T12:14:30, we'd have key/vals:
    --
    --     2013-10-08T12:14:30 => OverlapData1
    --     2013-10-08 => OverlapData2
    --
    -- OverlapData1 is considered "primary", whereas OverlapData2 is
    -- "secondary". When inserting @ts@, we verify two conditions:
    --
    -- See NOTE: [Timestamp Overlaps] for details.
    eDuplicate = foldr go initVal ys

    initVal =
      Ok
        ( NESet.singleton (MkSomeActivityKey y),
          initOverlapData
        )

    initOverlapData :: HashMap Timestamp OverlapData
    initOverlapData = activityToOverlapMap r

    -- NOTE: [SomeActivities error short-circuit]
    --
    -- Notice anything unfortunate about this function? It is not lazy in its
    -- right argument, despite being called with foldr! This is a shame as it
    -- means it will not short-circuit in the event of an error. While we need
    -- the accumulating map to actually check for errors (hence it is unclear
    -- how to achieve short-cicuiting w/ foldr), surely we could rewrite this
    -- to short-circuit with ordinary recursion?
    --
    -- Alas, there is a complication. At this point, we have already decoded
    -- the bytestring into @List SomeActivity@, so we are stuck with linear
    -- time anyway. What we'd want is a way to stream the decoding and check
    -- for errors right from the get go.
    --
    -- Manual testing with both foldl' and direct recursion possibly showed
    -- a (very) minor improvement on the larger benchmarks (10,000 activities),
    -- but it was so modest that it is hard to distinguish from noise. For now,
    -- we will stick with the status quo, with an eye towards real streaming.
    go :: SomeActivity -> SomeActivitiesAcc -> SomeActivitiesAcc
    go _ (Err overlap) = Err overlap
    go someActivity@(MkSomeActivity _ q) (Ok (acc, foundKeys)) =
      case checkOverlap q foundKeys of
        Ok foundKeys' ->
          let acc' = NESet.insert (MkSomeActivityKey someActivity) acc
           in Ok (acc', foundKeys')
        Err overlapped -> Err ((q ^. #title, q ^. #datetime), overlapped)

-- REVIEW: Now that I think about it, this elaborate overlap detection might
-- not be worth it. First, note that Timestamp's Eq/Ord is lawful exactly
-- because it does not detect overlaps: Timestamps w/ less precision are
-- always considered "lesser" than those with more.
--
-- The entire point of overlap detection is for preventing ambiguities when
-- creating charts e.g. if we have activities with datetimes:
--
--     2024-10-08
--     2024-10-08T12:30:00
--
-- How do we sort these? Well, our Eq/Ord always does just fine by arbtirarily
-- deciding less precision means less. And if the user supplies an actual
-- duplicate e.g. another 2024-10-08, well that is always an error.
--
-- So what does overlap detection buy us? Arguably not much. If we just resort
-- to our Eq/Ord then duplicate detect is much simple, and we do not really
-- lose much. Consider removing it.

-- | NOTE: [Timestamp Overlaps]
--
-- Timestamp data we use when checking for overlaps. First, we partition
-- timestamps into "primary" and "secondary" categories. Primary timestamps
-- are those that correspond to an actual Activity i.e. activity.datetime.
-- Secondary timestamps are all of the potential "overlaps" for primary
-- timestamps. For instance, given an activity with timestamp
--
-- @
--    ts := "2024-08-10T13:15:30-0700"
-- @
--
-- Then we will have:
--
-- @
--   "2024-08-10T13:15:30-0700" -- primary
--   "2024-08-10T13:15:30"      -- secondary
--   "2024-08-10"               -- secondary
-- @
--
-- An "overlap error" is defined as having a primary timestamp duplicate some
-- other (primary or secondary) timestamp.
--
-- Then when checking a new timestamp @ts@ for uniqueness, we verify:
--
-- 1. @ts@ does not exist in the map as a _primary_ or _secondary_ key.
--
--     Both of these are errors. The former means we have an ordinary duplicate,
--     whereas the latter is an overlap.
--
-- 2. None of @ts@'s overlaps (hence, secondary keys) exist in the map as
--    a primary key.
--
-- Notice that encountering duplicate secondary keys is fine e.g.
--
-- @
--   "2024-08-10T13:15:30"
--   "2024-08-10T12:15:30"
-- @
--
-- will have the same secondary key @2024-08-10@, but that is not a conflict.
data OverlapData
  = -- | The value is a _primary_ key i.e. the timestamp corresponds
    -- to an actual Activity's. The only caveat here is that it might not be
    -- "exact" equality in the case of zoned time e.g.
    --
    --   2024-08-10T13:15:30-0700
    --   2024-08-10T12:15:30-0800
    --
    -- will compare Eq because of UTC conversions, though they are not
    -- strictly the same data.
    OverlapPrimary Timestamp (Maybe Text)
  | -- | The value is a _secondary_ key i.e. the timestamp is merely an
    -- overlap for some activity's actual timestamp.
    OverlapSecondary Timestamp (Maybe Text)

-- | Verifies that the given timestamp does not overlap with any map entries.
-- An overlap is defined as a primary timestamp equaling some other
-- (primary or secondary) timestamp.
checkOverlap ::
  -- | Timestamp to insert.
  Activity d ->
  -- | Map.
  HashMap Timestamp OverlapData ->
  -- | Error or new map, with the timestamp (and overlaps) inserted.
  Result TitleAndTime (HashMap Timestamp OverlapData)
checkOverlap activity map = case HMap.lookup (activity ^. #datetime) map of
  -- 1. The timestamp exists in the map, error.
  Just (OverlapPrimary origTs mTitle) -> Err (mTitle, origTs)
  Just (OverlapSecondary origTs mTitle) -> Err (mTitle, origTs)
  -- 2. Timestamp does not exist in the map, check its overlaps for a
  --    match.
  Nothing ->
    let overlaps = TS.strictOverlaps (activity ^. #datetime)
        init =
          activityToOverlapMap'
            (activity ^. #datetime)
            (activity ^. #title)
            overlaps
     in HMap.union map <$> foldr go (Ok init) overlaps
  where
    go ::
      Timestamp ->
      Result TitleAndTime (HashMap Timestamp OverlapData) ->
      Result TitleAndTime (HashMap Timestamp OverlapData)
    go t acc = case HMap.lookup t map of
      -- 2.1 The timestamp has an overlap that exists as a _primary_
      --     key in the map, error.
      Just (OverlapPrimary origTs mTitle) -> Err (mTitle, origTs)
      -- 2.2 The timestamp either does not exist in the map or it only exists
      --     as a _secondary_ key. That is fine.
      _ -> acc

-- | Creates a map based on the activity. Adds the activity's timestamp as a
-- Primary entry and all potential overlaps as secondary entries.
activityToOverlapMap :: Activity d -> HashMap Timestamp OverlapData
activityToOverlapMap activity =
  activityToOverlapMap'
    (activity ^. #datetime)
    (activity ^. #title)
    (TS.strictOverlaps $ activity ^. #datetime)

-- | Helper for 'activityToOverlapMap'. This exists entirely so we do not have
-- to calculate the overlaps twice in some places. It is intended to always
-- be called like:
--
-- @
--   activityToOverlapMap' r.datetime r.title (TS.strictOverlaps r.datetime)
-- @
--
-- 'activityToOverlapMap' should be preferred as it is safer to use correctly.
activityToOverlapMap' ::
  Timestamp ->
  Maybe Text ->
  List Timestamp ->
  HashMap Timestamp OverlapData
activityToOverlapMap' ts mTitle overlaps =
  HMap.fromList
    $ (ts, OverlapPrimary ts mTitle)
    : fmap
      (,OverlapSecondary ts mTitle)
      overlaps

type TitleAndTime = Tuple2 (Maybe Text) Timestamp

type SomeActivitiesAcc =
  Result
    (Tuple2 TitleAndTime TitleAndTime)
    (Tuple2 (NESet SomeActivityKey) (HashMap Timestamp OverlapData))

-------------------------------------------------------------------------------
--                                    Misc                                   --
-------------------------------------------------------------------------------

-- | Derives a pace from some activity.
deriveSomePace :: SomeActivity -> SomePacePD
deriveSomePace (MkSomeActivity sr r) = withSingI sr $ hideDistance $ derivePace r

applySomeActivity2 ::
  (forall d. (SingI d) => Activity d -> Activity d -> r) ->
  SomeActivity ->
  SomeActivity ->
  r
applySomeActivity2 f p1 p2 =
  DistU.convertToMeters p1 `f` DistU.convertToMeters p2

mapSomeActivities ::
  (forall d. Activity d -> Activity d) ->
  SomeActivities ->
  SomeActivities
mapSomeActivities f (MkSomeActivities s) = MkSomeActivities $ NESet.map g s
  where
    g (MkSomeActivityKey (MkSomeActivity d r)) =
      MkSomeActivityKey (MkSomeActivity d (f r))

mapAccumSomeActivities ::
  (Semigroup b) =>
  (forall d. Activity d -> Tuple2 (Activity d) b) ->
  SomeActivities ->
  Tuple2 SomeActivities b
mapAccumSomeActivities @b f (MkSomeActivities s) = (MkSomeActivities newActivities, result)
  where
    (newActivities, result) = Set.foldl' g init rest

    g ::
      Tuple2 (NESet SomeActivityKey) b ->
      SomeActivityKey ->
      Tuple2 (NESet SomeActivityKey) b
    g (rs, bs) (MkSomeActivityKey (MkSomeActivity d r)) =
      let (newActivity, b) = f r
       in ( NESet.insert (MkSomeActivityKey (MkSomeActivity d newActivity)) rs,
            b <> bs
          )

    root :: SomeActivityKey
    rest :: Set SomeActivityKey
    (root, rest) = NESet.deleteFindMin s

    initSet :: NESet SomeActivityKey
    (initSet, initB) = case root of
      MkSomeActivityKey (MkSomeActivity d r) ->
        let (activity1, b1) = f r
         in ( NESet.singleton (MkSomeActivityKey (MkSomeActivity d activity1)),
              b1
            )

    init :: Tuple2 (NESet SomeActivityKey) b
    init = (initSet, initB)

unionSomeActivities ::
  SomeActivities ->
  SomeActivities ->
  Result ActivityDatetimeOverlapE SomeActivities
unionSomeActivities xs ys = mkSomeActivities (toListSR xs <> toListSR ys)
  where
    toListSR :: SomeActivities -> NonEmpty SomeActivity
    toListSR (MkSomeActivities rs) =
      fmap (\(MkSomeActivityKey sr) -> sr)
        . NESet.toList
        $ rs

someActivitiesToNE :: SomeActivities -> NonEmpty SomeActivity
someActivitiesToNE =
  fmap (view #unSomeActivityKey)
    . NESet.toList
    . view #unSomeActivities

someActivitiesToList :: SomeActivities -> List SomeActivity
someActivitiesToList = NE.toList . someActivitiesToNE

makeFieldLabelsNoPrefix ''SomeActivityKey
