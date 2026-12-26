{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Pacer.Command.Chart.Data.ChartData
  ( -- * Primary
    ChartData (..),
    ChartY (..),
    ChartY1 (..),
    mkChartData,

    -- * Misc
    handleChartType,
    smoothRolling,
    smoothWindow,
    allGroups,
  )
where

import Data.Foldable1 (foldl1')
import Data.List (all)
import Data.List qualified as L
import Data.Sequence qualified as Seq
import Data.Sequence.NonEmpty qualified as NESeq
import Effectful.Logger.Dynamic (LogLevel (LevelDebug))
import Effectful.Logger.Dynamic qualified as Logger
import Pacer.Command.Chart.Data.Activity
  ( Activity (MkActivity, datetime, distance, duration),
    SomeActivities (MkSomeActivities),
    SomeActivity (MkSomeActivity),
    SomeActivityKey,
  )
import Pacer.Command.Chart.Data.Activity qualified as Activity
import Pacer.Command.Chart.Data.ChartRequest
  ( ChartRequest,
    ChartSmooth (smoothPeriod, smoothType),
    ChartSmoothType (ChartSmoothRolling, ChartSmoothWindow),
    ChartSumPeriod (ChartSumDays, ChartSumMonth, ChartSumWeek, ChartSumYear),
    ChartType (ChartTypeDefault, ChartTypeSum),
    YAxisType
      ( YAxisAscent,
        YAxisDescent,
        YAxisDistance,
        YAxisDuration,
        YAxisPace
      ),
  )
import Pacer.Command.Chart.Data.Expr (FilterExpr, eval)
import Pacer.Command.Chart.Data.Expr.Filter
  ( FilterType
      ( FilterAscent,
        FilterDate,
        FilterDescent,
        FilterDistance,
        FilterDuration,
        FilterLabel,
        FilterPace,
        FilterType
      ),
  )
import Pacer.Command.Chart.Data.Expr.Filter qualified as Filter
import Pacer.Command.Chart.Data.Expr.Ord (FilterOpOrd)
import Pacer.Command.Chart.Data.Expr.Ord qualified as Ord
import Pacer.Command.Chart.Data.Time.Moment (Moment (MomentTimestamp))
import Pacer.Command.Chart.Data.Time.Timestamp (Timestamp)
import Pacer.Command.Chart.Data.Time.Timestamp qualified as TS
import Pacer.Configuration.Env.Types (LogEnv)
import Pacer.Configuration.Logging (LogVerbosity (LogV1))
import Pacer.Data.Distance
  ( DistanceNND,
    DistancePD,
    SomeDistanceNND,
    SomeDistancePD,
  )
import Pacer.Data.Distance qualified as Dist
import Pacer.Data.Distance.Units
  ( DistanceUnit (Foot, Kilometer, Meter, Mile),
  )
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration (DurationPD)
import Pacer.Data.Pace (SomePace (MkSomePace), SomePacePD)
import Pacer.Data.Pace qualified as Pace
import Pacer.Exception (CreateChartE (CreateChartFilterEmpty))
import Pacer.Prelude
import Pacer.Utils qualified as U
import Pacer.Utils.Json (JsonValue, ToJSON (toJSON), (.=))
import Pacer.Utils.Json qualified as Json

mkYJson :: DistanceUnit -> List Double -> YAxisType -> Text -> JsonValue
mkYJson dunit yVal yType yId =
  Json.object
    [ "data" .= (doubleToJson <$> yVal),
      "label" .= mkYLabel yType, -- m, km, mi
      "type" .= yType, -- distance, duration, pace
      "id" .= yId -- y, y1
    ]
  where
    -- By rounding up to 2 digits, we make the output a bit more stable and
    -- don't have to worry about rounding on the frontend.
    --
    -- This seems to work pretty well, and unlike roundDec2DropZ, means we
    -- do not need to format to string then parse back to double.
    --
    -- Alternatively, we could convert to Fixed.
    doubleToJson :: Double -> Double
    doubleToJson x = fromInteger (round (x * 100)) / 100

    mkYLabel :: YAxisType -> Text
    mkYLabel = \case
      YAxisAscent -> display dunit
      YAxisDescent -> display dunit
      YAxisDistance -> display dunit
      YAxisDuration -> "time"
      -- See NOTE: [Chart Units]
      YAxisPace ->
        "pace /" <> case dunit of
          -- TODO: This should probably be an error.
          Foot -> "ft"
          Meter -> "400m"
          Kilometer -> "km"
          Mile -> "mi"

-- | Data for a chart with a single Y axis.
data ChartY = MkChartY
  { -- | X and Y axis data.
    values :: NESeq (Tuple2 Timestamp Double),
    -- | Y axis type. This is used for the label on the line itself, __not__
    -- the y-axis (that label is on ChartOptions).
    yType :: YAxisType,
    -- | Distance unit for y-axis, if it used.
    yDistUnit :: DistanceUnit
  }
  deriving stock (Eq, Show)

makeFieldLabelsNoPrefix ''ChartY

instance ToJSON ChartY where
  toJSON c =
    Json.object
      [ "xAxis" .= x,
        "yAxes"
          .= Json.object
            [ "y" .= yAxis
            ]
      ]
    where
      (x, y) = L.unzip $ toList $ c ^. #values

      yAxis = mkYJson (c ^. #yDistUnit) y (c ^. #yType) "y"

-- See NOTE: [Numeric Type]

-- | Data for a chart with two Y axes.
data ChartY1 = MkChartY1
  { -- | Data for a chart with two y Axes.
    values :: NESeq (Tuple3 Timestamp Double Double),
    -- | Type of first Y axis.
    yType :: YAxisType,
    -- | Type of second Y axis.
    y1Type :: YAxisType,
    -- | Distance unit for y-axis, if it used.
    yDistUnit :: DistanceUnit,
    -- | Distance unit for y1-axis, if it used.
    y1DistUnit :: DistanceUnit
  }
  deriving stock (Eq, Show)

makeFieldLabelsNoPrefix ''ChartY1

instance ToJSON ChartY1 where
  toJSON c =
    Json.object
      [ "xAxis" .= x,
        "yAxes"
          .= Json.object
            [ "y" .= yAxis,
              "y1" .= y1Axis
            ]
      ]
    where
      (x, y, y1) = L.unzip3 $ toList $ c ^. #values
      yAxis = mkYJson (c ^. #yDistUnit) y (c ^. #yType) "y"
      y1Axis = mkYJson (c ^. #y1DistUnit) y1 (c ^. #y1Type) "y1"

-- | Holds chart data.
data ChartData
  = ChartDataY ChartY
  | ChartDataY1 ChartY1
  deriving stock (Eq, Show)

instance ToJSON ChartData where
  toJSON (ChartDataY x) = toJSON x
  toJSON (ChartDataY1 x) = toJSON x

-- | Accumulator for chart with a single Y axis.
type AccY = NESeq (Tuple2 Timestamp Double)

-- | Accumulator for chart with two Y axes.
type AccY1 = NESeq (Tuple3 Timestamp Double Double)

-- | Turns a sequence of activities and a chart request into a chart.
mkChartData ::
  forall es.
  ( Logger :> es,
    Reader LogEnv :> es
  ) =>
  -- | Final distance unit to use.
  DistanceUnit ->
  -- | Final pace unit to use.
  DistanceUnit ->
  -- | Global filters
  List FilterExpr ->
  -- | List of activities.
  SomeActivities ->
  -- | Chart request.
  ChartRequest ->
  -- | ChartData result. Nothing if no activities passed the request's filter.
  Eff es (Result CreateChartE ChartData)
mkChartData finalDistUnit finalPaceUnit globalFilters as request = do
  case filteredActivities of
    Empty -> pure $ Err $ CreateChartFilterEmpty $ request ^. #title
    r :<| rs -> do
      activities <- handleChartType (request ^. #chartType) (r :<|| rs)
      pure $ Ok $ mkChartDataSets finalDistUnit finalPaceUnit request activities
  where
    (MkSomeActivities (SetToSeqNE someActivities)) = as
    filteredActivities =
      filterActivities
        someActivities
        (globalFilters ++ request ^. #filters)

-- | Transforms the activities based on the chart type.
handleChartType ::
  forall es.
  ( Logger :> es,
    Reader LogEnv :> es
  ) =>
  Maybe ChartType ->
  NESeq SomeActivity ->
  Eff es (NESeq SomeActivity)
handleChartType @es mChartType someActivities = case mChartType of
  Nothing -> pure someActivities
  Just ChartTypeDefault -> pure someActivities
  Just (ChartTypeSum period mSmooth) ->
    runSmooth mSmooth <$> sumPeriod (getStartDay someActivities) period
  where
    getStartDay :: NESeq SomeActivity -> Day
    getStartDay =
      TS.timestampToDay
        . Activity.someActivityApplyActivity (view #datetime)
        . NESeq.head

    runSmooth ::
      Maybe ChartSmooth ->
      NESeq SomeActivity ->
      NESeq SomeActivity
    runSmooth mSmooth xs = case mSmooth of
      Nothing -> xs
      Just cs -> case cs ^. #smoothType of
        ChartSmoothRolling -> smoothRolling (cs ^. #smoothPeriod) xs
        ChartSmoothWindow -> smoothWindow (cs ^. #smoothPeriod) xs

    -- groupBy on Mapping to period
    sumPeriod :: Day -> ChartSumPeriod -> Eff es (NESeq SomeActivity)
    sumPeriod startDay period =
      (fmap . fmap) (sumActivities $ TimestampRound roundFn)
        . groupByPeriod
        $ someActivities
      where
        compPeriod :: Timestamp -> Timestamp -> Bool
        roundFn :: Timestamp -> Timestamp

        -- The idea here is:
        --
        -- 1. We group the activities via the compPeriod function i.e. determine
        --    if they belong in the same time interval.
        --
        -- 2. Round the first element in the group down to the interval
        --    start (e.g. calendary week, arbitrary start day), then sum
        --    up everything in that group as one event.
        (compPeriod, roundFn) = case period of
          ChartSumWeek -> (TS.sameWeek, TS.roundTimestampWeek)
          ChartSumMonth -> (TS.sameMonth, TS.roundTimestampMonth)
          ChartSumYear -> (TS.sameYear, TS.roundTimestampYear)
          ChartSumDays days ->
            (TS.sameInterval startDay days, TS.roundInterval startDay days)

        groupByPeriod ::
          NESeq SomeActivity ->
          Eff es (NESeq (NESeq SomeActivity))
        groupByPeriod ys = do
          let xs =
                U.neSeqGroupBy
                  (\r1 r2 -> compPeriod (toDatetime r1) (toDatetime r2))
                  ys

          -- We should only do this when the level is debug and verbosity,
          -- since the json output can be very large. Furthermore, we
          -- want to guard all of this logic first since we do not want to
          -- unnecessarily decode the json to text, unless we are actually
          -- going to use it.
          logEnv <- ask @LogEnv
          case (logEnv ^. #level, logEnv ^. #verbosity) of
            (Just LevelDebug, LogV1) -> do
              let json = toStrictBS $ Json.encodePretty xs
              jsonTxt <- decodeUtf8ThrowM json
              $(Logger.logDebug) jsonTxt
            _ -> pure ()

          pure xs

    toDatetime :: SomeActivity -> Timestamp
    toDatetime = view #datetime

mkChartDataSets ::
  DistanceUnit ->
  DistanceUnit ->
  ChartRequest ->
  NESeq SomeActivity ->
  ChartData
mkChartDataSets finalDistUnit finalPaceUnit request activities@(MkSomeActivity sd _ :<|| _) =
  case request ^. #y1Axis of
    Nothing ->
      let values = withSingI sd $ foldMap1 toAccY activities
          yType = request ^. #yAxis
          yDistUnit = chooseDistUnit finalDistUnit finalPaceUnit yType
       in ChartDataY
            $ MkChartY
              { values,
                yType,
                yDistUnit
              }
    Just y1Type ->
      let values = withSingI sd $ foldMap1 (toAccY1 y1Type) activities
          yType = request ^. #yAxis
          yDistUnit = chooseDistUnit finalDistUnit finalPaceUnit yType
          y1DistUnit = chooseDistUnit finalDistUnit finalPaceUnit y1Type
       in ChartDataY1
            $ MkChartY1
              { values,
                yType,
                y1Type,
                yDistUnit,
                y1DistUnit
              }
  where
    toAccY :: SomeActivity -> AccY
    toAccY sr@(MkSomeActivity _ r) = NESeq.singleton (r ^. #datetime, toY sr)

    toAccY1 :: YAxisType -> SomeActivity -> AccY1
    toAccY1 yAxisType sr@(MkSomeActivity _ r) =
      NESeq.singleton (r ^. #datetime, toY sr, toYHelper yAxisType sr)

    toY :: SomeActivity -> Double
    toY = toYHelper $ request ^. #yAxis

    toYHelper :: YAxisType -> SomeActivity -> Double
    toYHelper axisType (MkSomeActivity s r) = case axisType of
      YAxisAscent ->
        withSingI s $ case toSing (toElevUnit finalDistUnit) of
          SomeSing @_ @e s2 ->
            withSingI s2
              $ toElevRaw #ascent
              $ DistU.convertDistance e r
      YAxisDescent ->
        withSingI s $ case toSing (toElevUnit finalDistUnit) of
          SomeSing @_ @e s2 ->
            withSingI s2
              $ toElevRaw #descent
              $ DistU.convertDistance e r
      YAxisDistance ->
        withSingI s $ case toSing finalDistUnit of
          SomeSing @_ @e s2 ->
            withSingI s2
              $ toDistRaw
              $ DistU.convertDistance e r
      YAxisDuration -> toDurRaw r
      YAxisPace ->
        withSingI s
          $ case toSing finalPaceUnit of -- See NOTE: [Chart Units]
            SomeSing @_ @e s2 ->
              withSingI s2
                $ toPaceRaw
                $ DistU.convertDistance e r

    toPaceRaw :: (SingI d) => Activity d -> Double
    toPaceRaw =
      view (#unPace % #duration % #unDuration % #unPositive)
        . Pace.normalize
        . Activity.derivePace

    toDistRaw :: Activity d -> Double
    toDistRaw = view (#distance % #unDistance % #unPositive)

    toElevRaw :: (forall e. Lens' (Activity e) (DistanceNND e)) -> Activity d -> Double
    toElevRaw l = view (l % #unDistance % #unNonNegative)

    toDurRaw :: Activity d -> Double
    toDurRaw = view (#duration % #unDuration % #unPositive)

-- | Given distUnit and paceUnit, chooses the correct unit for the axis type.
chooseDistUnit :: DistanceUnit -> DistanceUnit -> YAxisType -> DistanceUnit
chooseDistUnit distUnit paceUnit = \case
  YAxisAscent -> toElevUnit distUnit
  YAxisDescent -> toElevUnit distUnit
  YAxisDistance -> distUnit
  -- Duration does not use either unit (time), so it does not matter what
  -- we choose.
  YAxisDuration -> distUnit
  YAxisPace -> paceUnit

toElevUnit :: DistanceUnit -> DistanceUnit
toElevUnit = \case
  Foot -> Foot
  Meter -> Meter
  Kilometer -> Meter
  Mile -> Foot

-- NOTE: [Chart Units]
--
-- In general, the frontend supports all units as the y-axis:
--
--   distance: m, km, mi
--   duration: <time>
--   pace: m, km, mi
--
-- The pace must be normalized, hence it is /400m, /km, or /mi.
--
-- It would be nice to allow for multiple units e.g. distance-unit and
-- pace-unit. But that is a low priority.

-- | A moving window has the group representative be the median element.
smoothWindow ::
  PWord8 ->
  NESeq SomeActivity ->
  NESeq SomeActivity
smoothWindow = smooth takeMedian
  where
    takeMedian xs = NESeq.index xs (length xs .%. 2)

-- | Rolling average takes only historical data i.e. the group representative
-- is always the latest.
smoothRolling ::
  PWord8 ->
  NESeq SomeActivity ->
  NESeq SomeActivity
smoothRolling = smooth NESeq.last

smooth ::
  (NESeq Timestamp -> Timestamp) ->
  PWord8 ->
  NESeq SomeActivity ->
  NESeq SomeActivity
smooth sumTs k = sumChunks . allGroups k
  where
    sumChunks :: NESeq (NESeq SomeActivity) -> NESeq SomeActivity
    sumChunks = fmap sumChunk
      where
        sumChunk :: NESeq SomeActivity -> SomeActivity
        sumChunk xs =
          divAct len $ sumActivities (TimestampAddAll sumTs) xs
          where
            -- Safe because len > 0
            len =
              unsafePositive
                . toℝ
                . length
                $ xs

        divAct :: PDouble -> SomeActivity -> SomeActivity
        divAct numActs (MkSomeActivity sd a) =
          MkSomeActivity
            sd
            ( a
                { distance = a ^. #distance .% numActs,
                  duration = a ^. #duration .% numActs
                }
            )

-- | Like 'NESeq.chunksOf', except returns all (overlapping) groups e.g.
--
-- @
--   allGroups 3 [1 .. 5]
--     <=> [ [1,2,3], [2,3,4], [3,4,5] ]
-- @
allGroups :: (HasCallStack, Show a) => PWord8 -> NESeq a -> NESeq (NESeq a)
allGroups @a k = go
  where
    go :: NESeq a -> NESeq (NESeq a)
    go xs = case takeNAndRest k xs of
      (ys, Seq.Empty) -> NESeq.singleton ys
      (ys, z :<| zs) -> ys :<|| NESeq.toSeq (go (z :<|| zs))

takeNAndRest :: (HasCallStack, Show a) => PWord8 -> NESeq a -> Tuple2 (NESeq a) (Seq a)
takeNAndRest k ys@(_ :<|| xs)
  | k' >= length ys = (ys, Seq.Empty)
  | otherwise = (zs, xs)
  where
    k' = toInt $ k ^. #unPositive
    zs = case NESeq.take k' ys of
      Seq.Empty ->
        error
          $ mconcat
            [ "Took empty list for len ",
              show k,
              " and list: ",
              show ys
            ]
      (w :<| ws) -> w :<|| ws

    toInt = fromIntegral @Word8 @Int

data TimestampMod
  = -- | Function to apply to the _first_ timestamp in the group, which is
    -- the group's timestamp.
    TimestampRound (Timestamp -> Timestamp)
  | -- | Function that calculates the group's timestamp based on _all_
    -- timestamps (e.g. taking the median timestamp).
    --
    -- The 'AddAll' should be understood as general monoid add, not numeric
    -- sum.
    TimestampAddAll (NESeq Timestamp -> Timestamp)

sumActivities ::
  -- | Timestamp modifier.
  TimestampMod ->
  NESeq SomeActivity ->
  SomeActivity
sumActivities timestampMod acts@(MkSomeActivity sy y :<|| ys) =
  case foldl1' go (init :<|| ys) of
    MkSomeActivity sd summedAct ->
      -- Potentially modify the timestamp.
      MkSomeActivity sd (over' #datetime finalTs summedAct)
  where
    -- Either take the first timestamp or combine all in some fashion,
    -- per tsAddAll.
    finalTs dt = tsAddAll dt (view #datetime <$> acts)

    tsRound :: Timestamp -> Timestamp
    tsAddAll :: Timestamp -> NESeq Timestamp -> Timestamp

    (tsRound, tsAddAll) = case timestampMod of
      -- 1. We are applying a unary function to the first timestamp only,
      --    hence the 'addAll' function merely takes the first argument.
      TimestampRound g -> (g, const)
      -- 2. We are using the 'allAll' function, hence we apply no special
      --    behavior to the first element.
      TimestampAddAll g -> (identity, const g)

    go :: SomeActivity -> SomeActivity -> SomeActivity
    go (MkSomeActivity sacc acc) (MkSomeActivity sr r) =
      MkSomeActivity sacc
        $ MkActivity
          { ascent = newAscent,
            atype = acc ^. #atype,
            -- Only need to add distance and duration, since everything
            -- else is set in the initial value (init).
            datetime = acc ^. #datetime,
            descent = newDescent,
            distance = newDist,
            duration = acc ^. #duration .+. r ^. #duration,
            labels = acc ^. #labels,
            title = acc ^. #title
          }
      where
        newDist =
          withSingI sacc
            $ withSingI sr
            $ Dist.liftDistLeft2
              (.+.)
              (acc ^. #distance)
              (r ^. #distance)

        newAscent =
          withSingI sacc
            $ withSingI sr
            $ Dist.liftDistLeft2
              (.+.)
              (acc ^. #ascent)
              (r ^. #ascent)

        newDescent =
          withSingI sacc
            $ withSingI sr
            $ Dist.liftDistLeft2
              (.+.)
              (acc ^. #descent)
              (r ^. #descent)

    init =
      MkSomeActivity sy
        $ MkActivity
          { ascent = y ^. #ascent,
            -- REVIEW: Should this be Nothing? Or something else e.g.
            -- first element, "Sum", or maybe logic to see if all
            -- all elements have the same type?
            atype = Nothing,
            datetime = tsRound $ y ^. #datetime,
            descent = y ^. #descent,
            -- NOTE: No need to convert the distance to the requested
            -- distance here, as mkChartDataSets will take care of it.
            distance = y ^. #distance,
            duration = y ^. #duration,
            labels = mempty,
            title = Nothing
          }

filterActivities ::
  NESeq SomeActivityKey ->
  List FilterExpr ->
  Seq SomeActivity
filterActivities rs filters =
  view #unSomeActivityKey <$> NESeq.filter filterActivity rs
  where
    filterActivity :: SomeActivityKey -> Bool
    filterActivity r = all (eval (applyFilter r)) filters

    applyFilter :: SomeActivityKey -> FilterType -> Bool
    applyFilter srk (FilterAscent op d) =
      applyElev #ascent (srk ^. #unSomeActivityKey) op d
    applyFilter srk (FilterDescent op d) =
      applyElev #descent (srk ^. #unSomeActivityKey) op d
    applyFilter srk (FilterLabel lblSet) =
      Filter.applyFilterSet (srk ^. (#unSomeActivityKey % #labels)) lblSet
    applyFilter srk (FilterDate op m) =
      applyDate (srk ^. #unSomeActivityKey) op m
    applyFilter srk (FilterDistance op d) =
      applyDist (srk ^. #unSomeActivityKey) op d
    applyFilter srk (FilterDuration op d) =
      applyDur (srk ^. #unSomeActivityKey) op d
    applyFilter srk (FilterPace op p) =
      applyPace (srk ^. #unSomeActivityKey) op p
    applyFilter srk (FilterType fe) = case srk ^. #unSomeActivityKey of
      MkSomeActivity _ r -> case r ^. #atype of
        Just atype -> Filter.applyFilterElem atype fe
        Nothing -> False

    applyDate :: SomeActivity -> FilterOpOrd -> Moment -> Bool
    applyDate (MkSomeActivity _ r) op = Ord.toIFun op activityMoment
      where
        activityMoment = MomentTimestamp $ r ^. #datetime

    applyDist :: SomeActivity -> FilterOpOrd -> SomeDistancePD -> Bool
    applyDist (MkSomeActivity @activityDist sr r) op fDist =
      withSingI sr $ Ord.toFun op (r ^. #distance) fDist'
      where
        fDist' :: DistancePD activityDist
        fDist' = withSingI sr $ DistU.convertDistance activityDist fDist

    applyDur :: SomeActivity -> FilterOpOrd -> DurationPD -> Bool
    applyDur (MkSomeActivity _ r) op = Ord.toFun op (r ^. #duration)

    applyPace :: SomeActivity -> FilterOpOrd -> SomePacePD -> Bool
    applyPace someActivity@(MkSomeActivity _ _) op (MkSomePace sfp fPace) =
      -- 1. convert someActivity to activityPace
      case Activity.deriveSomePace someActivity of
        (MkSomePace @activityDist srp activityPace) ->
          -- 2. convert filterPace to activityPace's units
          withSingI srp
            $ withSingI sfp
            $ case DistU.convertDistance activityDist fPace of
              fPace' -> Ord.toFun op activityPace fPace'

    applyElev ::
      (forall d. Lens' (Activity d) (DistanceNND d)) ->
      SomeActivity ->
      FilterOpOrd ->
      SomeDistanceNND ->
      Bool
    applyElev l (MkSomeActivity @activityDist sr r) op fDist =
      withSingI sr $ Ord.toFun op (r ^. l) fDist'
      where
        fDist' :: DistanceNND activityDist
        fDist' = withSingI sr $ DistU.convertDistance activityDist fDist
