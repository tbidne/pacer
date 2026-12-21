-- | Derive functionality.
module Pacer.Command.Derive
  ( -- * Top level handler
    handle,

    -- * Low level functions

    -- ** Distance
    deriveDistance,
    deriveSomeDistance,

    -- ** Duration
    deriveDuration,
    deriveSomeDuration,

    -- ** Pace
    derivePace,
    deriveSomePace,

    -- ** Speed
    deriveSpeed,
    deriveSomeSpeed,
  )
where

import Pacer.Command.Derive.Params
  ( DeriveParamsFinal,
    DeriveQuantity (DeriveDistance, DeriveDuration, DerivePace),
  )
import Pacer.Command.Utils qualified as Utils
import Pacer.Data.Distance
  ( Distance (MkDistance),
    DistancePD,
    HasDistance (hideDistance),
    SomeDistance (MkSomeDistance),
    SomeDistancePD,
  )
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration (Duration (MkDuration), DurationPD)
import Pacer.Data.Pace
  ( Pace (MkPace),
    PacePD,
    SomePace (MkSomePace),
    SomePacePD,
  )
import Pacer.Data.Pace qualified as Pace
import Pacer.Data.Rate (RateType (RatePace, RateSpeed))
import Pacer.Data.Speed (SomeSpeedPD, SpeedPD)
import Pacer.Data.Speed qualified as Speed
import Pacer.Exception qualified as PEx
import Pacer.Prelude

-- | Handles derive command.
handle ::
  forall es.
  (Terminal :> es) =>
  DeriveParamsFinal ->
  Eff es Unit
handle @es params = case params ^. #quantity of
  DeriveDistance duration pace -> handleDistance duration pace
  DeriveDuration paceOptUnits dist -> handleDuration paceOptUnits dist
  DerivePace duration dist -> handlePace duration dist
  where
    handleDistance :: DurationPD -> Either SomePacePD SomeSpeedPD -> Eff es Unit
    handleDistance duration ePaceSpeed = do
      let dist = case ePaceSpeed of
            Left pace -> deriveSomeDistance duration pace
            Right speed -> deriveSomeDistanceSpeed duration speed

      when (is (#rate % _Just) params)
        $ throwM PEx.CommandDeriveInvalidRate

      case params ^. #unit of
        Nothing -> Utils.putDisplayLn dist
        Just unit -> case toSing unit of
          SomeSing @_ @e s -> withSingI s $ do
            let dist' = DistU.convertDistance e dist
            Utils.putDisplayLn dist'

    handleDuration :: Either3 SomePacePD DurationPD SomeSpeedPD -> SomeDistancePD -> Eff es Unit
    handleDuration paceOptUnits dist = do
      when (is (#unit % _Just) params)
        $ throwM PEx.CommandDeriveDurationUnit

      when (is (#rate % _Just) params)
        $ throwM PEx.CommandDeriveInvalidRate

      let duration = case paceOptUnits of
            E31 pace -> deriveSomeDuration dist pace
            E32 paceDuration -> case dist of
              MkSomeDistance _ distx ->
                deriveDuration distx (Pace.fromDuration paceDuration)
            E33 speed -> deriveSomeDurationSpeed dist speed
      Utils.putDisplayLn duration

    handlePace :: DurationPD -> SomeDistancePD -> Eff es Unit
    handlePace duration dist = do
      let pace = deriveSomePace dist duration

      case params ^. #rate of
        Nothing -> Utils.displayConvert pace unit
        Just RatePace -> Utils.displayConvert pace unit
        Just RateSpeed -> Utils.displayConvert (Speed.fromSomePace pace) unit
      where
        unit = params ^. #unit

-- | Given a distance and a duration, derives the pace.
derivePace ::
  forall d.
  (SingI d) =>
  -- | Distance.
  DistancePD d ->
  -- | Duration.
  DurationPD ->
  -- | Pace.
  PacePD d
derivePace distance duration = Pace.normalize $ Pace.mkPace duration distance

-- | Given a distance and a duration, derives the speed.
deriveSpeed ::
  (SingI d) =>
  DistancePD d ->
  DurationPD ->
  SpeedPD d
deriveSpeed distance = Speed.fromPace . derivePace distance

-- | Given an existentially-quantified distance and a duration, derives
-- the pace.
deriveSomePace ::
  -- | Existentially-quantified distance.
  SomeDistancePD ->
  -- | Duration.
  DurationPD ->
  -- | Pace.
  SomePacePD
deriveSomePace (MkSomeDistance sdist distance) duration =
  withSingI sdist
    $ hideDistance
    $ derivePace distance duration

-- | Given an existentially-quantified distance and a duration, derives
-- the speed.
deriveSomeSpeed ::
  SomeDistancePD ->
  DurationPD ->
  SomeSpeedPD
deriveSomeSpeed distance = Speed.fromSomePace . deriveSomePace distance

-- | Given a distance and pace, derives the duration.
deriveDuration ::
  -- | Distance.
  DistancePD d ->
  -- | Pace.
  PacePD d ->
  -- | Duration.
  DurationPD
deriveDuration dist (MkPace r) =
  (r ^. #duration .* (dist ^. #unDistance)) .% (r ^. #distance % #unDistance)

-- | Given existentially-quantified distance and pace, derives the duration.
-- Different distance units are converted.
deriveSomeDuration ::
  -- | Existentially-quantified distance.
  SomeDistancePD ->
  -- | Existentially-quantified pace.
  SomePacePD ->
  -- | Duration.
  DurationPD
deriveSomeDuration
  (MkSomeDistance sdistance distance)
  (MkSomePace @distUnit space pace) =
    deriveDuration distance' pace
    where
      distance' =
        withSingI sdistance
          $ withSingI space
          $ DistU.convertDistance distUnit distance

deriveSomeDurationSpeed ::
  -- | Existentially-quantified distance.
  SomeDistancePD ->
  -- | Existentially-quantified pace.
  SomeSpeedPD ->
  -- | Duration.
  DurationPD
deriveSomeDurationSpeed distance =
  deriveSomeDuration distance
    . Speed.applySomeSpeed (hideDistance . Speed.toPace)

-- | Given a duration and pace, derives the distance.
deriveDistance ::
  forall d.
  -- | Distance.
  DurationPD ->
  -- | Pace.
  PacePD d ->
  -- | Distance.
  DistancePD d
deriveDistance duration (MkPace r) =
  MkDistance dist
  where
    MkDuration paceDuration = r ^. #duration
    paceDist = r ^. #distance

    paceFactor = duration ^. #unDuration .%. paceDuration
    dist = paceFactor .*. paceDist ^. #unDistance

-- | Given a duration and existentially-quantified pace, derives the
-- distance.
deriveSomeDistance ::
  -- | Duration.
  DurationPD ->
  -- | Existentially-quantified Pace.
  SomePacePD ->
  -- | Existentially-quantified Distance.
  SomeDistancePD
deriveSomeDistance duration (MkSomePace space pace) =
  MkSomeDistance space $ deriveDistance duration pace

-- | Given a duration and existentially-quantified pace, derives the
-- distance.
deriveSomeDistanceSpeed ::
  -- | Duration.
  DurationPD ->
  -- | Existentially-quantified Pace.
  SomeSpeedPD ->
  -- | Existentially-quantified Distance.
  SomeDistancePD
deriveSomeDistanceSpeed duration =
  deriveSomeDistance duration
    . Speed.applySomeSpeed (hideDistance . Speed.toPace)
