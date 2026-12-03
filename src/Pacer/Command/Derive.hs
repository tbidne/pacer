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
    HasDistance (hideDistance),
    SomeDistance (MkSomeDistance),
  )
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration (Duration (MkDuration))
import Pacer.Data.Pace
  ( Pace (MkPace),
    SomePace (MkSomePace),
  )
import Pacer.Data.Pace qualified as Pace
import Pacer.Data.Rate (RateType (RatePace, RateSpeed))
import Pacer.Data.Speed (SomeSpeed, Speed)
import Pacer.Data.Speed qualified as Speed
import Pacer.Exception qualified as PEx
import Pacer.Prelude

-- | Handles derive command.
handle ::
  forall es a.
  ( Display a,
    Fromℤ a,
    HasCallStack,
    MetricSpace a,
    Ord a,
    Semifield a,
    Show a,
    Terminal :> es,
    Toℚ a
  ) =>
  DeriveParamsFinal a ->
  Eff es Unit
handle @es @a params = case params ^. #quantity of
  DeriveDistance duration pace -> handleDistance duration pace
  DeriveDuration paceOptUnits dist -> handleDuration paceOptUnits dist
  DerivePace duration dist -> handlePace duration dist
  where
    handleDistance :: Duration a -> Either (SomePace a) (SomeSpeed a) -> Eff es Unit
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

    handleDuration :: Either3 (SomePace a) (Duration a) (SomeSpeed a) -> SomeDistance a -> Eff es Unit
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

    handlePace :: Duration a -> SomeDistance a -> Eff es Unit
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
  forall d a.
  ( AMonoid a,
    Fromℤ a,
    MGroup a,
    Ord a,
    Show a,
    SingI d
  ) =>
  -- | Distance.
  Distance d a ->
  -- | Duration.
  Duration a ->
  -- | Pace.
  Pace d a
derivePace distance duration = Pace.normalize $ Pace.mkPace duration distance

-- | Given a distance and a duration, derives the speed.
deriveSpeed ::
  ( AMonoid a,
    Fromℤ a,
    Ord a,
    MGroup a,
    SingI d,
    Show a
  ) =>
  Distance d a ->
  Duration a ->
  Speed d a
deriveSpeed distance = Speed.fromPace . derivePace distance

-- | Given an existentially-quantified distance and a duration, derives
-- the pace.
deriveSomePace ::
  forall a.
  (Fromℤ a, Ord a, Semifield a, Show a) =>
  -- | Existentially-quantified distance.
  SomeDistance a ->
  -- | Duration.
  Duration a ->
  -- | Pace.
  SomePace a
deriveSomePace (MkSomeDistance sdist distance) duration =
  withSingI sdist
    $ hideDistance
    $ derivePace distance duration

-- | Given an existentially-quantified distance and a duration, derives
-- the speed.
deriveSomeSpeed ::
  ( Fromℤ a,
    Ord a,
    Show a,
    Semifield a
  ) =>
  SomeDistance a ->
  Duration a ->
  SomeSpeed a
deriveSomeSpeed distance = Speed.fromSomePace . deriveSomePace distance

-- | Given a distance and pace, derives the duration.
deriveDuration ::
  (MGroup a) =>
  -- | Distance.
  Distance d a ->
  -- | Pace.
  Pace d a ->
  -- | Duration.
  Duration a
deriveDuration dist (MkPace r) =
  (r ^. #duration .* (dist ^. #unDistance)) .% (r ^. #distance % #unDistance)

-- | Given existentially-quantified distance and pace, derives the duration.
-- Different distance units are converted.
deriveSomeDuration ::
  ( Fromℤ a,
    Ord a,
    Semifield a,
    Show a
  ) =>
  -- | Existentially-quantified distance.
  SomeDistance a ->
  -- | Existentially-quantified pace.
  SomePace a ->
  -- | Duration.
  Duration a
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
  ( Fromℤ a,
    Ord a,
    Semifield a,
    Show a
  ) =>
  -- | Existentially-quantified distance.
  SomeDistance a ->
  -- | Existentially-quantified pace.
  SomeSpeed a ->
  -- | Duration.
  Duration a
deriveSomeDurationSpeed distance =
  deriveSomeDuration distance
    . Speed.applySomeSpeed (hideDistance . Speed.toPace)

-- | Given a duration and pace, derives the distance.
deriveDistance ::
  forall d a.
  (MGroup a) =>
  -- | Distance.
  Duration a ->
  -- | Pace.
  Pace d a ->
  -- | Distance.
  Distance d a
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
  forall a.
  (MGroup a) =>
  -- | Duration.
  Duration a ->
  -- | Existentially-quantified Pace.
  SomePace a ->
  -- | Existentially-quantified Distance.
  SomeDistance a
deriveSomeDistance duration (MkSomePace space pace) =
  MkSomeDistance space $ deriveDistance duration pace

-- | Given a duration and existentially-quantified pace, derives the
-- distance.
deriveSomeDistanceSpeed ::
  forall a.
  ( AMonoid a,
    Fromℤ a,
    MGroup a,
    Ord a,
    Show a
  ) =>
  -- | Duration.
  Duration a ->
  -- | Existentially-quantified Pace.
  SomeSpeed a ->
  -- | Existentially-quantified Distance.
  SomeDistance a
deriveSomeDistanceSpeed duration =
  deriveSomeDistance duration
    . Speed.applySomeSpeed (hideDistance . Speed.toPace)
