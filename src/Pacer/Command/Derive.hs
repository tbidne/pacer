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
  )
where

import Pacer.Command.Derive.Params
  ( DeriveParamsFinal,
    DeriveQuantity (DeriveDistance, DeriveDuration, DerivePace),
  )
import Pacer.Data.Distance
  ( Distance (MkDistance),
    HasDistance (hideDistance),
    SomeDistance (MkSomeDistance),
  )
import Pacer.Data.Distance.Units (DistanceUnit (Kilometer, Meter, Mile))
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration (Duration (MkDuration))
import Pacer.Data.Duration qualified as Duration
import Pacer.Data.Pace
  ( Pace (MkPace),
    SomePace (MkSomePace),
  )
import Pacer.Data.Pace qualified as Pace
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
    handleDistance :: Duration a -> SomePace a -> Eff es Unit
    handleDistance duration pace = do
      let dist = deriveSomeDistance duration pace
      case params ^. #unit of
        Nothing -> handleDisplay dist
        Just unit -> case toSing unit of
          SomeSing @_ @e s -> withSingI s $ do
            let dist' = DistU.convertDistance e dist
            handleDisplay dist'

    handleDuration :: Either (SomePace a) (Duration a) -> SomeDistance a -> Eff es Unit
    handleDuration paceOptUnits dist = do
      when (is (#unit % _Just) params)
        $ throwM PEx.CommandDeriveDurationUnit

      let duration = case paceOptUnits of
            Left pace -> deriveSomeDuration dist pace
            Right paceDuration -> case dist of
              MkSomeDistance _ distx ->
                deriveDuration distx (Pace.fromDuration paceDuration)
      handleDisplay duration

    handlePace :: Duration a -> SomeDistance a -> Eff es Unit
    handlePace duration dist = do
      let pace = deriveSomePace dist duration
      case params ^. #unit of
        Nothing -> handleDisplay pace
        Just unit -> case unit of
          Meter -> handleDisplay $ DistU.convertDistance Meter pace
          Kilometer -> handleDisplay $ DistU.convertDistance Kilometer pace
          Mile -> handleDisplay $ DistU.convertDistance Mile pace

    handleDisplay :: forall x. (Display x) => x -> Eff es Unit
    handleDisplay = putTextLn . display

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
