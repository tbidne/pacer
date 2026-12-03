{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Pacer.Data.Pace
  ( -- * Pace
    Pace (..),

    -- ** Creation
    mkPace,
    fromDuration,

    -- ** Elimination
    unPace,

    -- ** Functions
    normalize,

    -- * SomePace
    SomePace (..),
    applySomePace,
    applySomePace2,
    liftSomePace,
  )
where

import Pacer.Class.Parser (Parser (parser))
import Pacer.Class.Parser qualified as P
import Pacer.Class.Units (singFactor)
import Pacer.Data.Distance
  ( DisplayCustom (MkDisplayCustom, dropOne, dropZeroes, roundMeters, spaceUnit),
    Distance (MkDistance),
    DistanceUnit (Kilometer, Meter, Mile),
    HasDistance
      ( DistanceVal,
        HideDistance,
        distanceOf,
        distanceUnitOf,
        hideDistance
      ),
    SomeDistance (MkSomeDistance),
    paceDistance,
  )
import Pacer.Data.Distance qualified as Dist
import Pacer.Data.Distance.Units
  ( ConvertDistance (ConvertedDistance, convertDistance_),
    SDistanceUnit (SKilometer, SMeter, SMile),
  )
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration (Duration (MkDuration))
import Pacer.Data.Rate
  ( Rate (MkRate, distance, duration),
    RateType (RatePace),
  )
import Pacer.Data.Rate qualified as Rate
import Pacer.Prelude
import Text.Megaparsec.Char qualified as MPC

-------------------------------------------------------------------------------
--                                    Pace                                   --
-------------------------------------------------------------------------------

-- | Represents a duration per distance e.g. 4'30" per kilometer.
type Pace :: DistanceUnit -> Type -> Type
newtype Pace d a = MkPace {unPace :: Rate RatePace d a}
  deriving stock (Show)

makeFieldLabelsNoPrefix ''Pace

-------------------------------------------------------------------------------
--                                Base Classes                               --
-------------------------------------------------------------------------------

instance (NFData a) => NFData (Pace d a) where
  rnf (MkPace r) = r `deepseq` ()

-- NOTE: Eq normalizes. This is not technically necessary, as we do not seem
-- to rely on equality anywhere (or at least there are no tests, that do).
-- That said, it is safer and almost certainly the right thing to do.

instance
  ( AMonoid a,
    Fromℤ a,
    MetricSpace a,
    MGroup a,
    Ord a,
    Show a,
    SingI d
  ) =>
  Eq (Pace d a)
  where
  x == y = x' ^. #duration == y' ^. #duration
    where
      x' = normalize x ^. #unPace
      y' = normalize y ^. #unPace

instance
  ( AMonoid a,
    Fromℤ a,
    MetricSpace a,
    MGroup a,
    Ord a,
    Show a,
    SingI d
  ) =>
  Ord (Pace d a)
  where
  x <= y = x' ^. #duration <= y' ^. #duration
    where
      x' = normalize x ^. #unPace
      y' = normalize y ^. #unPace

instance
  ( AMonoid a,
    Display a,
    Fromℤ a,
    MetricSpace a,
    MSemigroup a,
    Ord a,
    Show a,
    SingI d,
    Toℚ a
  ) =>
  Display (Pace d a)
  where
  displayBuilder :: forall e. (SingI e) => Pace e a -> TextBuilderLinear
  displayBuilder (MkPace r) =
    mconcat
      [ displayBuilder dur,
        " /",
        Dist.displayBuilderCustom dispSettings dist
      ]
    where
      dispSettings =
        MkDisplayCustom
          { dropOne = True,
            dropZeroes = True,
            roundMeters = True,
            spaceUnit = False
          }

      dist = r ^. #distance
      dur = r ^. #duration

-------------------------------------------------------------------------------
--                                   Algebra                                 --
-------------------------------------------------------------------------------

instance (MSemigroup a) => MSemiSpace (Pace d a) (Positive a) where
  MkPace r .* k = MkPace $ Rate.applyNumerator (.*. k) r

instance (MGroup a) => MSpace (Pace d a) (Positive a) where
  MkPace r .% k = MkPace $ Rate.applyNumerator (.%. k) r

-------------------------------------------------------------------------------
--                                    Units                                  --
-------------------------------------------------------------------------------

instance
  ( Fromℤ a,
    Ord a,
    Semifield a,
    Show a,
    SingI d
  ) =>
  ConvertDistance (Pace d a)
  where
  type ConvertedDistance (Pace d a) e = Pace e a
  type ToConstraints (Pace d a) _ = CUnit

  -- Say we have p1 := 10min/2mi, and we want meters. Then our base conversion
  -- factor is
  --
  --   unitFactor := 1 mi / 1_609 m
  --
  -- Hence the converted value is
  --
  --   p2 := (600s / 2mi) * unitFactor
  --      == 0.18645...
  --
  -- Then normalize to /400m, so
  --
  --  p2_norm := p2 * 400
  --          == 75s
  --
  -- We finish with 1m15s/400m.
  --
  -- Note that since the user only chooses the output /unit/, not the quantity,
  -- our only sensible choice is to normalize the output.
  convertDistance_ :: forall d1 d2. (SingI d1, SingI d2) => Pace d1 a -> Pace d2 a
  convertDistance_ @d1 @d2 (MkPace r) =
    MkPace
      $ MkRate
        { distance = MkDistance d2Norm,
          duration = MkDuration t2
        }
    where
      MkDistance d1 = r ^. #distance
      MkDuration t1 = r ^. #duration

      MkDistance d2Norm = paceDistance @d2

      t2 = ((t1 .%. d1) .*. unitFactor) .*. d2Norm

      unitFactor = toBase .%. fromBase

      fromBase = singFactor @_ @d1
      toBase = singFactor @_ @d2

instance (MMonoid a, SingI d) => HasDistance (Pace d a) where
  type DistanceVal (Pace d a) = Distance d a
  type HideDistance (Pace d a) = SomePace a

  distanceUnitOf :: (SingI e) => Pace e a -> DistanceUnit
  distanceUnitOf @e _ = fromSingI @_ @e

  distanceOf _ = MkDistance one

  hideDistance :: forall e. (SingI e) => Pace e a -> SomePace a
  hideDistance @e = MkSomePace (sing @e)

-------------------------------------------------------------------------------
--                                   Parsing                                 --
-------------------------------------------------------------------------------

-- NOTE: [Pace Parsing]
--
-- Parses a pace like "1h 4'30\"", where each h/m/s component is optional,
-- but we must have at least one.
--
-- Like Duration, we have separate instances for 'a' and 'Positive a'.
--
-- See NOTE: [SomePace Parsing]

instance
  ( AMonoid a,
    Fromℤ a,
    Ord a,
    Show a
  ) =>
  Parser (Pace d a)
  where
  parser = do
    duration <- parser
    pure
      $ MkPace
      $ Rate.MkRate
        { distance = MkDistance $ fromℤ 1,
          duration
        }

-------------------------------------------------------------------------------
--                                    Misc                                   --
-------------------------------------------------------------------------------

normalize ::
  forall d a.
  ( AMonoid a,
    Fromℤ a,
    Ord a,
    MGroup a,
    SingI d,
    Show a
  ) =>
  Pace d a ->
  Pace d a
normalize @d (MkPace r) =
  MkPace
    $ Rate.MkRate
      { distance = MkDistance dNorm,
        duration = t .* k
      }
  where
    d = r ^. #distance
    t = r ^. #duration

    MkDistance dNorm = paceDistance @d

    k = dNorm .%. d ^. #unDistance

-- | Creates a pace from a duration and distance.
mkPace :: Duration a -> Distance d a -> Pace d a
mkPace duration distance =
  MkPace
    $ Rate.MkRate
      { duration,
        distance
      }

-- | Creates a pace from a duration.
fromDuration :: forall d a. (AMonoid a, Fromℤ a, Ord a, Show a) => Duration a -> Pace d a
fromDuration dur = mkPace dur (MkDistance $ fromℤ 1)

-- | Eliminates a pace to the underlying duration.
unPace :: Pace d a -> Tuple2 (Duration a) (Distance d a)
unPace (MkPace r) = (r ^. #duration, r ^. #distance)

-------------------------------------------------------------------------------
--                                  SomePace                                 --
-------------------------------------------------------------------------------

-- | Pace, existentially quantifying the distance unit.
type SomePace :: Type -> Type
data SomePace a where
  MkSomePace :: Sing d -> Pace d a -> SomePace a

-------------------------------------------------------------------------------
--                                Base Classes                               --
-------------------------------------------------------------------------------

instance (NFData a) => NFData (SomePace a) where
  rnf (MkSomePace s p) = s `deepseq` p `deepseq` ()

instance
  ( Eq a,
    Fromℤ a,
    MetricSpace a,
    Ord a,
    Semifield a,
    Show a
  ) =>
  Eq (SomePace a)
  where
  (==) = applySomePace2 (==)

instance
  ( Fromℤ a,
    MetricSpace a,
    Ord a,
    Semifield a,
    Show a
  ) =>
  Ord (SomePace a)
  where
  (<=) = applySomePace2 (<=)

instance (Show a) => Show (SomePace a) where
  showsPrec i (MkSomePace s x) =
    showParen
      (i >= 11)
      ( showString "MkSomePace "
          . showsPrec 11 s
          . showSpace
          . withSingI s showsPrec 11 x
      )

instance
  ( AMonoid a,
    Display a,
    Fromℤ a,
    MetricSpace a,
    MSemigroup a,
    Ord a,
    Show a,
    Toℚ a
  ) =>
  Display (SomePace a)
  where
  displayBuilder (MkSomePace s x) = withSingI s displayBuilder x

-------------------------------------------------------------------------------
--                                   Algebra                                 --
-------------------------------------------------------------------------------

instance (MSemigroup a) => MSemiSpace (SomePace a) (Positive a) where
  MkSomePace s x .* k = MkSomePace s (x .* k)

instance (MGroup a) => MSpace (SomePace a) (Positive a) where
  MkSomePace s x .% k = MkSomePace s (x .% k)

-------------------------------------------------------------------------------
--                                    Units                                  --
-------------------------------------------------------------------------------

instance
  ( Fromℤ a,
    Ord a,
    Semifield a,
    Show a
  ) =>
  ConvertDistance (SomePace a)
  where
  type ConvertedDistance (SomePace a) e = Pace e a
  type ToConstraints (SomePace a) _ = CUnit

  convertDistance_ :: (SingI e) => SomePace a -> Pace e a
  convertDistance_ (MkSomePace s p) = withSingI s $ convertDistance_ p

instance (MMonoid a) => HasDistance (SomePace a) where
  type DistanceVal (SomePace a) = SomeDistance a
  type HideDistance (SomePace a) = SomePace a

  distanceUnitOf (MkSomePace s _) = fromSing s

  distanceOf (MkSomePace s p) = withSingI s $ hideDistance $ distanceOf p

  hideDistance = id

-------------------------------------------------------------------------------
--                                   Parsing                                 --
-------------------------------------------------------------------------------

-- NOTE: [SomePace Parsing]
--
-- Adds units to pace e.g. "1h 4'30\" /km".
--
-- See NOTE: [Pace Parsing]

instance
  (AMonoid a, Fromℚ a, Ord a, Parser a, Show a) =>
  Parser (SomePace a)
  where
  parser :: forall b. (AMonoid b, Fromℚ b, Ord b, Parser b, Show b) => P.MParser (SomePace b)
  parser @b = do
    dur <- parser @(Duration b)
    MPC.space
    MPC.char '/'

    -- Parser either a distance ('4 km') or unit ('km')
    parseDistance dur <|> parseDistanceUnit dur
    where
      parseDistance dur = do
        sd@(MkSomeDistance _ (MkDistance d)) <- parser @(SomeDistance b)
        let dunit = distanceUnitOf sd

        pure $ mkSomePace dur dunit d

      parseDistanceUnit dur = do
        dunit <- parser @DistanceUnit
        let d = fromℤ 1

        pure $ mkSomePace dur dunit d

      mkSomePace duration dunit d =
        case dunit of
          Meter -> MkSomePace SMeter (MkPace $ MkRate {duration, distance = MkDistance d})
          Kilometer -> MkSomePace SKilometer (MkPace $ MkRate {duration, distance = MkDistance d})
          Mile -> MkSomePace SMile (MkPace $ MkRate {duration, distance = MkDistance d})

-------------------------------------------------------------------------------
--                                    Misc                                   --
-------------------------------------------------------------------------------

applySomePace ::
  (forall d. (SingI d) => Pace d a -> r) ->
  SomePace a ->
  r
applySomePace f (MkSomePace u p) = withSingI u f p

applySomePace2 ::
  (Fromℤ a, Ord a, Semifield a, Show a) =>
  (forall d. (SingI d) => Pace d a -> Pace d a -> r) ->
  SomePace a ->
  SomePace a ->
  r
applySomePace2 f p1 p2 =
  DistU.convertToKilometers p1 `f` DistU.convertToKilometers p2

liftSomePace ::
  (forall d. (SingI d) => Pace d a -> Pace d a) ->
  SomePace a ->
  SomePace a
liftSomePace f (MkSomePace u p) = withSingI u $ MkSomePace u $ f p
