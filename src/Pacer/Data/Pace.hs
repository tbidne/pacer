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
import Pacer.Class.Units (normValue, singFactor)
import Pacer.Data.Distance
  ( Distance (MkDistance),
    DistanceUnit (Kilometer, Meter, Mile),
    HasDistance
      ( DistanceVal,
        HideDistance,
        distanceOf,
        distanceUnitOf,
        hideDistance
      ),
    SomeDistance (MkSomeDistance),
    displayBuilderShort,
  )
import Pacer.Data.Distance.Units
  ( ConvertDistance (ConvertedDistance, convertDistance_),
    SDistanceUnit (SKilometer, SMeter, SMile),
  )
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration (Duration (MkDuration))
import Pacer.Prelude
import Text.Megaparsec.Char qualified as MPC

-------------------------------------------------------------------------------
--                                    Pace                                   --
-------------------------------------------------------------------------------

-- | Represents a duration per distance e.g. 4'30" per kilometer.
type Pace :: DistanceUnit -> Type -> Type
data Pace d a = MkPace
  { duration :: Duration a,
    distance :: Distance d a
  }

makeFieldLabelsNoPrefix ''Pace

-------------------------------------------------------------------------------
--                                Base Classes                               --
-------------------------------------------------------------------------------

instance (NFData a) => NFData (Pace d a) where
  rnf (MkPace t d) = t `deepseq` d `deepseq` ()

-- Getter just so we do not have to add PaceDistF to a bunch of functions that
-- only require elimination.
instance
  ( k ~ A_Getter,
    x ~ Tuple2 (Duration a) (Distance d a),
    y ~ Tuple2 (Duration a) (Distance d a)
  ) =>
  LabelOptic "unPace" k (Pace d a) (Pace d a) x y
  where
  labelOptic = to unPace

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
  x == y = normalize x ^. #unPace == normalize y ^. #unPace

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
  x <= y = x ^. #unPace <= y ^. #unPace

instance (Show a, SingI d) => Show (Pace d a) where
  showsPrec :: forall e. (SingI e) => Int -> Pace e a -> String -> String
  showsPrec i (MkPace t d) =
    showParen
      (i >= 11)
      ( showString "MkPace "
          . showsPrec 11 t
          . showSpace
          . showsPrec 11 d
      )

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
  displayBuilder (MkPace t dist) =
    mconcat
      [ displayBuilder t,
        " /",
        displayBuilderShort dist
      ]

-------------------------------------------------------------------------------
--                                   Algebra                                 --
-------------------------------------------------------------------------------

instance (MSemigroup a) => MSemiSpace (Pace d a) (Positive a) where
  MkPace t d .* k = MkPace (t .* k) d

instance (MGroup a) => MSpace (Pace d a) (Positive a) where
  MkPace t d .% k = MkPace (t .% k) d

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
  convertDistance_ @d1 @d2 (MkPace (MkDuration t1) (MkDistance d1)) =
    MkPace
      (MkDuration t2)
      (MkDistance d2Norm)
    where
      d2Val = fromSingI @_ @d2
      d2Norm = normValue d2Val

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
  parser = MkPace <$> parser <*> pure (MkDistance $ fromℤ 1)

-------------------------------------------------------------------------------
--                                    Misc                                   --
-------------------------------------------------------------------------------

normalize ::
  ( AMonoid a,
    Fromℤ a,
    Ord a,
    MGroup a,
    SingI d,
    Show a
  ) =>
  Pace d a ->
  Pace d a
normalize (MkPace t d) =
  MkPace
    (t .* k)
    (MkDistance dNorm)
  where
    dNorm = normValue $ distanceUnitOf d

    k = dNorm .%. d ^. #unDistance

-- | Creates a pace from a duration and distance.
mkPace :: Duration a -> Distance d a -> Pace d a
mkPace = MkPace

-- | Creates a pace from a duration.
fromDuration :: forall d a. (AMonoid a, Fromℤ a, Ord a, Show a) => Duration a -> Pace d a
fromDuration dur = mkPace dur (MkDistance $ fromℤ 1)

-- | Eliminates a pace to the underlying duration.
unPace :: Pace d a -> Tuple2 (Duration a) (Distance d a)
unPace (MkPace t d) = (t, d)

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

      mkSomePace dur dunit d =
        case dunit of
          Meter -> MkSomePace SMeter (MkPace dur (MkDistance d))
          Kilometer -> MkSomePace SKilometer (MkPace dur (MkDistance d))
          Mile -> MkSomePace SMile (MkPace dur (MkDistance d))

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
