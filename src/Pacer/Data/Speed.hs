{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Pacer.Data.Speed
  ( -- * Speed
    Speed (..),

    -- ** Creation
    mkSpeed,
    fromDistance,
    fromPace,

    -- ** Elimination
    toPace,
    unSpeed,

    -- ** Functions
    displayBuilderFull,
    normalize,

    -- * SomeSpeed
    SomeSpeed (..),

    -- ** Creation
    fromSomePace,

    -- ** Elimination
    toSomePace,

    -- ** Functions
    applySomeSpeed,
    applySomeSpeed2,
    liftSomeSpeed,
  )
where

import Pacer.Class.Parser (Parser (parser))
import Pacer.Class.Parser qualified as P
import Pacer.Class.Units (singFactor)
import Pacer.Data.Distance
  ( DisplayCustom (MkDisplayCustom, dropOne, dropZeroes, roundMeters, spaceUnit),
    Distance (MkDistance),
    DistanceUnit,
    HasDistance
      ( DistanceVal,
        HideDistance,
        distanceOf,
        distanceUnitOf,
        hideDistance
      ),
    SomeDistance (MkSomeDistance),
  )
import Pacer.Data.Distance qualified as Dist
import Pacer.Data.Distance.Units
  ( ConvertDistance (ConvertedDistance, convertDistance_),
    SDistanceUnit (SKilometer, SMeter, SMile),
  )
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration
  ( Duration (MkDuration),
    displayBuilderShort,
    speedDuration,
  )
import Pacer.Data.Pace (Pace (MkPace), SomePace)
import Pacer.Data.Pace qualified as Pace
import Pacer.Data.Rate
  ( Rate (MkRate, distance, duration),
    RateType (RatePace, RateSpeed),
  )
import Pacer.Data.Rate qualified as Rate
import Pacer.Prelude
import Text.Megaparsec.Char qualified as MPC

-------------------------------------------------------------------------------
--                                   Speed                                   --
-------------------------------------------------------------------------------

-- | Represents a duration per distance e.g. 4'30" per kilometer.
type Speed :: DistanceUnit -> Type -> Type
newtype Speed d a = MkSpeed {unSpeed :: Rate RateSpeed d a}
  deriving stock (Show)

makeFieldLabelsNoPrefix ''Speed

-------------------------------------------------------------------------------
--                                Base Classes                               --
-------------------------------------------------------------------------------

instance (NFData a) => NFData (Speed d a) where
  rnf (MkSpeed r) = r `deepseq` ()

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
  Eq (Speed d a)
  where
  x == y = x' ^. #distance == y' ^. #distance
    where
      x' = normalize x ^. #unSpeed
      y' = normalize y ^. #unSpeed

instance
  ( AMonoid a,
    Fromℤ a,
    MetricSpace a,
    MGroup a,
    Ord a,
    Show a,
    SingI d
  ) =>
  Ord (Speed d a)
  where
  x <= y = x' ^. #distance <= y' ^. #distance
    where
      x' = normalize x ^. #unSpeed
      y' = normalize y ^. #unSpeed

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
  Display (Speed d a)
  where
  displayBuilder :: forall e. (SingI e) => Speed e a -> TextBuilderLinear
  displayBuilder (MkSpeed r) =
    mconcat
      [ Dist.displayBuilderCustom dispSettings dist,
        "/",
        displayBuilderShort dur
      ]
    where
      dispSettings =
        MkDisplayCustom
          { dropOne = True,
            dropZeroes = True,
            roundMeters = False,
            spaceUnit = True
          }

      dist = r ^. #distance
      dur = r ^. #duration

-- | Display speed without "prettifying" distance i.e. no dropping zeroes
-- and no rounding meters.
displayBuilderFull ::
  ( AMonoid a,
    Fromℤ a,
    MetricSpace a,
    MSemigroup a,
    Ord a,
    Show a,
    SingI d,
    Toℚ a
  ) =>
  Speed d a ->
  TextBuilderLinear
displayBuilderFull (MkSpeed r) =
  mconcat
    [ Dist.displayBuilderCustom dispSettings dist,
      "/",
      displayBuilderShort dur
    ]
  where
    dispSettings =
      MkDisplayCustom
        { dropOne = True,
          dropZeroes = False,
          roundMeters = False,
          spaceUnit = True
        }

    dist = r ^. #distance
    dur = r ^. #duration

-------------------------------------------------------------------------------
--                                   Algebra                                 --
-------------------------------------------------------------------------------

instance (MSemigroup a) => MSemiSpace (Speed d a) (Positive a) where
  MkSpeed r .* k = MkSpeed $ Rate.applyNumerator (.*. k) r

instance (MGroup a) => MSpace (Speed d a) (Positive a) where
  MkSpeed r .% k = MkSpeed $ Rate.applyNumerator (.%. k) r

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
  ConvertDistance (Speed d a)
  where
  type ConvertedDistance (Speed d a) e = Speed e a
  type ToConstraints (Speed d a) _ = CUnit

  -- Say we have s1 := 16m/2s, and we want miles per hour. Then our base
  -- conversion factor is
  --
  --   unitFactor := 1_609 m / 1 mi
  --
  -- Hence the converted value is
  --
  --   s2 := (16m / 2s) * unitFactor
  --      == 0.00497...
  --
  -- Then normalize to /1h, so
  --
  --  s2_norm := s2 * 3600
  --          == 17.89
  --
  -- We finish with 17.89mi/1h.
  --
  -- Note that since the user only chooses the output /unit/, not the quantity,
  -- our only sensible choice is to normalize the output.
  convertDistance_ :: forall d1 d2. (SingI d1, SingI d2) => Speed d1 a -> Speed d2 a
  convertDistance_ @d1 @d2 (MkSpeed r) =
    MkSpeed
      $ MkRate
        { distance = MkDistance d2,
          duration = MkDuration t2Norm
        }
    where
      MkDistance d1 = r ^. #distance
      MkDuration t1 = r ^. #duration

      MkDuration t2Norm = speedDuration @d2

      d2 = ((d1 .%. t1) .*. unitFactor) .*. t2Norm

      unitFactor = fromBase .%. toBase

      fromBase = singFactor @_ @d1
      toBase = singFactor @_ @d2

instance (MMonoid a, SingI d) => HasDistance (Speed d a) where
  type DistanceVal (Speed d a) = Distance d a
  type HideDistance (Speed d a) = SomeSpeed a

  distanceUnitOf :: (SingI e) => Speed e a -> DistanceUnit
  distanceUnitOf @e _ = fromSingI @_ @e

  distanceOf _ = MkDistance one

  hideDistance :: forall e. (SingI e) => Speed e a -> SomeSpeed a
  hideDistance @e = MkSomeSpeed (sing @e)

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
  Speed d a ->
  Speed d a
normalize @d (MkSpeed r) =
  MkSpeed
    $ MkRate
      { distance = d .* k,
        duration = MkDuration tNorm
      }
  where
    d = r ^. #distance
    t = r ^. #duration

    MkDuration tNorm = speedDuration @d

    k = tNorm .%. t ^. #unDuration

-- | Creates a speed from a distance and duration.
mkSpeed :: Distance d a -> Duration a -> Speed d a
mkSpeed distance duration =
  MkSpeed
    $ MkRate
      { duration,
        distance
      }

-- | Creates a pace from a duration.
fromDistance ::
  forall d a.
  ( AMonoid a,
    Fromℤ a,
    Ord a,
    SingI d,
    Show a
  ) =>
  Distance d a ->
  Speed d a
fromDistance @d dur = mkSpeed dur (speedDuration @d)

-- | Creates a normalized speed from a pace.
fromPace ::
  forall d a.
  ( AMonoid a,
    Fromℤ a,
    Ord a,
    MGroup a,
    SingI d,
    Show a
  ) =>
  Pace d a ->
  Speed d a
fromPace = normalize . MkSpeed . Rate.retag RateSpeed . view #unPace

-- | Creates a normalize pace from a speed.
toPace ::
  forall d a.
  ( AMonoid a,
    Fromℤ a,
    Ord a,
    MGroup a,
    SingI d,
    Show a
  ) =>
  Speed d a ->
  Pace d a
toPace = Pace.normalize . MkPace . Rate.retag RatePace . view #unSpeed

-- | Eliminates a pace to the underlying duration.
unSpeed :: Speed d a -> Tuple2 (Duration a) (Distance d a)
unSpeed (MkSpeed r) = (r ^. #duration, r ^. #distance)

-------------------------------------------------------------------------------
--                                  SomePace                                 --
-------------------------------------------------------------------------------

-- | Pace, existentially quantifying the distance unit.
type SomeSpeed :: Type -> Type
data SomeSpeed a where
  MkSomeSpeed :: Sing d -> Speed d a -> SomeSpeed a

-------------------------------------------------------------------------------
--                                Base Classes                               --
-------------------------------------------------------------------------------

instance (NFData a) => NFData (SomeSpeed a) where
  rnf (MkSomeSpeed s p) = s `deepseq` p `deepseq` ()

instance
  ( Eq a,
    Fromℤ a,
    MetricSpace a,
    Ord a,
    Semifield a,
    Show a
  ) =>
  Eq (SomeSpeed a)
  where
  (==) = applySomeSpeed2 (==)

instance
  ( Fromℤ a,
    MetricSpace a,
    Ord a,
    Semifield a,
    Show a
  ) =>
  Ord (SomeSpeed a)
  where
  (<=) = applySomeSpeed2 (<=)

instance (Show a) => Show (SomeSpeed a) where
  showsPrec i (MkSomeSpeed s x) =
    showParen
      (i >= 11)
      ( showString "MkSomeSpeed "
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
  Display (SomeSpeed a)
  where
  displayBuilder (MkSomeSpeed s x) = withSingI s displayBuilder x

-------------------------------------------------------------------------------
--                                   Algebra                                 --
-------------------------------------------------------------------------------

instance (MSemigroup a) => MSemiSpace (SomeSpeed a) (Positive a) where
  MkSomeSpeed s x .* k = MkSomeSpeed s (x .* k)

instance (MGroup a) => MSpace (SomeSpeed a) (Positive a) where
  MkSomeSpeed s x .% k = MkSomeSpeed s (x .% k)

-------------------------------------------------------------------------------
--                                    Units                                  --
-------------------------------------------------------------------------------

instance
  ( Fromℤ a,
    Ord a,
    Semifield a,
    Show a
  ) =>
  ConvertDistance (SomeSpeed a)
  where
  type ConvertedDistance (SomeSpeed a) e = Speed e a
  type ToConstraints (SomeSpeed a) _ = CUnit

  convertDistance_ :: (SingI e) => SomeSpeed a -> Speed e a
  convertDistance_ (MkSomeSpeed s p) = withSingI s $ convertDistance_ p

instance (MMonoid a) => HasDistance (SomeSpeed a) where
  type DistanceVal (SomeSpeed a) = SomeDistance a
  type HideDistance (SomeSpeed a) = SomeSpeed a

  distanceUnitOf (MkSomeSpeed s _) = fromSing s

  distanceOf (MkSomeSpeed s p) = withSingI s $ hideDistance $ distanceOf p

  hideDistance = id

-------------------------------------------------------------------------------
--                                   Parsing                                 --
-------------------------------------------------------------------------------

instance
  (AMonoid a, Fromℚ a, Ord a, Parser a, Show a) =>
  Parser (SomeSpeed a)
  where
  parser :: forall b. (AMonoid b, Fromℚ b, Ord b, Parser b, Show b) => P.MParser (SomeSpeed b)
  parser = do
    someDistance <- parser
    MPC.space
    MPC.char '/'

    parseDurationUnit someDistance <|> parseDuration someDistance
    where
      parseDurationUnit someDistance = do
        dur <-
          asum
            [ MPC.char 's' $> MkDuration (fromℤ 1),
              MPC.char 'm' $> MkDuration (fromℤ 60),
              MPC.char 'h' $> MkDuration (fromℤ 3_600)
            ]

        pure $ mkSomeSpeed dur someDistance

      parseDuration someDistance = do
        dur <- parser
        pure $ mkSomeSpeed dur someDistance

      mkSomeSpeed :: Duration a -> SomeDistance a -> SomeSpeed a
      mkSomeSpeed duration someDistance =
        case someDistance of
          MkSomeDistance sz distance -> case sz of
            SMeter -> MkSomeSpeed SMeter (MkSpeed $ MkRate {duration, distance})
            SKilometer -> MkSomeSpeed SKilometer (MkSpeed $ MkRate {duration, distance})
            SMile -> MkSomeSpeed SMile (MkSpeed $ MkRate {duration, distance})

-------------------------------------------------------------------------------
--                                    Misc                                   --
-------------------------------------------------------------------------------

applySomeSpeed ::
  (forall d. (SingI d) => Speed d a -> r) ->
  SomeSpeed a ->
  r
applySomeSpeed f (MkSomeSpeed u p) = withSingI u f p

applySomeSpeed2 ::
  (Fromℤ a, Ord a, Semifield a, Show a) =>
  (forall d. (SingI d) => Speed d a -> Speed d a -> r) ->
  SomeSpeed a ->
  SomeSpeed a ->
  r
applySomeSpeed2 f p1 p2 =
  DistU.convertToKilometers p1 `f` DistU.convertToKilometers p2

liftSomeSpeed ::
  (forall d. (SingI d) => Speed d a -> Speed d a) ->
  SomeSpeed a ->
  SomeSpeed a
liftSomeSpeed f (MkSomeSpeed u p) = withSingI u $ MkSomeSpeed u $ f p

toSomePace ::
  ( AMonoid a,
    Fromℤ a,
    MGroup a,
    Ord a,
    Show a
  ) =>
  SomeSpeed a ->
  SomePace a
toSomePace = applySomeSpeed (hideDistance . toPace)

fromSomePace ::
  ( AMonoid a,
    Fromℤ a,
    MGroup a,
    Ord a,
    Show a
  ) =>
  SomePace a ->
  SomeSpeed a
fromSomePace = Pace.applySomePace (hideDistance . fromPace)
