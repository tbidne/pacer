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
    liftDistance,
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

-- | Represents a duration per distance e.g. 4:30 per kilometer.
type Speed :: DistanceUnit -> Type
newtype Speed d = MkSpeed {unSpeed :: Rate RateSpeed d}
  deriving stock (Show)

makeFieldLabelsNoPrefix ''Speed

-------------------------------------------------------------------------------
--                                Base Classes                               --
-------------------------------------------------------------------------------

instance NFData (Speed d) where
  rnf (MkSpeed r) = r `deepseq` ()

-- NOTE: Eq normalizes. This is not technically necessary, as we do not seem
-- to rely on equality anywhere (or at least there are no tests, that do).
-- That said, it is safer and almost certainly the right thing to do.

instance (SingI d) => Eq (Speed d) where
  -- Do NOT reuse distance's equality. Why? Because distance declares e.g.
  -- 7.5 m == 7 m.
  --
  -- This is reasonable when we do not want "fractions of a meter", but
  -- for speeds it very much matters e.g. 3.4 m/s /= 3 m/s.
  --
  -- TODO: Potentially, we should rethink the Distance equality.
  x == y = ɛEq ɛ xD yD
    where
      x' = normalize x ^. #unSpeed
      y' = normalize y ^. #unSpeed

      xD = x' ^. #distance % #unDistance
      yD = y' ^. #distance % #unDistance

      ɛ = 0.01

instance (SingI d) => Ord (Speed d) where
  x <= y = x == y || xD < yD
    where
      x' = normalize x ^. #unSpeed
      y' = normalize y ^. #unSpeed

      xD = x' ^. #distance % #unDistance
      yD = y' ^. #distance % #unDistance

instance (SingI d) => Display (Speed d) where
  displayBuilder :: forall e. (SingI e) => Speed e -> TextBuilderLinear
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
displayBuilderFull :: (SingI d) => Speed d -> TextBuilderLinear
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

instance MSemiSpace (Speed d) PDouble where
  MkSpeed r .* k = MkSpeed $ Rate.applyNumerator (.*. k) r

instance MSpace (Speed d) PDouble where
  MkSpeed r .% k = MkSpeed $ Rate.applyNumerator (.%. k) r

-------------------------------------------------------------------------------
--                                    Units                                  --
-------------------------------------------------------------------------------

instance (SingI d) => ConvertDistance (Speed d) where
  type ConvertedDistance (Speed d) e = Speed e
  type ToConstraints (Speed d) _ = CUnit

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
  convertDistance_ :: forall d1 d2. (SingI d1, SingI d2) => Speed d1 -> Speed d2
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

instance (SingI d) => HasDistance (Speed d) where
  type DistanceVal (Speed d) = Distance d
  type HideDistance (Speed d) = SomeSpeed

  distanceUnitOf :: (SingI e) => Speed e -> DistanceUnit
  distanceUnitOf @e _ = fromSingI @_ @e

  distanceOf _ = MkDistance one

  hideDistance :: forall e. (SingI e) => Speed e -> SomeSpeed
  hideDistance @e = MkSomeSpeed (sing @e)

-------------------------------------------------------------------------------
--                                    Misc                                   --
-------------------------------------------------------------------------------

normalize :: forall d. (SingI d) => Speed d -> Speed d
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
mkSpeed :: Distance d -> Duration -> Speed d
mkSpeed distance duration =
  MkSpeed
    $ MkRate
      { duration,
        distance
      }

-- | Creates a pace from a duration.
fromDistance :: forall d. (SingI d) => Distance d -> Speed d
fromDistance @d dur = mkSpeed dur (speedDuration @d)

-- | Creates a normalized speed from a pace.
fromPace :: forall d. (SingI d) => Pace d -> Speed d
fromPace = normalize . MkSpeed . Rate.retag RateSpeed . view #unPace

-- | Creates a normalize pace from a speed.
toPace :: forall d. (SingI d) => Speed d -> Pace d
toPace = Pace.normalize . MkPace . Rate.retag RatePace . view #unSpeed

-- | Eliminates a pace to the underlying duration.
unSpeed :: Speed d -> Tuple2 Duration (Distance d)
unSpeed (MkSpeed r) = (r ^. #duration, r ^. #distance)

liftDistance :: (PDouble -> PDouble) -> Speed d -> Speed d
liftDistance k (MkSpeed r) = MkSpeed $ Rate.applyNumerator k r

-------------------------------------------------------------------------------
--                                  SomePace                                 --
-------------------------------------------------------------------------------

-- | Pace, existentially quantifying the distance unit.
type SomeSpeed :: Type
data SomeSpeed where
  MkSomeSpeed :: Sing d -> Speed d -> SomeSpeed

-------------------------------------------------------------------------------
--                                Base Classes                               --
-------------------------------------------------------------------------------

instance NFData SomeSpeed where
  rnf (MkSomeSpeed s p) = s `deepseq` p `deepseq` ()

instance Eq SomeSpeed where
  (==) = applySomeSpeed2 (==)

instance Ord SomeSpeed where
  (<=) = applySomeSpeed2 (<=)

instance Show SomeSpeed where
  showsPrec i (MkSomeSpeed s x) =
    showParen
      (i >= 11)
      ( showString "MkSomeSpeed "
          . showsPrec 11 s
          . showSpace
          . withSingI s showsPrec 11 x
      )

instance Display SomeSpeed where
  displayBuilder (MkSomeSpeed s x) = withSingI s displayBuilder x

-------------------------------------------------------------------------------
--                                   Algebra                                 --
-------------------------------------------------------------------------------

instance MSemiSpace SomeSpeed PDouble where
  MkSomeSpeed s x .* k = MkSomeSpeed s (x .* k)

instance MSpace SomeSpeed PDouble where
  MkSomeSpeed s x .% k = MkSomeSpeed s (x .% k)

-------------------------------------------------------------------------------
--                                    Units                                  --
-------------------------------------------------------------------------------

instance ConvertDistance SomeSpeed where
  type ConvertedDistance SomeSpeed e = Speed e
  type ToConstraints SomeSpeed _ = CUnit

  convertDistance_ :: (SingI e) => SomeSpeed -> Speed e
  convertDistance_ (MkSomeSpeed s p) = withSingI s $ convertDistance_ p

instance HasDistance SomeSpeed where
  type DistanceVal SomeSpeed = SomeDistance
  type HideDistance SomeSpeed = SomeSpeed

  distanceUnitOf (MkSomeSpeed s _) = fromSing s

  distanceOf (MkSomeSpeed s p) = withSingI s $ hideDistance $ distanceOf p

  hideDistance = id

-------------------------------------------------------------------------------
--                                   Parsing                                 --
-------------------------------------------------------------------------------

instance Parser SomeSpeed where
  parser :: P.MParser SomeSpeed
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

      mkSomeSpeed :: Duration -> SomeDistance -> SomeSpeed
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
  (forall d. (SingI d) => Speed d -> r) ->
  SomeSpeed ->
  r
applySomeSpeed f (MkSomeSpeed u p) = withSingI u f p

applySomeSpeed2 ::
  (forall d. (SingI d) => Speed d -> Speed d -> r) ->
  SomeSpeed ->
  SomeSpeed ->
  r
applySomeSpeed2 f p1 p2 =
  DistU.convertToKilometers p1 `f` DistU.convertToKilometers p2

liftSomeSpeed ::
  (forall d. (SingI d) => Speed d -> Speed d) ->
  SomeSpeed ->
  SomeSpeed
liftSomeSpeed f (MkSomeSpeed u p) = withSingI u $ MkSomeSpeed u $ f p

toSomePace :: SomeSpeed -> SomePace
toSomePace = applySomeSpeed (hideDistance . toPace)

fromSomePace :: SomePace -> SomeSpeed
fromSomePace = Pace.applySomePace (hideDistance . fromPace)
