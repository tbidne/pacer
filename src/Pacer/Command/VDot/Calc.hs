module Pacer.Command.VDot.Calc
  ( VDot (..),
    calcVdot,
    vDotToDist,
  )
where

import GHC.Float (exp)
import GHC.Real ((^))
import Pacer.Command.Derive qualified as Derive
import Pacer.Data.Distance (SomeDistance)
import Pacer.Data.Distance qualified as Dist
import Pacer.Data.Distance.Units
  ( DistanceUnit (Meter),
  )
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration (Duration (MkDuration))
import Pacer.Data.Speed (SomeSpeed, Speed)
import Pacer.Data.Speed qualified as Speed
import Pacer.Prelude

newtype VDot = MkVDot Double
  deriving stock (Show)
  deriving newtype (MetricSpace)

instance Eq VDot where
  MkVDot x == MkVDot y = ɛEq 0.01 x y

instance Ord VDot where
  MkVDot x <= MkVDot y = MkVDot x == MkVDot y || x < y

instance Display VDot where
  displayBuilder (MkVDot v) = Dist.roundDec1DropZ v

newtype Vo2 = MkVo2 Double

newtype Share = MkShare Double

-- | vdot := vo2 / share
calcVdot ::
  ( Fromℤ a,
    Ord a,
    Semifield a,
    Show a,
    Toℝ a
  ) =>
  SomeSpeed a ->
  Duration a ->
  VDot
calcVdot speed duration = MkVDot $ vo2 / share
  where
    MkVo2 vo2 = calcVo2 speed
    MkShare share = calcShare duration

-- NOTE: HLINT normally warns for code like
--
--  -1 ^ 2
--
-- because unary negation has a lower precedence than some operators,
-- and in fact:
--
--   -1 ^ 2 === -1
--
-- But we have -XLexicalNegation globally enabled, which fixes this
-- so that
--
--   --   -1 ^ 2 === 1
--
-- Hence we do not need this rule.
--
{- HLINT ignore "Parenthesize unary negation" -}

-- vo2 := -4.6 + 0.182258 * v + 0.000104 * v^2
-- v is in meters/minute
calcVo2 ::
  forall a.
  ( Fromℤ a,
    Ord a,
    Semifield a,
    Show a,
    Toℝ a
  ) =>
  SomeSpeed a ->
  Vo2
calcVo2 @a speed = MkVo2 $ -4.6 + 0.182258 * v + 0.000104 * (v ^ (2 :: Int))
  where
    speedFinal :: Speed Meter a
    speedFinal =
      (.* fromℤ 60)
        . Speed.normalize
        . DistU.convertDistance Meter
        $ speed

    speedDist = speedFinal ^. #unSpeed % #distance % #unDistance
    speedDur = speedFinal ^. #unSpeed % #duration % #unDuration

    v = toℝ $ speedDist .%. speedDur

vDotToDist ::
  VDot ->
  SomeDistance Double ->
  Duration Double
vDotToDist = bisect

bisect ::
  VDot ->
  SomeDistance Double ->
  Duration Double
bisect vdot dist = go 30 86_400 50
  where
    go :: Double -> Double -> Int -> Duration Double
    go !low !high !gas =
      let speed = Derive.deriveSomeSpeed dist med
          medD = (low + high) / 2
          med = MkDuration (unsafePositive medD)
          medVdot = calcVdot speed med
       in if
            -- 1. Gas runs out -> return
            | gas <= 0 -> med
            -- 2. Derived w/in threshold -> return
            | vdot == medVdot -> med
            -- 3. Window is closed -> return what we have
            | ɛEq 0.25 low high -> med
            -- 4. Derived is too large -> recurse on slower times
            | vdot < medVdot -> go medD high (gas - 1)
            -- 5. Derived is too small -> recurse on faster times
            | otherwise -> go low medD (gas - 1)

-- | share := 0.8 + 0.1894393 * e^(-0.012778 * t) + 0.2989558 * e^(-0.1932605 * t)
-- t is time in minutes
calcShare ::
  ( AMonoid a,
    Fromℤ a,
    MGroup a,
    Ord a,
    Show a,
    Toℝ a
  ) =>
  Duration a ->
  Share
calcShare duration = MkShare $ 0.8 + 0.1894393 * exp (-0.012778 * t) + 0.2989558 * exp (-0.1932605 * t)
  where
    t =
      toℝ
        . view #unDuration
        . (.% fromℤ 60)
        $ duration
