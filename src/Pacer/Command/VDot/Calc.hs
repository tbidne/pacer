{-# LANGUAGE TemplateHaskell #-}

{- HLINT ignore "Use camelCase" -}

module Pacer.Command.VDot.Calc
  ( VDot (..),
    calcVdot,
    calcVDotDist,
    calcVDotPace,
  )
where

import GHC.Float (Floating (sqrt), exp)
import GHC.Real ((^))
import Pacer.Command.Derive qualified as Derive
import Pacer.Data.Distance (SomeDistancePD)
import Pacer.Data.Distance qualified as Dist
import Pacer.Data.Distance.Units (DistanceUnit (Meter))
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration (Duration (MkDuration), DurationPD)
import Pacer.Data.Pace (PacePD)
import Pacer.Data.Speed (SomeSpeedPD, SpeedPD)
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

-- | Calculates V.O2 from a speed and time.
calcVdot :: SomeSpeedPD -> DurationPD -> VDot
calcVdot speed duration = MkVDot $ vo2 / share
  where
    -- vdot := vo2 / share
    MkVo2 vo2 = calcVo2 speed
    MkShare share = calcShare duration

-- | Given a vdot v and some distance d, returns a time t that corresponds
-- to the same vdot for d.
calcVDotDist :: VDot -> SomeDistancePD -> DurationPD
calcVDotDist vdot dist =
  -- Starting our bisect at very wide (unrealistic) ranges i.e. 30 seconds
  -- and 1 day. Runs for at most 50 steps, though in practice it converges
  -- much more quickly.
  bisect 30 86_400 50
  where
    bisect :: Double -> Double -> Int -> DurationPD
    bisect !low !high !fuel =
      let speed = Derive.deriveSomeSpeed dist med
          medD = (low + high) / 2
          med = MkDuration (unsafePositive medD)
          medVdot = calcVdot speed med
       in if
            -- 1. Fuel runs out -> return
            | fuel <= 0 -> med
            -- 2. Derived w/in threshold -> return
            | vdot == medVdot -> med
            -- 3. Window is closed -> return what we have
            | ɛEq minWindowSize low high -> med
            -- 4. Derived is too large -> recurse on slower times
            | vdot < medVdot -> bisect medD high (fuel - 1)
            -- 5. Derived is too small -> recurse on faster times
            | otherwise -> bisect low medD (fuel - 1)

    -- The smaller this is, the more precision we get, at the cost of
    -- performance. Should probably be < 1, though 0.5 seems pretty good
    -- too.
    minWindowSize = 0.25

-- | Given a vdot and a "percent of vdot", returns a pace corresponding
-- to that percent.
--
-- E.g. calcVDotPace vdot 1.0 is generally around 3k - 5k pace.
calcVDotPace :: VDot -> Double -> PacePD Meter
calcVDotPace (MkVDot vdot) vdotTarget = Speed.toPace metersPerMin
  where
    metersPerMin =
      Speed.mkSpeed
        (Dist.MkDistance (unsafePositive calcV))
        (MkDuration $$(mkPositiveTH 60))

    c = vdot_C - (vdot * vdotTarget)

    calcV = (-vdot_B + sqrt (vdot_B * vdot_B - 4 * vdot_A * c)) / (2 * vdot_A)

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
calcVo2 :: SomeSpeedPD -> Vo2
calcVo2 speed = MkVo2 $ vdot_C + vdot_B * v + vdot_A * (v ^ (2 :: Int))
  where
    speedFinal :: SpeedPD Meter
    speedFinal =
      (.* fromℤ 60)
        . Speed.normalize
        . DistU.convertDistance Meter
        $ speed

    speedDist = speedFinal ^. #unSpeed % #distance % #unDistance
    speedDur = speedFinal ^. #unSpeed % #duration % #unDuration

    v = (speedDist .%. speedDur) ^. #unPositive

-- | share := 0.8 + 0.1894393 * e^(-0.012778 * t) + 0.2989558 * e^(-0.1932605 * t)
-- t is time in minutes
calcShare :: DurationPD -> Share
calcShare duration = MkShare $ 0.8 + 0.1894393 * exp (-0.012778 * t) + 0.2989558 * exp (-0.1932605 * t)
  where
    t =
      view (#unDuration % #unPositive)
        . (.% fromℤ 60)
        $ duration

vdot_A :: Double
vdot_A = 0.000104

vdot_B :: Double
vdot_B = 0.182258

vdot_C :: Double
vdot_C = -4.6
