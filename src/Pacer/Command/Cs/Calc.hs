{-# LANGUAGE TemplateHaskell #-}

{- HLINT ignore "Use camelCase" -}

module Pacer.Command.Cs.Calc
  ( CriticalSpeed (..),
    calcCs,
    calcCsPlus,
    calcCsMinus,
    calcLt1,
    calcEasy,
  )
where

import GHC.Float (Floating (sqrt))
import Numeric.Data.Positive qualified as Pos
import Pacer.Command.Cs.Params
  ( CsMode (CsModeMedian, CsModeSafe),
    CsPercentile (CsPercentile80, CsPercentile90, CsPercentile95),
  )
import Pacer.Data.Distance (Distance (MkDistance))
import Pacer.Data.Distance.Units (DistanceUnit (Kilometer, Meter))
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration (Duration)
import Pacer.Data.Pace qualified as Pace
import Pacer.Data.Speed (Speed)
import Pacer.Data.Speed qualified as Speed
import Pacer.Prelude

-- | Calculates critical speed from a 5km time.
calcCs :: Duration -> CriticalSpeed
calcCs =
  MkCriticalSpeed
    . Speed.liftDistance (Pos.unsafeLiftPositive (.+. beta_0_ms))
    . (.* beta_1)
    . DistU.convertToMeters
    . Speed.fromPace
    . (\t -> Pace.mkPace @Kilometer t (MkDistance $$(mkPositiveTH 5)))
  where
    beta_0_ms = -0.089005809699
    beta_1 = $$(mkPositiveTH 0.97724125411) :: PDouble

-- | Calculates CS- -- aka threshold or LT2 -- from critical speed.
calcCsMinus :: CsMode -> CriticalSpeed -> Speed Meter
calcCsMinus = \case
  CsModeMedian -> (.* cs_minus_median) . unCriticalSpeed
  CsModeSafe ->
    Speed.liftDistance (Pos.unsafeLiftPositive (.-. 0.2691))
      . (.* cs_minus_safe)
      . unCriticalSpeed
  where
    cs_minus_median = $$(mkPositiveTH 0.97) :: PDouble
    -- See NOTE: [Safe-mode constants] for how the safe constants were
    -- chosen. Note that the simple AI suggestion was 0.955.
    cs_minus_safe = $$(mkPositiveTH 1.0003) :: PDouble

-- | Calculates CS+ -- aka vo2max -- from critical speed.
calcCsPlus :: CsMode -> CriticalSpeed -> Speed Meter
calcCsPlus = \case
  CsModeMedian -> (.* cs_plus_median) . unCriticalSpeed
  CsModeSafe ->
    Speed.liftDistance (Pos.unsafeLiftPositive (.+. 0.3455))
      . (.* cs_plus_safe)
      . unCriticalSpeed
  where
    cs_plus_median = $$(mkPositiveTH 1.03) :: PDouble
    -- NOTE: [Safe-mode constants]
    --
    -- AI suggested a constant multiple of 1.045. This works reasonably well
    -- for faster paces, but the ranges become well off the real app at slower
    -- paces. Instead, we obtained input/outputs from the real app, then used
    -- least squares to derive the regression.
    --
    -- E.g. The real app gives these paces/km for 15, 20, and 25 min:
    --
    --   cs+: 2:58, 3:57, 4:52
    --   cs:  3:07, 4:11, 5:15
    --   cs-: 3:18, 4:27, 5:43
    --
    -- Translating to speed m/s:
    --
    --   cs+: 5.62, 4.22, 3.42
    --   cs:  5.35, 3.98, 3.17
    --   cs-: 5.05, 3.75, 2.92
    --
    -- So then our cs+ function is a regression of:
    --
    --   (5.35, 5.62), (3.98, 4.22), (3.17, 3.42)
    --
    -- cs- is:
    --
    --   (5.35, 5.05), (3.98, 3.75), (3.17, 2.92)
    --
    -- This is how these constants were derived. I used 5k times of
    -- 13m, 15m, 20m, 25m, 30m.
    cs_plus_safe = $$(mkPositiveTH 0.9791) :: PDouble

-- | Calculates LT1 from critical speed.
calcLt1 :: CriticalSpeed -> Speed Meter
calcLt1 =
  Speed.liftDistance (Pos.unsafeLiftPositive (.+. normal_a_ms))
    . (.* normal_b)
    . unCriticalSpeed
  where
    normal_a_ms :: Double
    normal_a_ms = -0.11490778836

    normal_b :: PDouble
    normal_b = $$(mkPositiveTH 0.90135927585)

-- | Calculates "easy" pace from critical speed and LT1.
calcEasy :: CsPercentile -> CriticalSpeed -> Speed Meter -> Speed Meter
calcEasy percentile (MkCriticalSpeed s) lt1 =
  Speed.fromDistance
    . MkDistance
    . Pos.unsafePositive
    $ easy_ms
  where
    se_pred_sq =
      normal_se_q0
        + (normal_se_q1 * cs_ms)
        + (normal_se_q2 * cs_ms * cs_ms)

    cs_ms = s ^. #unSpeed % #distance % #unDistance % #unPositive
    lt1_ms = lt1 ^. #unSpeed % #distance % #unDistance % #unPositive

    easy_ms = lt1_ms - (conf * sqrt (v_base_ms2 + se_pred_sq))

    conf = case percentile of
      CsPercentile80 -> 0.84162123357
      CsPercentile90 -> 1.2815515655
      CsPercentile95 -> 1.644853627

    v_base_ms2 = 0.23359128838

    normal_se_q0 :: Double
    normal_se_q0 = 0.08756945848

    normal_se_q1 :: Double
    normal_se_q1 = -0.041837740213

    normal_se_q2 :: Double
    normal_se_q2 = 0.0054618238225

newtype CriticalSpeed = MkCriticalSpeed (Speed Meter)

unCriticalSpeed :: CriticalSpeed -> Speed Meter
unCriticalSpeed (MkCriticalSpeed s) = s
