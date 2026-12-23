{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Pacer.Data.Duration
  ( -- * Duration
    Duration (..),
    DurationD,
    DurationPD,

    -- ** Elimination
    toHrMinSec,

    -- ** Functions
    displayBuilderShort,
    toTimeString,
    liftDuration,
    liftDuration2,
    speedDuration,
  )
where

import Data.Char qualified as Ch
import Data.Text qualified as T
import Pacer.Class.Parser (Parser (parser))
import Pacer.Class.Parser qualified as P
import Pacer.Data.Distance.Units
  ( DistanceUnit
      ( Foot,
        Kilometer,
        Meter,
        Mile
      ),
  )
import Pacer.Prelude
import Text.Megaparsec qualified as MP

-------------------------------------------------------------------------------
--                                  Duration                                 --
-------------------------------------------------------------------------------

-- | Represents time as seconds.
type Duration :: Type -> Type
newtype Duration a = MkDuration {unDuration :: a}
  deriving stock (Generic, Show)
  deriving anyclass (NFData)

makeFieldLabelsNoPrefix ''Duration

type DurationD = Duration Double

type DurationPD = Duration PDouble

-------------------------------------------------------------------------------
--                                Base Classes                               --
-------------------------------------------------------------------------------

instance (MetricSpace a) => Eq (Duration a) where
  MkDuration x == MkDuration y = ɛEq 1 x y

instance (MetricSpace a, Ord a) => Ord (Duration a) where
  dx@(MkDuration x) <= dy@(MkDuration y) = dx == dy || x < y

instance (Toℝ a) => Display (Duration a) where
  displayBuilder x =
    mconcat
      [ hTxt,
        mTxt,
        ":",
        pad2 s <> displayBuilder s
      ]
    where
      (h, m, s) = toHrMinSec x

      hTxt =
        if h == 0
          then ""
          else displayBuilder h <> ":"

      mTxt =
        if h == 0
          then displayBuilder m
          else pad2 m <> displayBuilder m

      pad2 i
        | i < 10 = "0"
        | otherwise = ""

-------------------------------------------------------------------------------
--                                   Algebra                                 --
-------------------------------------------------------------------------------

instance (ASemigroup a) => ASemigroup (Duration a) where
  (.+.) = liftDuration2 (.+.)

instance (MSemigroup a) => MSemiSpace (Duration a) a where
  MkDuration x .* k = MkDuration (x .*. k)

instance (MGroup a) => MSpace (Duration a) a where
  MkDuration x .% k = MkDuration (x .%. k)

-------------------------------------------------------------------------------
--                                   Parsing                                 --
-------------------------------------------------------------------------------

-- NOTE: [Duration Parsing]
--
-- Parses a time string and converts to the requested units. We have separate
-- (overlapping) instances for 'a' and 'Positive a', since the latter needs
-- to perform a positive check.
--
-- See NOTE: [SomeDuration Parsing]

instance (AMonoid a, Fromℤ a, Ord a, Show a) => Parser (Duration (Positive a)) where
  parser = do
    parseDuration
      P.parseTimeStringPos
      P.parseClockStringPos

instance (AMonoid a, Fromℤ a, Ord a, Show a) => Parser (Duration (NonNegative a)) where
  parser = do
    parseDuration
      P.parseTimeString
      P.parseClockString

parseDuration :: (Text -> P.MParser a) -> (Text -> P.MParser a) -> P.MParser (Duration a)
parseDuration pTimeStr pClockStr = do
  txt <-
    MP.takeWhile1P
      (Just "time-string")
      (\c -> Ch.isDigit c || c `T.elem` chars)

  MkDuration <$> (MP.try (pTimeStr txt) <|> pClockStr txt)
  where
    chars = "hmds:"

-------------------------------------------------------------------------------
--                                    Misc                                   --
-------------------------------------------------------------------------------

liftDuration ::
  (a -> b) ->
  Duration a ->
  Duration b
liftDuration f (MkDuration x) = MkDuration (f x)

liftDuration2 ::
  (a -> b -> c) ->
  Duration a ->
  Duration b ->
  Duration c
liftDuration2 f (MkDuration x) (MkDuration y) = MkDuration (f x y)

-- | Gives the default duration when creating speeds.
speedDuration ::
  forall (d :: DistanceUnit) a.
  (Fromℤ a, SingI d) =>
  (Duration a)
speedDuration @d = MkDuration . fromℤ $ case dunit of
  Foot -> 1
  Meter -> 1
  Kilometer -> 3_600
  Mile -> 3_600
  where
    dunit = fromSing (sing @d)

toHrMinSec :: (Toℝ a) => Duration a -> Tuple3 Word32 Word32 Word32
toHrMinSec (MkDuration x) = normalizeTime (h_init, m_init, s_init)
  where
    d = toℝ x

    -- total_seconds: duration in seconds, via a -> Rational -> Double
    total_seconds :: Double
    total_seconds = d

    -- In general _init means the calculated value __before__ we handle
    -- normalizing (e.g. 60 seconds -> 1 minute).

    -- h_init := non-normalized hours
    -- frac_h := the decimal remainder, fraction of an hour
    (h_init, frac_h) = properFraction @Double $ total_seconds / k_hr

    -- rem_seconds := total number of seconds from the frac_h remainder,
    -- after multiplying by the hour/second factor.
    rem_seconds :: Double
    rem_seconds = fromℤ (round (frac_h * k_hr))

    -- m is the integral number of minutes
    -- frac_m in [0, 1) is the fraction of a minute leftover i.e. multiply
    -- by k (60) to get num seconds.

    -- m_init: non-normalized minutes
    -- frac_m: the decimal remainder, fraction of a minute
    (m_init, frac_m) = properFraction $ rem_seconds / k_min

    -- s_init: non-normalized seconds
    s_init :: Word32
    s_init = round $ frac_m * k_min

    k_min :: Double
    k_min = 60

    k_hr :: Double
    k_hr = 3_600

toTimeString :: (Toℝ a) => Duration a -> Text
toTimeString d =
  mconcat
    [ showu h "h",
      showu m "m",
      showu s "s"
    ]
  where
    (h, m, s) = toHrMinSec d
    showu 0 _ = ""
    showu x u = showt x <> u

-- Normalizes values. This is a bit clunky. Alternatively, we could
-- simply trade our 'round' usages for 'floor', and that would probably avoid
-- having non-normalized values. But round is more precise, hence we
-- prefer it.
normalizeTime :: Tuple3 Word32 Word32 Word32 -> Tuple3 Word32 Word32 Word32
normalizeTime (h, m, s) = (h_final, m_final, s_final)
  where
    (m_temp, s_final) =
      if s == 60
        then (m + 1, 0)
        else (m, s)

    (h_final, m_final) =
      if m_temp == 60
        then (h + 1, 0)
        else (h, m_temp)

-- | Examples. Tested via Pace display unit tests.
--
-- - h
-- - m
-- - s
-- - 2h
-- - 1h2m
displayBuilderShort ::
  (Toℝ a) =>
  Duration a ->
  TextBuilderLinear
displayBuilderShort dur = case toHrMinSec dur of
  (1, 0, 0) -> "h"
  (0, 1, 0) -> "m"
  (0, 0, 1) -> "s"
  (h, 0, 0) -> displayBuilder h <> "h"
  (0, m, 0) -> displayBuilder m <> "m"
  (0, 0, s) -> displayBuilder s <> "s"
  _ -> displayBuilder dur
