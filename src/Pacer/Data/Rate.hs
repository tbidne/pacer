{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Pacer.Data.Rate
  ( -- * Rate
    Rate (..),
    RateType (..),
    SRateType (..),
    RateD,
    RatePD,

    -- ** Functions
    applyNumerator,
    liftRate,
    retag,
    retag_,
  )
where

import Pacer.Class.Parser (Parser (parser))
import Pacer.Class.Parser qualified as P
import Pacer.Data.Distance (Distance, DistanceUnit)
import Pacer.Data.Distance qualified as Dist
import Pacer.Data.Duration (Duration)
import Pacer.Data.Duration qualified as Dur
import Pacer.Prelude

-------------------------------------------------------------------------------
--                                  Rate Type                                --
-------------------------------------------------------------------------------

data RateType
  = RatePace
  | RateSpeed
  deriving stock (Bounded, Enum, Eq, Generic, Show)
  deriving anyclass (NFData)

instance Display RateType where
  displayBuilder = \case
    RatePace -> "pace"
    RateSpeed -> "speed"

instance Parser RateType where
  parser =
    asum
      [ P.string "pace" $> RatePace,
        P.string "speed" $> RateSpeed
      ]

-------------------------------------------------------------------------------
--                                 Singleton                                 --
-------------------------------------------------------------------------------

-- | Singleton for 'RateType'.
data SRateType (r :: RateType) where
  SRatePace :: SRateType RatePace
  SRateSpeed :: SRateType RateSpeed

deriving stock instance Show (SRateType d)

instance NFData (SRateType d) where
  rnf SRatePace = ()
  rnf SRateSpeed = ()

type instance Sing = SRateType

instance SingI RatePace where
  sing = SRatePace

instance SingI RateSpeed where
  sing = SRateSpeed

instance SingKind RateType where
  type Demote RateType = RateType

  fromSing SRatePace = RatePace
  fromSing SRateSpeed = RateSpeed

  toSing RatePace = SomeSing SRatePace
  toSing RateSpeed = SomeSing SRateSpeed

-------------------------------------------------------------------------------
--                                    Rate                                   --
-------------------------------------------------------------------------------

-- | Relates distance and time.
type Rate :: RateType -> DistanceUnit -> Type -> Type
data Rate r d a = MkRate
  { distance :: Distance d a,
    duration :: Duration a
  }
  deriving stock (Eq, Generic)
  deriving anyclass (NFData)

makeFieldLabelsNoPrefix ''Rate

type RateD r d = Rate r d Double

type RatePD r d = Rate r d PDouble

-------------------------------------------------------------------------------
--                                Base Classes                               --
-------------------------------------------------------------------------------

instance (Show a, SingI d, SingI r) => Show (Rate r d a) where
  showsPrec :: forall r2 e. (SingI r2, SingI e) => Int -> Rate r2 e a -> String -> String
  showsPrec @r2 i (MkRate d t) =
    showParen
      (i >= 11)
      ( showString "MkRate {rateType = "
          . showsPrec 11 rateType
          . showString ", distance = "
          . showsPrec 11 d
          . showString ", duration = "
          . showsPrec 11 t
          . showString "}"
      )
    where
      rateType = fromSing (sing @r2)

-------------------------------------------------------------------------------
--                                    Misc                                   --
-------------------------------------------------------------------------------

applyNumerator ::
  forall r d a.
  (SingI r) =>
  (a -> a) ->
  Rate r d a ->
  Rate r d a
applyNumerator @r f rate =
  MkRate
    { distance,
      duration
    }
  where
    (distance, duration) = case fromSing (sing @r) of
      RatePace -> (rateDist, Dur.liftDuration f rateDur)
      RateSpeed -> (Dist.liftDist f rateDist, rateDur)

    rateDist = rate ^. #distance
    rateDur = rate ^. #duration

liftRate :: (a -> b) -> Rate r d a -> Rate r d b
liftRate k rate =
  MkRate
    { distance = Dist.liftDist k (rate ^. #distance),
      duration = Dur.liftDuration k (rate ^. #duration)
    }

retag :: forall r1 d a. forall r2 -> Rate r1 d a -> Rate r2 d a
retag _ = retag_

retag_ :: forall r1 r2 d a. Rate r1 d a -> Rate r2 d a
retag_ rate = MkRate {distance, duration}
  where
    distance = rate ^. #distance
    duration = rate ^. #duration
