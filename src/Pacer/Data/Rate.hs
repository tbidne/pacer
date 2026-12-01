{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Pacer.Data.Rate
  ( -- * Rate
    Rate (..),
    RateType (..),
    SRateType (..),

    -- ** Functions
    applyNumerator,
  )
where

import Pacer.Data.Distance (Distance, DistanceUnit)
import Pacer.Data.Duration (Duration)
import Pacer.Data.Duration qualified as Dur
import Pacer.Prelude

-------------------------------------------------------------------------------
--                                  Rate Type                                --
-------------------------------------------------------------------------------

data RateType
  = RatePace
  deriving stock (Bounded, Enum, Eq, Generic, Show)
  deriving anyclass (NFData)

instance Display RateType where
  displayBuilder = \case
    RatePace -> "pace"

-------------------------------------------------------------------------------
--                                 Singleton                                 --
-------------------------------------------------------------------------------

-- | Singleton for 'RateType'.
data SRateType (r :: RateType) where
  SRatePace :: SRateType RatePace

deriving stock instance Show (SRateType d)

instance NFData (SRateType d) where
  rnf SRatePace = ()

type instance Sing = SRateType

instance SingI RatePace where
  sing = SRatePace

instance SingKind RateType where
  type Demote RateType = RateType

  fromSing SRatePace = RatePace

  toSing RatePace = SomeSing SRatePace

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
  (Positive a -> Positive a) ->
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

    rateDist = rate ^. #distance
    rateDur = rate ^. #duration
