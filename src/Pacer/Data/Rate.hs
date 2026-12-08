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
type Rate :: RateType -> DistanceUnit -> Type
data Rate r d = MkRate
  { distance :: Distance d,
    duration :: Duration
  }
  deriving stock (Eq, Generic)
  deriving anyclass (NFData)

makeFieldLabelsNoPrefix ''Rate

-------------------------------------------------------------------------------
--                                Base Classes                               --
-------------------------------------------------------------------------------

instance (SingI d, SingI r) => Show (Rate r d) where
  showsPrec :: forall r2 e. (SingI r2, SingI e) => Int -> Rate r2 e -> String -> String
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
  forall r d.
  (SingI r) =>
  (PDouble -> PDouble) ->
  Rate r d ->
  Rate r d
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

retag :: forall r1 d. forall r2 -> Rate r1 d -> Rate r2 d
retag _ = retag_

retag_ :: forall r1 r2 d. Rate r1 d -> Rate r2 d
retag_ rate = MkRate {distance, duration}
  where
    distance = rate ^. #distance
    duration = rate ^. #duration
