{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Derive parameters.
module Pacer.Command.Derive.Params
  ( -- * Types
    DeriveParams (..),
    DeriveParamsArgs,
    DeriveParamsFinal,
    DeriveQuantity (..),

    -- * Functions
    evolvePhase,

    -- * Type families
    DeriveQuantityF,
  )
where

import Pacer.Configuration.Phase
  ( ConfigPhase (ConfigPhaseArgs, ConfigPhaseFinal),
  )
import Pacer.Configuration.Utils (DistanceDurationPaceSpeedArgs)
import Pacer.Data.Distance (DistanceUnit, SomeDistance)
import Pacer.Data.Duration (Duration)
import Pacer.Data.Pace (SomePace)
import Pacer.Data.Rate (RateType)
import Pacer.Data.Speed (SomeSpeed)
import Pacer.Exception
  ( CommandDeriveE
      ( CommandDeriveArgs0,
        CommandDeriveArgs1,
        CommandDeriveArgs3,
        CommandDeriveArgs4,
        CommandDeriveNoPaceUnit,
        CommandDerivePaceAndSpeed
      ),
  )
import Pacer.Prelude

-- | Quantity to derive.
data DeriveQuantity a
  = -- | Derives distance from duration and pace.
    DeriveDistance (Duration a) (Either (SomePace a) (SomeSpeed a))
  | -- | Derives duration from pace and distance.
    DeriveDuration (Either3 (SomePace a) (Duration a) (SomeSpeed a)) (SomeDistance a)
  | -- | Derives pace from duration and distance.
    DerivePace (Duration a) (SomeDistance a)

type family DeriveQuantityF p a where
  DeriveQuantityF ConfigPhaseArgs a = DistanceDurationPaceSpeedArgs a
  DeriveQuantityF ConfigPhaseFinal a = DeriveQuantity a

-- | Derive params.
type DeriveParams :: ConfigPhase -> Type -> Type
data DeriveParams p a = MkDeriveParams
  { -- | Quantity to derive.
    quantity :: DeriveQuantityF p a,
    -- | Possible output rate.
    rate :: Maybe RateType,
    -- | Possible output unit.
    unit :: Maybe DistanceUnit
  }

makeFieldLabelsNoPrefix ''DeriveParams

type DeriveParamsArgs a = DeriveParams ConfigPhaseArgs a

type DeriveParamsFinal a = DeriveParams ConfigPhaseFinal a

deriving stock instance
  (Eq a, Eq (DeriveQuantityF p a)) => Eq (DeriveParams p a)

deriving stock instance
  (Show a, Show (DeriveQuantityF p a)) => Show (DeriveParams p a)

-- | Evolve derive params' phase.
evolvePhase ::
  ( HasCallStack,
    MonadThrow m
  ) =>
  DeriveParamsArgs a ->
  m (DeriveParamsFinal a)
evolvePhase args =
  case ( ddpArgs ^. #mDuration,
         ddpArgs ^. #mPaceOptUnits,
         ddpArgs ^. #mSomeDistance,
         ddpArgs ^. #mSomeSpeed
       ) of
    (Just _, Just _, Just _, Just _) -> throwM CommandDeriveArgs4
    (Just _, Just _, Just _, Nothing) -> throwM CommandDeriveArgs3
    (Just _, Just _, Nothing, Just _) -> throwM CommandDeriveArgs3
    (Just _, Nothing, Just _, Just _) -> throwM CommandDeriveArgs3
    (Nothing, Just _, Just _, Just _) -> throwM CommandDeriveArgs3
    (Nothing, Nothing, Nothing, Nothing) -> throwM CommandDeriveArgs0
    -- Duration x Pace -> Distance
    (Just a, Just b, Nothing, Nothing) -> case b of
      Left pace -> pure $ MkDeriveParams (DeriveDistance a (Left pace)) rate unit
      Right _ -> throwM CommandDeriveNoPaceUnit
    -- Duration x Speed -> Distance
    (Just a, Nothing, Nothing, Just speed) ->
      pure $ MkDeriveParams (DeriveDistance a (Right speed)) rate unit
    -- PaceOptUnits x Distance -> Duration
    (Nothing, Just b, Just c, Nothing) -> case b of
      Left pace -> pure $ MkDeriveParams (DeriveDuration (E31 pace) c) rate unit
      Right dur -> pure $ MkDeriveParams (DeriveDuration (E32 dur) c) rate unit
    -- Speed x Distance -> Duration
    (Nothing, Nothing, Just c, Just speed) ->
      pure $ MkDeriveParams (DeriveDuration (E33 speed) c) rate unit
    -- Duration x Distance -> Pace
    (Just a, Nothing, Just c, Nothing) ->
      pure $ MkDeriveParams (DerivePace a c) rate unit
    -- Pace and Speed not allowed.
    (Nothing, Just _, Nothing, Just _) -> throwM CommandDerivePaceAndSpeed
    (Just _, Nothing, Nothing, Nothing) -> throwM CommandDeriveArgs1
    (Nothing, Just _, Nothing, Nothing) -> throwM CommandDeriveArgs1
    (Nothing, Nothing, Just _, Nothing) -> throwM CommandDeriveArgs1
    (Nothing, Nothing, Nothing, Just _) -> throwM CommandDeriveArgs1
  where
    ddpArgs = args ^. #quantity
    unit = args ^. #unit
    rate = args ^. #rate
