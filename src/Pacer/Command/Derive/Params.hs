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
import Pacer.Data.Distance (DistanceUnit, SomeDistancePD)
import Pacer.Data.Duration (DurationPD)
import Pacer.Data.Pace (SomePacePD)
import Pacer.Data.Rate (RateType)
import Pacer.Data.Speed (SomeSpeedPD)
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
data DeriveQuantity
  = -- | Derives distance from duration and pace.
    DeriveDistance DurationPD (Either SomePacePD SomeSpeedPD)
  | -- | Derives duration from pace and distance.
    DeriveDuration (Either3 SomePacePD DurationPD SomeSpeedPD) SomeDistancePD
  | -- | Derives pace from duration and distance.
    DerivePace DurationPD SomeDistancePD

type family DeriveQuantityF p where
  DeriveQuantityF ConfigPhaseArgs = DistanceDurationPaceSpeedArgs
  DeriveQuantityF ConfigPhaseFinal = DeriveQuantity

-- | Derive params.
type DeriveParams :: ConfigPhase -> Type
data DeriveParams p = MkDeriveParams
  { -- | Quantity to derive.
    quantity :: DeriveQuantityF p,
    -- | Possible output rate.
    rate :: Maybe RateType,
    -- | Possible output unit.
    unit :: Maybe DistanceUnit
  }

makeFieldLabelsNoPrefix ''DeriveParams

type DeriveParamsArgs = DeriveParams ConfigPhaseArgs

type DeriveParamsFinal = DeriveParams ConfigPhaseFinal

deriving stock instance
  (Eq (DeriveQuantityF p)) => Eq (DeriveParams p)

deriving stock instance
  (Show (DeriveQuantityF p)) => Show (DeriveParams p)

-- | Evolve derive params' phase.
evolvePhase ::
  ( HasCallStack,
    MonadThrow m
  ) =>
  DeriveParamsArgs ->
  m DeriveParamsFinal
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
