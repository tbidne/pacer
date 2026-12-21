{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Scale parameters.
module Pacer.Command.Scale.Params
  ( -- * Types
    ScaleParams (..),
    ScaleParamsArgs,
    ScaleParamsFinal,
    ScaleQuantity (..),

    -- * Functions
    evolvePhase,

    -- * Type families
    ScaleQuantityF,
  )
where

import Pacer.Configuration.Phase (ConfigPhase (ConfigPhaseArgs, ConfigPhaseFinal))
import Pacer.Configuration.Utils (DistanceDurationPaceSpeedArgs, PaceOptUnits)
import Pacer.Data.Distance (DistanceUnit, SomeDistancePD)
import Pacer.Data.Duration (DurationPD)
import Pacer.Data.Rate (RateType)
import Pacer.Data.Speed (SomeSpeedPD)
import Pacer.Exception
  ( CommandScaleE
      ( CommandScaleArgs0,
        CommandScaleArgs2,
        CommandScaleArgs3,
        CommandScaleArgs4
      ),
  )
import Pacer.Prelude

-- | Quantity to scale.
data ScaleQuantity
  = ScaleDistance SomeDistancePD
  | ScaleDuration DurationPD
  | ScalePace PaceOptUnits
  | ScaleSpeed SomeSpeedPD

type family ScaleQuantityF p where
  ScaleQuantityF ConfigPhaseArgs = DistanceDurationPaceSpeedArgs
  ScaleQuantityF ConfigPhaseFinal = ScaleQuantity

-- | Scale parameters.
type ScaleParams :: ConfigPhase -> Type
data ScaleParams p = MkScaleParams
  { -- | Scale factor.
    factor :: Maybe PDouble,
    -- | Quantity to scale.
    quantity :: ScaleQuantityF p,
    -- | Possible output rate.
    rate :: Maybe RateType,
    -- | Possible output unit.
    unit :: Maybe DistanceUnit
  }

makeFieldLabelsNoPrefix ''ScaleParams

type ScaleParamsArgs = ScaleParams ConfigPhaseArgs

type ScaleParamsFinal = ScaleParams ConfigPhaseFinal

deriving stock instance (Eq (ScaleQuantityF p)) => Eq (ScaleParams p)

deriving stock instance (Show (ScaleQuantityF p)) => Show (ScaleParams p)

-- | Evolve scale params' phase.
evolvePhase ::
  ( HasCallStack,
    MonadThrow m
  ) =>
  ScaleParamsArgs ->
  m ScaleParamsFinal
evolvePhase args =
  case ( ddpArgs ^. #mSomeDistance,
         ddpArgs ^. #mDuration,
         ddpArgs ^. #mPaceOptUnits,
         ddpArgs ^. #mSomeSpeed
       ) of
    (Just _, Just _, Just _, Just _) -> throwM CommandScaleArgs4
    (Just _, Just _, Just _, Nothing) -> throwM CommandScaleArgs3
    (Just _, Just _, Nothing, Just _) -> throwM CommandScaleArgs3
    (Just _, Nothing, Just _, Just _) -> throwM CommandScaleArgs3
    (Nothing, Just _, Just _, Just _) -> throwM CommandScaleArgs3
    (Nothing, Nothing, Nothing, Nothing) -> throwM CommandScaleArgs0
    (Just a, Nothing, Nothing, Nothing) ->
      pure $ MkScaleParams factor (ScaleDistance a) rate unit
    (Nothing, Just b, Nothing, Nothing) ->
      pure $ MkScaleParams factor (ScaleDuration b) rate unit
    (Nothing, Nothing, Just c, Nothing) ->
      pure $ MkScaleParams factor (ScalePace c) rate unit
    (Nothing, Nothing, Nothing, Just d) ->
      pure $ MkScaleParams factor (ScaleSpeed d) rate unit
    _ -> throwM CommandScaleArgs2
  where
    ddpArgs = args ^. #quantity
    factor = args ^. #factor
    rate = args ^. #rate
    unit = args ^. #unit
