{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Convert parameters.
module Pacer.Command.Convert.Params
  ( ConvertParams (..),
    ConvertParamsArgs,
    ConvertParamsFinal,

    -- * Functions
    evolvePhase,

    -- * Type families
    ConvertParamsF,
  )
where

import Pacer.Configuration.Phase
  ( ConfigPhase (ConfigPhaseArgs, ConfigPhaseFinal),
  )
import Pacer.Configuration.Utils (DistancePaceArgs)
import Pacer.Data.Distance (DistanceUnit, SomeDistancePD)
import Pacer.Data.Pace (SomePacePD)
import Pacer.Data.Rate (RateType)
import Pacer.Data.Speed (SomeSpeedPD)
import Pacer.Exception
  ( CommandConvertE
      ( CommandConvertArgs0,
        CommandConvertArgs2,
        CommandConvertArgs3
      ),
  )
import Pacer.Prelude

type family ConvertParamsF p where
  ConvertParamsF ConfigPhaseArgs = DistancePaceArgs
  ConvertParamsF ConfigPhaseFinal = Either3 SomeDistancePD SomePacePD SomeSpeedPD

-- | Convert params.
type ConvertParams :: ConfigPhase -> Type
data ConvertParams p = MkConvertParams
  { -- | Quantity to convert.
    quantity :: ConvertParamsF p,
    -- | Possible output rate.
    rate :: Maybe RateType,
    -- | Optional output unit.
    unit :: Maybe DistanceUnit
  }

makeFieldLabelsNoPrefix ''ConvertParams

type ConvertParamsArgs = ConvertParams ConfigPhaseArgs

type ConvertParamsFinal = ConvertParams ConfigPhaseFinal

deriving stock instance (Eq (ConvertParamsF p)) => Eq (ConvertParams p)

deriving stock instance (Show (ConvertParamsF p)) => Show (ConvertParams p)

-- | Evolve convert params' phase.
evolvePhase ::
  ( HasCallStack,
    MonadThrow m
  ) =>
  ConvertParamsArgs ->
  m ConvertParamsFinal
evolvePhase args =
  case ( dpArgs ^. #mSomeDistance,
         dpArgs ^. #mSomePace,
         dpArgs ^. #mSomeSpeed
       ) of
    (Just _, Just _, Just _) -> throwM CommandConvertArgs3
    (Just _, Just _, Nothing) -> throwM CommandConvertArgs2
    (Just _, Nothing, Just _) -> throwM CommandConvertArgs2
    (Nothing, Just _, Just _) -> throwM CommandConvertArgs2
    (Nothing, Nothing, Nothing) -> throwM CommandConvertArgs0
    (Just a, Nothing, Nothing) -> pure $ MkConvertParams (E31 a) (args ^. #rate) (args ^. #unit)
    (Nothing, Just b, Nothing) -> pure $ MkConvertParams (E32 b) (args ^. #rate) (args ^. #unit)
    (Nothing, Nothing, Just c) -> pure $ MkConvertParams (E33 c) (args ^. #rate) (args ^. #unit)
  where
    dpArgs = args ^. #quantity
