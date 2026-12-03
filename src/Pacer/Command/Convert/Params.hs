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
import Pacer.Data.Distance (DistanceUnit, SomeDistance)
import Pacer.Data.Pace (SomePace)
import Pacer.Data.Rate (RateType)
import Pacer.Data.Speed (SomeSpeed)
import Pacer.Exception
  ( CommandConvertE
      ( CommandConvertArgs0,
        CommandConvertArgs2,
        CommandConvertArgs3
      ),
  )
import Pacer.Prelude

type family ConvertParamsF p a where
  ConvertParamsF ConfigPhaseArgs a = DistancePaceArgs a
  ConvertParamsF ConfigPhaseFinal a = Either3 (SomeDistance a) (SomePace a) (SomeSpeed a)

-- | Convert params.
type ConvertParams :: ConfigPhase -> Type -> Type
data ConvertParams p a = MkConvertParams
  { -- | Quantity to convert.
    quantity :: ConvertParamsF p a,
    -- | Possible output rate.
    rate :: Maybe RateType,
    -- | Optional output unit.
    unit :: Maybe DistanceUnit
  }

makeFieldLabelsNoPrefix ''ConvertParams

type ConvertParamsArgs a = ConvertParams ConfigPhaseArgs a

type ConvertParamsFinal a = ConvertParams ConfigPhaseFinal a

deriving stock instance (Eq (ConvertParamsF p a)) => Eq (ConvertParams p a)

deriving stock instance (Show (ConvertParamsF p a)) => Show (ConvertParams p a)

-- | Evolve convert params' phase.
evolvePhase ::
  ( HasCallStack,
    MonadThrow m
  ) =>
  ConvertParamsArgs a ->
  m (ConvertParamsFinal a)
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
