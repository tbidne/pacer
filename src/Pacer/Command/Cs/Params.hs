{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Pacer.Command.Cs.Params
  ( -- * Types
    CsParams (..),
    CsMode (..),
    CsPercentile (..),
    CsParamsArgs,
    CsParamsFinal,

    -- * Functions
    evolvePhase,
  )
where

import Pacer.Command.Utils (mkColorFn)
import Pacer.Command.VDot.Params (ColorF)
import Pacer.Configuration.Phase
  ( ConfigPhase (ConfigPhaseArgs, ConfigPhaseFinal),
    ConfigPhaseF,
  )
import Pacer.Data.Distance (DistanceUnit)
import Pacer.Data.Duration (DurationPD)
import Pacer.Prelude

data CsMode
  = CsModeMedian
  | CsModeSafe
  deriving stock (Bounded, Enum, Eq, Show)

data CsPercentile
  = CsPercentile80
  | CsPercentile90
  | CsPercentile95
  deriving stock (Bounded, Enum, Eq, Show)

-- | VDot parameters.
type CsParams :: ConfigPhase -> Type
data CsParams p = MkCsParams
  { color :: ColorF p,
    duration :: DurationPD,
    mode :: ConfigPhaseF p CsMode,
    percentile :: ConfigPhaseF p CsPercentile,
    unit :: Maybe DistanceUnit
  }

makeFieldLabelsNoPrefix ''CsParams

type CsParamsArgs = CsParams ConfigPhaseArgs

type CsParamsFinal = CsParams ConfigPhaseFinal

deriving stock instance
  ( Eq (ColorF p),
    Eq (ConfigPhaseF p CsMode),
    Eq (ConfigPhaseF p CsPercentile)
  ) =>
  Eq (CsParams p)

deriving stock instance
  ( Show (ColorF p),
    Show (ConfigPhaseF p CsMode),
    Show (ConfigPhaseF p CsPercentile)
  ) =>
  Show (CsParams p)

-- | Evolve cv params' phase.
evolvePhase ::
  (MonadThrow m) =>
  CsParamsArgs ->
  m CsParamsFinal
evolvePhase args =
  pure
    $ MkCsParams
      { color = mkColorFn $ fromMaybe True $ args ^. #color,
        duration = args ^. #duration,
        mode = fromMaybe CsModeMedian $ args ^. #mode,
        percentile = fromMaybe CsPercentile80 $ args ^. #percentile,
        unit = args ^. #unit
      }
