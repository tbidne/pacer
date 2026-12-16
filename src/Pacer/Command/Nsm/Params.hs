{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Pacer.Command.Nsm.Params
  ( -- * Types
    NsmParams (..),
    NsmParamsArgs,
    NsmParamsFinal,
    DeriveQuantity (..),

    -- * Functions
    evolvePhase,

    -- * Type families
    VDotQuantitiesF,
  )
where

import Pacer.Command.Derive.Params
  ( DeriveQuantity (DeriveDistance, DeriveDuration, DerivePace),
  )
import Pacer.Command.Utils (mkColorFn)
import Pacer.Command.VDot.Params
  ( ColorF,
    VDotQuantitiesF,
    km5,
  )
import Pacer.Configuration.Phase
  ( ConfigPhase (ConfigPhaseArgs, ConfigPhaseFinal),
  )
import Pacer.Data.Distance (DistanceUnit)
import Pacer.Exception
  ( CommandNsmE
      ( CommandNsmArgs0,
        CommandNsmArgs1,
        CommandNsmArgs3,
        CommandNsmArgs4,
        CommandNsmNoPaceUnit,
        CommandNsmPaceAndSpeed
      ),
  )
import Pacer.Prelude

-- | VDot parameters.
type NsmParams :: ConfigPhase -> Type
data NsmParams p = MkNsmParams
  { color :: ColorF p,
    quantity :: VDotQuantitiesF p,
    unit :: Maybe DistanceUnit
  }

makeFieldLabelsNoPrefix ''NsmParams

type NsmParamsArgs = NsmParams ConfigPhaseArgs

type NsmParamsFinal = NsmParams ConfigPhaseFinal

deriving stock instance
  ( Eq (ColorF p),
    Eq (VDotQuantitiesF p)
  ) =>
  Eq (NsmParams p)

deriving stock instance
  ( Show (ColorF p),
    Show (VDotQuantitiesF p)
  ) =>
  Show (NsmParams p)

-- | Evolve scale params' phase.
evolvePhase ::
  ( HasCallStack,
    MonadThrow m
  ) =>
  NsmParamsArgs ->
  m NsmParamsFinal
evolvePhase args =
  case ( ddpArgs ^. #mDuration,
         ddpArgs ^. #mPaceOptUnits,
         ddpArgs ^. #mSomeDistance,
         ddpArgs ^. #mSomeSpeed
       ) of
    (Just _, Just _, Just _, Just _) -> throwM CommandNsmArgs4
    (Just _, Just _, Just _, Nothing) -> throwM CommandNsmArgs3
    (Just _, Just _, Nothing, Just _) -> throwM CommandNsmArgs3
    (Just dur, Just paceOpt, Nothing, Nothing) -> case paceOpt of
      Left pace -> pure $ mkNsmParams $ DeriveDistance dur (Left pace)
      Right _ -> throwM CommandNsmNoPaceUnit
    (Just _, Nothing, Just _, Just _) -> throwM CommandNsmArgs3
    (Just dur, Nothing, Just dist, Nothing) ->
      pure $ mkNsmParams $ DerivePace dur dist
    (Just dur, Nothing, Nothing, Just speed) ->
      pure $ mkNsmParams $ DeriveDistance dur (Right speed)
    (Just dur, Nothing, Nothing, Nothing) ->
      -- If we receive only distance, default to 5km.
      pure $ mkNsmParams $ DerivePace dur km5
    (Nothing, Just _, Just _, Just _) -> throwM CommandNsmArgs3
    (Nothing, Just paceOpt, Just dist, Nothing) ->
      case paceOpt of
        Left pace -> pure $ mkNsmParams $ DeriveDuration (E31 pace) dist
        Right dur -> pure $ mkNsmParams $ DeriveDuration (E32 dur) dist
    (Nothing, Just _, Nothing, Just _) -> throwM CommandNsmPaceAndSpeed
    (Nothing, Just _, Nothing, Nothing) -> throwM CommandNsmArgs1
    (Nothing, Nothing, Just dist, Just speed) ->
      pure $ mkNsmParams $ DeriveDuration (E33 speed) dist
    (Nothing, Nothing, Just _, Nothing) -> throwM CommandNsmArgs1
    (Nothing, Nothing, Nothing, Just _) -> throwM CommandNsmArgs1
    (Nothing, Nothing, Nothing, Nothing) -> throwM CommandNsmArgs0
  where
    ddpArgs = args ^. #quantity

    mkNsmParams quantity =
      MkNsmParams
        { color = mkColorFn $ fromMaybe True $ args ^. #color,
          quantity,
          unit = args ^. #unit
        }
