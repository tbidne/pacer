{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Pacer.Command.VDot.Params
  ( -- * Types
    VDotParams (..),
    VDotParamsArgs,
    VDotParamsFinal,
    DeriveQuantity (..),
    VDotOutput (..),

    -- * Functions
    evolvePhase,

    -- * Type families
    VDotQuantitiesF,
  )
where

import Pacer.Command.Derive.Params
  ( DeriveQuantity (DeriveDistance, DeriveDuration, DerivePace),
  )
import Pacer.Configuration.Phase
  ( ConfigPhase (ConfigPhaseArgs, ConfigPhaseFinal),
    ConfigPhaseF,
  )
import Pacer.Configuration.Utils (DistanceDurationPaceSpeedArgs)
import Pacer.Data.Distance (SomeDistance)
import Pacer.Exception
  ( CommandVDotE
      ( CommandVDotArgs0,
        CommandVDotArgs1,
        CommandVDotArgs3,
        CommandVDotArgs4,
        CommandVDotNoPaceUnit,
        CommandVDotPaceAndSpeed
      ),
  )
import Pacer.Prelude

type VDotQuantitiesF :: ConfigPhase -> Type -> Type
type family VDotQuantitiesF p a where
  VDotQuantitiesF ConfigPhaseArgs a = DistanceDurationPaceSpeedArgs a
  VDotQuantitiesF ConfigPhaseFinal a = DeriveQuantity a

data VDotOutput a
  = VDotOutputDist (SomeDistance a)
  | VDotOutputFull
  | VDotOutputSimple
  deriving stock (Eq, Show)

-- | VDot parameters.
type VDotParams :: ConfigPhase -> Type -> Type
data VDotParams p a = MkVDotParams
  { color :: ConfigPhaseF p Bool,
    output :: ConfigPhaseF p (VDotOutput a),
    quantity :: VDotQuantitiesF p a
  }

makeFieldLabelsNoPrefix ''VDotParams

type VDotParamsArgs = VDotParams ConfigPhaseArgs

type VDotParamsFinal = VDotParams ConfigPhaseFinal

deriving stock instance
  ( Eq (ConfigPhaseF p Bool),
    Eq (ConfigPhaseF p (VDotOutput a)),
    Eq (VDotQuantitiesF p a)
  ) =>
  Eq (VDotParams p a)

deriving stock instance
  ( Show (ConfigPhaseF p Bool),
    Show (ConfigPhaseF p (VDotOutput a)),
    Show (VDotQuantitiesF p a)
  ) =>
  Show (VDotParams p a)

-- | Evolve scale params' phase.
evolvePhase ::
  ( HasCallStack,
    MonadThrow m
  ) =>
  VDotParamsArgs a ->
  m (VDotParamsFinal a)
evolvePhase args =
  case ( ddpArgs ^. #mDuration,
         ddpArgs ^. #mPaceOptUnits,
         ddpArgs ^. #mSomeDistance,
         ddpArgs ^. #mSomeSpeed
       ) of
    (Just _, Just _, Just _, Just _) -> throwM CommandVDotArgs4
    (Just _, Just _, Just _, Nothing) -> throwM CommandVDotArgs3
    (Just _, Just _, Nothing, Just _) -> throwM CommandVDotArgs3
    (Just dur, Just paceOpt, Nothing, Nothing) -> case paceOpt of
      Left pace -> pure $ mkVDotParams $ DeriveDistance dur (Left pace)
      Right _ -> throwM CommandVDotNoPaceUnit
    (Just _, Nothing, Just _, Just _) -> throwM CommandVDotArgs3
    (Just dur, Nothing, Just dist, Nothing) ->
      pure $ mkVDotParams $ DerivePace dur dist
    (Just dur, Nothing, Nothing, Just speed) ->
      pure $ mkVDotParams $ DeriveDistance dur (Right speed)
    (Just _, Nothing, Nothing, Nothing) -> throwM CommandVDotArgs1
    (Nothing, Just _, Just _, Just _) -> throwM CommandVDotArgs3
    (Nothing, Just paceOpt, Just dist, Nothing) ->
      case paceOpt of
        Left pace -> pure $ mkVDotParams $ DeriveDuration (E31 pace) dist
        Right dur -> pure $ mkVDotParams $ DeriveDuration (E32 dur) dist
    (Nothing, Just _, Nothing, Just _) -> throwM CommandVDotPaceAndSpeed
    (Nothing, Just _, Nothing, Nothing) -> throwM CommandVDotArgs1
    (Nothing, Nothing, Just dist, Just speed) ->
      pure $ mkVDotParams $ DeriveDuration (E33 speed) dist
    (Nothing, Nothing, Just _, Nothing) -> throwM CommandVDotArgs1
    (Nothing, Nothing, Nothing, Just _) -> throwM CommandVDotArgs1
    (Nothing, Nothing, Nothing, Nothing) -> throwM CommandVDotArgs0
  where
    ddpArgs = args ^. #quantity

    (color, output) = case (args ^. #color, args ^. #output) of
      -- Only default color on for VDotOutputFull.
      (Nothing, Just o) -> case o of
        VDotOutputDist d -> (False, VDotOutputDist d)
        VDotOutputFull -> (True, VDotOutputFull)
        VDotOutputSimple -> (False, VDotOutputSimple)
      (c, o) -> (fromMaybe True c, fromMaybe VDotOutputFull o)

    mkVDotParams quantity =
      MkVDotParams
        { color,
          output,
          quantity
        }
