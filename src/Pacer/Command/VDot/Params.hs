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
    ColorF,
    VDotQuantitiesF,

    -- * Misc
    km5,
  )
where

import Pacer.Command.Derive.Params
  ( DeriveQuantity (DeriveDistance, DeriveDuration, DerivePace),
  )
import Pacer.Command.Utils (ColorFn, mkColorFn)
import Pacer.Configuration.Phase
  ( ConfigPhase (ConfigPhaseArgs, ConfigPhaseFinal),
    ConfigPhaseF,
  )
import Pacer.Configuration.Utils (DistanceDurationPaceSpeedArgs)
import Pacer.Data.Distance
  ( Distance (MkDistance),
    SomeDistance (MkSomeDistance),
    SomeDistancePD,
  )
import Pacer.Data.Distance.Units (DistanceUnit, SDistanceUnit (SKilometer))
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

type ColorF :: ConfigPhase -> Type
type family ColorF p where
  ColorF ConfigPhaseArgs = Maybe Bool
  ColorF ConfigPhaseFinal = ColorFn

type VDotQuantitiesF :: ConfigPhase -> Type
type family VDotQuantitiesF p where
  VDotQuantitiesF ConfigPhaseArgs = DistanceDurationPaceSpeedArgs
  VDotQuantitiesF ConfigPhaseFinal = DeriveQuantity

data VDotOutput
  = VDotOutputDist SomeDistancePD
  | VDotOutputFull
  | VDotOutputSimple
  deriving stock (Eq, Show)

-- | VDot parameters.
type VDotParams :: ConfigPhase -> Type
data VDotParams p = MkVDotParams
  { color :: ColorF p,
    output :: ConfigPhaseF p VDotOutput,
    quantity :: VDotQuantitiesF p,
    unit :: Maybe DistanceUnit
  }

makeFieldLabelsNoPrefix ''VDotParams

type VDotParamsArgs = VDotParams ConfigPhaseArgs

type VDotParamsFinal = VDotParams ConfigPhaseFinal

deriving stock instance
  ( Eq (ColorF p),
    Eq (ConfigPhaseF p VDotOutput),
    Eq (VDotQuantitiesF p)
  ) =>
  Eq (VDotParams p)

deriving stock instance
  ( Show (ColorF p),
    Show (ConfigPhaseF p VDotOutput),
    Show (VDotQuantitiesF p)
  ) =>
  Show (VDotParams p)

-- | Evolve scale params' phase.
evolvePhase ::
  ( HasCallStack,
    MonadThrow m
  ) =>
  VDotParamsArgs ->
  m VDotParamsFinal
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
    (Just dur, Nothing, Nothing, Nothing) ->
      -- If we receive only distance, default to 5km.
      pure $ mkVDotParams $ DerivePace dur km5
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

    (doColor, output) = case (args ^. #color, args ^. #output) of
      -- Only default color on for VDotOutputFull.
      (Nothing, Just o) -> case o of
        VDotOutputDist d -> (False, VDotOutputDist d)
        VDotOutputFull -> (True, VDotOutputFull)
        VDotOutputSimple -> (False, VDotOutputSimple)
      (c, o) -> (fromMaybe True c, fromMaybe VDotOutputFull o)

    mkVDotParams quantity =
      MkVDotParams
        { color = mkColorFn doColor,
          output,
          quantity,
          unit = args ^. #unit
        }

km5 :: SomeDistancePD
km5 = MkSomeDistance SKilometer $ MkDistance $$(mkPositiveTH @Double 5)
