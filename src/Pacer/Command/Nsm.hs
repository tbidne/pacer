module Pacer.Command.Nsm
  ( handle,
  )
where

import Pacer.Command.Derive qualified as Derive
import Pacer.Command.Derive.Params
  ( DeriveQuantity (DeriveDistance, DeriveDuration, DerivePace),
  )
import Pacer.Command.Nsm.Output qualified as Output
import Pacer.Command.Nsm.Params (NsmParamsFinal)
import Pacer.Command.VDot.Calc qualified as Calc
import Pacer.Data.Distance (DistanceUnit)
import Pacer.Data.Distance qualified as Dist
import Pacer.Data.Duration (DurationPD)
import Pacer.Data.Pace qualified as Pace
import Pacer.Data.Speed (SomeSpeedPD)
import Pacer.Data.Speed qualified as Speed
import Pacer.Prelude

-- | Handles vdot command.
handle ::
  forall es.
  ( HasCallStack,
    Terminal :> es
  ) =>
  NsmParamsFinal ->
  Eff es Unit
handle params = putTextLn $ Output.displayNsm params dunit vdot
  where
    (speed, duration, dunit) = mkNsmParams params
    vdot = Calc.calcVdot speed duration

mkNsmParams :: NsmParamsFinal -> Tuple3 SomeSpeedPD DurationPD DistanceUnit
mkNsmParams params = case params ^. #quantity of
  DeriveDistance dur rate -> case rate of
    Left pace ->
      ( Speed.fromSomePace pace,
        dur,
        mkDistUnit $ Dist.distanceUnitOf pace
      )
    Right speed -> (speed, dur, Dist.distanceUnitOf speed)
  DerivePace dur dist ->
    ( Derive.deriveSomeSpeed dist dur,
      dur,
      mkDistUnit $ Dist.distanceUnitOf dist
    )
  DeriveDuration rate dist -> case rate of
    E31 pace ->
      ( Speed.fromSomePace pace,
        Derive.deriveSomeDuration dist pace,
        mkDistUnit $ Dist.distanceUnitOf dist
      )
    E32 dur ->
      let unit = Dist.distanceUnitOf dist
          pace = case toSing unit of
            SomeSing @_ @e s ->
              withSingI s $ Dist.hideDistance $ Pace.fromDuration @e dur
       in ( Speed.fromSomePace pace,
            Derive.deriveSomeDuration dist pace,
            mkDistUnit $ Dist.distanceUnitOf dist
          )
    E33 speed ->
      ( speed,
        Derive.deriveSomeDuration dist (Speed.toSomePace speed),
        mkDistUnit $ Dist.distanceUnitOf dist
      )
  where
    mkDistUnit d = fromMaybe d (params ^. #unit)
