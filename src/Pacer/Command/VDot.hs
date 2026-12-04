module Pacer.Command.VDot
  ( handle,
  )
where

import Pacer.Command.Derive qualified as Derive
import Pacer.Command.Derive.Params
  ( DeriveQuantity (DeriveDistance, DeriveDuration, DerivePace),
  )
import Pacer.Command.Utils qualified as Utils
import Pacer.Command.VDot.Calc qualified as Calc
import Pacer.Command.VDot.Output qualified as Output
import Pacer.Command.VDot.Params
  ( VDotOutput (VDotOutputDist, VDotOutputFull, VDotOutputSimple),
    VDotParamsFinal,
  )
import Pacer.Data.Distance qualified as Dist
import Pacer.Data.Duration (Duration)
import Pacer.Data.Pace qualified as Pace
import Pacer.Data.Speed (SomeSpeed)
import Pacer.Data.Speed qualified as Speed
import Pacer.Prelude

-- | Handles vdot command.
handle ::
  forall es a.
  ( Field a,
    Fromℚ a,
    HasCallStack,
    Ord a,
    Show a,
    Terminal :> es,
    Toℚ a
  ) =>
  VDotParamsFinal a ->
  Eff es Unit
handle params = case params ^. #output of
  VDotOutputDist dist -> Utils.putDisplayLn $ Calc.calcVDotDist vdot dist
  VDotOutputFull -> putTextLn $ Output.displayVDotFull params vdot
  VDotOutputSimple -> putTextLn $ Output.displayVDotSimple params vdot
  where
    (speed, duration) = mkVDotParams params
    vdot = Calc.calcVdot speed duration

mkVDotParams ::
  ( Fromℤ a,
    Ord a,
    Semifield a,
    Show a
  ) =>
  VDotParamsFinal a ->
  Tuple2 (SomeSpeed a) (Duration a)
mkVDotParams params = case params ^. #quantity of
  DeriveDistance dur rate -> case rate of
    Left pace -> (Speed.fromSomePace pace, dur)
    Right speed -> (speed, dur)
  DerivePace dur dist -> (Derive.deriveSomeSpeed dist dur, dur)
  DeriveDuration rate dist -> case rate of
    E31 pace ->
      ( Speed.fromSomePace pace,
        Derive.deriveSomeDuration dist pace
      )
    E32 dur ->
      let unit = Dist.distanceUnitOf dist
          pace = case toSing unit of
            SomeSing @_ @e s ->
              withSingI s $ Dist.hideDistance $ Pace.fromDuration @e dur
       in ( Speed.fromSomePace pace,
            Derive.deriveSomeDuration dist pace
          )
    E33 speed ->
      ( speed,
        Derive.deriveSomeDuration dist (Speed.toSomePace speed)
      )
