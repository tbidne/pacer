module Pacer.Command.Cs
  ( handle,
  )
where

import Pacer.Command.Cs.Calc qualified as Calc
import Pacer.Command.Cs.Output qualified as Output
import Pacer.Command.Cs.Params (CsParamsFinal)
import Pacer.Data.Distance.Units (DistanceUnit (Kilometer))
import Pacer.Prelude

-- | Handles cs command.
handle ::
  forall es.
  ( HasCallStack,
    Terminal :> es
  ) =>
  CsParamsFinal ->
  Eff es Unit
handle params = putTextLn $ Output.displayCs params dunit cs
  where
    cs = Calc.calcCs (params ^. #duration)

    dunit = fromMaybe Kilometer (params ^. #unit)
