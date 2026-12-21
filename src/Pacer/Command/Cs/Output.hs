module Pacer.Command.Cs.Output
  ( displayCs,
  )
where

import Pacer.Command.Cs.Calc (CriticalSpeed (MkCriticalSpeed))
import Pacer.Command.Cs.Calc qualified as Calc
import Pacer.Command.Cs.Params (CsParamsFinal)
import Pacer.Command.Utils qualified as Utils
import Pacer.Command.VDot.Output qualified as VDot.Output
import Pacer.Data.Distance (DistanceUnit (Meter))
import Pacer.Data.Distance qualified as DistU
import Pacer.Data.Distance.Units qualified as Dist
import Pacer.Data.Pace (SomePacePD)
import Pacer.Data.Speed (SpeedPD)
import Pacer.Data.Speed qualified as Speed
import Pacer.Prelude

displayCs :: CsParamsFinal -> DistanceUnit -> CriticalSpeed -> Text
displayCs params dunit cs@(MkCriticalSpeed cs') =
  Utils.formatTable2 (params ^. #color) rows
  where
    rows =
      ("Paces", VDot.Output.mkUnitLabel dunit)
        :| paceRows

    paceRows =
      [ ("CS+", display $ toPace csPlus),
        ("CS", display $ toPace cs'),
        ("CS-", display $ toPace csMinus),
        ("LT1", display $ toPace lt1),
        ("Easy", display $ toPace easy)
      ]

    csPlus = Calc.calcCsPlus mode cs
    csMinus = Calc.calcCsMinus mode cs
    lt1 = Calc.calcLt1 cs
    easy = Calc.calcEasy percentile cs lt1

    mode = params ^. #mode
    percentile = params ^. #percentile

    toPace :: SpeedPD Meter -> SomePacePD
    toPace speed =
      case toSing dunit of
        SomeSing @_ @e s ->
          withSingI s
            $ DistU.hideDistance
            $ Dist.convertDistance e
            $ Speed.toPace speed
