{-# LANGUAGE TemplateHaskell #-}

module Pacer.Command.Nsm.Output
  ( displayNsm,
  )
where

import Data.Text qualified as T
import Pacer.Command.Derive qualified as Derive
import Pacer.Command.Nsm.Params (NsmParamsFinal)
import Pacer.Command.Utils (ColorFn)
import Pacer.Command.Utils qualified as Utils
import Pacer.Command.VDot.Calc (VDot)
import Pacer.Command.VDot.Calc qualified as Calc
import Pacer.Command.VDot.Output qualified as VDot.Output
import Pacer.Data.Distance
  ( Distance (MkDistance),
    DistanceUnit,
    SomeDistance (MkSomeDistance),
    SomeDistancePD,
  )
import Pacer.Data.Distance qualified as Dist
import Pacer.Data.Distance.Units (SDistanceUnit (SKilometer))
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Prelude

-- | Returns a textual representation of vdot and nsm paces.
displayNsm :: NsmParamsFinal -> DistanceUnit -> VDot -> Text
displayNsm params dunit vdot =
  T.intercalate
    "\n"
    [ vdotTxt,
      "",
      pacesTxt,
      "",
      intervalTxt
    ]
  where
    vdotTxt = VDot.Output.displayVDotLabeled (params ^. #color) vdot

    pacesTxt = mkPaces colorFn dunit vdot

    intervalTxt = mkIntervals colorFn dunit vdot

    colorFn = params ^. #color

-- | Produces table rows for easy and threshold paces.
mkPaces :: ColorFn -> DistanceUnit -> VDot -> Text
mkPaces colorFn dunit vdot = Utils.formatTable2 colorFn rows
  where
    rows =
      ("Paces", VDot.Output.mkUnitLabel dunit)
        :| paceRows

    -- NOTE: [Hardcoded Nsm Factors]
    --
    -- These values chosen by reverse-engineering online calculators
    -- e.g. lactrace.com
    paces = [("Easy", 0.59), ("Threshold", 0.88)]

    paceRows :: List (Tuple2 Text Text)
    paceRows =
      paces <&> \(label, k) ->
        let pace = Calc.calcVDotPace vdot k
            paceU = case toSing dunit of
              SomeSing @_ @e s ->
                withSingI s
                  $ DistU.convertDistance e pace
                  ^. #unPace
                  % #duration
         in (label, display paceU)

-- | Produces table rows for interval paces.
mkIntervals :: ColorFn -> DistanceUnit -> VDot -> Text
mkIntervals colorFn dunit vdot = Utils.formatTable2 colorFn rows
  where
    rows =
      ("Intervals", VDot.Output.mkUnitLabel dunit)
        :| intervalRows

    intervalRows :: List (Tuple2 Text Text)
    intervalRows =
      intervalDists <&> \(label, dist) ->
        let equivDur = Calc.calcVDotDist vdot dist
            pace = Derive.deriveSomePace dist equivDur

            (paceL, paceR) = case toSing dunit of
              SomeSing @_ @e s ->
                withSingI s
                  $ let l = DistU.convertDistance e pace ^. #unPace % #duration
                        r = l .* paceHighFactor
                     in (l, r)
         in (label, VDot.Output.displayRange paceL paceR)

-- Choosing 15k/half/30k paces and multiplying by this factor ends us
-- producing very close paces to online calculators. Alternatively,
-- defining our short/med/long pace ranges as:
--
--   short: 0.90 - 0.87
--   med:   0.88 - 0.85
--   long:  0.86 - 0.83
--
-- And using Calc.calcVDotPace also worked fairly well.
--
-- See NOTE: [Hardcoded Nsm Factors].
paceHighFactor :: PDouble
paceHighFactor = $$(mkPositiveTH 1.03)

intervalDists :: List (Tuple2 Text SomeDistancePD)
intervalDists =
  [ ("Long", MkSomeDistance SKilometer (MkDistance $$(mkPositiveTH 30))),
    ("Medium", MkSomeDistance SKilometer Dist.halfMarathon),
    ("Short", MkSomeDistance SKilometer (MkDistance $$(mkPositiveTH 15)))
  ]
