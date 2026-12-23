{-# LANGUAGE TemplateHaskell #-}

module Pacer.Command.VDot.Output
  ( -- * Primary
    displayVDotFull,
    displayVDotSimple,

    -- * Misc
    dispSettings,
    displayRange,
    displayVDotLabeled,
    mkUnitLabel,
  )
where

import Data.Text qualified as T
import Pacer.Command.Derive qualified as Derive
import Pacer.Command.Utils (Color (Red), ColorFn)
import Pacer.Command.Utils qualified as Utils
import Pacer.Command.VDot.Calc (VDot)
import Pacer.Command.VDot.Calc qualified as Calc
import Pacer.Command.VDot.Params
  ( VDotParamsFinal,
  )
import Pacer.Data.Distance
  ( DisplayCustom (MkDisplayCustom, dropOne, dropZeroes, roundMeters, spaceUnit),
    Distance (MkDistance),
    DistanceUnit (Foot, Kilometer, Meter, Mile),
    SomeDistance (MkSomeDistance),
    SomeDistancePD,
  )
import Pacer.Data.Distance qualified as Dist
import Pacer.Data.Distance.Units (SDistanceUnit (SKilometer, SMeter, SMile))
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Prelude

-- | Returns a textual representation of vdot and equivalent performances.
displayVDotFull :: VDotParamsFinal -> DistanceUnit -> VDot -> Text
displayVDotFull params dunit vdot =
  T.intercalate
    "\n"
    [ vdotTxt,
      "",
      tableTxt,
      "",
      pacesTxt
    ]
  where
    vdotTxt = displayVDotLabeled (params ^. #color) vdot
    tableTxt = displayVDotRaceTable params dunit vdot
    pacesTxt = displayVDotPaceTable params dunit vdot

-- | Returns a textual representation of vdot.
displayVDotSimple :: ColorFn -> VDot -> Text
displayVDotSimple colorFn = (colorFn ^. #unColorFn) Red . display

displayVDotRaceTable :: VDotParamsFinal -> DistanceUnit -> VDot -> Text
displayVDotRaceTable params dunit vdot =
  Utils.formatTable3
    (params ^. #color)
    rows
  where
    rows =
      ("Distance", "Time", mkUnitLabel dunit)
        :| distRows

    distRows :: List (Tuple3 Text Text Text)
    distRows =
      dists <&> \dist ->
        let equivDur = Calc.calcVDotDist vdot dist
            pace = Derive.deriveSomePace dist equivDur
            paceU = case toSing dunit of
              SomeSing @_ @e s ->
                withSingI s
                  $ view (#unPace % #duration)
                  . DistU.convertDistance e
                  $ pace

            label = mkLabel dist
         in (label, display equivDur, display paceU)

    mkLabel dist = case dist of
      MkSomeDistance @e sz d ->
        withSingI sz
          $ if
            | dist == Dist.hideDistance (Dist.marathon @e) -> "Marathon     "
            | dist == Dist.hideDistance (Dist.halfMarathon @e) -> "Half Marathon"
            | otherwise ->
                runBuilder
                  . Dist.displayBuilderCustom dispSettings
                  $ d

displayVDotLabeled :: ColorFn -> VDot -> Text
displayVDotLabeled colorFn =
  (colorFn ^. #unColorFn) Red
    . ("V.O2: " <>)
    . display

displayVDotPaceTable :: VDotParamsFinal -> DistanceUnit -> VDot -> Text
displayVDotPaceTable params dunit vdot =
  Utils.formatTable2
    (params ^. #color)
    rows
  where
    rows =
      ("Paces", mkUnitLabel dunit)
        :| vdotRows

    vdotPaces :: List VDotPace
    vdotPaces = [minBound .. maxBound]

    vdotRows :: List (Tuple2 Text Text)
    vdotRows =
      vdotPaces <&> \pace ->
        let (low, high) = vdotPaceToRange pace
            lowPace = Calc.calcVDotPace vdot low
            highPace = Calc.calcVDotPace vdot high

            (lowU, highU) =
              case toSing dunit of
                SomeSing @_ @e s ->
                  withSingI s
                    $ let l = DistU.convertDistance e highPace
                          r = DistU.convertDistance e lowPace
                       in ( l ^. #unPace % #duration,
                            r ^. #unPace % #duration
                          )
         in (display pace, displayRange lowU highU)

dists :: List SomeDistancePD
dists =
  [ MkSomeDistance SKilometer Dist.marathon,
    MkSomeDistance SKilometer Dist.halfMarathon,
    MkSomeDistance SKilometer (MkDistance $$(mkPositiveTH 15)),
    MkSomeDistance SKilometer (MkDistance $$(mkPositiveTH 10)),
    MkSomeDistance SKilometer (MkDistance $$(mkPositiveTH 5)),
    MkSomeDistance SMile (MkDistance $$(mkPositiveTH 2)),
    MkSomeDistance SKilometer (MkDistance $$(mkPositiveTH 3)),
    MkSomeDistance SMile (MkDistance $$(mkPositiveTH 1)),
    MkSomeDistance SMeter (MkDistance $$(mkPositiveTH 1_500)),
    MkSomeDistance SMeter (MkDistance $$(mkPositiveTH 1_000)),
    MkSomeDistance SMeter (MkDistance $$(mkPositiveTH 800))
  ]

dispSettings :: DisplayCustom
dispSettings =
  MkDisplayCustom
    { dropOne = False,
      dropZeroes = True,
      roundMeters = True,
      spaceUnit = True
    }

-- | Jack Daniels' paces.
data VDotPace
  = VDotPaceE
  | VDotPaceM
  | VDotPaceT
  | VDotPaceI
  | VDotPaceR
  deriving stock (Bounded, Eq, Enum, Ord, Show)

instance Display VDotPace where
  displayBuilder = \case
    VDotPaceE -> "E"
    VDotPaceM -> "M"
    VDotPaceT -> "T"
    VDotPaceI -> "I"
    VDotPaceR -> "R"

-- Factors obtained from https://vdoto2.com/calculator, clicking on the
-- pace descriptions after submitting an entry.
vdotPaceToRange :: VDotPace -> Tuple2 Double Double
vdotPaceToRange VDotPaceE = (0.59, 0.74)
vdotPaceToRange VDotPaceM = (0.75, 0.84)
vdotPaceToRange VDotPaceT = (0.83, 0.88)
vdotPaceToRange VDotPaceI = (0.97, 1.00)
vdotPaceToRange VDotPaceR = (1.01, 1.05)

-- This should match paceDistance.
--
-- TODO: Would be nice for Foot to be an error.
mkUnitLabel :: DistanceUnit -> Text
mkUnitLabel = \case
  Foot -> "/ft"
  Meter -> "/400m"
  Kilometer -> "/km"
  Mile -> "/mi"

displayRange :: (Display a, Display b) => a -> b -> Text
displayRange l u = display l <> " - " <> display u
