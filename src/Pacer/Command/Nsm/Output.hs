{-# LANGUAGE TemplateHaskell #-}

module Pacer.Command.Nsm.Output
  ( displayNsm,
  )
where

import Data.List qualified as L
import Data.Text qualified as T
import Pacer.Command.Derive qualified as Derive
import Pacer.Command.Nsm.Params (NsmParamsFinal)
import Pacer.Command.Utils qualified as Utils
import Pacer.Command.VDot.Calc (VDot)
import Pacer.Command.VDot.Calc qualified as Calc
import Pacer.Command.VDot.Output qualified as VDot.Output
import Pacer.Command.VDot.Params (Color (Green), ColorFn (MkColorFn))
import Pacer.Data.Distance
  ( Distance (MkDistance),
    DistanceUnit,
    SomeDistance (MkSomeDistance),
  )
import Pacer.Data.Distance qualified as Dist
import Pacer.Data.Distance.Units (SDistanceUnit (SKilometer))
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration (Duration)
import Pacer.Data.Stream qualified as Stream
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
mkPaces (MkColorFn colorFn) dunit vdot =
  T.intercalate
    "\n"
    [ header,
      headerLine,
      T.intercalate "\n" body
    ]
  where
    unitLabel = VDot.Output.mkUnitLabel dunit

    header =
      colorFn
        Green
        ( mconcat
            [ VDot.Output.rpadN 9 "Paces",
              " | ",
              unitLabel
            ]
        )
    hyphenLen = 12 + maxPaceCol
    headerLine = colorFn Green (T.replicate hyphenLen "-")

    body = L.reverse $ foldPaces [] $ \acc color label paceU ->
      colorFn
        color
        ( mconcat
            [ VDot.Output.rpadN 9 label,
              " | ",
              display paceU
            ]
        )
        : acc

    maxPaceCol = max maxPaceLen (T.length unitLabel)

    maxPaceLen = foldPaces 0 $ \(!maxPace) _ _ paceU ->
      let curr = T.length (display paceU)
       in max curr maxPace

    -- NOTE: [Hardcoded Nsm Factors]
    --
    -- These values chosen by reverse-engineering online calculators
    -- e.g. lactrace.com
    colorFactors =
      Stream.zipL
        VDot.Output.colorStream
        [("Easy", 0.59), ("Threshold", 0.88)]

    foldPaces :: forall r. r -> (r -> Color -> Text -> Duration -> r) -> r
    foldPaces init f = Utils.foldlFlip' init colorFactors $ \acc (color, (label, k)) ->
      let pace = Calc.calcVDotPace vdot k
          paceU = case toSing dunit of
            SomeSing @_ @e s ->
              withSingI s
                $ DistU.convertDistance e pace
                ^. #unPace
                % #duration
       in f acc color label paceU

-- | Produces table rows for interval paces.
mkIntervals :: ColorFn -> DistanceUnit -> VDot -> Text
mkIntervals (MkColorFn colorFn) dunit vdot =
  T.intercalate
    "\n"
    [ header,
      headerLine,
      T.intercalate "\n" body
    ]
  where
    unitLabel = VDot.Output.mkUnitLabel dunit

    header =
      colorFn
        Green
        ( mconcat
            [ VDot.Output.rpadN 9 "Intervals",
              " | ",
              unitLabel
            ]
        )

    hyphenLen = 12 + maxIntervalCol
    headerLine = colorFn Green (T.replicate hyphenLen "-")

    body = L.reverse $ foldIntervals [] $ \acc color label paceL paceR ->
      colorFn
        color
        ( mconcat
            [ VDot.Output.rpadN 9 label,
              " | ",
              display paceL,
              " - ",
              display paceR
            ]
        )
        : acc

    maxIntervalCol = max maxIntervalLen (T.length unitLabel)

    maxIntervalLen = foldIntervals 0 $ \(!maxPace) _ _ paceL paceR ->
      let curr = T.length (display paceL <> " - " <> display paceR)
       in max curr maxPace

    colorDists = Stream.zipL VDot.Output.colorStream intervalDists

    foldIntervals :: forall r. r -> (r -> Color -> Text -> Duration -> Duration -> r) -> r
    foldIntervals init f = Utils.foldlFlip' init colorDists $ \acc (color, (label, dist)) ->
      let equivDur = Calc.calcVDotDist vdot dist
          pace = Derive.deriveSomePace dist equivDur

          (paceL, paceR) = case toSing dunit of
            SomeSing @_ @e s ->
              withSingI s
                $ let l = DistU.convertDistance e pace ^. #unPace % #duration
                      r = l .* paceHighFactor
                   in (l, r)
       in f acc color label paceL paceR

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

intervalDists :: List (Tuple2 Text SomeDistance)
intervalDists =
  [ ("Long", MkSomeDistance SKilometer (MkDistance $$(mkPositiveTH 30))),
    ("Medium", MkSomeDistance SKilometer Dist.halfMarathon),
    ("Short", MkSomeDistance SKilometer (MkDistance $$(mkPositiveTH 15)))
  ]
