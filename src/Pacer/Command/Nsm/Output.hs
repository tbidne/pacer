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
import Pacer.Data.Stream (Stream ((:>)))
import Pacer.Data.Stream qualified as Stream
import Pacer.Prelude

-- | Returns a textual representation of vdot and nsm paces.
displayNsm :: NsmParamsFinal -> DistanceUnit -> VDot -> Text
displayNsm params dunit vdot =
  T.intercalate
    "\n"
    [ vdotTxt,
      "",
      header,
      pacesTxt,
      intervalTxt
    ]
  where
    vdotTxt = VDot.Output.displayVDotLabeled (params ^. #color) vdot

    header = header1 <> "\n" <> header2

    (colorStream, pacesTxt) = mkPaces colorFn dunit vdot

    (maxIntervalLen, intervalTxt) = mkIntervals colorFn dunit vdot colorStream

    header1 =
      runColor
        Green
        ( mconcat
            [ VDot.Output.rpadN 16 "Paces",
              " | ",
              VDot.Output.mkUnitLabel dunit
            ]
        )

    hyphenLen = 19 + maxIntervalLen
    header2 = runColor Green (T.replicate hyphenLen "-")

    colorFn@(MkColorFn runColor) = params ^. #color

-- | Produces table rows for easy and threshold paces.
mkPaces :: ColorFn -> DistanceUnit -> VDot -> Tuple2 (Stream Color) Text
mkPaces (MkColorFn colorFn) dunit vdot = (colors, T.intercalate "\n" body)
  where
    (c1 :> c2 :> colors) = VDot.Output.colorStream

    -- NOTE: [Hardcoded Nsm Factors]
    --
    -- These values chosen by reverse-engineering online calculators
    -- e.g. lactrace.com
    body =
      [ mkPace c1 "Easy" 0.59,
        mkPace c2 "Threshold" 0.88
      ]

    mkPace color label k =
      let pace = Calc.calcVDotPace vdot k
          paceU = case toSing dunit of
            SomeSing @_ @e s ->
              withSingI s
                $ DistU.convertDistance e pace
                ^. #unPace
                % #duration
       in colorFn color
            $ mconcat
              [ VDot.Output.rpadN 16 label,
                " | ",
                display paceU
              ]

-- | Produces table rows for interval paces.
mkIntervals :: ColorFn -> DistanceUnit -> VDot -> Stream Color -> Tuple2 Int Text
mkIntervals (MkColorFn colorFn) dunit vdot colorStream =
  ( maxIntervalLen,
    T.intercalate "\n" body
  )
  where
    body = L.reverse $ foldIntervals [] $ \acc color label paceL paceR ->
      colorFn
        color
        ( mconcat
            [ VDot.Output.rpadN 16 label,
              " | ",
              display paceL,
              " - ",
              display paceR
            ]
        )
        : acc

    maxIntervalLen = foldIntervals 0 $ \(!maxPace) _ _ paceL paceR ->
      let curr = T.length (display paceL <> " - " <> display paceR)
       in max curr maxPace

    colorDists = Stream.zipL colorStream intervalDists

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
  [ ("Long intervals", MkSomeDistance SKilometer (MkDistance $$(mkPositiveTH 30))),
    ("Medium intervals", MkSomeDistance SKilometer Dist.halfMarathon),
    ("Short intervals", MkSomeDistance SKilometer (MkDistance $$(mkPositiveTH 15)))
  ]
