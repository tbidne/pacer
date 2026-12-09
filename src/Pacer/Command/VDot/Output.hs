{-# LANGUAGE TemplateHaskell #-}

module Pacer.Command.VDot.Output
  ( -- * Primary
    displayVDotFull,
    displayVDotSimple,

    -- * Misc
    colorStream,
    dispSettings,
    displayVDotLabeled,
    mkUnitLabel,
    rpadN,
  )
where

import Data.List qualified as L
import Data.Text qualified as T
import Pacer.Command.Derive qualified as Derive
import Pacer.Command.Utils qualified as Utils
import Pacer.Command.VDot.Calc (VDot)
import Pacer.Command.VDot.Calc qualified as Calc
import Pacer.Command.VDot.Params
  ( Color (Blue, Green, Magenta, Red),
    ColorFn (MkColorFn),
    VDotParamsFinal,
  )
import Pacer.Data.Distance
  ( DisplayCustom (MkDisplayCustom, dropOne, dropZeroes, roundMeters, spaceUnit),
    Distance (MkDistance),
    DistanceUnit (Kilometer, Meter, Mile),
    SomeDistance (MkSomeDistance),
  )
import Pacer.Data.Distance qualified as Dist
import Pacer.Data.Distance.Units (SDistanceUnit (SKilometer, SMeter, SMile))
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration (Duration)
import Pacer.Data.Stream (Stream ((:>)))
import Pacer.Data.Stream qualified as Stream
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
  T.intercalate
    "\n"
    [ header1,
      header2,
      body
    ]
  where
    unitLabel = mkUnitLabel dunit

    header1 =
      colorFn'
        Green
        ( mconcat
            [ rpadN 14 "Distance",
              rpadN (maxTimeCol + 2) "| Time",
              " | ",
              unitLabel
            ]
        )

    hyphenLen = 19 + maxTimeCol + maxPaceCol
    header2 = colorFn' Green (T.replicate hyphenLen "-")

    body =
      T.intercalate "\n" $ L.reverse $ foldDists [] $ \lines color label equivDur pace ->
        colorFn'
          color
          ( mconcat
              [ label,
                " | ",
                rpadN maxTimeCol $ display equivDur,
                " | ",
                display pace
              ]
          )
          : lines

    maxPaceCol = max maxPaceLen (T.length unitLabel)
    maxTimeCol = max maxTimeLen (T.length "Time")

    (maxTimeLen, maxPaceLen) = foldDists (0, 0) $ \(!maxTime, !maxPace) _ _ equivDur pace ->
      let currTime = T.length $ display equivDur
          currPace = T.length $ display pace
       in (max currTime maxTime, max currPace maxPace)

    distStream :: List (Tuple2 Color SomeDistance)
    distStream = Stream.zipL colorStream dists

    foldDists :: forall r. r -> (r -> Color -> Text -> Duration -> Duration -> r) -> r
    foldDists init f = Utils.foldlFlip' init distStream $ \acc (color, dist) ->
      let equivDur = Calc.calcVDotDist vdot dist
          pace = Derive.deriveSomePace dist equivDur
          paceU = case toSing dunit of
            SomeSing @_ @e s ->
              withSingI s
                $ view (#unPace % #duration)
                . DistU.convertDistance e
                $ pace

          label = mkLabel dist
       in f acc color label equivDur paceU

    mkLabel dist = case dist of
      MkSomeDistance @e sz d ->
        withSingI sz
          $ if
            | dist == Dist.hideDistance (Dist.marathon @e) -> "Marathon     "
            | dist == Dist.hideDistance (Dist.halfMarathon @e) -> "Half Marathon"
            | otherwise ->
                rpadN 13
                  . runBuilder
                  . Dist.displayBuilderCustom dispSettings
                  $ d

    MkColorFn colorFn' = params ^. #color

displayVDotLabeled :: ColorFn -> VDot -> Text
displayVDotLabeled colorFn =
  (colorFn ^. #unColorFn) Red
    . ("V.O2: " <>)
    . display

displayVDotPaceTable :: VDotParamsFinal -> DistanceUnit -> VDot -> Text
displayVDotPaceTable params dunit vdot =
  T.intercalate
    "\n"
    [ header1,
      header2,
      body
    ]
  where
    MkColorFn colorFn = params ^. #color

    header1 =
      colorFn
        Green
        ( mconcat
            [ "Paces | ",
              mkUnitLabel dunit
            ]
        )
    header2 = colorFn Green (T.replicate (maxPaceLen + 8) "-")

    body =
      T.intercalate "\n" $ L.reverse $ foldPaces [] $ \lines color pace lowU highU ->
        colorFn
          color
          ( mconcat
              [ rpadN 5 $ display pace,
                " | ",
                display lowU,
                " - ",
                display highU
              ]
          )
          : lines

    maxPaceLen = foldPaces 0 $ \(!maxPace) _ _ lowU highU ->
      let curr = T.length (display lowU <> " - " <> display highU)
       in max curr maxPace

    vdotPaces :: List (Tuple2 Color VDotPace)
    vdotPaces = Stream.zipL colorStream [minBound .. maxBound]

    foldPaces :: forall r. r -> (r -> Color -> VDotPace -> Duration -> Duration -> r) -> r
    foldPaces init f = Utils.foldlFlip' init vdotPaces $ \acc (color, pace) ->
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
       in f acc color pace lowU highU

dists :: List SomeDistance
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

rpadN :: Int -> Text -> Text
rpadN n txt =
  let diff = n - T.length txt
   in if diff > 0
        then txt <> T.replicate diff " "
        else txt

mkUnitLabel :: DistanceUnit -> Text
mkUnitLabel = \case
  Meter -> "/400m"
  Kilometer -> "/km"
  Mile -> "/mi"

colorStream :: Stream Color
colorStream = Blue :> Magenta :> colorStream
