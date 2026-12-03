module Pacer.Command.VDot.Output
  ( displayVDotFull,
    displayVDotSimple,
  )
where

import Data.Text qualified as T
import Pacer.Command.Derive qualified as Derive
import Pacer.Command.VDot.Calc (VDot)
import Pacer.Command.VDot.Calc qualified as Calc
import Pacer.Command.VDot.Params (VDotParamsFinal)
import Pacer.Data.Distance
  ( DisplayCustom (MkDisplayCustom, dropOne, dropZeroes, roundMeters, spaceUnit),
    Distance (MkDistance),
    DistanceUnit (Kilometer, Mile),
    SomeDistance (MkSomeDistance),
  )
import Pacer.Data.Distance qualified as Dist
import Pacer.Data.Distance.Units (SDistanceUnit (SKilometer, SMeter, SMile))
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Prelude

-- | Returns a textual representation of vdot and equivalent performances.
displayVDotFull :: VDotParamsFinal a -> VDot -> Text
displayVDotFull params vdot = T.intercalate "\n" [vdotTxt, header, body]
  where
    vdotTxt =
      colorFn red
        . (<> "\n")
        . ("V.O2: " <>)
        . display
        $ vdot

    header = header1 <> "\n" <> header2

    header1 =
      colorFn
        green
        ( mconcat
            [ rpadN 14 "Distance",
              rpadN 12 "| Time",
              rpadN 8 "| /km",
              "| /mi"
            ]
        )

    header2 = colorFn green (T.replicate 41 "-")

    body =
      T.intercalate "\n" $ zip dists colorStream <&> \(dist, color) ->
        let equivDur = Calc.vDotToDist vdot dist
            pace = Derive.deriveSomePace dist equivDur
            paceKm = DistU.convertDistance Kilometer pace ^. #unPace % #duration
            paceMi = DistU.convertDistance Mile pace ^. #unPace % #duration

            label = mkLabel dist
         in colorFn color
              $ mconcat
                [ label,
                  " | ",
                  rpadN 9 $ display equivDur,
                  " | ",
                  display paceKm,
                  " | ",
                  display paceMi
                ]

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

    colorFn c =
      if params ^. #color
        then \m -> c <> m <> endColor
        else id

-- | Returns a textual representation of vdot.
displayVDotSimple :: VDotParamsFinal a -> VDot -> Text
displayVDotSimple params = colorFn red . display
  where
    colorFn c =
      if params ^. #color
        then \m -> c <> m <> endColor
        else id

dists :: List (SomeDistance Double)
dists =
  [ MkSomeDistance SKilometer Dist.marathon,
    MkSomeDistance SKilometer Dist.halfMarathon,
    MkSomeDistance SKilometer (MkDistance $ unsafePositive 15),
    MkSomeDistance SKilometer (MkDistance $ unsafePositive 10),
    MkSomeDistance SKilometer (MkDistance $ unsafePositive 5),
    MkSomeDistance SMile (MkDistance $ unsafePositive 3),
    MkSomeDistance SMile (MkDistance $ unsafePositive 2),
    MkSomeDistance SMeter (MkDistance $ unsafePositive 3_200),
    MkSomeDistance SKilometer (MkDistance $ unsafePositive 3),
    MkSomeDistance SMile (MkDistance $ unsafePositive 1),
    MkSomeDistance SMeter (MkDistance $ unsafePositive 1_600),
    MkSomeDistance SMeter (MkDistance $ unsafePositive 1_500)
  ]

dispSettings :: DisplayCustom
dispSettings =
  MkDisplayCustom
    { dropOne = False,
      dropZeroes = True,
      roundMeters = True,
      spaceUnit = True
    }

rpadN :: Int -> Text -> Text
rpadN n txt =
  let diff = n - T.length txt
   in if diff > 0
        then txt <> T.replicate diff " "
        else txt

colorStream :: List Text
colorStream = blue : magenta : colorStream

blue :: Text
blue = "\ESC[34m"

green :: Text
green = "\ESC[32m"

magenta :: Text
magenta = "\ESC[35m"

red :: Text
red = "\ESC[31m"

endColor :: Text
endColor = "\ESC[0m"
