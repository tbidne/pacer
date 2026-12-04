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

    -- NOTE: We have an alignment problem. Right now there are 3 columns
    -- that technically have dynamic length: Time, /km, and /mi.
    --
    --   - Time is for all and intents fixed at 7, because the longest
    --     distance, marathon, is basically 7 digits for everyone e.g.
    --     4:23:23.
    --
    --     Requiring 10+ hours for the marathon corresponds to a 67min 5km,
    --     probably not worth considering.
    --
    --   - /mi does not matter since it is the right-most column, hence
    --     variable length fields do not affect anything.
    --
    -- That leaves /km. Paces are generally 4 digits e.g. 4:56. To get more,
    -- e.g. a marathon pace of 10+ min, requires a vdot of 18.2, about a
    -- 46 min 5k. This is certainly realistic, but it is still very niche.
    --
    -- The only way to address this would be to do a first pass on the data
    -- to collect the largest pace, then iterate again, using this info
    -- to correctly pad the column. This does not seem worth it for such
    -- an uncommon situation.
    --
    -- A better idea would be to only run this extra logic when the vdot is
    -- low enough, since that means we do not have to do the extra loop in
    -- normal situations. But this is still very low priority.

    header1 =
      colorFn
        green
        ( mconcat
            [ rpadN 14 "Distance",
              rpadN 10 "| Time",
              rpadN 7 "| /km",
              "| /mi"
            ]
        )

    header2 = colorFn green (T.replicate 37 "-")

    body =
      T.intercalate "\n" $ zip dists colorStream <&> \(dist, color) ->
        let equivDur = Calc.calcVDotDist vdot dist
            pace = Derive.deriveSomePace dist equivDur
            paceKm = DistU.convertDistance Kilometer pace ^. #unPace % #duration
            paceMi = DistU.convertDistance Mile pace ^. #unPace % #duration

            label = mkLabel dist
         in colorFn color
              $ mconcat
                [ label,
                  " | ",
                  rpadN 7 $ display equivDur,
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
