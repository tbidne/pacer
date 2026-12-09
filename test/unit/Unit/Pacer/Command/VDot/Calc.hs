module Unit.Pacer.Command.VDot.Calc
  ( -- * Tests
    tests,
  )
where

import Pacer.Class.Parser qualified as P
import Pacer.Command.Derive qualified as Derive
import Pacer.Command.VDot.Calc (VDot (MkVDot))
import Pacer.Command.VDot.Calc qualified as Calc
import Pacer.Data.Distance
  ( Distance (MkDistance),
    SomeDistance (MkSomeDistance),
  )
import Pacer.Data.Distance.Units (SDistanceUnit (SMeter))
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration (Duration)
import Pacer.Data.Speed (SomeSpeed)
import Unit.Prelude
import Unit.TestUtils qualified as TUtils

tests :: TestTree
tests =
  testGroup
    "Pacer.VDot.Calc"
    [ testVDotDist,
      testVDotDistCases,
      testVDotPaceCases
    ]

testVDotDist :: TestTree
testVDotDist = testProp desc "testVDotDist" $ do
  vdot <- forAll genVDot
  dist <- forAll genSomeDistance

  let (dur, speed, vdotDerived, vdotFinal) = deriveVDot vdot dist

  annotateShow dur
  annotateShow speed
  annotateShow vdotDerived

  -- This is more relaxed than the actual equality difference (0.01), due to
  -- rounding.
  --
  -- E.g. We could have:
  --
  --  - vdot: 20.44
  --  - vdot_derived: 20.446
  --
  -- These differ by 0.006 < 0.01, yet will round to
  --
  --  - vdot: 20.44
  --  - vdot: 20.45
  --
  -- Hence let's just make the check a bit weaker.
  diff vdot vdotEq vdotFinal
  where
    desc = "vdot ~ calcVDotDist vdot <dist>"

-- This is essentially cases of testVDotDist that failed on CI before we
-- relaxed equals.
testVDotDistCases :: TestTree
testVDotDistCases = testCase desc $ do
  for_ vals $ \(vdot, dist) -> do
    let (_, _, _, vdotFinal) = deriveVDot vdot dist
        msg =
          mconcat
            [ show vdot,
              " /= ",
              show vdotFinal
            ]

    assertBool msg (vdot `vdotEq` vdotFinal)
  where
    desc = "calcVDotDist cases"

    vals :: List (Tuple2 VDot SomeDistance)
    vals =
      [ (MkVDot 78.6, mkSd SMeter 870),
        (MkVDot 86.7, mkSd SMeter 1032),
        (MkVDot 86.2, mkSd SMeter 996.26)
      ]

testVDotPaceCases :: TestTree
testVDotPaceCases = testCase desc $ do
  "2:40 /km" @=? run 78.6 1.0
  "4:01 /km" @=? run 78.6 0.6
  "3:50 /km" @=? run 50 1.0
  "2:46 /km" @=? run 50 1.5
  where
    run v k =
      display
        . DistU.convertToKilometers
        $ Calc.calcVDotPace (MkVDot v) k

    desc = "calcVDotPace cases"

-- Should be within 1, inclusive.
vdotEq :: VDot -> VDot -> Bool
vdotEq = ɛEq 0.11

deriveVDot ::
  VDot ->
  SomeDistance ->
  Tuple4 Duration SomeSpeed VDot VDot
deriveVDot vdot dist = (dur, speed, vdotDerived, vdotFinal)
  where
    dur = Calc.calcVDotDist vdot dist
    speed = Derive.deriveSomeSpeed dist dur
    vdotDerived = Calc.calcVdot speed dur

    vdotFinal =
      MkVDot
        . errorErr
        . P.parseAll @Double
        . display
        $ vdotDerived

mkSd :: SDistanceUnit d -> Double -> SomeDistance
mkSd sz d = MkSomeDistance sz (MkDistance (unsafePositive d))

genVDot :: Gen VDot
genVDot = MkVDot <$> TUtils.genDoubleRange 20 90

-- NOTE: We intentionally keep the range quite narrow. At lower levels,
-- our bisect algorithm progressively gets worse, ultimately producing
-- nonsense.
--
-- VDot is intended for aerobic events, so it makes sense that is breaks
-- down at lesser distances. Moreover, we only use bisect in the
-- [1500, marathon] range, so we do not need to worry about other values.
genSomeDistance :: Gen SomeDistance
genSomeDistance = do
  d <- TUtils.genDoubleRange 800 (42_195 * 2)

  pure $ MkSomeDistance SMeter (MkDistance $ unsafePositive d)
