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
import Unit.Prelude
import Unit.TestUtils qualified as TUtils

tests :: TestTree
tests =
  testGroup
    "Pacer.VDot.Calc"
    [ testVDotDist
    ]

testVDotDist :: TestTree
testVDotDist = testProp desc "testVDotDist" $ do
  vdot <- forAll genVDot
  dist <- forAll genSomeDistance

  let dur = Calc.vDotToDist vdot dist
      speed = Derive.deriveSomeSpeed dist dur
      vdotDerived = Calc.calcVdot speed dur

  annotateShow dur
  annotateShow speed
  annotateShow vdotDerived

  let vdotFinal =
        MkVDot
          . errorErr
          . P.parseAll @Double
          . display
          $ vdotDerived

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
  diff vdot (ɛEq 0.1) vdotFinal
  where
    desc = "vdot ~ vDotToDist vdot <dist>"

genVDot :: Gen VDot
genVDot = MkVDot <$> TUtils.genDoubleRange 20 90

-- NOTE: We intentionally keep the range quite narrow. At lower levels,
-- our bisect algorithm progressively gets worse, ultimately producing
-- nonsense.
--
-- VDot is intended for aerobic events, so it makes sense that is breaks
-- down at lesser distances. Moreover, we only use bisect in the
-- [1500, marathon] range, so we do not need to worry about other values.
genSomeDistance :: Gen (SomeDistance Double)
genSomeDistance = do
  d <- TUtils.genDoubleRange 800 (42_195 * 2)

  pure $ MkSomeDistance SMeter (MkDistance $ unsafePositive d)
