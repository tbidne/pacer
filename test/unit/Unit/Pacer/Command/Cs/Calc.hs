module Unit.Pacer.Command.Cs.Calc
  ( -- * Tests
    tests,
  )
where

import Hedgehog.Gen qualified as G
import Hedgehog.Range qualified as R
import Pacer.Command.Cs.Calc (CriticalSpeed (MkCriticalSpeed))
import Pacer.Command.Cs.Calc qualified as Calc
import Pacer.Command.Cs.Params
  ( CsMode (CsModeMedian, CsModeSafe),
    CsPercentile (CsPercentile80, CsPercentile90, CsPercentile95),
  )
import Pacer.Data.Duration (Duration (MkDuration))
import Unit.Prelude

tests :: TestTree
tests =
  testGroup
    "Pacer.Cs.Calc"
    [ testCs,
      testCsMode,
      testCsPercentile
    ]

-- Verifies that we can calculate critical speed w/o errors (non-positives)
-- and that basic order is respected.
testCs :: TestTree
testCs = testProp desc "testCs" $ do
  time <- forAll genTime
  mode <- forAll G.enumBounded
  percentile <- forAll G.enumBounded

  let cs@(MkCriticalSpeed cs') = Calc.calcCs time
      csMinus = Calc.calcCsMinus mode cs
      csPlus = Calc.calcCsPlus mode cs
      lt1 = Calc.calcLt1 cs
      easy = Calc.calcEasy percentile cs lt1

  annotateShow cs'
  annotateShow csMinus
  annotateShow csPlus
  annotateShow lt1
  annotateShow easy

  -- NOTE: These invariants may not hold at outliers! For instance, a 5km
  -- of 52:40 and --mode safe calculates cs- 14:01/km and LT1 as 13:54/km.
  -- We have several options:
  --
  -- 1. Cap the range at a "reasonable" time in the tests.
  -- 2. Remove the cs- / lt1 invariant.
  -- 3. Warn/error at outliers.
  --
  -- We choose 1 for now, and add a disclaimer to the README.
  diff csPlus (>=) cs'
  diff cs' (>=) csMinus
  diff csMinus (>=) lt1
  diff lt1 (>=) easy
  where
    desc = "Calculates critical speed"

testCsMode :: TestTree
testCsMode = testProp desc "testCsMode" $ do
  time <- forAll genTime

  let cs@(MkCriticalSpeed cs') = Calc.calcCs time

  annotateShow cs'

  diff (Calc.calcCsMinus CsModeMedian cs) (>=) (Calc.calcCsMinus CsModeSafe cs)
  diff (Calc.calcCsPlus CsModeMedian cs) (<=) (Calc.calcCsPlus CsModeSafe cs)
  where
    desc = "Verifies --mode properties"

testCsPercentile :: TestTree
testCsPercentile = testProp desc "testCsPercentile" $ do
  time <- forAll genTime
  percentile <- forAll G.enumBounded

  let cs@(MkCriticalSpeed cs') = Calc.calcCs time
      lt1 = Calc.calcLt1 cs
      easy = Calc.calcEasy percentile cs lt1

  annotateShow cs'
  annotateShow lt1
  annotateShow easy

  diff (Calc.calcEasy CsPercentile80 cs lt1) (>=) (Calc.calcEasy CsPercentile90 cs lt1)
  diff (Calc.calcEasy CsPercentile90 cs lt1) (>=) (Calc.calcEasy CsPercentile95 cs lt1)
  where
    desc = "Verifies --percentile properties"

genTime :: Gen Duration
genTime = MkDuration . unsafePositive . fromIntegral <$> genSeconds
  where
    genSeconds = G.integral @_ @Int (R.exponentialFrom low low high)

    -- 12 min
    low = 720

    -- 30 min
    high = 1800
