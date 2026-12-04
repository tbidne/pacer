{-# LANGUAGE AllowAmbiguousTypes #-}

module Unit.Pacer.Data.Duration
  ( -- * Tests
    tests,

    -- * Generators
    genDuration,
    genDurationPosText,
  )
where

import Data.List (take)
import Data.Text qualified as T
import Hedgehog qualified as H
import Hedgehog.Gen qualified as G
import Hedgehog.Range qualified as R
import Pacer.Class.Parser qualified as Parser
import Pacer.Data.Duration (Duration (MkDuration))
import Pacer.Data.Duration qualified as Duration
import Unit.Prelude
import Unit.TestUtils qualified as Utils

tests :: TestTree
tests =
  testGroup
    "Pacer.Data.Duration"
    [ parseTests,
      equalityTests,
      displayTests,
      conversionTests
    ]

parseTests :: TestTree
parseTests =
  testGroup
    "Parsing"
    [ testParseDurationCases,
      testParseDurationFailureCases
    ]

testParseDurationCases :: TestTree
testParseDurationCases = testCase "Parses Duration" $ do
  for_ strs $ \s -> do
    Ok (mkDurationD 12_600) @=? Parser.parse s

  for_ zstrs $ \s -> do
    assertErr "PDouble zero" $ Parser.parse @(Duration Double) s
  where
    -- All the same time value
    strs =
      [ "12600",
        "12600s",
        "210m",
        "208m120s",
        "3h30m",
        "3h30m0s",
        "2h15m4500s",
        "3:30:00",
        "03:30:00"
      ]

    zstrs =
      [ "0h",
        "0h0m",
        "0h0m0s",
        "0m",
        "0m0s",
        "0s",
        "0",
        "00",
        "00:00",
        "00:00:00"
      ]

testParseDurationFailureCases :: TestTree
testParseDurationFailureCases = testCase "Parse failures" $ do
  for_ vals $ \(d, t) ->
    assertErr d $ Parser.parse @(Duration Double) t
  where
    vals =
      [ ("Empty", ""),
        ("Text 'word'", "word"),
        ("Wrong order", "2s3m")
      ]

equalityTests :: TestTree
equalityTests =
  testGroup
    "Equality"
    [ testEquivClass,
      testEqualityCases
    ]

testEquivClass :: TestTree
testEquivClass = testProp desc "testEquivClass" $ do
  -- 1.1 Needed so that below subtraction does not cause an error.
  t <- forAll (genDurationGtN 1.1)

  let tgt = t .+. MkDuration (fromℚ 1.1)
      tgte = t .+. MkDuration (fromℚ 0.9)
      tlt = unsafeSub 1.1 t
      tlte = unsafeSub 0.9 t

  t === tlte
  t === tgte
  t /== tgt
  t /== tlt
  where
    desc = "Tests equality equivalence class"

    unsafeSub n =
      Duration.liftDuration (\x -> unsafePositive $ (x ^. #unPositive) - n)

testEqualityCases :: TestTree
testEqualityCases = testCase "Tests expected equality cases" $ do
  mkDurationD 10_000 @=? mkDurationD 10_000.9
  mkDurationD 10_000 @/=? mkDurationD 10_001.1
  mkDurationD 10_000 @=? mkDurationD 9_999.1
  mkDurationD 10_000 @/=? mkDurationD 9_998.9

displayTests :: TestTree
displayTests =
  testGroup
    "Display"
    [ testDisplayCases,
      testDisplay
    ]

testDisplayCases :: TestTree
testDisplayCases = testCase "Displays expected" $ do
  "0:07" @=? display (mkDurationD 7)
  "0:32" @=? display (mkDurationD 32)
  "1:04" @=? display (mkDurationD 64)
  "1:09" @=? display (mkDurationD 69)
  "1:28:45" @=? display (mkDurationD 5_325)

testDisplay :: TestTree
testDisplay = testProp desc "testDisplay" $ do
  dRaw <- forAll genDurationNum
  let d = MkDuration dRaw
      dInt = round @_ @Int $ dRaw ^. #unPositive

  let t = display d
      tLen = T.length t

  annotate $ unpackText t

  -- Use dInt over d for comparisons due to epsilon check.
  if
    -- 0:30
    | dInt < 600 -> 4 === tLen
    -- 12:02
    | dInt < 3600 -> 5 === tLen
    -- 1:4:02
    | otherwise -> H.diff 6 (<=) tLen
  where
    desc = "Display properties"

conversionTests :: TestTree
conversionTests =
  testGroup
    "Conversions"
    [ testHrMinSecNormalized,
      testHrMinSecCasesTxt,
      testHrMinSecCasesData
    ]

testHrMinSecNormalized :: TestTree
testHrMinSecNormalized = testProp desc "testHrMinSecNormalized" $ do
  d <- forAll genDuration

  let (_, m, s) = Duration.toHrMinSec d

  hdiff m (<) 60
  hdiff s (<) 60
  where
    desc = "testHrMinSec is normalized"

testHrMinSecCasesTxt :: TestTree
testHrMinSecCasesTxt = testProp1 desc name $ do
  for_ vals $ \(e, v) -> do
    go (e, v)
  where
    name = "testHrMinSecCasesTxt"
    desc = "testHrMinSec text examples"

    vals :: List (Tuple2 (Tuple3 Word32 Word32 Word32) Text)
    vals =
      [ ((5, 1, 0), "5h1m"),
        ((1000, 0, 0), "1000h")
      ]

    go ::
      Tuple2 (Tuple3 Word32 Word32 Word32) Text ->
      PropertyT IO Unit
    go (e, txt) = do
      d <- parseOrDieM @(Duration Double) txt

      annotateShow d

      let r = Duration.toHrMinSec d

      e === r

testHrMinSecCasesData :: TestTree
testHrMinSecCasesData = testProp1 desc name $ do
  for_ vals go
  where
    name = "testHrMinSecCases"
    desc = "testHrMinSec data examples"

    vals :: List (Tuple2 (Tuple3 Word32 Word32 Word32) (Duration Double))
    vals =
      [ ((6, 0, 0), MkDuration $ unsafePositive 21599.5)
      ]

    go ::
      Tuple2 (Tuple3 Word32 Word32 Word32) (Duration Double) ->
      PropertyT IO Unit
    go (e, sd) = do
      annotateShow sd

      let r = Duration.toHrMinSec sd

      e === r

genDuration :: Gen (Duration Double)
genDuration = MkDuration <$> genDurationNum

genDurationNum :: Gen PDouble
genDurationNum = Utils.genDoublePos

genDurationGtN :: Double -> Gen (Duration Double)
genDurationGtN x = MkDuration . (.+. unsafePositive x) <$> Utils.genDoublePos

genDurationPosText :: Gen Text
genDurationPosText = do
  G.choice [genDurationTimeString, genDurationClockText]

genDurationClockText :: Gen Text
genDurationClockText = do
  nz <- genBlockNE
  units <- G.list (R.linear 1 2) genBlock
  unitsNz <- G.shuffle (nz : units)

  pure $ T.intercalate ":" unitsNz
  where
    genBlock = showt <$> G.integral @_ @Int (R.linear 0 99)
    genBlockNE = showt <$> G.integral @_ @Int (R.linear 1 99)

-- Generates a time string like "1d2h3m4s", where we have between 1 and 4
-- units.
genDurationTimeString :: Gen Text
genDurationTimeString = do
  toTake <- G.integral (R.linear 0 3)
  (nonZero, maybeZeroes) <- genAllUnitsShuffledPos
  let someUnits = snd <$> sortOn fst (nonZero : take toTake maybeZeroes)

  pure $ mconcat someUnits

-- Because unit order matters, we need to pair time strings w/ an index for
-- sorting after shuffling.
type TimeUnitIndexed = Tuple2 Word8 Text

genAllUnitsShuffledPos :: Gen (Tuple2 TimeUnitIndexed (List TimeUnitIndexed))
genAllUnitsShuffledPos = do
  n1 <- Utils.genTextℕ
  n2 <- Utils.genTextℕ
  n3 <- Utils.genTextℕ
  p <- Utils.genTextℕ1

  (y : xs) <- G.shuffle $ zip [0 ..] ["d", "h", "m", "s"]

  pure (second (p <>) y, zipWith (\t -> second (t <>)) [n1, n2, n3] xs)
