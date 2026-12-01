module Unit.Pacer.Data.Pace
  ( -- * Tests
    tests,

    -- * Generators
    genSomePace,
  )
where

import Hedgehog.Gen qualified as G
import Pacer.Class.Parser qualified as Parser
import Pacer.Data.Distance
  ( Distance (MkDistance),
    DistanceUnit (Kilometer, Meter, Mile),
  )
import Pacer.Data.Distance.Units (SDistanceUnit (SKilometer, SMeter, SMile))
import Pacer.Data.Duration (Duration (MkDuration))
import Pacer.Data.Pace (Pace (MkPace), SomePace (MkSomePace), mkPace)
import Pacer.Data.Pace qualified as Pace
import Pacer.Data.Rate (Rate (MkRate, distance))
import Unit.Pacer.Data.Distance.Units qualified as Units
import Unit.Pacer.Data.Duration qualified as D
import Unit.Pacer.Data.Duration qualified as Duration
import Unit.Prelude

tests :: TestTree
tests =
  testGroup
    "Pacer.Data.Pace"
    [ parsingTests,
      displayTests,
      normalizeTests
    ]

parsingTests :: TestTree
parsingTests =
  testGroup
    "Parsing"
    [ testParsePaceGenText,
      testParseSomePaceGenText,
      testParsePaceCases,
      testParsePaceFailureCases
    ]

testParsePaceGenText :: TestTree
testParsePaceGenText = testProp desc "testParsePaceGenText" $ do
  t <- forAll genPaceText

  parseOrDieM_ @(Pace Meter Double) t
  parseOrDieM_ @(Pace Kilometer Double) t
  parseOrDieM_ @(Pace Mile Double) t
  where
    desc = "Parses text to Pace"

testParseSomePaceGenText :: TestTree
testParseSomePaceGenText = testProp desc "testParseSomePaceGenText" $ do
  t <- forAll genSomePaceText

  parseOrDieM_ @(SomePace Double) t
  where
    desc = "Parses text to SomePace"

testParsePaceCases :: TestTree
testParsePaceCases = testCase "Parses text to expected SomePace" $ do
  for_ [(v, u) | v <- vals, u <- units] $ \((e, t), (dunit, short, long)) -> do
    case toSing dunit of
      SomeSing @DistanceUnit @d sdist -> withSingI sdist $ do
        Ok (mkPaceD @d e) @=? Parser.parse t
        Ok (mkSomePaceD sdist e) @=? Parser.parse (t <> short)
        Ok (mkSomePaceD sdist e) @=? Parser.parse (t <> long)

  for_ [(v, u) | v <- zVals, u <- units] $ \(t, (dunit, short, long)) -> do
    case toSing dunit of
      SomeSing @DistanceUnit @d sdist -> withSingI sdist $ do
        assertErr "PDouble zero" $ Parser.parse @(Pace d Double) t
        assertErr "PDouble zero" $ Parser.parse @(SomePace Double) (t <> short)
        assertErr "PDouble zero" $ Parser.parse @(SomePace Double) (t <> long)
  where
    vals =
      [ (3_600, "1h"),
        (3_840, "1h4m"),
        (3_870, "1h4m30s"),
        (240, "4m"),
        (270, "4m30s"),
        (30, "30s"),
        (30, "30")
      ]

    units =
      [ (Meter, " /m", " /meters"),
        (Kilometer, " /km", " /kilometers"),
        (Mile, " /mi", " /miles")
      ]

    zVals =
      [ "0h",
        "0h0m",
        "0h0m00s",
        "0m",
        "0m0s",
        "0s",
        "0"
      ]

testParsePaceFailureCases :: TestTree
testParsePaceFailureCases = testCase "Parse failures" $ do
  for_ [(v, u) | v <- bothVals, u <- units] $ \((d, t), dunit) -> do
    case toSing dunit of
      SomeSing @DistanceUnit @d sdist -> withSingI sdist $ do
        assertErr d $ Parser.parseAll @(Pace d Double) t

    assertErr d $ Parser.parseAll @(SomePace Double) t

  for_ [(v, u) | v <- vals, u <- units] $ \((d, t), dunit) -> do
    case toSing dunit of
      SomeSing @DistanceUnit @d sdist -> withSingI sdist $ do
        assertErr d $ Parser.parseAll @(Pace d Double) t

  for_ someVals $ \(d, t) -> do
    assertErr d $ Parser.parseAll @(SomePace Double) t
  where
    bothVals =
      [ ("Empty", ""),
        ("Text 'word'", "word"),
        ("Bad units", "4m30s /meter"), -- singular
        ("Bad units", "4m30s /kilometer"), -- singular
        ("Bad units", "4m30s /mile"), -- singular
        ("Multiple units", "4m30s /km /mi"),
        ("Wrong order", "/km 4m30s")
      ]
    vals = [("With units", "4'30\" /km")]
    someVals = [("No units", "4'30\"")]
    units = [Meter, Kilometer, Mile]

displayTests :: TestTree
displayTests =
  testGroup
    "Display"
    [ testDisplayCases
    ]

testDisplayCases :: TestTree
testDisplayCases = testCase "Displays expected" $ do
  "3'09\" /km" @=? display (Pace.fromDuration @Kilometer @Double (MkDuration $ fromℤ 189))
  "5'20\" /km" @=? display (Pace.fromDuration @Kilometer @Double (MkDuration $ fromℤ 320))
  "5'20\" /mi" @=? display (Pace.fromDuration @Mile @Double (MkDuration $ fromℤ 320))
  "5'20\" /km" @=? display (mkSp SKilometer (Pace.fromDuration $ MkDuration $ fromℤ 320))
  "5'20\" /mi" @=? display (mkSp SMile (Pace.fromDuration $ MkDuration $ fromℤ 320))
  "1'02\" /400m" @=? display (mkSp SMeter (mkPace (MkDuration $ fromℤ 62) (MkDistance $ fromℤ 400)))
  "1'02\" /500m" @=? display (mkSp SMeter (mkPace (MkDuration $ fromℤ 62) (MkDistance $ fromℤ 500)))
  "6'40\" /2km" @=? display (mkSp SKilometer (mkPace (MkDuration $ fromℤ 400) (MkDistance $ fromℚ 2.00)))
  "6'40\" /2.5km" @=? display (mkSp SKilometer (mkPace (MkDuration $ fromℤ 400) (MkDistance $ fromℚ 2.50)))
  "6'40\" /2.05km" @=? display (mkSp SKilometer (mkPace (MkDuration $ fromℤ 400) (MkDistance $ fromℚ 2.05)))
  "6'40\" /2mi" @=? display (mkSp SMile (mkPace (MkDuration $ fromℤ 400) (MkDistance $ fromℚ 2.00)))
  "6'40\" /2.5mi" @=? display (mkSp SMile (mkPace (MkDuration $ fromℤ 400) (MkDistance $ fromℚ 2.50)))
  "6'40\" /2.05mi" @=? display (mkSp SMile (mkPace (MkDuration $ fromℤ 400) (MkDistance $ fromℚ 2.05)))

normalizeTests :: TestTree
normalizeTests =
  testGroup
    "Normalize"
    [ testNormalizeProps,
      testNormalizeCases
    ]

testNormalizeProps :: TestTree
testNormalizeProps = testProp desc "testNormalizeProps" $ do
  pace <- forAll genSomePace
  let paceNormalized = Pace.liftSomePace Pace.normalize pace

  pace === paceNormalized

  case paceNormalized of
    MkSomePace sz (MkPace (MkRate {distance = dist})) -> case sz of
      SMeter -> dist === MkDistance (fromℤ 400)
      SKilometer -> dist === MkDistance (fromℤ 1)
      SMile -> dist === MkDistance (fromℤ 1)
  where
    desc = "Normalize properties"

testNormalizeCases :: TestTree
testNormalizeCases = testCase "Normalizes expected" $ do
  "1'30\" /400m" @=? display (normalizeSp $ mkSp SMeter (mkPace (MkDuration $ fromℤ 45) (MkDistance $ fromℚ 200)))
  "5'00\" /km" @=? display (normalizeSp $ mkSp SKilometer (mkPace (MkDuration $ fromℤ 600) (MkDistance $ fromℚ 2)))
  "5'00\" /mi" @=? display (normalizeSp $ mkSp SMile (mkPace (MkDuration $ fromℤ 600) (MkDistance $ fromℚ 2)))

normalizeSp :: SomePace Double -> SomePace Double
normalizeSp = Pace.liftSomePace Pace.normalize

mkSp :: SDistanceUnit d -> Pace d Double -> SomePace Double
mkSp = MkSomePace

genPaceText :: Gen Text
genPaceText = D.genDurationPosText

genSomePaceText :: Gen Text
genSomePaceText = do
  p <- genPaceText

  u <- G.element ["m", "meters", "km", "kilometers", "mi", "miles"]

  pure
    $ mconcat
      [ p,
        " /",
        u
      ]

genSomePace :: Gen (SomePace Double)
genSomePace = do
  u <- Units.genDistanceUnit
  seconds <- Duration.genDuration

  case u of
    Meter -> pure $ MkSomePace SMeter (Pace.fromDuration seconds)
    Kilometer -> pure $ MkSomePace SKilometer (Pace.fromDuration seconds)
    Mile -> pure $ MkSomePace SMile (Pace.fromDuration seconds)
