module Unit.Pacer.Data.Pace
  ( -- * Tests
    tests,

    -- * Generators
    genSomePace,

    -- * Misc
    mkSp,
  )
where

import Hedgehog.Gen qualified as G
import Pacer.Class.Parser qualified as Parser
import Pacer.Data.Distance
  ( DistanceUnit (Kilometer, Meter, Mile),
  )
import Pacer.Data.Distance.Units (SDistanceUnit (SFoot, SKilometer, SMeter, SMile))
import Pacer.Data.Pace (Pace (MkPace))
import Pacer.Data.Pace qualified as Pace
import Pacer.Data.Rate (Rate (MkRate, distance, duration))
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

  parseOrDieM_ @(PacePD Meter) t
  parseOrDieM_ @(PacePD Kilometer) t
  parseOrDieM_ @(PacePD Mile) t
  where
    desc = "Parses text to Pace"

testParseSomePaceGenText :: TestTree
testParseSomePaceGenText = testProp desc "testParseSomePaceGenText" $ do
  t <- forAll genSomePaceText

  parseOrDieM_ @SomePacePD t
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
        assertErr "PDouble zero" $ Parser.parse @(PacePD d) t
        assertErr "PDouble zero" $ Parser.parse @SomePacePD (t <> short)
        assertErr "PDouble zero" $ Parser.parse @SomePacePD (t <> long)

  Ok "3:00 /km" @=? fmap display (Parser.parse @SomePacePD "3m / km")
  Ok "3:00 /km" @=? fmap display (Parser.parse @SomePacePD "3m/ km")
  Ok "3:00 /km" @=? fmap display (Parser.parse @SomePacePD "3m /km")
  Ok "3:00 /km" @=? fmap display (Parser.parse @SomePacePD "3m/km")
  where
    vals =
      [ (3_600, "1h"),
        (3_600, "1:00:00"),
        (3_840, "1h4m"),
        (3_870, "1h4m30s"),
        (3_870, "01:04:30"),
        (240, "4m"),
        (270, "4m30s"),
        (30, "30s"),
        (30, "30"),
        (30, "00:30")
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
        assertErr d $ Parser.parseAll @(PacePD d) t

    assertErr d $ Parser.parseAll @SomePacePD t

  for_ [(v, u) | v <- vals, u <- units] $ \((d, t), dunit) -> do
    case toSing dunit of
      SomeSing @DistanceUnit @d sdist -> withSingI sdist $ do
        assertErr d $ Parser.parseAll @(PacePD d) t

  for_ someVals $ \(d, t) -> do
    assertErr d $ Parser.parseAll @SomePacePD t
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
    vals = [("With units", "4:30 /km")]
    someVals = [("No units", "4:30")]
    units = [Meter, Kilometer, Mile]

displayTests :: TestTree
displayTests =
  testGroup
    "Display"
    [ testDisplayCases
    ]

testDisplayCases :: TestTree
testDisplayCases = testCase "Displays expected" $ do
  "3:09 /km" @=? display (Pace.fromDuration @Kilometer @PDouble (MkDuration $ fromℤ 189))
  "5:20 /km" @=? display (Pace.fromDuration @Kilometer @PDouble (MkDuration $ fromℤ 320))
  "5:20 /mi" @=? display (Pace.fromDuration @Mile @PDouble (MkDuration $ fromℤ 320))
  "5:20 /km" @=? display (mkSp SKilometer 320 1)
  "5:20 /mi" @=? display (mkSp SMile 320 1)
  "1:02 /400m" @=? display (mkSp SMeter 62 400)
  "1:02 /500m" @=? display (mkSp SMeter 62 500)
  "6:40 /2km" @=? display (mkSp SKilometer 400 2.00)
  "6:40 /2.5km" @=? display (mkSp SKilometer 400 2.50)
  "6:40 /2.05km" @=? display (mkSp SKilometer 400 2.05)
  "6:40 /2mi" @=? display (mkSp SMile 400 2.00)
  "6:40 /2.5mi" @=? display (mkSp SMile 400 2.50)
  "6:40 /2.05mi" @=? display (mkSp SMile 400 2.05)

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
      SFoot -> dist === MkDistance (fromℤ 1)
      SMeter -> dist === MkDistance (fromℤ 400)
      SKilometer -> dist === MkDistance (fromℤ 1)
      SMile -> dist === MkDistance (fromℤ 1)
  where
    desc = "Normalize properties"

testNormalizeCases :: TestTree
testNormalizeCases = testCase "Normalizes expected" $ do
  "1:30 /400m" @=? display (normalizeSp $ mkSp SMeter 45 200)
  "5:00 /km" @=? display (normalizeSp $ mkSp SKilometer 600 2)
  "5:00 /mi" @=? display (normalizeSp $ mkSp SMile 600 2)

normalizeSp :: SomePacePD -> SomePacePD
normalizeSp = Pace.liftSomePace Pace.normalize

mkSp :: SDistanceUnit d -> Double -> Double -> SomePacePD
mkSp sz dur dist =
  MkSomePace sz
    $ MkPace
    $ MkRate
      { distance = MkDistance $ unsafePositive dist,
        duration = MkDuration $ unsafePositive dur
      }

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

genSomePace :: Gen SomePacePD
genSomePace = do
  u <- Units.genDistanceUnit
  seconds <- Duration.genDuration

  pure $ case toSing u of
    SomeSing s ->
      withSingI s
        $ MkSomePace s (Pace.fromDuration seconds)
