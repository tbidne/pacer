module Unit.Pacer.Data.Speed
  ( -- * Tests
    tests,

    -- * Generators
    genSomeSpeed,
  )
where

import Hedgehog.Gen qualified as G
import Pacer.Class.Parser qualified as Parser
import Pacer.Data.Distance
  ( Distance (MkDistance),
    DistanceUnit (Kilometer, Meter, Mile),
    SomeDistance (MkSomeDistance),
  )
import Pacer.Data.Distance.Units (SDistanceUnit (SKilometer, SMeter, SMile))
import Pacer.Data.Duration (Duration (MkDuration))
import Pacer.Data.Rate (Rate (MkRate, distance, duration))
import Pacer.Data.Speed (SomeSpeed (MkSomeSpeed), Speed (MkSpeed), mkSpeed)
import Pacer.Data.Speed qualified as Speed
import Unit.Pacer.Data.Distance qualified as Dist
import Unit.Pacer.Data.Duration qualified as Duration
import Unit.Pacer.Data.Pace qualified as Pace
import Unit.Prelude

tests :: TestTree
tests =
  testGroup
    "Pacer.Data.Speed"
    [ parsingTests,
      displayTests,
      normalizeTests,
      paceTests
    ]

parsingTests :: TestTree
parsingTests =
  testGroup
    "Parsing"
    [ testParseSomeSpeedGenText,
      testParseSpeedCases,
      testParseSpeedFailureCases
    ]

testParseSomeSpeedGenText :: TestTree
testParseSomeSpeedGenText = testProp desc "testParseSomeSpeedGenText" $ do
  t <- forAll genSomeSpeedText

  parseOrDieM_ @SomeSpeed t
  where
    desc = "Parses text to SomeSpeed"

testParseSpeedCases :: TestTree
testParseSpeedCases = testCase "Parses text to expected SomeSpeed" $ do
  for_ vals $ \(eDist, eDur, dunit, t) -> do
    case toSing dunit of
      SomeSing @DistanceUnit sdist -> withSingI sdist $ do
        Ok (mkSomeSpeedD sdist eDist eDur) @=? Parser.parse t

  for_ zVals $ \t -> do
    assertErr "PDouble zero" $ Parser.parse @SomeSpeed t

  Ok "3 m/s" @=? fmap display (Parser.parse @SomeSpeed "3 m / s")
  Ok "3 m/s" @=? fmap display (Parser.parse @SomeSpeed "3m / s")
  Ok "3 m/s" @=? fmap display (Parser.parse @SomeSpeed "3m/ s")
  Ok "3 m/s" @=? fmap display (Parser.parse @SomeSpeed "3m /s")
  Ok "3 m/s" @=? fmap display (Parser.parse @SomeSpeed "3 m/s")
  Ok "3 m/s" @=? fmap display (Parser.parse @SomeSpeed "3m/s")
  where
    vals =
      [ (5, 1, Meter, "5m/s"),
        (18, 3, Meter, "18m/3s"),
        (5, 3_600, Kilometer, "5km/h"),
        (18, 10_800, Kilometer, "18km/3h"),
        (5, 3_600, Mile, "5mi/h"),
        (18, 10_800, Mile, "18mi/3h"),
        -- Clock time.
        (18, 3, Meter, "18m/00:03"),
        (18, 10_800, Mile, "18mi/3:00:00")
      ]

    zVals =
      [ "0m/s",
        "0km/h",
        "0mi/h",
        "5m/0s",
        "5km/0h",
        "5mi/0h",
        "0"
      ]

testParseSpeedFailureCases :: TestTree
testParseSpeedFailureCases = testCase "Parse failures" $ do
  for_ vals $ \(d, t) -> do
    assertErr d $ Parser.parseAll @SomeSpeed t
  where
    vals =
      [ ("Empty", ""),
        ("Text 'word'", "word"),
        ("Bad units", "5m /second"),
        ("Bad units", "5km /minute"),
        ("Bad units", "5mi /hour"),
        ("Multiple units", "4m30s /s /h"),
        ("Wrong order", "/s 5m")
      ]

displayTests :: TestTree
displayTests =
  testGroup
    "Display"
    [ testDisplayCases
    ]

testDisplayCases :: TestTree
testDisplayCases = testCase "Displays expected" $ do
  "5 m/s" @=? display (mkSs SMeter 5 1)
  "20 m/s" @=? display (mkSs SMeter 20 1)

  "5 km/h" @=? display (mkSs SKilometer 5 3_600)
  "2.5 km/h" @=? display (mkSs SKilometer 2.5 3_600)
  "5 km/30m" @=? display (mkSs SKilometer 5 1_800)

  "5 mi/h" @=? display (mkSs SMile 5 3_600)
  "2.5 mi/h" @=? display (mkSs SMile 2.50 3_600)
  "5 mi/2h" @=? display (mkSs SMile 5 7_200)

normalizeTests :: TestTree
normalizeTests =
  testGroup
    "Normalize"
    [ testNormalizeProps,
      testNormalizeCases
    ]

testNormalizeProps :: TestTree
testNormalizeProps = testProp desc "testNormalizeProps" $ do
  speed <- forAll genSomeSpeed
  let speedNormalized = Speed.liftSomeSpeed Speed.normalize speed

  speed === speedNormalized

  case speedNormalized of
    MkSomeSpeed sz (MkSpeed (MkRate {duration = dur})) -> case sz of
      SMeter -> dur === MkDuration (fromℤ 1)
      SKilometer -> dur === MkDuration (fromℤ 3_600)
      SMile -> dur === MkDuration (fromℤ 3_600)
  where
    desc = "Normalize properties"

testNormalizeCases :: TestTree
testNormalizeCases = testCase "Normalizes expected" $ do
  "5 m/s" @=? display (normalizeSp $ mkSs SMeter 10 2)
  "15 km/h" @=? display (normalizeSp $ mkSs SKilometer 7.5 1_800)
  "30 mi/h" @=? display (normalizeSp $ mkSs SMile 30 3_600)

paceTests :: TestTree
paceTests =
  testGroup
    "To/From Pace"
    [ testToPaceIso,
      testFromPaceIso,
      testToPaceCases,
      testFromPaceCases
    ]

testToPaceIso :: TestTree
testToPaceIso = testProp desc "testToPaceIso" $ do
  speed <- forAll genSomeSpeed
  let pace = Speed.toSomePace speed
      speed' = Speed.fromSomePace pace

  annotateShow pace

  speed === speed'
  where
    desc = "fromPace . toPace == id"

testFromPaceIso :: TestTree
testFromPaceIso = testProp desc "testFromPaceIso" $ do
  pace <- forAll Pace.genSomePace
  let speed = Speed.fromSomePace pace
      pace' = Speed.toSomePace speed

  annotateShow speed

  pace === pace'
  where
    desc = "toPace . fromPace == id"

testToPaceCases :: TestTree
testToPaceCases = testCase "toPace cases" $ do
  "1:20 /400m" @=? display (Speed.toSomePace $ mkSs SMeter 5 1)
  "3:00 /km" @=? display (Speed.toSomePace $ mkSs SKilometer 10 1_800)
  "6:00 /mi" @=? display (Speed.toSomePace $ mkSs SMile 10 3_600)

testFromPaceCases :: TestTree
testFromPaceCases = testCase "fromPace cases" $ do
  "5 m/s" @=? display (Speed.fromSomePace $ Pace.mkSp SMeter 80 400)
  "20 km/h" @=? display (Speed.fromSomePace $ Pace.mkSp SKilometer 180 1)
  "10 mi/h" @=? display (Speed.fromSomePace $ Pace.mkSp SMile 360 1)

normalizeSp :: SomeSpeed -> SomeSpeed
normalizeSp = Speed.liftSomeSpeed Speed.normalize

mkSs :: SDistanceUnit d -> Double -> Double -> SomeSpeed
mkSs sz dist dur =
  MkSomeSpeed sz
    $ MkSpeed
    $ MkRate
      { distance = MkDistance $ unsafePositive dist,
        duration = MkDuration $ unsafePositive dur
      }

genSomeSpeedText :: Gen Text
genSomeSpeedText = do
  p <- Dist.genSomeDistanceText

  u <-
    G.choice
      [ G.element ["s", "m", "h"],
        Duration.genDurationPosText
      ]

  pure
    $ mconcat
      [ p,
        " /",
        u
      ]

genSomeSpeed :: Gen SomeSpeed
genSomeSpeed = do
  dist <- Dist.genSomeDistance
  seconds <- Duration.genDuration

  case dist of
    MkSomeDistance sz d -> pure $ MkSomeSpeed sz (mkSpeed d seconds)
