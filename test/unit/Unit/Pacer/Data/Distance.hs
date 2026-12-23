{-# LANGUAGE AllowAmbiguousTypes #-}

module Unit.Pacer.Data.Distance
  ( -- * Tests
    tests,

    -- * Generators
    genDistanceText,
    genSomeDistance,
    genSomeDistanceText,
  )
where

import Hedgehog.Gen qualified as G
import Pacer.Class.Parser qualified as Parser
import Pacer.Data.Distance
  ( DisplayCustom
      ( MkDisplayCustom,
        dropOne,
        dropZeroes,
        roundMeters,
        spaceUnit
      ),
    Kilometers,
    Meters,
    Miles,
  )
import Pacer.Data.Distance qualified as Dist
import Pacer.Data.Distance.Units
  ( DistanceUnit (Foot, Kilometer, Meter, Mile),
    SDistanceUnit (SMeter),
  )
import Unit.Pacer.Data.Distance.Units qualified as Units
import Unit.Prelude
import Unit.TestUtils qualified as Utils

tests :: TestTree
tests =
  testGroup
    "Pacer.Data.Distance"
    [ parseTests,
      equalityTests,
      displayTests
    ]

parseTests :: TestTree
parseTests =
  testGroup
    "Parsing"
    [ testParseDistanceGenText,
      testParseDisplayRoundtrip,
      testParseDistanceCases,
      testParseSomeDistanceCases,
      testParseDistanceFailureCases
    ]

testParseDistanceGenText :: TestTree
testParseDistanceGenText = testProp desc "testParseDistanceGenText" $ do
  d <- forAll genDistanceText
  parseOrDieM_ @(Meters PDouble) d
  parseOrDieM_ @(Kilometers PDouble) d
  parseOrDieM_ @(Miles PDouble) d

  sd <- forAll genSomeDistanceText
  parseOrDieM_ @SomeDistancePD sd
  where
    desc = "Parses text to (Some)Distance"

-- NOTE:
--
--   - Injectivity is relative to short/long units, but we already test that
--     in the Units tests, so not much reason to re-do them here.
--
--   - display . parse is __not__ a round trip even on short units, because
--     we currently allow 0 or more whitespace between the number and the
--     units.

testParseDisplayRoundtrip :: TestTree
testParseDisplayRoundtrip = testProp desc name $ do
  -- NOTE: Distance is __not__ a round trip because the display includes the
  -- units, but we don't parse units.
  r <- forAll genSomeDistance

  let t = display r
  annotateUnpack t

  r2 <- parseOrDieM @SomeDistancePD t

  r === r2
  where
    name = "testParseDisplayRoundtrip"
    desc = "parse . display is a round trip"

testParseDistanceCases :: TestTree
testParseDistanceCases = testCase "Parses Distance" $ do
  for_ [(v, u) | v <- vals, u <- units] $ \(val, dunit) -> do
    case toSing dunit of
      SomeSing @DistanceUnit @d sdist -> withSingI sdist $ do
        Ok (mkDistanceD @d val) @=? Parser.parse (showt val)

  for_ hvals $ \(val, dunit, txt) -> do
    case toSing dunit of
      SomeSing @DistanceUnit @d sdist -> withSingI sdist $ do
        Ok (mkDistanceD @d val) @=? Parser.parse txt

  for_ units $ \dunit -> do
    case toSing dunit of
      SomeSing @DistanceUnit @d sdist ->
        withSingI sdist
          $ assertErr "PDouble zero"
          $ Parser.parse @(DistancePD d) "0"
  where
    vals = [7, 4.83, 452.5301]

    units = [Meter, Kilometer, Mile]

    hvals =
      [ (42_195, Meter, "marathon"),
        (42.195, Kilometer, "marathon"),
        (26.2188, Mile, "marathon"),
        (21_097.5, Meter, "half-marathon"),
        (21.0975, Kilometer, "half-marathon"),
        (13.1094, Mile, "half-marathon"),
        (21_097.5, Meter, "half"),
        (21.0975, Kilometer, "half"),
        (13.1094, Mile, "half")
      ]

testParseSomeDistanceCases :: TestTree
testParseSomeDistanceCases = testCase "Parses SomeDistance" $ do
  let args :: List (Tuple4 Double DistanceUnit Text Text)
      args = [(v, u, utxt, s) | v <- vals, (u, utxt) <- units, s <- ["", " "]]
  for_ args $ \(val, dist, unitTxt, spc) -> do
    case toSing dist of
      SomeSing sdist -> do
        Ok (mkSomeDistanceD sdist val) @=? Parser.parse (showt val <> spc <> unitTxt)

  for_ hvals $ \(dist, val, txt) -> do
    case toSing dist of
      SomeSing sdist -> do
        Ok (mkSomeDistanceD sdist val) @=? Parser.parse txt

  for_ units $ \(_, unitTxt) -> do
    assertErr "PDouble zero" $ Parser.parse @SomeDistancePD ("0" <> unitTxt)
  where
    vals = [7, 4.83, 452.5301]

    units =
      [ (Foot, "ft"),
        (Foot, "feet"),
        (Meter, "m"),
        (Meter, "meters"),
        (Kilometer, "km"),
        (Kilometer, "kilometers"),
        (Mile, "mi"),
        (Mile, "miles")
      ]

    hvals =
      [ (Kilometer, 42.195, "marathon"),
        (Kilometer, 21.0975, "half-marathon"),
        (Kilometer, 21.0975, "half")
      ]

testParseDistanceFailureCases :: TestTree
testParseDistanceFailureCases = testCase "Parse failures" $ do
  for_ bothVals $ \(d, t) -> do
    assertErr d $ Parser.parseAll @(Meters PDouble) t
    assertErr d $ Parser.parseAll @SomeDistancePD t

  for_ vals $ \(d, t) -> do
    assertErr d $ Parser.parseAll @(Meters PDouble) t

  for_ someVals $ \(d, t) -> do
    assertErr d $ Parser.parseAll @SomeDistancePD t
  where
    bothVals =
      [ ("Empty", ""),
        ("Text 'word'", "word"),
        ("Multiple units", "2 km meters"),
        ("Wrong order", "km 2")
      ]
    vals = [("With units", "2 km")]
    someVals = [("No units", "2")]

equalityTests :: TestTree
equalityTests =
  testGroup
    "Equality"
    [ testEquivClass,
      testEqualityCases
    ]

testEquivClass :: TestTree
testEquivClass = testProp desc "testEquivClass" $ do
  t <- forAll (genSomeDistanceGtN 1.1)

  let tgt = t .+. mkSomeDistanceD SMeter 0.01
      tgte = t .+. mkSomeDistanceD SMeter 0.008
      tlt = unsafeSub 0.01 t
      tlte = unsafeSub 0.008 t

  t === tlte
  t === tgte
  t /== tgt
  t /== tlt
  where
    desc = "Tests equality equivalence class"

    unsafeSub n =
      Dist.liftSomeDist
        (Dist.liftDist (\x -> unsafePositive $ (x ^. #unPositive) - n))

testEqualityCases :: TestTree
testEqualityCases = testCase "Tests expected equality cases" $ do
  mkDistanceD @Meter 10_000 @=? mkDistanceD 10_000.008
  mkDistanceD @Meter 10_000 @/=? mkDistanceD 10_001.01
  mkDistanceD @Meter 10_000 @=? mkDistanceD 9_999.998
  mkDistanceD @Meter 10_000 @/=? mkDistanceD 9_999.99

  mkDistanceD @Meter 2.1 @/=? mkDistanceD 2.11

  -- In contrast to the above, none of these should be equal since equality
  -- should be based on __meters__, not raw value.
  notEq @Kilometer
  notEq @Mile
  where
    notEq :: forall (d :: DistanceUnit). (SingI d) => Assertion
    notEq @d = do
      mkDistanceD @d 10_000 @/=? mkDistanceD 10_000.008
      mkDistanceD @d 10_000 @/=? mkDistanceD 10_001.01
      mkDistanceD @d 10_000 @/=? mkDistanceD 9_999.998
      mkDistanceD @d 10_000 @/=? mkDistanceD 9_999.99

displayTests :: TestTree
displayTests =
  testGroup
    "Display"
    [ testDisplayCases,
      testDisplayCustom
    ]

testDisplayCases :: TestTree
testDisplayCases = testCase "Displays expected" $ do
  "10000.9 m" @=? display (mkDistanceD @Meter 10_000.9)
  "10000.9 m" @=? display (mkDistanceD @Meter 10_000.90)
  "10000.92 m" @=? display (mkDistanceD @Meter 10_000.92)
  "10000.03 m" @=? display (mkDistanceD @Meter 10_000.03)
  "10000 m" @=? display (mkDistanceD @Meter 10_000.00)
  "10000.9 km" @=? display (mkDistanceD @Kilometer 10_000.9)
  "10000.9 mi" @=? display (mkDistanceD @Mile 10_000.9)

testDisplayCustom :: TestTree
testDisplayCustom = testCase "Test displayBuilderCustom" $ do
  -- perms
  "10.40m" @=? runBuilder (Dist.displayBuilderCustom settings d1)
  "10.40m" @=? runBuilder (Dist.displayBuilderCustom (setDropO settings) d1)
  "10.40 m" @=? runBuilder (Dist.displayBuilderCustom (setUnit settings) d1)
  "10m" @=? runBuilder (Dist.displayBuilderCustom (setRound settings) d1)
  "10 m" @=? runBuilder (Dist.displayBuilderCustom (setRound $ setUnit settings) d1)
  "10.4m" @=? runBuilder (Dist.displayBuilderCustom (setDropZ settings) d1)
  "10.4 m" @=? runBuilder (Dist.displayBuilderCustom (setDropZ $ setUnit settings) d1)
  "10 m" @=? runBuilder (Dist.displayBuilderCustom (setDropZ $ setRound $ setUnit settings) d1)
  -- default pace
  "10m" @=? runBuilder (Dist.displayBuilderCustom (setDropO $ setDropZ $ setRound settings) d1)
  "10.4km" @=? runBuilder (Dist.displayBuilderCustom (setDropO $ setDropZ $ setRound settings) d2)
  "mi" @=? runBuilder (Dist.displayBuilderCustom (setDropO $ setDropZ $ setRound settings) d3)
  -- default speed
  "10.4 m" @=? runBuilder (Dist.displayBuilderCustom (setDropO $ setUnit $ setDropZ settings) d1)
  "10.4 km" @=? runBuilder (Dist.displayBuilderCustom (setDropO $ setUnit $ setDropZ settings) d2)
  " mi" @=? runBuilder (Dist.displayBuilderCustom (setDropO $ setUnit $ setDropZ settings) d3)
  -- full speed
  "10.40 m" @=? runBuilder (Dist.displayBuilderCustom (setDropO $ setUnit settings) d1)
  "10.40 km" @=? runBuilder (Dist.displayBuilderCustom (setDropO $ setUnit settings) d2)
  " mi" @=? runBuilder (Dist.displayBuilderCustom (setDropO $ setUnit settings) d3)
  where
    d1 = mkDistanceD @Meter 10.40
    d2 = mkDistanceD @Kilometer 10.40
    d3 = mkDistanceD @Mile 1

    setDropO = set' #dropOne True
    setDropZ = set' #dropZeroes True
    setRound = set' #roundMeters True
    setUnit = set' #spaceUnit True

    settings =
      MkDisplayCustom
        { dropOne = False,
          dropZeroes = False,
          roundMeters = False,
          spaceUnit = False
        }

genSomeDistance :: Gen SomeDistancePD
genSomeDistance = do
  d <- Utils.genDoublePos
  u <- Units.genDistanceUnit

  pure $ case toSing u of
    SomeSing su -> MkSomeDistance su (MkDistance d)

genSomeDistanceGtN :: Double -> Gen SomeDistancePD
genSomeDistanceGtN x = do
  d <- Utils.genDoublePos
  u <- Units.genDistanceUnit

  pure $ case toSing u of
    SomeSing su -> MkSomeDistance su (MkDistance (unsafePositive x .+. d))

genDistanceText :: Gen Text
genDistanceText =
  G.choice
    [ Utils.genTextDoublePos,
      pure "marathon",
      pure "half-marathon",
      pure "half"
    ]

genSomeDistanceText :: Gen Text
genSomeDistanceText = do
  G.choice
    [ do
        d <- Utils.genTextDoublePos
        t <- Units.genDistanceUnitText
        s <- Utils.genAffineSpace

        pure
          $ mconcat
            [ d,
              s,
              t
            ],
      pure "marathon",
      pure "half-marathon",
      pure "half"
    ]
