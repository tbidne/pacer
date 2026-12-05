module Functional.Pacer.Command.Scale (tests) where

import Data.Text qualified as T
import Functional.Prelude
import Pacer.Exception (CommandScaleE)

tests :: TestTree
tests =
  seqTestGroup
    "Pacer.Command.Scale"
    [ scaleDistanceTests,
      scaleDurationTests,
      scalePaceTests,
      scaleSpeedTests,
      argsErrorTests
    ]

scaleDistanceTests :: TestTree
scaleDistanceTests =
  seqTestGroup
    "Distance"
    [ testScaleDistance,
      testScaleDistanceUnit,
      testScaleDistanceRatePaceError,
      testScaleDistanceRateSpeedError
    ]

testScaleDistance :: TestTree
testScaleDistance = testCase "Scales distance" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (d, k) = ["scale", "--distance", d, "-k", k]
    vals =
      zip
        [1 ..]
        [ (("10 m", "2"), "20 m"),
          (("10 meters", "0.5"), "5 m"),
          (("10 km", "2"), "20.00 km"),
          (("10 kilometers", "0.5"), "5.00 km"),
          (("10 mi", "2"), "20.00 mi"),
          (("10 miles", "0.5"), "5.00 mi")
        ]

testScaleDistanceUnit :: TestTree
testScaleDistanceUnit = testCase "Scales distance with unit" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (d, k, u) = ["scale", "--distance", d, "-k", k, "--unit", u]
    vals =
      zip
        [1 ..]
        [ (("10 m", "2", "m"), "20 m"),
          (("10 m", "2", "km"), "0.02 km"),
          (("10 m", "2", "mi"), "0.01 mi"),
          (("10 km", "2", "m"), "20000 m"),
          (("10 km", "2", "km"), "20.00 km"),
          (("10 km", "2", "mi"), "12.43 mi"),
          (("10 mi", "0.5", "meters"), "8045 m"),
          (("10 mi", "0.5", "kilometers"), "8.04 km"),
          (("10 mi", "0.5", "miles"), "5.00 mi")
        ]

testScaleDistanceRatePaceError :: TestTree
testScaleDistanceRatePaceError = runException @CommandScaleE desc expected args
  where
    desc = "Scale distance error with --rate pace"
    args = ["scale", "--distance", "5km", "-k", "2", "--rate", "pace"]
    expected = "--rate is only allowed when scaling --pace or --speed."

testScaleDistanceRateSpeedError :: TestTree
testScaleDistanceRateSpeedError = runException @CommandScaleE desc expected args
  where
    desc = "Scale distance error with --rate speed"
    args = ["scale", "--distance", "5km", "-k", "2", "--rate", "speed"]
    expected = "--rate is only allowed when scaling --pace or --speed."

scaleDurationTests :: TestTree
scaleDurationTests =
  seqTestGroup
    "Duration"
    [ testScaleDuration,
      testScaleDurationUnitError,
      testScaleDurationRatePaceError,
      testScaleDurationRateSpeedError
    ]

testScaleDuration :: TestTree
testScaleDuration = testCase "Scales duration" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (d, k) = ["scale", "--duration", d, "-k", k]
    vals =
      zip
        [1 ..]
        [ (("4m15s", "1.1"), "4:40"),
          (("4:15", "1.1"), "4:40"),
          (("4m15s", "0.8"), "3:24"),
          (("4:15", "0.8"), "3:24")
        ]

testScaleDurationUnitError :: TestTree
testScaleDurationUnitError = runException @CommandScaleE desc expected args
  where
    desc = "Scale duration error with -u m"
    args = ["scale", "--duration", "5m", "-k", "2", "-u", "km"]
    expected = "--unit is not used when scaling duration."

testScaleDurationRatePaceError :: TestTree
testScaleDurationRatePaceError = runException @CommandScaleE desc expected args
  where
    desc = "Scale duration error with --rate pace"
    args = ["scale", "--duration", "5m", "-k", "2", "--rate", "pace"]
    expected = "--rate is only allowed when scaling --pace or --speed."

testScaleDurationRateSpeedError :: TestTree
testScaleDurationRateSpeedError = runException @CommandScaleE desc expected args
  where
    desc = "Scale duration error with --rate speed"
    args = ["scale", "--duration", "5m", "-k", "2", "--rate", "speed"]
    expected = "--rate is only allowed when scaling --pace or --speed."

scalePaceTests :: TestTree
scalePaceTests =
  seqTestGroup
    "Pace"
    [ testScalePace,
      testScalePaceUnit,
      testScalePaceUnitError,
      testScalePaceRateNoUnitError,
      testScalePaceNoFactor,
      testScalePaceNoFactorRate,
      testScalePaceNoFactorConvert,
      testScalePaceNoFactorUnitError
    ]

testScalePace :: TestTree
testScalePace = testCase "Scales pace" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (p, k, Nothing) = ["scale", "--pace", p, "-k", k]
    mkArgs (p, k, Just r) = ["scale", "--pace", p, "-k", k, "--rate", r]
    vals =
      zip
        [1 ..]
        [ (("4m15s", "1.1", Nothing), "4:40"),
          (("90s /400m", "0.8", Nothing), "1:12 /400m"),
          (("1:30 /400m", "0.8", Nothing), "1:12 /400m"),
          (("4m15s /km", "0.8", Nothing), "3:24 /km"),
          (("4m15s /mi", "0.8", Nothing), "3:24 /mi"),
          -- rate
          (("90s /400m", "0.8", Just "pace"), "1:12 /400m"),
          (("90s /400m", "0.8", Just "speed"), "5.56 m/s"),
          (("4m15s /km", "0.8", Just "pace"), "3:24 /km"),
          (("4m15s /km", "0.8", Just "speed"), "17.65 km/h"),
          (("4m15s /mi", "0.8", Just "pace"), "3:24 /mi"),
          (("4m15s /mi", "0.8", Just "speed"), "17.65 mi/h")
        ]

testScalePaceUnit :: TestTree
testScalePaceUnit = testCase "Scales pace with unit" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (p, k, u, Nothing) = ["scale", "--pace", p, "-k", k, "--unit", u]
    mkArgs (p, k, u, Just r) = ["scale", "--pace", p, "-k", k, "--unit", u, "--rate", r]
    vals =
      zip
        [1 ..]
        [ (("90s /400m", "2", "m", Nothing), "3:00 /400m"),
          (("90s /400m", "2", "km", Nothing), "7:30 /km"),
          (("90s /400m", "2", "mi", Nothing), "12:04 /mi"),
          (("4m15s /km", "2", "m", Nothing), "3:24 /400m"),
          (("4m15s /km", "2", "km", Nothing), "8:30 /km"),
          (("4m15s /km", "2", "mi", Nothing), "13:41 /mi"),
          (("4m15s /mi", "2", "meters", Nothing), "2:07 /400m"),
          (("4m15s /mi", "2", "kilometers", Nothing), "5:17 /km"),
          (("4m15s /mi", "2", "miles", Nothing), "8:30 /mi"),
          -- rate m
          (("90s /400m", "2", "m", Just "pace"), "3:00 /400m"),
          (("90s /400m", "2", "m", Just "speed"), "2.22 m/s"),
          (("90s /400m", "2", "km", Just "pace"), "7:30 /km"),
          (("90s /400m", "2", "km", Just "speed"), "8 km/h"),
          (("90s /400m", "2", "mi", Just "pace"), "12:04 /mi"),
          (("90s /400m", "2", "mi", Just "speed"), "4.97 mi/h"),
          -- rate km
          (("4m15s /km", "2", "m", Just "pace"), "3:24 /400m"),
          (("4m15s /km", "2", "m", Just "speed"), "1.96 m/s"),
          (("4m15s /km", "2", "km", Just "pace"), "8:30 /km"),
          (("4m15s /km", "2", "km", Just "speed"), "7.06 km/h"),
          (("4m15s /km", "2", "mi", Just "pace"), "13:41 /mi"),
          (("4m15s /km", "2", "mi", Just "speed"), "4.39 mi/h"),
          -- rate mi
          (("4m15s /mi", "2", "meters", Just "pace"), "2:07 /400m"),
          (("4m15s /mi", "2", "meters", Just "speed"), "3.15 m/s"),
          (("4m15s /mi", "2", "kilometers", Just "pace"), "5:17 /km"),
          (("4m15s /mi", "2", "kilometers", Just "speed"), "11.36 km/h"),
          (("4m15s /mi", "2", "miles", Just "pace"), "8:30 /mi"),
          (("4m15s /mi", "2", "miles", Just "speed"), "7.06 mi/h")
        ]

testScalePaceUnitError :: TestTree
testScalePaceUnitError = runException @CommandScaleE desc expected args
  where
    desc = "Scale pace error with no unit and --unit"
    args = ["scale", "--pace", "4m15s", "-k", "2", "-u", "km"]
    expected =
      mconcat
        [ "Scaling pace with --unit requires that the original units are ",
          "given e.g. --pace '4m15s /km'."
        ]

testScalePaceRateNoUnitError :: TestTree
testScalePaceRateNoUnitError = runException @CommandScaleE desc expected args
  where
    desc = "Scale pace error with no unit and --rate"
    args = ["scale", "--pace", "4m15s", "-k", "2", "--rate", "pace"]
    expected =
      mconcat
        [ "Scaling pace with --rate requires that the original units are ",
          "given e.g. --pace '4m15s /km'."
        ]

testScalePaceNoFactor :: TestTree
testScalePaceNoFactor = testCase "Scales pace without factor" $ do
  runArgs Nothing args expected
  where
    args = ["scale", "--pace", "4m"]
    expected =
      T.intercalate
        "\n"
        [ "0.80: 3:12",
          "0.85: 3:24",
          "0.90: 3:36",
          "0.95: 3:48",
          "1.00: 4:00",
          "1.05: 4:12",
          "1.10: 4:24",
          "1.15: 4:36",
          "1.20: 4:48"
        ]

testScalePaceNoFactorRate :: TestTree
testScalePaceNoFactorRate = testCase "Scales pace without factor with --rate" $ do
  runArgs Nothing (args "pace") expectedPaces
  runArgs Nothing (args "speed") expectedSpeeds
  where
    args r = ["scale", "--pace", "4m/km", "--rate", r]
    expectedPaces =
      T.intercalate
        "\n"
        [ "0.80: 3:12 /km",
          "0.85: 3:24 /km",
          "0.90: 3:36 /km",
          "0.95: 3:48 /km",
          "1.00: 4:00 /km",
          "1.05: 4:12 /km",
          "1.10: 4:24 /km",
          "1.15: 4:36 /km",
          "1.20: 4:48 /km"
        ]

    expectedSpeeds =
      T.intercalate
        "\n"
        [ "0.80: 18.75 km/h",
          "0.85: 17.65 km/h",
          "0.90: 16.67 km/h",
          "0.95: 15.79 km/h",
          "1.00: 15.00 km/h",
          "1.05: 14.29 km/h",
          "1.10: 13.64 km/h",
          "1.15: 13.04 km/h",
          "1.20: 12.50 km/h"
        ]

testScalePaceNoFactorConvert :: TestTree
testScalePaceNoFactorConvert = testCase "Scales pace without factor with unit and convert" $ do
  runArgs Nothing args expected
  where
    args = ["scale", "--pace", "4m/km", "-u", "mi"]
    expected =
      T.intercalate
        "\n"
        [ "0.80: 5:09 /mi",
          "0.85: 5:28 /mi",
          "0.90: 5:48 /mi",
          "0.95: 6:07 /mi",
          "1.00: 6:26 /mi",
          "1.05: 6:45 /mi",
          "1.10: 7:05 /mi",
          "1.15: 7:24 /mi",
          "1.20: 7:43 /mi"
        ]

testScalePaceNoFactorUnitError :: TestTree
testScalePaceNoFactorUnitError = runException @CommandScaleE desc expected args
  where
    desc = "Scale pace error with no unit and --unit"
    args = ["scale", "--pace", "4m15s", "-u", "km"]
    expected =
      mconcat
        [ "Scaling pace with --unit requires that the original units are ",
          "given e.g. --pace '4m15s /km'."
        ]

scaleSpeedTests :: TestTree
scaleSpeedTests =
  seqTestGroup
    "Speed"
    [ testScaleSpeed,
      testScaleSpeedUnit,
      testScaleSpeedNoFactor,
      testScaleSpeedNoFactorRate,
      testScaleSpeedNoFactorConvert
    ]

testScaleSpeed :: TestTree
testScaleSpeed = testCase "Scales speed" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (p, k, Nothing) = ["scale", "--speed", p, "-k", k]
    mkArgs (p, k, Just r) = ["scale", "--speed", p, "-k", k, "--rate", r]
    vals =
      zip
        [1 ..]
        [ (("10 m/s", "0.8", Nothing), "8 m/s"),
          (("10 m/s", "0.8", Just "speed"), "8 m/s"),
          (("10 m/s", "0.8", Just "pace"), "0:50 /400m"),
          (("10 km/h", "0.8", Nothing), "8 km/h"),
          (("10 km/h", "0.8", Just "speed"), "8 km/h"),
          (("10 km/h", "0.8", Just "pace"), "7:30 /km"),
          (("10 mi/h", "0.8", Nothing), "8 mi/h"),
          (("10 mi/h", "0.8", Just "speed"), "8 mi/h"),
          (("10 mi/h", "0.8", Just "pace"), "7:30 /mi"),
          (("10 mi/1:00:00", "0.8", Just "pace"), "7:30 /mi")
        ]

testScaleSpeedUnit :: TestTree
testScaleSpeedUnit = testCase "Scales speed with unit" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (p, k, u, Nothing) = ["scale", "--speed", p, "-k", k, "--unit", u]
    mkArgs (p, k, u, Just r) = ["scale", "--speed", p, "-k", k, "--unit", u, "--rate", r]
    vals =
      zip
        [1 ..]
        [ -- no rate
          (("10 m/s", "2", "m", Nothing), "20 m/s"),
          (("10 m/s", "2", "km", Nothing), "72 km/h"),
          (("10 m/s", "2", "mi", Nothing), "44.75 mi/h"),
          -- rate speed
          (("10 m/s", "2", "m", Just "speed"), "20 m/s"),
          (("10 m/s", "2", "km", Just "speed"), "72 km/h"),
          (("10 m/s", "2", "mi", Just "speed"), "44.75 mi/h"),
          -- rate pace
          (("10 m/s", "2", "m", Just "pace"), "0:20 /400m"),
          (("10 m/s", "2", "km", Just "pace"), "0:50 /km"),
          (("10 m/s", "2", "mi", Just "pace"), "1:20 /mi"),
          -- no rate
          (("10 km/h", "2", "m", Nothing), "5.56 m/s"),
          (("10 km/h", "2", "km", Nothing), "20 km/h"),
          (("10 km/h", "2", "mi", Nothing), "12.43 mi/h"),
          -- rate speed
          (("10 km/h", "2", "m", Just "speed"), "5.56 m/s"),
          (("10 km/h", "2", "km", Just "speed"), "20 km/h"),
          (("10 km/h", "2", "mi", Just "speed"), "12.43 mi/h"),
          -- rate pace
          (("10 km/h", "2", "m", Just "pace"), "1:12 /400m"),
          (("10 km/h", "2", "km", Just "pace"), "3:00 /km"),
          (("10 km/h", "2", "mi", Just "pace"), "4:50 /mi"),
          -- no rate
          (("10 mi/h", "2", "m", Nothing), "8.94 m/s"),
          (("10 mi/h", "2", "km", Nothing), "32.18 km/h"),
          (("10 mi/h", "2", "mi", Nothing), "20 mi/h"),
          -- rate speed
          (("10 mi/h", "2", "m", Just "speed"), "8.94 m/s"),
          (("10 mi/h", "2", "km", Just "speed"), "32.18 km/h"),
          (("10 mi/h", "2", "mi", Just "speed"), "20 mi/h"),
          -- rate pace
          (("10 mi/h", "2", "m", Just "pace"), "0:45 /400m"),
          (("10 mi/h", "2", "km", Just "pace"), "1:52 /km"),
          (("10 mi/h", "2", "mi", Just "pace"), "3:00 /mi")
        ]

testScaleSpeedNoFactor :: TestTree
testScaleSpeedNoFactor = testCase "Scales speed without factor" $ do
  runArgs Nothing args expected
  where
    args = ["scale", "--speed", "10m/s"]
    expected =
      T.intercalate
        "\n"
        [ "0.80: 8.00 m/s",
          "0.85: 8.50 m/s",
          "0.90: 9.00 m/s",
          "0.95: 9.50 m/s",
          "1.00: 10.00 m/s",
          "1.05: 10.50 m/s",
          "1.10: 11.00 m/s",
          "1.15: 11.50 m/s",
          "1.20: 12.00 m/s"
        ]

testScaleSpeedNoFactorRate :: TestTree
testScaleSpeedNoFactorRate = testCase "Scales speed without factor with --rate" $ do
  runArgs Nothing (args "speed") expectedSpeeds
  runArgs Nothing (args "pace") expectedPaces
  where
    args r = ["scale", "--speed", "10m/s", "--rate", r]
    expectedSpeeds =
      T.intercalate
        "\n"
        [ "0.80: 8.00 m/s",
          "0.85: 8.50 m/s",
          "0.90: 9.00 m/s",
          "0.95: 9.50 m/s",
          "1.00: 10.00 m/s",
          "1.05: 10.50 m/s",
          "1.10: 11.00 m/s",
          "1.15: 11.50 m/s",
          "1.20: 12.00 m/s"
        ]

    expectedPaces =
      T.intercalate
        "\n"
        [ "0.80: 0:50 /400m",
          "0.85: 0:47 /400m",
          "0.90: 0:44 /400m",
          "0.95: 0:42 /400m",
          "1.00: 0:40 /400m",
          "1.05: 0:38 /400m",
          "1.10: 0:36 /400m",
          "1.15: 0:35 /400m",
          "1.20: 0:33 /400m"
        ]

testScaleSpeedNoFactorConvert :: TestTree
testScaleSpeedNoFactorConvert = testCase "Scales speed without factor with unit and convert" $ do
  runArgs Nothing args expected
  where
    args = ["scale", "--speed", "10km/h", "-u", "mi"]
    expected =
      T.intercalate
        "\n"
        [ "0.80: 4.97 mi/h",
          "0.85: 5.28 mi/h",
          "0.90: 5.59 mi/h",
          "0.95: 5.90 mi/h",
          "1.00: 6.22 mi/h",
          "1.05: 6.53 mi/h",
          "1.10: 6.84 mi/h",
          "1.15: 7.15 mi/h",
          "1.20: 7.46 mi/h"
        ]

argsErrorTests :: TestTree
argsErrorTests =
  seqTestGroup
    "General args errors"
    [ testScaleError
        "Empty quantity error"
        "Scale requires exactly 1 quantity, received 0."
        [],
      testScaleErrorNoFactor
        "Distance no factor"
        "--factor is required for --distance and --duration."
        ["--distance", "5 km"],
      testScaleErrorNoFactor
        "Duration no factor"
        "--factor is required for --distance and --duration."
        ["--duration", "8h"],
      testScaleError
        "Distance and Duration"
        "Scale requires exactly 1 quantity, received 2."
        ["--distance", "5 km", "--duration", "4m30s"],
      testScaleError
        "Distance and Pace"
        "Scale requires exactly 1 quantity, received 2."
        ["--distance", "5 km", "--pace", "4m30s"],
      testScaleError
        "Duration and Pace"
        "Scale requires exactly 1 quantity, received 2."
        ["--duration", "8h", "--pace", "4m30s"],
      testScaleError
        "Distance, Duration, Pace"
        "Scale requires exactly 1 quantity, received 3."
        ["--distance", "marathon", "--duration", "3h", "--pace", "4m30s"],
      testScaleError
        "Distance, Duration, Speed"
        "Scale requires exactly 1 quantity, received 3."
        ["--distance", "marathon", "--duration", "3h", "--speed", "5m/s"],
      testScaleError
        "Distance, Speed, Pace"
        "Scale requires exactly 1 quantity, received 3."
        ["--distance", "marathon", "--speed", "5m/s", "--pace", "4m30s"],
      testScaleError
        "Speed, Duration, Pace"
        "Scale requires exactly 1 quantity, received 3."
        ["--speed", "5m/s", "--duration", "3h", "--pace", "4m30s"],
      testScaleError
        "4 args error"
        "Scale requires exactly 1 quantity, received 4."
        ["--distance", "marathon", "--duration", "3h", "--pace", "4m30s", "--speed", "5m/s"]
    ]
  where
    testScaleError desc expected args =
      testScaleErrorNoFactor desc expected ("-k" : "2" : args)

    testScaleErrorNoFactor desc expected args =
      runException @CommandScaleE desc expected args'
      where
        args' = "scale" : args
