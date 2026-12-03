module Functional.Pacer.Command.Derive (tests) where

import Functional.Prelude
import Pacer.Exception (CommandDeriveE)

tests :: TestTree
tests =
  testGroup
    "Pacer.Command.Derive"
    [ distanceTests,
      durationTests,
      paceTests,
      argsErrorTests
    ]

distanceTests :: TestTree
distanceTests =
  testGroup
    "Distance"
    [ testDeriveToDistance,
      testDeriveToDistanceUnit,
      testDeriveToDistanceRateError
    ]

testDeriveToDistance :: TestTree
testDeriveToDistance = testCase "Derives distance" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (d, Left p) = ["derive", "--duration", d, "--pace", p]
    mkArgs (d, Right s) = ["derive", "--duration", d, "--speed", s]
    vals =
      zip
        [1 ..]
        [ (("2h", Left "80s /400m"), "36000 m"),
          (("2h20s", Left "90s /500m"), "40111 m"),
          (("20m", Left "1s /m"), "1200 m"),
          (("3h", Left "4m30s /km"), "40.00 km"),
          (("2h20s", Left "4m10s /km"), "28.88 km"),
          (("20m", Left "4m /kilometers"), "5.00 km"),
          (("2h30m", Left "5m /mi"), "30.00 mi"),
          (("3h", Left "5m /miles"), "36.00 mi"),
          (("2h", Right "5m/s"), "36000 m"),
          (("2h", Right "10km/h"), "20.00 km"),
          (("2h", Right "8mi/h"), "16.00 mi")
        ]

testDeriveToDistanceUnit :: TestTree
testDeriveToDistanceUnit = testCase "Derives distance with unit" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (du, Left p, u) = ["derive", "--duration", du, "--pace", p, "--unit", u]
    mkArgs (du, Right s, u) = ["derive", "--duration", du, "--speed", s, "--unit", u]
    vals =
      zip
        [1 ..]
        [ (("3h", Left "100s /400m", "m"), "43200 m"),
          (("3h", Left "100s /400m", "km"), "43.20 km"),
          (("3h", Left "100s /400m", "mi"), "26.85 mi"),
          (("3h", Left "4m30s /km", "m"), "40000 m"),
          (("3h", Left "4m30s /km", "km"), "40.00 km"),
          (("3h", Left "4m30s /km", "mi"), "24.86 mi"),
          (("3h", Left "4m30s /mi", "m"), "64360 m"),
          (("3h", Left "4m30s /mi", "km"), "64.36 km"),
          (("3h", Left "4m30s /mi", "mi"), "40.00 mi"),
          (("3h", Right "5m/s", "km"), "54.00 km"),
          (("3h", Right "10km/h", "mi"), "18.65 mi"),
          (("3h", Right "8mi/h", "m"), "38616 m")
        ]

testDeriveToDistanceRateError :: TestTree
testDeriveToDistanceRateError = runException @CommandDeriveE desc expected args
  where
    desc = "Derive distance error with --rate"
    args = ["derive", "--duration", "1h", "--pace", "5m/km", "--rate", "pace"]
    expected = "--rate is only allowed when deriving pace."

durationTests :: TestTree
durationTests =
  testGroup
    "Duration"
    [ testDeriveToDuration,
      testDeriveToDurationUnitError,
      testDeriveToDurationRateError
    ]

testDeriveToDuration :: TestTree
testDeriveToDuration = testCase "Derives duration" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (d, Left p) = ["derive", "--distance", d, "--pace", p]
    mkArgs (d, Right s) = ["derive", "--distance", d, "--speed", s]
    vals =
      zip
        [1 ..]
        [ (("42000 m", Left "4m30s"), "3150h 0'00\""),
          (("42000 m", Left "1m48s /400m"), "3h 9'00\""),
          (("42000 meters", Left "4m30s /km"), "3h 9'00\""),
          (("42000 m", Left "4m30s /mi"), "1h 57'28\""),
          (("42 km", Left "4m30s"), "3h 9'00\""),
          (("42 km", Left "1m48s /400m"), "3h 9'00\""),
          (("42 kilometers", Left "4m30s /km"), "3h 9'00\""),
          (("42 km", Left "4m30s /mi"), "1h 57'28\""),
          (("10 mi", Left "4m30s"), "45'00\""),
          (("10 mi", Left "1m48s /400m"), "1h 12'24\""),
          (("10 miles", Left "4m30s /km"), "1h 12'24\""),
          (("10 mi", Left "4m30s /mi"), "45'00\""),
          (("marathon", Left "5m"), "3h 30'58\""),
          (("marathon", Left "2m /400m"), "3h 30'58\""),
          (("marathon", Left "5m /km"), "3h 30'58\""),
          (("marathon", Left "5m /mi"), "2h 11'07\""),
          (("half-marathon", Left "5m"), "1h 45'29\""),
          (("half", Left "2m /400m"), "1h 45'29\""),
          (("half-marathon", Left "5m /km"), "1h 45'29\""),
          (("half-marathon", Left "5m /mi"), "1h 5'34\""),
          (("10 km", Right "5m/s"), "33'20\""),
          (("10 km", Right "10km/h"), "1h 0'00\""),
          (("10 km", Right "8mi/h"), "46'37\"")
        ]

testDeriveToDurationUnitError :: TestTree
testDeriveToDurationUnitError = runException @CommandDeriveE desc expected args
  where
    desc = "Derive duration error with -u m"
    args = ["derive", "--distance", "marathon", "--pace", "5m", "-u", "km"]
    expected = "--unit is not used when deriving duration."

testDeriveToDurationRateError :: TestTree
testDeriveToDurationRateError = runException @CommandDeriveE desc expected args
  where
    desc = "Derive distance error with --rate"
    args = ["derive", "--distance", "5km", "--speed", "5m/s", "--rate", "speed"]
    expected = "--rate is only allowed when deriving pace."

paceTests :: TestTree
paceTests =
  testGroup
    "Pace"
    [ testDeriveToPace,
      testDeriveToPaceUnit
    ]

testDeriveToPace :: TestTree
testDeriveToPace = testCase "Derives pace" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (di, du, Nothing) = ["derive", "--distance", di, "--duration", du]
    mkArgs (di, du, Just r) = ["derive", "--distance", di, "--duration", du, "--rate", r]
    vals =
      zip
        [1 ..]
        [ (("42 m", "3h30s", Nothing), "28h 39'03\" /400m"),
          (("42 km", "3h30s", Nothing), "4'18\" /km"),
          (("42 mi", "3h30s", Nothing), "4'18\" /mi"),
          (("10 meters", "4h", Nothing), "160h 0'00\" /400m"),
          (("10 kilometers", "4h", Nothing), "24'00\" /km"),
          (("10 miles", "4h", Nothing), "24'00\" /mi"),
          (("marathon", "4h20s", Nothing), "5'42\" /km"),
          (("half-marathon", "3h30s", Nothing), "8'33\" /km"),
          (("15 km", "2h", Just "pace"), "8'00\" /km"),
          (("15 km", "2h", Just "speed"), "7.5 km/h")
        ]

testDeriveToPaceUnit :: TestTree
testDeriveToPaceUnit = testCase "Derives pace with unit" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (di, du, Nothing, u) = ["derive", "--distance", di, "--duration", du, "--unit", u]
    mkArgs (di, du, Just r, u) = ["derive", "--distance", di, "--duration", du, "--unit", u, "--rate", r]
    vals =
      zip
        [1 ..]
        [ (("marathon", "4h20s", Nothing, "m"), "2'17\" /400m"),
          (("marathon", "4h20s", Nothing, "km"), "5'42\" /km"),
          (("marathon", "4h20s", Nothing, "mi"), "9'10\" /mi"),
          (("26.2 miles", "3h", Nothing, "km"), "4'16\" /km"),
          (("26.2 miles", "3h", Nothing, "mi"), "6'52\" /mi"),
          (("marathon", "3h", Nothing, "m"), "1'42\" /400m"),
          (("15 km", "2h", Just "speed", "m"), "2.08 m/s"),
          (("15 km", "2h", Just "speed", "km"), "7.5 km/h"),
          (("15 km", "2h", Just "speed", "mi"), "4.66 mi/h")
        ]

argsErrorTests :: TestTree
argsErrorTests =
  testGroup
    "General args errors"
    [ testDeriveError
        "Empty args error"
        "Derive requires exactly 2 quantities, received 0."
        [],
      testDeriveError
        "Distance only error"
        singleArgErr
        ["--distance", "marathon"],
      testDeriveError
        "Duration only error"
        singleArgErr
        ["--duration", "3h"],
      testDeriveError
        "Pace only error"
        singleArgErr
        ["--pace", "4m30s"],
      testDeriveError
        "Derive distance requires pace units"
        "Deriving distance requires that pace has units."
        ["--duration", "3h", "--pace", "4m30s"],
      testDeriveError
        "Pace and Speed"
        "Only one of --pace or --speed is allowed."
        ["--pace", "5m/km", "--speed", "5m/s"],
      testDeriveError
        "Distance, Duration, Pace"
        "Derive requires exactly 2 quantities, received 3."
        ["--distance", "marathon", "--duration", "3h", "--pace", "4m30s"],
      testDeriveError
        "Distance, Duration, Speed"
        "Derive requires exactly 2 quantities, received 3."
        ["--distance", "marathon", "--duration", "3h", "--speed", "5m/s"],
      testDeriveError
        "Distance, Speed, Pace"
        "Derive requires exactly 2 quantities, received 3."
        ["--distance", "marathon", "--speed", "5m/s", "--pace", "4m30s"],
      testDeriveError
        "Speed, Duration, Pace"
        "Derive requires exactly 2 quantities, received 3."
        ["--speed", "5m/s", "--duration", "3h", "--pace", "4m30s"],
      testDeriveError
        "Distance, Duration, Pace, Speed"
        "Derive requires exactly 2 quantities, received 4."
        ["--distance", "marathon", "--duration", "3h", "--pace", "4m30s", "--speed", "5m/s"]
    ]
  where
    singleArgErr = "Derive requires exactly 2 quantities, received 1."

    testDeriveError desc expected args =
      runException @CommandDeriveE desc expected args'
      where
        args' = "derive" : args
