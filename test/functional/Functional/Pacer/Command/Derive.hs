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
      testDeriveToDistanceUnit
    ]

testDeriveToDistance :: TestTree
testDeriveToDistance = testCase "Derives distance" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (d, p) = ["derive", "--duration", d, "--pace", p]
    vals =
      zip
        [1 ..]
        [ (("2h", "80s /400m"), "36000 m"),
          (("2h20s", "90s /500m"), "40111 m"),
          (("20m", "1s /m"), "1200 m"),
          (("3h", "4m30s /km"), "40.00 km"),
          (("2h20s", "4m10s /km"), "28.88 km"),
          (("20m", "4m /kilometers"), "5.00 km"),
          (("2h30m", "5m /mi"), "30.00 mi"),
          (("3h", "5m /miles"), "36.00 mi")
        ]

testDeriveToDistanceUnit :: TestTree
testDeriveToDistanceUnit = testCase "Derives distance with unit" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (du, p, u) = ["derive", "--duration", du, "--pace", p, "--unit", u]
    vals =
      zip
        [1 ..]
        [ (("3h", "100s /400m", "m"), "43200 m"),
          (("3h", "100s /400m", "km"), "43.20 km"),
          (("3h", "100s /400m", "mi"), "26.85 mi"),
          (("3h", "4m30s /km", "m"), "40000 m"),
          (("3h", "4m30s /km", "km"), "40.00 km"),
          (("3h", "4m30s /km", "mi"), "24.86 mi"),
          (("3h", "4m30s /mi", "m"), "64360 m"),
          (("3h", "4m30s /mi", "km"), "64.36 km"),
          (("3h", "4m30s /mi", "mi"), "40.00 mi")
        ]

durationTests :: TestTree
durationTests =
  testGroup
    "Duration"
    [ testDeriveToDuration,
      testDeriveToDurationUnitError
    ]

testDeriveToDuration :: TestTree
testDeriveToDuration = testCase "Derives duration" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (d, p) = ["derive", "--distance", d, "--pace", p]
    vals =
      zip
        [1 ..]
        [ (("42000 m", "4m30s"), "3150h 0'00\""),
          (("42000 m", "1m48s /400m"), "3h 9'00\""),
          (("42000 meters", "4m30s /km"), "3h 9'00\""),
          (("42000 m", "4m30s /mi"), "1h 57'28\""),
          (("42 km", "4m30s"), "3h 9'00\""),
          (("42 km", "1m48s /400m"), "3h 9'00\""),
          (("42 kilometers", "4m30s /km"), "3h 9'00\""),
          (("42 km", "4m30s /mi"), "1h 57'28\""),
          (("10 mi", "4m30s"), "45'00\""),
          (("10 mi", "1m48s /400m"), "1h 12'24\""),
          (("10 miles", "4m30s /km"), "1h 12'24\""),
          (("10 mi", "4m30s /mi"), "45'00\""),
          (("marathon", "5m"), "3h 30'58\""),
          (("marathon", "2m /400m"), "3h 30'58\""),
          (("marathon", "5m /km"), "3h 30'58\""),
          (("marathon", "5m /mi"), "2h 11'07\""),
          (("half-marathon", "5m"), "1h 45'29\""),
          (("half", "2m /400m"), "1h 45'29\""),
          (("half-marathon", "5m /km"), "1h 45'29\""),
          (("half-marathon", "5m /mi"), "1h 5'34\"")
        ]

testDeriveToDurationUnitError :: TestTree
testDeriveToDurationUnitError = runException @CommandDeriveE desc expected args
  where
    desc = "Derive duration error with -u m"
    args = ["derive", "--distance", "marathon", "--pace", "5m", "-u", "km"]
    expected = "--unit is not used when deriving duration."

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
    mkArgs (di, du) = ["derive", "--distance", di, "--duration", du]
    vals =
      zip
        [1 ..]
        [ (("42 m", "3h30s"), "28h 39'03\" /400m"),
          (("42 km", "3h30s"), "4'18\" /km"),
          (("42 mi", "3h30s"), "4'18\" /mi"),
          (("10 meters", "4h"), "160h 0'00\" /400m"),
          (("10 kilometers", "4h"), "24'00\" /km"),
          (("10 miles", "4h"), "24'00\" /mi"),
          (("marathon", "4h20s"), "5'42\" /km"),
          (("half-marathon", "3h30s"), "8'33\" /km")
        ]

testDeriveToPaceUnit :: TestTree
testDeriveToPaceUnit = testCase "Derives pace with unit" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (di, du, u) = ["derive", "--distance", di, "--duration", du, "--unit", u]
    vals =
      zip
        [1 ..]
        [ (("marathon", "4h20s", "m"), "2'17\" /400m"),
          (("marathon", "4h20s", "km"), "5'42\" /km"),
          (("marathon", "4h20s", "mi"), "9'10\" /mi"),
          (("26.2 miles", "3h", "km"), "4'16\" /km"),
          (("26.2 miles", "3h", "mi"), "6'52\" /mi"),
          (("marathon", "3h", "m"), "1'42\" /400m")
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
        "3 args error"
        "Derive requires exactly 2 quantities, received 3."
        ["--distance", "marathon", "--duration", "3h", "--pace", "4m30s"]
    ]
  where
    singleArgErr = "Derive requires exactly 2 quantities, received 1."

    testDeriveError desc expected args =
      runException @CommandDeriveE desc expected args'
      where
        args' = "derive" : args
