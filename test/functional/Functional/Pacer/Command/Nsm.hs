{-# LANGUAGE QuasiQuotes #-}

module Functional.Pacer.Command.Nsm (tests) where

import Functional.Prelude
import Pacer.Exception (CommandNsmE)

tests :: IO OsPath -> TestTree
tests getTestDir =
  seqTestGroup
    "Pacer.Command.Nsm"
    [ outputTests getTestDir,
      argsErrorTests
    ]

outputTests :: IO OsPath -> TestTree
outputTests getTestDir =
  seqTestGroup
    "Output"
    [ testNsmBasic getTestDir,
      testNsmRespectsUnits getTestDir,
      testNsmConvertsUnit getTestDir,
      testNsmLongPace getTestDir,
      testNsmLongPaceMeters getTestDir,
      testNsmTimeOnly getTestDir
    ]

testNsmBasic :: IO OsPath -> TestTree
testNsmBasic =
  testNsmHelper
    ["--distance", "marathon", "--time", "3h"]
    "Basic output"
    [osstr|testNsmBasic|]

testNsmRespectsUnits :: IO OsPath -> TestTree
testNsmRespectsUnits =
  testNsmHelper
    ["--distance", "5mi", "--time", "35:00"]
    "Respects input unit"
    [osstr|testNsmRespectsUnits|]

testNsmConvertsUnit :: IO OsPath -> TestTree
testNsmConvertsUnit =
  testNsmHelper
    ["--distance", "5km", "--time", "30:00", "-u", "m"]
    "Converts to unit, formats long label"
    [osstr|testNsmConvertsUnit|]

testNsmLongPace :: IO OsPath -> TestTree
testNsmLongPace =
  testNsmHelper
    ["--distance", "5km", "--time", "70:00", "-u", "mi"]
    "Formats with long paces"
    [osstr|testNsmLongPace|]

testNsmLongPaceMeters :: IO OsPath -> TestTree
testNsmLongPaceMeters =
  testNsmHelper
    ["--distance", "5km", "--time", "60:00", "-u", "m"]
    "Formats with long paces and meters"
    [osstr|testNsmLongPaceMeters|]

testNsmTimeOnly :: IO OsPath -> TestTree
testNsmTimeOnly =
  testNsmHelper
    ["--time", "20m"]
    "--time only assumes --distance 5km"
    [osstr|testNsmTimeOnly|]

testNsmHelper :: List String -> TestName -> OsPath -> IO OsPath -> TestTree
testNsmHelper args testDesc testName getTestDir =
  testGoldenParams getTestDir
    $ MkGoldenParams
      { mkArgs = const $ ["nsm", "--color", "off"] ++ args,
        outFileName = GoldenOutputLogs,
        testDesc,
        testName
      }

argsErrorTests :: TestTree
argsErrorTests =
  seqTestGroup
    "General args errors"
    [ testDeriveError
        "Empty args error"
        "Nsm requires exactly 2 quantities, received 0."
        [],
      testDeriveError
        "Distance only error"
        singleArgErr
        ["--distance", "marathon"],
      testDeriveError
        "Pace only error"
        singleArgErr
        ["--pace", "4m30s"],
      testDeriveError
        "Pace with time requires units"
        "Pace requires units when computing nsm with time."
        ["--time", "3h", "--pace", "4m30s"],
      testDeriveError
        "Pace and Speed"
        "Only one of --pace or --speed is allowed."
        ["--pace", "5m/km", "--speed", "5m/s"],
      testDeriveError
        "Distance, Duration, Pace"
        threeArgErr
        ["--distance", "marathon", "--time", "3h", "--pace", "4m30s"],
      testDeriveError
        "Distance, Duration, Speed"
        threeArgErr
        ["--distance", "marathon", "--time", "3h", "--speed", "5m/s"],
      testDeriveError
        "Distance, Speed, Pace"
        threeArgErr
        ["--distance", "marathon", "--speed", "5m/s", "--pace", "4m30s"],
      testDeriveError
        "Speed, Duration, Pace"
        threeArgErr
        ["--speed", "5m/s", "--time", "3h", "--pace", "4m30s"],
      testDeriveError
        "Distance, Duration, Pace, Speed"
        "Nsm requires exactly 2 quantities, received 4."
        ["--distance", "marathon", "--time", "3h", "--pace", "4m30s", "--speed", "5m/s"],
      testDeriveError
        "Speed, Duration, Pace"
        threeArgErr
        ["--speed", "5m/s", "--time", "3h", "--pace", "4m30s"]
    ]
  where
    singleArgErr = "Nsm requires exactly 2 quantities, received 1."
    threeArgErr = "Nsm requires exactly 2 quantities, received 3."

    testDeriveError desc expected args =
      runException @CommandNsmE desc expected args'
      where
        args' = "nsm" : args
