{-# LANGUAGE QuasiQuotes #-}

module Functional.Pacer.Command.VDot (tests) where

import Functional.Prelude
import Pacer.Exception (CommandVDotE)

tests :: IO OsPath -> TestTree
tests getTestDir =
  seqTestGroup
    "Pacer.Command.VDot"
    [ testVDotDist,
      testVDotSimple,
      argsErrorTests,
      vdotFullTests getTestDir
    ]

testVDotDist :: TestTree
testVDotDist = testCase "VDot distance" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs args = ["vdot", "--color", "off", "--output"] ++ args
    vals =
      zip
        [1 ..]
        [ (["10km", "--distance", "5km", "--time", "20m"], "41:28"),
          (["5km", "--distance", "marathon", "--time", "3h"], "18:48"),
          (["5km", "--distance", "marathon", "--time", "1h59m30s"], "12:26"),
          (["1mi", "--time", "30m", "--speed", "3m/s"], "8:14")
        ]

vdotFullTests :: IO OsPath -> TestTree
vdotFullTests getTestDir =
  seqTestGroup
    "VDot full"
    [ testVDotFullBasic getTestDir,
      testVDotFullRespectsUnits getTestDir,
      testVDotFullConvertsUnit getTestDir,
      testVDotFullLongPace getTestDir,
      testVDotFullTimeOnly getTestDir
    ]

testVDotFullBasic :: IO OsPath -> TestTree
testVDotFullBasic =
  testVDotFullHelper
    ["--distance", "marathon", "--time", "3h"]
    "Basic output"
    [osstr|testVDotFullBasic|]

testVDotFullRespectsUnits :: IO OsPath -> TestTree
testVDotFullRespectsUnits =
  testVDotFullHelper
    ["--distance", "5mi", "--time", "35:00"]
    "Respects input unit"
    [osstr|testVDotFullRespectsUnits|]

testVDotFullConvertsUnit :: IO OsPath -> TestTree
testVDotFullConvertsUnit =
  testVDotFullHelper
    ["--distance", "5km", "--time", "30:00", "-u", "m"]
    "Converts to unit, formats long label"
    [osstr|testVDotFullConvertsUnit|]

testVDotFullLongPace :: IO OsPath -> TestTree
testVDotFullLongPace =
  testVDotFullHelper
    ["--distance", "5km", "--time", "70:00", "-u", "mi"]
    "Formats with long paces"
    [osstr|testVDotFullLongPace|]

testVDotFullTimeOnly :: IO OsPath -> TestTree
testVDotFullTimeOnly =
  testVDotFullHelper
    ["--time", "20m"]
    "--time only assumes --distance 5km"
    [osstr|testVDotFullTimeOnly|]

testVDotFullHelper :: List String -> TestName -> OsPath -> IO OsPath -> TestTree
testVDotFullHelper args testDesc testName getTestDir =
  testGoldenParams getTestDir
    $ MkGoldenParams
      { mkArgs = const $ ["vdot", "--color", "off"] ++ args,
        outFileName = GoldenOutputLogs,
        testDesc,
        testName
      }

testVDotSimple :: TestTree
testVDotSimple = testCase "VDot simple" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs args = ["vdot", "--color", "off", "--output", "simple"] ++ args
    vals =
      zip
        [1 ..]
        [ (["--distance", "5km", "--time", "20m"], "49.8"),
          (["--distance", "marathon", "--time", "3h"], "53.5"),
          (["--distance", "marathon", "--time", "1h59m30s"], "86.5"),
          (["--time", "30m", "--speed", "3m/s"], "34")
        ]

argsErrorTests :: TestTree
argsErrorTests =
  seqTestGroup
    "General args errors"
    [ testDeriveError
        "Empty args error"
        "VDot requires exactly 2 quantities, received 0."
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
        "Pace requires units when computing vdot with time."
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
        "VDot requires exactly 2 quantities, received 4."
        ["--distance", "marathon", "--time", "3h", "--pace", "4m30s", "--speed", "5m/s"],
      testDeriveError
        "Speed, Duration, Pace"
        threeArgErr
        ["--speed", "5m/s", "--time", "3h", "--pace", "4m30s"]
    ]
  where
    singleArgErr = "VDot requires exactly 2 quantities, received 1."
    threeArgErr = "VDot requires exactly 2 quantities, received 3."

    testDeriveError desc expected args =
      runException @CommandVDotE desc expected args'
      where
        args' = "vdot" : args
