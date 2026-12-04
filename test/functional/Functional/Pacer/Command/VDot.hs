module Functional.Pacer.Command.VDot (tests) where

import Data.Text qualified as T
import Functional.Prelude
import Pacer.Exception (CommandVDotE)

tests :: TestTree
tests =
  testGroup
    "Pacer.Command.VDot"
    [ testVDotDist,
      testVDotFull,
      testVDotSimple,
      argsErrorTests
    ]

testVDotDist :: TestTree
testVDotDist = testCase "VDot distance" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs args = ["vdot", "--color", "off", "--output"] ++ args
    vals =
      zip
        [1 ..]
        [ (["10km", "--distance", "5km", "--duration", "20m"], "41:28"),
          (["5km", "--distance", "marathon", "--duration", "3h"], "18:48"),
          (["5km", "--distance", "marathon", "--duration", "1h59m30s"], "12:26"),
          (["1mi", "--duration", "30m", "--speed", "3m/s"], "8:14")
        ]

testVDotFull :: TestTree
testVDotFull = testCase "VDot full" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs args = ["vdot", "--color", "off"] ++ args
    vals =
      zip
        [1 ..]
        [ (["--distance", "marathon", "--duration", "3h"], full1)
        ]

    full1 =
      T.intercalate
        "\n"
        [ "V.O2: 53.5",
          "",
          "Distance      | Time    | /km  | /mi",
          "-------------------------------------",
          "Marathon      | 3:00:00 | 4:16 | 6:52",
          "Half Marathon | 1:26:16 | 4:05 | 6:35",
          "15 km         | 59:55   | 4:00 | 6:26",
          "10 km         | 38:59   | 3:54 | 6:16",
          "5 km          | 18:48   | 3:46 | 6:03",
          "3 mi          | 18:07   | 3:45 | 6:02",
          "2 mi          | 11:44   | 3:39 | 5:52",
          "3200 m        | 11:40   | 3:39 | 5:52",
          "3 km          | 10:52   | 3:37 | 5:50",
          "1 mi          | 5:29    | 3:25 | 5:29",
          "1600 m        | 5:27    | 3:24 | 5:29",
          "1500 m        | 5:05    | 3:23 | 5:27"
        ]

testVDotSimple :: TestTree
testVDotSimple = testCase "VDot simple" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs args = ["vdot", "--color", "off", "--output", "simple"] ++ args
    vals =
      zip
        [1 ..]
        [ (["--distance", "5km", "--duration", "20m"], "49.8"),
          (["--distance", "marathon", "--duration", "3h"], "53.5"),
          (["--distance", "marathon", "--duration", "1h59m30s"], "86.5"),
          (["--duration", "30m", "--speed", "3m/s"], "34")
        ]

argsErrorTests :: TestTree
argsErrorTests =
  testGroup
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
        "Duration only error"
        singleArgErr
        ["--duration", "3h"],
      testDeriveError
        "Pace only error"
        singleArgErr
        ["--pace", "4m30s"],
      testDeriveError
        "Pace with duration requires units"
        "Pace requires units when computing vdot with duration."
        ["--duration", "3h", "--pace", "4m30s"],
      testDeriveError
        "Pace and Speed"
        "Only one of --pace or --speed is allowed."
        ["--pace", "5m/km", "--speed", "5m/s"],
      testDeriveError
        "Distance, Duration, Pace"
        threeArgErr
        ["--distance", "marathon", "--duration", "3h", "--pace", "4m30s"],
      testDeriveError
        "Distance, Duration, Speed"
        threeArgErr
        ["--distance", "marathon", "--duration", "3h", "--speed", "5m/s"],
      testDeriveError
        "Distance, Speed, Pace"
        threeArgErr
        ["--distance", "marathon", "--speed", "5m/s", "--pace", "4m30s"],
      testDeriveError
        "Speed, Duration, Pace"
        threeArgErr
        ["--speed", "5m/s", "--duration", "3h", "--pace", "4m30s"],
      testDeriveError
        "Distance, Duration, Pace, Speed"
        "VDot requires exactly 2 quantities, received 4."
        ["--distance", "marathon", "--duration", "3h", "--pace", "4m30s", "--speed", "5m/s"],
      testDeriveError
        "Speed, Duration, Pace"
        threeArgErr
        ["--speed", "5m/s", "--duration", "3h", "--pace", "4m30s"]
    ]
  where
    singleArgErr = "VDot requires exactly 2 quantities, received 1."
    threeArgErr = "VDot requires exactly 2 quantities, received 3."

    testDeriveError desc expected args =
      runException @CommandVDotE desc expected args'
      where
        args' = "vdot" : args
