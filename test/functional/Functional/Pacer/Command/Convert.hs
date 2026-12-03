module Functional.Pacer.Command.Convert (tests) where

import Functional.Prelude
import Pacer.Exception (CommandConvertE)

tests :: TestTree
tests =
  testGroup
    "Pacer.Command.Convert"
    [ convertDistanceTests,
      convertPaceTests,
      convertSpeedTests,
      argsErrorTests
    ]

convertDistanceTests :: TestTree
convertDistanceTests =
  testGroup
    "Distance"
    [ testConvertDistance
    ]

testConvertDistance :: TestTree
testConvertDistance = testCase "Converts distance" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (d, u) = ["convert", "--distance", d, "-u", u]
    vals =
      zip
        [1 ..]
        [ (("1000 m", "meters"), "1000 m"),
          (("1000 m", "kilometers"), "1.00 km"),
          (("1000 meters", "miles"), "0.62 mi"),
          (("10 km", "m"), "10000 m"),
          (("10 km", "km"), "10.00 km"),
          (("10 kilometers", "mi"), "6.22 mi"),
          (("10 mi", "m"), "16090 m"),
          (("10 mi", "kilometers"), "16.09 km"),
          (("10 miles", "miles"), "10.00 mi")
        ]

convertPaceTests :: TestTree
convertPaceTests =
  testGroup
    "Pace"
    [ testConvertPace,
      testConvertPaceRatePace,
      testConvertPaceRateSpeed
    ]

testConvertPace :: TestTree
testConvertPace = testCase "Converts pace" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (p, u) = ["convert", "--pace", p, "-u", u]
    vals =
      zip
        [1 ..]
        (zip paces pacesExpected)

paces :: List (Tuple2 String String)
paces =
  [ ("75s /400m", "meters"),
    ("75s /400meters", "km"),
    ("75s /400m", "mi"),
    ("4m15s /km", "m"),
    ("4m15s /km", "km"),
    ("4m15s /kilometers", "mi"),
    ("8m /2.5km", "mi"),
    ("4m15s /mi", "meters"),
    ("4m15s /mi", "kilometers"),
    ("4m15s /miles", "miles"),
    ("12m /3mi", "miles")
  ]

pacesExpected :: List Text
pacesExpected =
  [ "1'15\" /400m",
    "3'08\" /km",
    "5'02\" /mi",
    "1'42\" /400m",
    "4'15\" /km",
    "6'50\" /mi",
    "5'09\" /mi",
    "1'03\" /400m",
    "2'38\" /km",
    "4'15\" /mi",
    "4'00\" /mi"
  ]

testConvertPaceRatePace :: TestTree
testConvertPaceRatePace = testCase "Converts pace to pace" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (p, u) = ["convert", "--pace", p, "-u", u, "--rate", "pace"]
    vals =
      zip
        [1 ..]
        (zip paces pacesExpected)

testConvertPaceRateSpeed :: TestTree
testConvertPaceRateSpeed = testCase "Converts pace to speed" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (p, u) = ["convert", "--pace", p, "-u", u, "--rate", "speed"]
    vals =
      zip
        [1 ..]
        (zip paces expected)

    expected =
      [ "5.33 m/s",
        "19.2 km/h",
        "11.93 mi/h",
        "3.92 m/s",
        "14.12 km/h",
        "8.77 mi/h",
        "11.65 mi/h",
        "6.31 m/s",
        "22.72 km/h",
        "14.12 mi/h",
        "15 mi/h"
      ]

convertSpeedTests :: TestTree
convertSpeedTests =
  testGroup
    "Speed"
    [ testConvertSpeed,
      testConvertSpeedRateSpeed,
      testConvertSpeedRatePace
    ]

testConvertSpeed :: TestTree
testConvertSpeed = testCase "Converts speed" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (p, u) = ["convert", "--speed", p, "-u", u]
    vals =
      zip
        [1 ..]
        (zip speeds speedsExpected)

speeds :: List (Tuple2 String String)
speeds =
  [ ("5m/s", "meters"),
    ("5m/s", "km"),
    ("5m/s", "mi"),
    ("15 km/h", "m"),
    ("15 km/h", "kilometers"),
    ("15 km/h", "mi"),
    ("20 mi/h", "m"),
    ("20 mi/h", "km"),
    ("20 mi/h", "miles")
  ]

speedsExpected :: List Text
speedsExpected =
  [ "5 m/s",
    "18 km/h",
    "11.19 mi/h",
    "4.17 m/s",
    "15 km/h",
    "9.32 mi/h",
    "8.94 m/s",
    "32.18 km/h",
    "20 mi/h"
  ]

testConvertSpeedRateSpeed :: TestTree
testConvertSpeedRateSpeed = testCase "Converts speed to speed" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (p, u) = ["convert", "--speed", p, "-u", u, "--rate", "speed"]
    vals =
      zip
        [1 ..]
        (zip speeds speedsExpected)

testConvertSpeedRatePace :: TestTree
testConvertSpeedRatePace = testCase "Converts speed to pace" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (p, u) = ["convert", "--speed", p, "-u", u, "--rate", "pace"]
    vals =
      zip
        [1 ..]
        (zip speeds expected)

    expected =
      [ "1'20\" /400m",
        "3'20\" /km",
        "5'22\" /mi",
        "1'36\" /400m",
        "4'00\" /km",
        "6'26\" /mi",
        "0'45\" /400m",
        "1'52\" /km",
        "3'00\" /mi"
      ]

argsErrorTests :: TestTree
argsErrorTests =
  testGroup
    "General args errors"
    [ testConvertError
        "Empty quantity error"
        "Convert requires exactly 1 quantity, received 0."
        [],
      testConvertError
        "Distance and Pace"
        "Convert requires exactly 1 quantity, received 2."
        ["--distance", "5 km", "--pace", "4m30s /km"],
      testConvertError
        "Distance, Pace, and Speed"
        "Convert requires exactly 1 quantity, received 3."
        ["--distance", "5 km", "--pace", "4m30s /km", "--speed", "5m/s"],
      testConvertError
        "Distance and Rate"
        "--rate is only allowed when converting --pace or --speed."
        ["--distance", "5 km", "--rate", "pace"]
    ]
  where
    testConvertError desc expected args =
      runException @CommandConvertE desc expected args'
      where
        args' = "convert" : "-u" : "mi" : args
