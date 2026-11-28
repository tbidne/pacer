module Functional.Pacer.Command.Convert (tests) where

import Functional.Prelude
import Pacer.Exception (CommandConvertE)

tests :: TestTree
tests =
  testGroup
    "Pacer.Command.Convert"
    [ convertDistanceTests,
      convertPaceTests,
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
    [ testConvertPace
    ]

testConvertPace :: TestTree
testConvertPace = testCase "Converts pace" $ do
  runMultiArgs mkArgs vals
  where
    mkArgs (p, u) = ["convert", "--pace", p, "-u", u]
    vals =
      zip
        [1 ..]
        [ (("75s /400m", "meters"), "1'15\" /400m"),
          (("75s /400meters", "km"), "3'08\" /km"),
          (("75s /400m", "mi"), "5'02\" /mi"),
          (("4m15s /km", "m"), "1'42\" /400m"),
          (("4m15s /km", "km"), "4'15\" /km"),
          (("4m15s /kilometers", "mi"), "6'50\" /mi"),
          (("8m /2.5km", "mi"), "5'09\" /mi"),
          (("4m15s /mi", "meters"), "1'03\" /400m"),
          (("4m15s /mi", "kilometers"), "2'38\" /km"),
          (("4m15s /miles", "miles"), "4'15\" /mi"),
          (("12m /3mi", "miles"), "4'00\" /mi")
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
        ["--distance", "5 km", "--pace", "4m30s /km"]
    ]
  where
    testConvertError desc expected args =
      runException @CommandConvertE desc expected args'
      where
        args' = "convert" : "-u" : "mi" : args
