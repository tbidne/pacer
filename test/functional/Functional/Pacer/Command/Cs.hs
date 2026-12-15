{-# LANGUAGE QuasiQuotes #-}

module Functional.Pacer.Command.Cs (tests) where

import Functional.Prelude

tests :: IO OsPath -> TestTree
tests getTestDir =
  seqTestGroup
    "Pacer.Command.Cs"
    [ outputTests getTestDir
    ]

outputTests :: IO OsPath -> TestTree
outputTests getTestDir =
  seqTestGroup
    "Output"
    [ basicTests getTestDir,
      medianTests getTestDir,
      safeTests getTestDir,
      unitMetersTests getTestDir,
      unitKilometersTests getTestDir,
      unitMilesTests getTestDir,
      percentile80Tests getTestDir,
      percentile90Tests getTestDir,
      percentile95Tests getTestDir
    ]

basicTests :: IO OsPath -> TestTree
basicTests getTestDir =
  mkTests
    getTestDir
    "Basic"
    [osstr|basic|]
    []

medianTests :: IO OsPath -> TestTree
medianTests getTestDir =
  mkTests
    getTestDir
    "Median"
    [osstr|median|]
    ["--mode", "median"]

safeTests :: IO OsPath -> TestTree
safeTests getTestDir =
  mkTests
    getTestDir
    "Safe"
    [osstr|safe|]
    ["--mode", "safe"]

unitMetersTests :: IO OsPath -> TestTree
unitMetersTests getTestDir =
  mkTests
    getTestDir
    "Unit m"
    [osstr|unit_m|]
    ["--unit", "m"]

unitKilometersTests :: IO OsPath -> TestTree
unitKilometersTests getTestDir =
  mkTests
    getTestDir
    "Unit km"
    [osstr|unit_km|]
    ["--unit", "km"]

unitMilesTests :: IO OsPath -> TestTree
unitMilesTests getTestDir =
  mkTests
    getTestDir
    "Unit mi"
    [osstr|unit_mi|]
    ["--unit", "mi"]

percentile80Tests :: IO OsPath -> TestTree
percentile80Tests getTestDir =
  mkTests
    getTestDir
    "Percentile 80"
    [osstr|percentile_80|]
    ["--percentile", "80"]

percentile90Tests :: IO OsPath -> TestTree
percentile90Tests getTestDir =
  mkTests
    getTestDir
    "Percentile 90"
    [osstr|percentile_90|]
    ["--percentile", "90"]

percentile95Tests :: IO OsPath -> TestTree
percentile95Tests getTestDir =
  mkTests
    getTestDir
    "Percentile 95"
    [osstr|percentile_95|]
    ["--percentile", "95"]

mkTests :: IO OsPath -> TestName -> OsPath -> List String -> TestTree
mkTests getTestDir desc ext args =
  seqTestGroup
    desc
    (zipWith mkTest indices times)
  where
    times =
      [ "15m",
        "20m",
        "25m",
        "30m"
      ]

    indices = show @Int <$> [1, 2 ..]

    mkTest :: String -> String -> TestTree
    mkTest idx time =
      testCsHelper
        (args <> ["--time", time])
        ("Time " <> idx)
        ([osstr|testCs|] <> unsafeEncodeValid idx <> [osstr|_|] <> ext)
        getTestDir

testCsHelper :: List String -> TestName -> OsPath -> IO OsPath -> TestTree
testCsHelper args testDesc testName getTestDir =
  testGoldenParams getTestDir
    $ MkGoldenParams
      { mkArgs = const $ ["cs", "--color", "off"] ++ args,
        outFileName = GoldenOutputLogs,
        testDesc,
        testName
      }
