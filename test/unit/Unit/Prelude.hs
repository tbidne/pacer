{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Unit.Prelude
  ( module X,

    -- * Hedgehog
    (<=>),
    (~~~),
    (/~~),
    assertDiff,
    annotateUnpack,
    hdiff,
    testProp,
    testProp1,
    testPropMaxN,
    testPropN,

    -- * HUnit
    (@/=?),
    assertErr,

    -- * Golden
    GoldenParams (..),
    testGoldenParams,
    testGoldenParamsOs,

    -- * Parsing
    parseOrDie,
    parseOrDieM,
    parseOrDieM_,

    -- * Constructors
    mkDistanceD,
    mkSomeDistanceD,
    mkDurationD,
    mkPaceD,
    mkSomePaceD,
    mkSpeedD,
    mkSomeSpeedD,

    -- * Misc
    pShowBS,
    rootOsPath,
    rootPath,
  )
where

import FileSystem.IO (writeBinaryFileIO)
import FileSystem.OsPath qualified as FS.OsPath
import Hedgehog as X
  ( Gen,
    Property,
    PropertyName,
    PropertyT,
    Range,
    TestLimit,
    annotate,
    annotateShow,
    assert,
    diff,
    failure,
    forAll,
    property,
    withTests,
    (/==),
    (===),
  )
import Hedgehog qualified as H
import Pacer.Class.IOrd (IEq ((~~)), (/~))
import Pacer.Class.Parser (Parser)
import Pacer.Class.Parser qualified as Parser
import Pacer.Data.Distance as X
  ( Distance (MkDistance),
    DistancePD,
    SomeDistance (MkSomeDistance),
    SomeDistancePD,
  )
import Pacer.Data.Distance.Units (SDistanceUnit)
import Pacer.Data.Duration as X (Duration (MkDuration), DurationPD)
import Pacer.Data.Pace as X (Pace, PacePD, SomePace (MkSomePace), SomePacePD)
import Pacer.Data.Pace qualified as Pace
import Pacer.Data.Rate (Rate (MkRate, distance, duration))
import Pacer.Data.Speed as X
  ( SomeSpeed (MkSomeSpeed),
    SomeSpeedPD,
    Speed (MkSpeed),
    SpeedPD,
  )
import Pacer.Prelude as X hiding (IO)
import System.FilePath (FilePath)
import System.IO as X (IO)
import Test.Tasty as X (TestName, TestTree, askOption, localOption, testGroup)
import Test.Tasty.Golden as X (goldenVsFileDiff)
import Test.Tasty.HUnit as X
  ( Assertion,
    assertBool,
    assertFailure,
    testCase,
    (@=?),
  )
import Test.Tasty.Hedgehog as X (HedgehogTestLimit (HedgehogTestLimit), testPropertyNamed)
import Text.Pretty.Simple qualified as Pretty

data GoldenParams = MkGoldenParams
  { testDesc :: TestName,
    testName :: OsPath,
    runner :: IO ByteString
  }

makeFieldLabelsNoPrefix ''GoldenParams

-- | Concise alias for @testPropertyNamed . property@
testProp :: TestName -> PropertyName -> PropertyT IO Unit -> TestTree
testProp desc name = testPropertyNamed desc name . property

-- | 'testProp' that only runs a single test. Used for when we'd really want
-- HUnit's testCase, but with a better diff.
testProp1 :: TestName -> PropertyName -> PropertyT IO Unit -> TestTree
testProp1 = testPropN 1

-- | If a limit option exists (i.e. either cli --hedgehog-tests or manually
-- setting HedgehogTestLimit), then we take the minimum of limit and the
-- given maxLimit. This allows the following behavior:
--
-- - If a low limit is given (e.g. because we want tests to be fast), use it.
-- - If a higher limit is given, use the maxLimit, so we may end up running
--   more tests than usual, but not so many that the test takes forever.
--
-- Providing no limit means we use the default (100), which is hopefully a
-- reasonable mix of speed / robustness.
testPropMaxN ::
  TestLimit ->
  TestName ->
  PropertyName ->
  PropertyT IO Unit ->
  TestTree
testPropMaxN maxLimit desc name p =
  askOption $ \(HedgehogTestLimit mLimit) ->
    case mLimit of
      -- If no CLI arg is passed, use the default limit.
      Nothing -> testProp desc name p
      -- If a CLI arg is passed, take the min.
      Just cliLimit -> testPropN (min cliLimit maxLimit) desc name p

-- | 'testProp' that runs for specified N times.
testPropN :: TestLimit -> TestName -> PropertyName -> PropertyT IO Unit -> TestTree
testPropN numTests desc name =
  -- NOTE: Have to use localOption here as it overrides withTests. That is,
  -- hedgehog's withTests has NO effect here, so don't use it!
  localOption (HedgehogTestLimit (Just numTests))
    . testProp desc name

annotateUnpack :: Text -> PropertyT IO Unit
annotateUnpack = annotate . unpackText

assertDiff ::
  ( Parser a,
    Show a
  ) =>
  Word8 ->
  Text ->
  (a -> a -> Bool) ->
  Text ->
  PropertyT IO Unit
assertDiff @a i x op y = do
  annotateShow i
  hdiff (parseOrDie @a x) op (parseOrDie y)

-- | Specialization of (===), for lower operator precedence.
(<=>) :: Bool -> Bool -> PropertyT IO Unit
(<=>) = (===)

infix 1 <=>

(~~~) :: (IEq a, Show a) => a -> a -> PropertyT IO Unit
x ~~~ y = H.diff x (~~) y

infix 4 ~~~

(/~~) :: (IEq a, Show a) => a -> a -> PropertyT IO Unit
x /~~ y = H.diff x (/~) y

infix 4 /~~

(@/=?) :: (Eq a, Show a) => a -> a -> Assertion
x @/=? y = assertBool msg (x /= y)
  where
    msg =
      mconcat
        [ show x,
          " == ",
          show y
        ]

infix 1 @/=?

assertErr :: (Show a) => List Char -> Result e a -> Assertion
assertErr _ (Err _) = pure ()
assertErr s (Ok x) = assertFailure err
  where
    err =
      mconcat
        [ s,
          ": Expected Err, received Ok '",
          show x,
          "'"
        ]

parseOrDie :: (HasCallStack, Parser a) => Text -> a
parseOrDie = errorErr . Parser.parse

parseOrDieM :: forall a m. (MonadFail m, Parser a) => Text -> m a
parseOrDieM t = do
  case Parser.parse t of
    Ok r -> pure r
    Err err -> fail err

parseOrDieM_ :: forall a m. (MonadFail m, Parser a) => Text -> m Unit
parseOrDieM_ @a = void . parseOrDieM @a

hdiff :: (Show a, Show b) => a -> (a -> b -> Bool) -> b -> PropertyT IO Unit
hdiff = H.diff

mkDistanceD :: forall t. Double -> DistancePD t
mkDistanceD = MkDistance . unsafePositive

mkSomeDistanceD :: SDistanceUnit d -> Double -> SomeDistancePD
mkSomeDistanceD s = MkSomeDistance s . mkDistanceD

mkDurationD :: Double -> DurationPD
mkDurationD = MkDuration . unsafePositive

mkPaceD :: forall d. Double -> PacePD d
mkPaceD = Pace.fromDuration . MkDuration . unsafePositive

mkSomePaceD :: forall d. SDistanceUnit d -> Double -> SomePacePD
mkSomePaceD s = MkSomePace s . mkPaceD

mkSpeedD :: forall d. Double -> Double -> SpeedPD d
mkSpeedD dist dur =
  MkSpeed
    $ MkRate
      { distance = MkDistance $ unsafePositive dist,
        duration = MkDuration $ unsafePositive dur
      }

mkSomeSpeedD :: forall d. SDistanceUnit d -> Double -> Double -> SomeSpeedPD
mkSomeSpeedD s dist = MkSomeSpeed s . mkSpeedD dist

testGoldenParamsOs :: GoldenParams -> TestTree
testGoldenParamsOs goldenParams = testGoldenParams goldenParams'
  where
    goldenParams' =
      goldenParams
        { testName = goldenParams ^. #testName <> ([osp|_|] <> posixWindowsOsPath)
        }

testGoldenParams :: GoldenParams -> TestTree
testGoldenParams goldenParams =
  goldenDiff (goldenParams ^. #testDesc) goldenPath actualPath $ do
    trySync (goldenParams ^. #runner) >>= \case
      Left err -> writeActualFile $ exToBs err
      Right bs -> writeActualFile bs
  where
    outputPathStart =
      FS.OsPath.unsafeDecode
        $ [ospPathSep|test/unit/goldens|]
        </> (goldenParams ^. #testName)

    exToBs = encodeUtf8 . displayExceptiont

    writeActualFile :: ByteString -> IO Unit
    writeActualFile =
      writeBinaryFileIO (FS.OsPath.unsafeEncode actualPath)
        . (<> "\n")

    actualPath = outputPathStart <> ".actual"
    goldenPath = outputPathStart <> ".golden"

-- Note that an alternative to pretty-simple would be to use aeson's
-- ToJSON and print that. Of course that requires ToJSON instances.
pShowBS :: (Show a) => a -> ByteString
pShowBS = encodeUtf8 . toStrictText . Pretty.pShowOpt opts
  where
    opts =
      Pretty.defaultOutputOptionsNoColor
        { Pretty.outputOptionsIndentAmount = 2
        }

-- See NOTE: [Golden test diffing]
goldenDiff :: TestName -> FilePath -> FilePath -> IO Unit -> TestTree
goldenDiff x = goldenVsFileDiff x diffArgs
  where
    diffArgs ref new =
      [ "git",
        "diff",
        "--exit-code",
        "--color=always",
        "--no-index",
        ref,
        new
      ]

rootOsPath :: OsPath
rootOsPath = toOsPath rootPath

{- ORMOLU_DISABLE -}

rootPath :: Path Abs Dir
rootPath =
#if POSIX
  [absdir|/|]
#else
  [absdir|C:\|]
#endif

{- ORMOLU_ENABLE -}
