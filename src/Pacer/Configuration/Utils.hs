{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Pacer.Configuration.Utils
  ( -- * Custom types and parsers
    DistancePaceArgs (..),
    dpArgsParser,
    DistanceDurationPaceSpeedArgs (..),
    ddpArgsParser,
    PaceOptUnits,
    paceOptUnitsParserHelp,

    -- * Other Parsers
    distanceUnitParser,
    durationParser,
    rateParser,
    someDistanceParser,
    somePaceParser,
    switchParser,

    -- * Readers
    readOsPath,
    readPath,
    readParseable,

    -- * Commands
    mkCommand,
    mkCommandDesc,
    mkCommandDescChunk,

    -- * Itemize
    itemize,
    itemizeNoLine,

    -- * Misc
    mkHelp,
    mkHelpNoLine,
    mkMultiHelp,
  )
where

import FileSystem.OsPath qualified as OsPath
import Options.Applicative
  ( CommandFields,
    InfoMod,
    Mod,
    OptionFields,
    Parser,
    ReadM,
  )
import Options.Applicative qualified as OA
import Options.Applicative.Help (Chunk (Chunk), Doc)
import Options.Applicative.Help.Chunk qualified as Chunk
import Options.Applicative.Help.Pretty qualified as Pretty
import Pacer.Class.Parser qualified as P
import Pacer.Data.Distance (DistanceUnit, SomeDistance)
import Pacer.Data.Duration (Duration)
import Pacer.Data.Pace (SomePace)
import Pacer.Data.Pace qualified as Pace
import Pacer.Data.Rate (RateType)
import Pacer.Data.Speed (SomeSpeed)
import Pacer.Data.Speed qualified as Speed
import Pacer.Prelude

-- | Represents the pace. For some conversions, the units are optional,
-- hence we only require the underlying Duration (a Pace is just a duration
-- with a unit, after all).
--
-- It is arguably simpler to require a unit for pace, and make the user
-- use --duration for when they don't want a unit (e.g. convert or scale).
-- So why do we allow no units? Consider deriving duration:
--
--     derive --distance '10 km' --pace 5m30s
--
-- Requiring the user to type '/km' on the pace is redundant (hence annoying).
-- Furthermore, we cannot replace this with '--duration 5m30s', since that has
-- an entirely different meaning. Therefore it makes sense to have the units
-- optional here, so we might as well make the units optional wherever
-- sensible.
type PaceOptUnits a = Either (SomePace a) (Duration a)

paceOptUnitsParserHelp ::
  forall a.
  ( Fromℚ a,
    Ord a,
    P.Parser a,
    Semifield a,
    Show a
  ) =>
  String ->
  Parser (PaceOptUnits a)
paceOptUnitsParserHelp @a helpTxt =
  OA.option
    read
    ( mconcat
        [ OA.long "pace",
          OA.metavar "TIME[/UNIT]",
          mkHelp helpTxt
        ]
    )
  where
    read :: ReadM (PaceOptUnits a)
    read = do
      s <- OA.str
      case P.parseAll s of
        Ok duration -> pure $ Right duration
        Err err1 -> do
          case P.parseAll s of
            -- See NOTE: [Normalizing rate input]
            Ok pace -> pure $ Left $ Pace.liftSomePace Pace.normalize pace
            Err err2 ->
              fail
                $ mconcat
                  [ "Could not parse pace.\n* Error 1 (without unit):\n",
                    err1,
                    "\n* Error 2 (with unit):\n",
                    err2
                  ]

data DistancePaceArgs a = MkDistancePaceArgs
  { -- | Possible distance.
    mSomeDistance :: Maybe (SomeDistance a),
    -- | Possible pace.
    mSomePace :: Maybe (SomePace a),
    -- | Possible speed.
    mSomeSpeed :: Maybe (SomeSpeed a)
  }
  deriving stock (Eq, Show)

dpArgsParser ::
  forall a.
  ( Fromℚ a,
    Ord a,
    P.Parser a,
    Semifield a,
    Show a
  ) =>
  Parser (DistancePaceArgs a)
dpArgsParser = OA.parserOptionGroup "Quantities:" $ do
  mSomeDistance <- OA.optional someDistanceParser
  mSomePace <- OA.optional somePaceParser
  mSomeSpeed <- OA.optional someSpeedParser

  pure
    $ MkDistancePaceArgs
      { mSomeDistance,
        mSomePace,
        mSomeSpeed
      }

-- | Args for derive and scale. All args are optional, though we require
-- exactly 2 and 1, respectively.
data DistanceDurationPaceSpeedArgs a = MkDistanceDurationPaceSpeedArgs
  { -- | Possible duration.
    mDuration :: Maybe (Duration a),
    -- | Possible pace.
    mPaceOptUnits :: Maybe (PaceOptUnits a),
    -- | Possible distance.
    mSomeDistance :: Maybe (SomeDistance a),
    -- | Possible speed.
    mSomeSpeed :: Maybe (SomeSpeed a)
  }
  deriving stock (Eq, Show)

ddpArgsParser ::
  forall a.
  ( Fromℚ a,
    Ord a,
    P.Parser a,
    Semifield a,
    Show a
  ) =>
  String ->
  Parser (DistanceDurationPaceSpeedArgs a)
ddpArgsParser paceOptUnitsHelp = OA.parserOptionGroup "Quantities:" $ do
  mDuration <- OA.optional durationParser
  mPaceOptUnits <- OA.optional $ paceOptUnitsParserHelp paceOptUnitsHelp
  mSomeDistance <- OA.optional someDistanceParser
  mSomeSpeed <- OA.optional someSpeedParser

  pure
    $ MkDistanceDurationPaceSpeedArgs
      { mDuration,
        mPaceOptUnits,
        mSomeDistance,
        mSomeSpeed
      }

-- REVIEW: Now that we allow paces to include denominators other than 1,
-- should we also allow quantities here i.e. change to Distance?
distanceUnitParser :: Parser DistanceUnit
distanceUnitParser =
  OA.option
    readParseable
    ( mconcat
        [ OA.short 'u',
          OA.long "unit",
          OA.metavar "UNIT",
          OA.completeWith ["km", "kilometers", "m", "meters", "mi", "miles"],
          mkHelp helpTxt
        ]
    )
  where
    helpTxt = "Output unit e.g. 'km', 'miles'."

rateParser :: Parser RateType
rateParser =
  OA.option
    readParseable
    ( mconcat
        [ OA.short 'r',
          OA.long "rate",
          OA.metavar "(pace | speed)",
          OA.completeWith ["pace", "speed"],
          mkHelp helpTxt
        ]
    )
  where
    helpTxt =
      "Converts output rate values (pace or speed) to the given rate type."

durationParser ::
  forall a.
  ( Fromℚ a,
    Ord a,
    Semifield a,
    Show a
  ) =>
  Parser (Duration a)
durationParser =
  OA.option
    readParseable
    ( mconcat
        [ OA.long "duration",
          OA.metavar "TIME",
          mkHelp "A length of time e.g. '1h2m3s', '4:30'."
        ]
    )

someDistanceParser ::
  forall a.
  ( AMonoid a,
    Fromℚ a,
    Ord a,
    P.Parser a,
    Show a
  ) =>
  Parser (SomeDistance a)
someDistanceParser =
  OA.option
    readParseable
    ( mconcat
        [ OA.long "distance",
          OA.metavar "DIST",
          OA.completeWith ["marathon", "half-marathon", "half"],
          mkHelp "A distance with units e.g. '4 km'."
        ]
    )

somePaceParser ::
  forall a.
  ( Fromℚ a,
    Ord a,
    P.Parser a,
    Semifield a,
    Show a
  ) =>
  Parser (SomePace a)
somePaceParser =
  OA.option
    readSomePace
    ( mconcat
        [ OA.long "pace",
          OA.metavar "TIME(/UNIT)",
          mkHelp helpTxt
        ]
    )
  where
    helpTxt = "A pace e.g. '4m30s/km', '1h5m /mi', '4:30/km'."

someSpeedParser ::
  forall a.
  ( Fromℚ a,
    Ord a,
    P.Parser a,
    Semifield a,
    Show a
  ) =>
  Parser (SomeSpeed a)
someSpeedParser =
  OA.option
    readSomeSpeed
    ( mconcat
        [ OA.long "speed",
          OA.metavar "DIST/TIME",
          mkHelpNoLine "A speed e.g. '8m/s', '15km/h'"
        ]
    )

readOsPath :: ReadM OsPath
readOsPath = OA.str >>= OsPath.encodeFail

readPath :: (Exception e) => (OsPath -> Either e (Path b t)) -> ReadM (Path b t)
readPath pathParser = do
  osPath <- readOsPath
  case pathParser osPath of
    Left ex ->
      fail
        $ mconcat
          [ "Failed making path '",
            OsPath.decodeLenient osPath,
            "' absolute: ",
            displayException ex
          ]
    Right x -> pure x

-- In general, we want parseAll when parsing CLI args since we want any extra
-- characters to cause a parse failure.

-- NOTE: [Normalizing rate input]
--
-- All Pace inputs should be normalized.
readSomePace ::
  ( Fromℚ a,
    Ord a,
    P.Parser a,
    Semifield a,
    Show a
  ) =>
  ReadM (SomePace a)
readSomePace = Pace.liftSomePace Pace.normalize <$> readParseable

-- See NOTE: [Normalizing rate input]
readSomeSpeed ::
  ( Fromℚ a,
    Ord a,
    P.Parser a,
    Semifield a,
    Show a
  ) =>
  ReadM (SomeSpeed a)
readSomeSpeed = Speed.liftSomeSpeed Speed.normalize <$> readParseable

readParseable :: (P.Parser a) => ReadM a
readParseable =
  OA.str
    >>= ( P.parseAll >>> \case
            Ok y -> pure y
            Err err -> fail err
        )

switchParser :: Mod OA.OptionFields Bool -> Parser Bool
switchParser mods = OA.option r mods'
  where
    r =
      OA.str >>= \case
        "off" -> pure False
        "on" -> pure True
        other -> fail $ "Unrecognized: " ++ other

    mods' =
      mods
        <> OA.metavar "(on | off)"
        <> OA.completeWith ["on", "off"]

mkCommand :: String -> Parser a -> InfoMod a -> Mod CommandFields a
mkCommand cmdTxt parser helpTxt = OA.command cmdTxt (OA.info parser helpTxt)

mkHelp :: String -> Mod f a
mkHelp s = mkMultiHelp [s]

mkHelpNoLine :: String -> Mod f a
mkHelpNoLine s = mkMultiHelpNoLine [s]

mkMultiHelp :: List String -> Mod f a
mkMultiHelp =
  OA.helpDoc
    . fmap (<> Pretty.hardline)
    . Chunk.unChunk
    . Chunk.vsepChunks
    . fmap Chunk.paragraph

mkMultiHelpNoLine :: List String -> Mod f a
mkMultiHelpNoLine =
  OA.helpDoc
    . Chunk.unChunk
    . Chunk.vsepChunks
    . fmap Chunk.paragraph

mkCommandDesc :: String -> InfoMod a
mkCommandDesc = mkCommandDescChunk . Chunk.paragraph

mkCommandDescChunk :: Chunk Doc -> InfoMod a
mkCommandDescChunk =
  OA.progDescDoc
    . fmap (<> Pretty.hardline)
    . Chunk.unChunk

itemize :: NonEmpty String -> Mod OptionFields a
itemize =
  OA.helpDoc
    . Chunk.unChunk
    . fmap (<> Pretty.line)
    . itemizeHelper

-- | 'itemize' that does not append a trailing newline. Useful for the last
-- option in a group, as groups already start a newline.
itemizeNoLine :: NonEmpty String -> Mod OptionFields a
itemizeNoLine =
  OA.helpDoc
    . Chunk.unChunk
    . itemizeHelper

itemizeHelper :: NonEmpty String -> Chunk Doc
itemizeHelper (intro :| ds) =
  Chunk.vcatChunks
    ( Chunk.paragraph intro
        : (Chunk . Just) Pretty.softline
        : (toItem <$> ds)
    )
  where
    toItem d =
      fmap (Pretty.nest 2)
        . Chunk.paragraph
        $ ("- " <> d)

makeFieldLabelsNoPrefix ''DistancePaceArgs
makeFieldLabelsNoPrefix ''DistanceDurationPaceSpeedArgs
