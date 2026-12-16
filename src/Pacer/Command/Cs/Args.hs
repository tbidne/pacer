module Pacer.Command.Cs.Args
  ( parser,
  )
where

import Options.Applicative (Parser)
import Options.Applicative qualified as OA
import Pacer.Command.Cs.Params
  ( CsMode (CsModeMedian, CsModeSafe),
    CsParams (MkCsParams, color, duration, mode, percentile, unit),
    CsParamsArgs,
    CsPercentile (CsPercentile80, CsPercentile90, CsPercentile95),
  )
import Pacer.Configuration.Utils qualified as Utils
import Pacer.Prelude

-- | Parses nsm params.
parser :: Parser CsParamsArgs
parser = do
  duration <- timeParser

  color <- colorParser
  mode <- modeParser
  percentile <- percentileParser
  unit <- OA.optional Utils.distanceUnitParser
  pure
    $ MkCsParams
      { color,
        duration,
        mode,
        percentile,
        unit
      }
  where
    timeParser =
      OA.parserOptionGroup "Quantities:"
        $ Utils.durationParserMods help

    help = Utils.mkHelpNoLine "A 5km time."

colorParser :: Parser (Maybe Bool)
colorParser = OA.optional (Utils.switchParser mods)
  where
    mods =
      mconcat
        [ OA.long "color",
          Utils.mkHelp helpTxt
        ]

    helpTxt = "Enables output colors. Defaults to 'on' for --output full."

modeParser :: Parser (Maybe CsMode)
modeParser =
  OA.optional
    $ OA.option
      r
      ( mconcat
          [ OA.long "mode",
            OA.metavar "(median | safe)",
            OA.completeWith ["median", "safe"],
            Utils.mkHelp helpTxt
          ]
      )
  where
    helpTxt = "Median uses 50th percentile for cs+ and cs-; safe uses 90th. Defaults to 'median'."

    r =
      OA.str >>= \case
        "median" -> pure CsModeMedian
        "safe" -> pure CsModeSafe
        other -> fail $ "Unrecognized: " ++ other

percentileParser :: Parser (Maybe CsPercentile)
percentileParser =
  OA.optional
    $ OA.option
      r
      ( mconcat
          [ OA.long "percentile",
            OA.metavar "(80 | 90 | 95)",
            OA.completeWith ["80", "90", "95"],
            Utils.mkHelp helpTxt
          ]
      )
  where
    helpTxt = "Easy pace confidence. Defaults to '80'."

    r =
      OA.str >>= \case
        "80" -> pure CsPercentile80
        "90" -> pure CsPercentile90
        "95" -> pure CsPercentile95
        other -> fail $ "Unrecognized: " ++ other
