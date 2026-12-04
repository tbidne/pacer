{-# LANGUAGE OverloadedLists #-}

module Pacer.Command.VDot.Args
  ( parser,
  )
where

import Options.Applicative (Parser)
import Options.Applicative qualified as OA
import Pacer.Class.Parser qualified as P
import Pacer.Command.VDot.Params
  ( VDotOutput (VDotOutputDist, VDotOutputFull, VDotOutputSimple),
    VDotParams (MkVDotParams, color, output, quantity),
    VDotParamsArgs,
  )
import Pacer.Configuration.Utils qualified as Utils
import Pacer.Prelude

-- | Parses vdot params.
parser ::
  forall a.
  ( Fromℚ a,
    Ord a,
    P.Parser a,
    Semifield a,
    Show a
  ) =>
  Parser (VDotParamsArgs a)
parser = do
  quantity <- Utils.ddpArgsParser "A pace e.g. '4m30s/km', '1h5m /mi', '4:30'."
  color <- colorParser
  output <- outputParser
  pure
    $ MkVDotParams
      { color,
        output,
        quantity
      }

colorParser :: Parser (Maybe Bool)
colorParser = OA.optional (Utils.switchParser mods)
  where
    mods =
      mconcat
        [ OA.long "color",
          Utils.mkHelp helpTxt
        ]

    helpTxt = "Enables output colors. Defaults to 'on' for --output full."

outputParser ::
  ( AMonoid a,
    Fromℚ a,
    Ord a,
    P.Parser a,
    Show a
  ) =>
  Parser (Maybe (VDotOutput a))
outputParser =
  OA.optional
    $ OA.option
      r
      ( mconcat
          [ OA.long "output",
            OA.metavar "(full | simple | DIST)",
            OA.completeWith ["full", "simple"],
            Utils.itemize
              [ "Output type.",
                "full: Prints a table of equivalent race performances. The default.",
                "simple: Prints vdot score.",
                "DIST: Given a distance, prints the equivalent time performance."
              ]
          ]
      )
  where
    r =
      OA.str @Text >>= \case
        "simple" -> pure VDotOutputSimple
        "full" -> pure VDotOutputFull
        other -> fmap VDotOutputDist $ failErr $ P.parseAll other
