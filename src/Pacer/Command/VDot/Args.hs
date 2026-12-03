module Pacer.Command.VDot.Args
  ( parser,
  )
where

import Options.Applicative (Parser)
import Options.Applicative qualified as OA
import Pacer.Class.Parser qualified as P
import Pacer.Command.VDot.Params
  ( VDotOutput (VDotOutputFull, VDotOutputSimple),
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
  color <- colorParser
  output <- outputParser
  quantity <- Utils.ddpArgsParser "A pace e.g. '4m30s /km', '1h5m /mi', '4m30'."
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

    helpTxt = "Enables output colors. Defaults to 'on'."

outputParser :: Parser (Maybe VDotOutput)
outputParser =
  OA.optional
    $ OA.option
      r
      ( mconcat
          [ OA.long "output",
            OA.completeWith ["full", "simple"],
            Utils.mkHelp helpTxt
          ]
      )
  where
    helpTxt =
      mconcat
        [ "Output type. Defaults to 'full'. If color is unspecified, then ",
          "'simple' sets color to 'off'."
        ]

    r =
      OA.str >>= \case
        "simple" -> pure VDotOutputSimple
        "full" -> pure VDotOutputFull
        other -> fail $ "Unrecognized: " <> other
