{-# LANGUAGE OverloadedLists #-}

module Pacer.Command.Nsm.Args
  ( parser,
  )
where

import Options.Applicative (Parser)
import Options.Applicative qualified as OA
import Pacer.Command.Nsm.Params
  ( NsmParams (MkNsmParams, color, quantity, unit),
    NsmParamsArgs,
  )
import Pacer.Configuration.Utils qualified as Utils
import Pacer.Prelude

-- | Parses nsm params.
parser :: Parser NsmParamsArgs
parser = do
  quantity <- Utils.ddpArgsParser "A pace e.g. '4m30s/km', '1h5m /mi', '4:30'."
  color <- colorParser
  unit <- OA.optional Utils.distanceUnitParser
  pure
    $ MkNsmParams
      { color,
        quantity,
        unit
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
