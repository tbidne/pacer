-- | Derive CLI parsing.
module Pacer.Command.Derive.Args
  ( parser,
  )
where

import Options.Applicative (Parser)
import Options.Applicative qualified as OA
import Pacer.Command.Derive.Params
  ( DeriveParams (MkDeriveParams, quantity, rate, unit),
    DeriveParamsArgs,
  )
import Pacer.Configuration.Utils qualified as Utils
import Pacer.Prelude

-- | Parses derive params.
parser :: Parser DeriveParamsArgs
parser = do
  quantity <- Utils.ddpArgsParser helpTxt
  rate <- OA.optional Utils.rateParser
  unit <- OA.optional Utils.distanceUnitParser
  pure
    $ MkDeriveParams
      { quantity,
        rate,
        unit
      }
  where
    helpTxt =
      mconcat
        [ "A pace e.g. '4m30s/km', '1h5m /mi', '4:30'. If the units are not ",
          "given, we use the distance's units. Only kilometers and miles are ",
          "allowed."
        ]
