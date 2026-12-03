-- | Convert CLI parsing.
module Pacer.Command.Convert.Args
  ( parser,
  )
where

import Options.Applicative (Parser)
import Options.Applicative qualified as OA
import Pacer.Class.Parser qualified as P
import Pacer.Command.Convert.Params
  ( ConvertParams (MkConvertParams, quantity, rate, unit),
    ConvertParamsArgs,
  )
import Pacer.Configuration.Utils qualified as Utils
import Pacer.Prelude

-- | Parse convert args.
parser ::
  forall a.
  ( Fromℚ a,
    Ord a,
    P.Parser a,
    Semifield a,
    Show a
  ) =>
  Parser (ConvertParamsArgs a)
parser = do
  quantity <- Utils.dpArgsParser
  rate <- OA.optional Utils.rateParser
  unit <- OA.optional Utils.distanceUnitParser

  pure
    $ MkConvertParams
      { quantity,
        rate,
        unit
      }
