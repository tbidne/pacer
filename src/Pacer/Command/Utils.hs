{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Pacer.Command.Utils
  ( convert,
    displayConvert,
    putDisplayLn,

    -- * Table formatting
    formatTable2,
    formatTable3,

    -- ** Coloring
    ColorFn (..),
    mkColorFn,
    Color (Blue, Green, Magenta, Red),
  )
where

import Data.List qualified as L
import Data.Text qualified as T
import Pacer.Data.Distance (DistanceUnit (Foot), HasDistance (HideDistance, hideDistance))
import Pacer.Data.Distance.Units
  ( ConvertDistance (ConvertedDistance, ToConstraints),
    DistanceUnit (Kilometer, Meter, Mile),
    convertDistance,
  )
import Pacer.Data.Stream (Stream ((:>)))
import Pacer.Data.Stream qualified as Stream
import Pacer.Prelude

displayConvert ::
  ( ConvertDistance x,
    Display x,
    HasCallStack,
    HasDistance (ConvertedDistance x Foot),
    HasDistance (ConvertedDistance x Meter),
    HasDistance (ConvertedDistance x Kilometer),
    HasDistance (ConvertedDistance x Mile),
    HideDistance (ConvertedDistance x Foot) ~ x,
    HideDistance (ConvertedDistance x Meter) ~ x,
    HideDistance (ConvertedDistance x Kilometer) ~ x,
    HideDistance (ConvertedDistance x Mile) ~ x,
    Terminal :> es,
    ToConstraints x Foot,
    ToConstraints x Meter,
    ToConstraints x Kilometer,
    ToConstraints x Mile
  ) =>
  x ->
  Maybe DistanceUnit ->
  Eff es Unit
displayConvert v = putDisplayLn . convert v

convert ::
  ( ConvertDistance x,
    HasDistance (ConvertedDistance x Foot),
    HasDistance (ConvertedDistance x Meter),
    HasDistance (ConvertedDistance x Kilometer),
    HasDistance (ConvertedDistance x Mile),
    HideDistance (ConvertedDistance x Foot) ~ x,
    HideDistance (ConvertedDistance x Meter) ~ x,
    HideDistance (ConvertedDistance x Kilometer) ~ x,
    HideDistance (ConvertedDistance x Mile) ~ x,
    ToConstraints x Foot,
    ToConstraints x Meter,
    ToConstraints x Kilometer,
    ToConstraints x Mile
  ) =>
  x ->
  Maybe DistanceUnit ->
  x
convert v = \case
  Nothing -> v
  Just unit -> case unit of
    Foot -> hideDistance $ convertDistance Foot v
    Meter -> hideDistance $ convertDistance Meter v
    Kilometer -> hideDistance $ convertDistance Kilometer v
    Mile -> hideDistance $ convertDistance Mile v

putDisplayLn ::
  forall a es.
  ( Display a,
    HasCallStack,
    Terminal :> es
  ) =>
  a ->
  Eff es Unit
putDisplayLn = putTextLn . display

formatTable2 :: ColorFn -> NonEmpty (Tuple2 Text Text) -> Text
formatTable2 colorFn@(MkColorFn cfn) allRows@(h :| ds) =
  T.intercalate "\n" $ header : headerLine : body
  where
    header = mkRow (Green, h)
    headerLine = mkHyphenLine colorFn [max1, max2]
    body = mkRow <$> L.zip (Stream.toList colorStream) ds

    mkRow (color, (c1, c2)) =
      cfn color
        $ mconcat
          [ rpadN max1 c1,
            " | ",
            c2
          ]

    (cs1, cs2) = unzipNE allRows
    max1 = findMax cs1
    max2 = findMax cs2

formatTable3 :: ColorFn -> NonEmpty (Tuple3 Text Text Text) -> Text
formatTable3 colorFn@(MkColorFn cfn) allRows@(h :| ds) =
  T.intercalate "\n" $ header : headerLine : body
  where
    header = mkRow (Green, h)
    headerLine = mkHyphenLine colorFn [max1, max2, max3]

    body = mkRow <$> L.zip (Stream.toList colorStream) ds

    mkRow (color, (c1, c2, c3)) =
      cfn color
        $ mconcat
          [ rpadN max1 c1,
            " | ",
            rpadN max2 c2,
            " | ",
            c3
          ]

    (cs1, cs2, cs3) = unzipNE3 allRows
    max1 = findMax cs1
    max2 = findMax cs2
    max3 = findMax cs3

mkHyphenLine :: ColorFn -> List Int -> Text
mkHyphenLine (MkColorFn cfn) maxes = cfn Green $ T.replicate hyphenLen "-"
  where
    hyphenLen = mkHyphenLen maxes

mkHyphenLen :: List Int -> Int
mkHyphenLen maxes = L.sum maxes + sepLen
  where
    numCols = length maxes
    -- Number of cols - 1 * 3 accounts for each sep i.e. " | "
    sepLen = 3 * (numCols - 1)

findMax :: NonEmpty Text -> Int
findMax = foldl' (\(!prev) t -> max prev (T.length t)) 0

rpadN :: Int -> Text -> Text
rpadN n txt =
  let diff = n - T.length txt
   in if diff > 0
        then txt <> T.replicate diff " "
        else txt

data Color
  = Blue
  | Green
  | Magenta
  | Red

colorToCode :: Color -> Text
colorToCode = \case
  Blue -> "\ESC[34m"
  Green -> "\ESC[32m"
  Magenta -> "\ESC[35m"
  Red -> "\ESC[31m"

colorStream :: Stream Color
colorStream = Blue :> Magenta :> colorStream

newtype ColorFn = MkColorFn
  { unColorFn :: Color -> Text -> Text
  }

mkColorFn :: Bool -> ColorFn
mkColorFn True = MkColorFn $ \c t -> colorToCode c <> t <> "\ESC[0m"
mkColorFn False = MkColorFn $ const id

unzipNE :: NonEmpty (Tuple2 a b) -> Tuple2 (NonEmpty a) (NonEmpty b)
unzipNE ((a, b) :| xs) = (a :| as, b :| bs)
  where
    (as, bs) = L.unzip xs

unzipNE3 :: NonEmpty (Tuple3 a b c) -> Tuple3 (NonEmpty a) (NonEmpty b) (NonEmpty c)
unzipNE3 ((a, b, c) :| xs) = (a :| as, b :| bs, c :| cs)
  where
    (as, bs, cs) = L.unzip3 xs

makeFieldLabelsNoPrefix ''ColorFn
