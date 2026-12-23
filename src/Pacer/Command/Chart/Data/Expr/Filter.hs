{-# LANGUAGE UndecidableInstances #-}

-- | Provides filter.
module Pacer.Command.Chart.Data.Expr.Filter
  ( -- * Types
    FilterType (..),

    -- * Filters
    Elem.applyFilterElem,
    Set.applyFilterSet,
  )
where

import Pacer.Class.Parser (Parser (parser))
import Pacer.Command.Chart.Data.Activity.ActivityLabel (Label)
import Pacer.Command.Chart.Data.Activity.ActivityType (ActivityType)
import Pacer.Command.Chart.Data.Expr.Filter.Elem qualified as Elem
import Pacer.Command.Chart.Data.Expr.Filter.Set qualified as Set
import Pacer.Command.Chart.Data.Expr.Ord (FilterOpOrd)
import Pacer.Command.Chart.Data.Time.Moment (Moment)
import Pacer.Data.Distance (SomeDistanceNND, SomeDistancePD)
import Pacer.Data.Duration (DurationPD)
import Pacer.Data.Pace (SomePacePD)
import Pacer.Prelude
import Text.Megaparsec ((<?>))
import Text.Megaparsec.Char qualified as MPC

-------------------------------------------------------------------------------
--                                 FilterType                                --
-------------------------------------------------------------------------------

-- Note that these types should follow our chart's data type i.e. if
-- Activity's distance is fixed to PDouble (it is), then the filter
-- should also be fixed to PDouble.

-- | Ways in which we can filter activities.
data FilterType
  = -- | Filter based on ascent.
    FilterAscent FilterOpOrd SomeDistanceNND
  | -- | Filter based on ascent.
    FilterDescent FilterOpOrd SomeDistanceNND
  | -- | Filter based on distance.
    FilterDistance FilterOpOrd SomeDistancePD
  | -- | Filter based on duration.
    FilterDuration FilterOpOrd DurationPD
  | -- | Filter based on label set.
    FilterLabel (Set.FilterSet "label" Label)
  | -- | Filter based on date.
    FilterDate FilterOpOrd Moment
  | -- | Filter based on pace.
    FilterPace FilterOpOrd SomePacePD
  | -- | Filter based on type.
    FilterType (Elem.FilterElem "type" ActivityType)
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

instance Display FilterType where
  displayBuilder = \case
    FilterAscent op d ->
      mconcat
        [ "ascent ",
          displayBuilder op,
          " ",
          displayBuilder d
        ]
    FilterDescent op d ->
      mconcat
        [ "descent ",
          displayBuilder op,
          " ",
          displayBuilder d
        ]
    FilterDistance op d ->
      mconcat
        [ "distance ",
          displayBuilder op,
          " ",
          displayBuilder d
        ]
    FilterDuration op d ->
      mconcat
        [ "time ",
          displayBuilder op,
          " ",
          displayBuilder d
        ]
    FilterLabel labelsSet -> displayBuilder labelsSet
    FilterDate op m ->
      mconcat
        [ "datetime ",
          displayBuilder op,
          " ",
          displayBuilder m
        ]
    FilterPace op d ->
      mconcat
        [ "pace ",
          displayBuilder op,
          " ",
          displayBuilder d
        ]
    FilterType typeElem -> displayBuilder typeElem

instance Parser FilterType where
  parser =
    asum
      [ FilterLabel <$> parser,
        parseAscent <?> "ascent",
        parseDescent <?> "descent",
        parseDist <?> "distance",
        parseDuration <?> "time",
        parsePace <?> "pace",
        parseDate <?> "datetime",
        FilterType <$> parser
      ]
    where
      parseAscent = parsePred "ascent" FilterAscent
      parseDescent = parsePred "descent" FilterDescent
      parseDate = parsePred "datetime" FilterDate
      parseDist = parsePred "distance" FilterDistance
      parseDuration = parsePred "time" FilterDuration
      parsePace = parsePred "pace" FilterPace

      parsePred s cons = do
        MPC.string s
        MPC.space
        op <- parser
        MPC.space
        d <- parser
        pure $ cons op d
