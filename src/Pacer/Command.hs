{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE UndecidableInstances #-}

module Pacer.Command
  ( -- * Type
    Command (..),
    CommandPhaseArgs,
    CommandPhaseFinal,

    -- * Evolving
    evolvePhase,

    -- * Parsing
    parser,
  )
where

import Options.Applicative (Parser)
import Options.Applicative qualified as OA
import Pacer.Class.Parser qualified as P
import Pacer.Command.Chart.Args qualified as Chart
import Pacer.Command.Chart.Params qualified as Chart
import Pacer.Command.Convert.Args qualified as Convert
import Pacer.Command.Convert.Params qualified as Convert
import Pacer.Command.Derive.Args qualified as Derive
import Pacer.Command.Derive.Params qualified as Derive
import Pacer.Command.Scale.Args qualified as Scale
import Pacer.Command.Scale.Params qualified as Scale
import Pacer.Command.VDot.Args qualified as VDot
import Pacer.Command.VDot.Params qualified as VDot
import Pacer.Configuration.Config (ConfigWithPath)
import Pacer.Configuration.Env.Types (CachedPaths, LogEnv)
import Pacer.Configuration.Phase
  ( ConfigPhase (ConfigPhaseArgs, ConfigPhaseFinal),
    ConfigPhaseF,
  )
import Pacer.Configuration.Utils qualified as Utils
import Pacer.Prelude

-- | Possible commands
data Command p a
  = -- | Generate charts
    Chart (Chart.ChartParams p)
  | -- | Converts a quantity.
    Convert (Convert.ConvertParams p a)
  | -- | Given 2 of distance, duration, and pace, derives the 3rd.
    Derive (Derive.DeriveParams p a)
  | -- | Scales a value.
    Scale (Scale.ScaleParams p a)
  | -- | Calculates vdot.
    VDot (VDot.VDotParams p a)

type CommandPhaseArgs = Command ConfigPhaseArgs

type CommandPhaseFinal = Command ConfigPhaseFinal

deriving stock instance
  ( Eq a,
    Eq (Convert.ConvertParamsF p a),
    Eq (Derive.DeriveQuantityF p a),
    Eq (Chart.ActivityPathsF p),
    Eq (Chart.BuildDirF p),
    Eq (ConfigPhaseF p Bool),
    Eq (ConfigPhaseF p (VDot.VDotOutput a)),
    Eq (ConfigPhaseF p Word16),
    Eq (Chart.MPathF p File),
    Eq (Chart.PathF p Dir),
    Eq (Chart.PathF p File),
    Eq (Scale.ScaleQuantityF p a),
    Eq (VDot.VDotQuantitiesF p a)
  ) =>
  Eq (Command p a)

deriving stock instance
  ( Show a,
    Show (Convert.ConvertParamsF p a),
    Show (Derive.DeriveQuantityF p a),
    Show (Chart.ActivityPathsF p),
    Show (Chart.BuildDirF p),
    Show (ConfigPhaseF p Bool),
    Show (ConfigPhaseF p (VDot.VDotOutput a)),
    Show (ConfigPhaseF p Word16),
    Show (Chart.MPathF p File),
    Show (Chart.PathF p Dir),
    Show (Chart.PathF p File),
    Show (Scale.ScaleQuantityF p a),
    Show (VDot.VDotQuantitiesF p a)
  ) =>
  Show (Command p a)

-- | Evolve phase.
evolvePhase ::
  forall env a k es.
  ( HasCallStack,
    LoggerNS env k es,
    PathReader :> es,
    Reader LogEnv :> es,
    State CachedPaths :> es
  ) =>
  CommandPhaseArgs a ->
  Maybe ConfigWithPath ->
  Eff es (CommandPhaseFinal a)
evolvePhase @env cmd mConfig = case cmd of
  Chart params -> Chart <$> Chart.evolvePhase @env params mConfig
  Convert params -> Convert <$> Convert.evolvePhase params
  Derive params -> Derive <$> Derive.evolvePhase params
  Scale params -> Scale <$> Scale.evolvePhase params
  VDot params -> VDot <$> VDot.evolvePhase params

-- | Parse command.
parser ::
  forall a.
  ( Fromℚ a,
    Ord a,
    P.Parser a,
    Semifield a,
    Show a
  ) =>
  Parser (Command ConfigPhaseArgs a)
parser =
  OA.hsubparser
    ( mconcat
        [ Utils.mkCommand "chart" chartParser chartTxt,
          Utils.mkCommand "convert" convertParser convertTxt,
          Utils.mkCommand "derive" deriveParser deriveTxt,
          Utils.mkCommand "scale" scaleParser scaleTxt,
          Utils.mkCommand "vdot" vdotParser vdotTxt
        ]
    )
  where
    chartTxt =
      Utils.mkCommandDesc
        $ mconcat
          [ "Generates charts based on a chart-requests file and an ",
            "activites file(s). Runs a web-server that serves the charts ",
            "on localhost."
          ]
    convertTxt =
      Utils.mkCommandDesc
        "Converts a quantity. Requires exactly one quantity and the unit."
    deriveTxt =
      Utils.mkCommandDesc
        $ mconcat
          [ "Given two quantities, derives the third. For instance, given a ",
            "distance and a time, derives the pace."
          ]

    scaleTxt =
      Utils.mkCommandDesc
        "Scales a quantity. Requires exactly one quantity and the scale factor."

    vdotTxt = Utils.mkCommandDesc "Calculates vdot from two quantities."

    chartParser = Chart <$> Chart.parser
    convertParser = Convert <$> Convert.parser
    deriveParser = Derive <$> Derive.parser
    scaleParser = Scale <$> Scale.parser
    vdotParser = VDot <$> VDot.parser
