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
import Pacer.Command.Chart.Args qualified as Chart
import Pacer.Command.Chart.Params qualified as Chart
import Pacer.Command.Convert.Args qualified as Convert
import Pacer.Command.Convert.Params qualified as Convert
import Pacer.Command.Cs.Args qualified as Cs
import Pacer.Command.Cs.Params qualified as Cs
import Pacer.Command.Derive.Args qualified as Derive
import Pacer.Command.Derive.Params qualified as Derive
import Pacer.Command.Nsm.Args qualified as Nsm
import Pacer.Command.Nsm.Params qualified as Nsm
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
data Command p
  = -- | Generate charts
    Chart (Chart.ChartParams p)
  | -- | Converts a quantity.
    Convert (Convert.ConvertParams p)
  | -- | Calculates cs paces.
    Cs (Cs.CsParams p)
  | -- | Given 2 of distance, duration, and pace, derives the 3rd.
    Derive (Derive.DeriveParams p)
  | -- | Calculates nsm paces.
    Nsm (Nsm.NsmParams p)
  | -- | Scales a value.
    Scale (Scale.ScaleParams p)
  | -- | Calculates vdot.
    VDot (VDot.VDotParams p)

type CommandPhaseArgs = Command ConfigPhaseArgs

type CommandPhaseFinal = Command ConfigPhaseFinal

deriving stock instance
  ( Eq (Convert.ConvertParamsF p),
    Eq (Derive.DeriveQuantityF p),
    Eq (Chart.ActivityLabelsPathsF p),
    Eq (Chart.ActivityPathsF p),
    Eq (Chart.BuildDirF p),
    Eq (ConfigPhaseF p Cs.CsMode),
    Eq (ConfigPhaseF p Cs.CsPercentile),
    Eq (ConfigPhaseF p VDot.VDotOutput),
    Eq (ConfigPhaseF p Word16),
    Eq (Chart.MPathF p File),
    Eq (Chart.PathF p Dir),
    Eq (Chart.PathF p File),
    Eq (Scale.ScaleQuantityF p),
    Eq (VDot.ColorF p),
    Eq (VDot.VDotQuantitiesF p)
  ) =>
  Eq (Command p)

deriving stock instance
  ( Show (Convert.ConvertParamsF p),
    Show (Derive.DeriveQuantityF p),
    Show (Chart.ActivityLabelsPathsF p),
    Show (Chart.ActivityPathsF p),
    Show (Chart.BuildDirF p),
    Show (ConfigPhaseF p Cs.CsMode),
    Show (ConfigPhaseF p Cs.CsPercentile),
    Show (ConfigPhaseF p VDot.VDotOutput),
    Show (ConfigPhaseF p Word16),
    Show (Chart.MPathF p File),
    Show (Chart.PathF p Dir),
    Show (Chart.PathF p File),
    Show (Scale.ScaleQuantityF p),
    Show (VDot.ColorF p),
    Show (VDot.VDotQuantitiesF p)
  ) =>
  Show (Command p)

-- | Evolve phase.
evolvePhase ::
  forall env k es.
  ( HasCallStack,
    LoggerNS env k es,
    PathReader :> es,
    Reader LogEnv :> es,
    State CachedPaths :> es
  ) =>
  CommandPhaseArgs ->
  Maybe ConfigWithPath ->
  Eff es CommandPhaseFinal
evolvePhase @env cmd mConfig = case cmd of
  Chart params -> Chart <$> Chart.evolvePhase @env params mConfig
  Convert params -> Convert <$> Convert.evolvePhase params
  Cs params -> Cs <$> Cs.evolvePhase params
  Derive params -> Derive <$> Derive.evolvePhase params
  Nsm params -> Nsm <$> Nsm.evolvePhase params
  Scale params -> Scale <$> Scale.evolvePhase params
  VDot params -> VDot <$> VDot.evolvePhase params

-- | Parse command.
parser :: Parser (Command ConfigPhaseArgs)
parser =
  OA.hsubparser
    ( mconcat
        [ Utils.mkCommand "convert" convertParser convertTxt,
          Utils.mkCommand "derive" deriveParser deriveTxt,
          Utils.mkCommand "scale" scaleParser scaleTxt,
          OA.commandGroup "Basic commands:"
        ]
    )
    <|> OA.hsubparser
      ( mconcat
          [ Utils.mkCommand "cs" csParser csTxt,
            Utils.mkCommand "nsm" nsmParser nsmTxt,
            Utils.mkCommand "vdot" vdotParser vdotTxt,
            OA.commandGroup "Training calculators:",
            OA.hidden
          ]
      )
    <|> OA.hsubparser
      ( mconcat
          [ Utils.mkCommand "chart" chartParser chartTxt,
            OA.commandGroup "Miscellaneous commands:",
            OA.hidden
          ]
      )
  where
    chartTxt =
      Utils.mkCommandDescNoLine
        $ mconcat
          [ "Generates charts based on a chart-requests file and an ",
            "activites file(s). Runs a web-server that serves the charts ",
            "on localhost."
          ]

    convertTxt =
      Utils.mkCommandDesc
        "Converts a quantity. Requires exactly one quantity and the unit."

    csTxt =
      Utils.mkCommandDesc
        $ mconcat
          [ "Approximates 'critical speed' and derived paces from ",
            "a 5km time."
          ]

    deriveTxt =
      Utils.mkCommandDesc
        $ mconcat
          [ "Given two quantities, derives the third. For instance, given a ",
            "distance and a time, derives the pace."
          ]

    nsmTxt =
      Utils.mkCommandDesc
        $ mconcat
          [ "Derives 'norwegian singles method'-style training paces from ",
            "two quantities. If only --time is given, assumes '--distance 5km'."
          ]

    scaleTxt =
      Utils.mkCommandDescNoLine
        "Scales a quantity. Requires exactly one quantity and the scale factor."

    vdotTxt =
      Utils.mkCommandDescNoLine
        $ mconcat
          [ "Derives vdot from two quantities. If only --time is given, assumes ",
            "'--distance 5km'."
          ]

    chartParser = Chart <$> Chart.parser
    convertParser = Convert <$> Convert.parser
    csParser = Cs <$> Cs.parser
    deriveParser = Derive <$> Derive.parser
    nsmParser = Nsm <$> Nsm.parser
    scaleParser = Scale <$> Scale.parser
    vdotParser = VDot <$> VDot.parser
