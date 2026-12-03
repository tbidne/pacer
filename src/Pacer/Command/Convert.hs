-- | Convert functionality.
module Pacer.Command.Convert
  ( handle,
  )
where

import Pacer.Command.Convert.Params (ConvertParamsFinal)
import Pacer.Command.Utils qualified as Utils
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Rate (RateType (RatePace, RateSpeed))
import Pacer.Data.Speed qualified as Speed
import Pacer.Exception qualified as PEx
import Pacer.Prelude

-- | Handles convert command.
handle ::
  forall es a.
  ( Display a,
    Fromℤ a,
    HasCallStack,
    MetricSpace a,
    Ord a,
    Semifield a,
    Show a,
    Terminal :> es,
    Toℚ a
  ) =>
  ConvertParamsFinal a ->
  Eff es Unit
handle params = case params ^. #quantity of
  E31 dist -> do
    when (is (#rate % _Just) params) $ throwM PEx.CommandConvertInvalidRate

    case mUnit of
      Nothing -> Utils.putDisplayLn dist
      Just unit -> case toSing unit of
        SomeSing @_ @e s -> withSingI s $ do
          let dist' = DistU.convertDistance e dist
          Utils.putDisplayLn dist'
  E32 pace -> case params ^. #rate of
    Nothing -> Utils.displayConvert pace mUnit
    Just RatePace -> Utils.displayConvert pace mUnit
    Just RateSpeed -> Utils.displayConvert (Speed.fromSomePace pace) mUnit
  E33 speed -> case params ^. #rate of
    Nothing -> Utils.displayConvert speed mUnit
    Just RatePace -> Utils.displayConvert (Speed.toSomePace speed) mUnit
    Just RateSpeed -> Utils.displayConvert speed mUnit
  where
    mUnit = params ^. #unit
