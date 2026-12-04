-- | Scale functionality.
module Pacer.Command.Scale
  ( handle,
  )
where

import Pacer.Command.Scale.Params
  ( ScaleParamsFinal,
    ScaleQuantity
      ( ScaleDistance,
        ScaleDuration,
        ScalePace,
        ScaleSpeed
      ),
  )
import Pacer.Command.Utils qualified as Utils
import Pacer.Data.Distance (SomeDistance)
import Pacer.Data.Distance.Units qualified as DistU
import Pacer.Data.Duration (Duration)
import Pacer.Data.Duration qualified as Dur
import Pacer.Data.Pace (SomePace)
import Pacer.Data.Rate (RateType (RatePace, RateSpeed))
import Pacer.Data.Speed (SomeSpeed)
import Pacer.Data.Speed qualified as Speed
import Pacer.Exception qualified as PEx
import Pacer.Prelude

-- | Handles scale command.
handle ::
  forall es a.
  ( Display a,
    Field a,
    Fromℚ a,
    HasCallStack,
    MetricSpace a,
    Ord a,
    Show a,
    Terminal :> es,
    Toℚ a
  ) =>
  ScaleParamsFinal a ->
  Eff es Unit
handle @es @a params = case params ^. #quantity of
  ScaleDistance dist -> handleDist dist
  ScaleDuration duration -> handleDuration duration
  ScalePace paceOptUnits -> handlePace paceOptUnits
  ScaleSpeed speed -> handleSpeed speed
  where
    handleDist :: SomeDistance a -> Eff es Unit
    handleDist dist = do
      when (is (#rate % _Just) params) $ throwM PEx.CommandScaleInvalidRate

      factor <- requireFactor $ params ^. #factor
      let distScaled = dist .* factor
      case params ^. #unit of
        Nothing -> Utils.putDisplayLn distScaled
        Just unit -> case toSing unit of
          SomeSing @_ @e s -> withSingI s $ do
            let distScaled' = DistU.convertDistance e distScaled
            Utils.putDisplayLn distScaled'

    handleDuration :: Duration a -> Eff es Unit
    handleDuration duration = do
      when (is (#rate % _Just) params) $ throwM PEx.CommandScaleInvalidRate
      when (is (#unit % _Just) params) $ throwM PEx.CommandScaleDurationUnit

      factor <- requireFactor $ params ^. #factor

      Utils.putDisplayLn $ duration .* factor

    handlePace :: Either (SomePace a) (Duration a) -> Eff es Unit
    handlePace paceOptUnits =
      case paceOptUnits of
        Left pace -> do
          let convFunction sp = Utils.convert sp (params ^. #unit)
          case scaleFactor pace of
            Left p ->
              displayConvert
                (MkDisplayable . convFunction)
                (MkDisplayable . Speed.fromSomePace . convFunction)
                id
                (params ^. #rate == Just RateSpeed)
                p
            Right ps ->
              displayConvert
                (MkDisplayable . convFunction)
                (MkDisplayable . MkAlignSpeed . Speed.fromSomePace . convFunction)
                (\k -> MkRateList . fmap (second k))
                (params ^. #rate == Just RateSpeed)
                ps
        Right duration -> do
          when (is (#unit % _Just) params) $ do
            let example = Dur.toTimeString duration <> " /km"
            throwM $ PEx.CommandScalePaceUnitNoUnit example

          when (is (#rate % _Just) params) $ do
            let example = Dur.toTimeString duration <> " /km"
            throwM $ PEx.CommandScalePaceRateNoUnit example

          case scaleFactor duration of
            Left p -> Utils.putDisplayLn p
            Right ps -> handleDisplayPaces ps

    handleSpeed :: SomeSpeed a -> Eff es Unit
    handleSpeed speed = do
      let convFunction sp = Utils.convert sp (params ^. #unit)
      case scaleFactor speed of
        Left p ->
          displayConvert
            (MkDisplayable . convFunction)
            (MkDisplayable . Speed.toSomePace . convFunction)
            id
            (params ^. #rate == Just RatePace)
            p
        Right ps ->
          displayConvert
            (MkDisplayable . MkAlignSpeed . convFunction)
            (MkDisplayable . Speed.toSomePace . convFunction)
            (\k -> MkRateList . fmap (second k))
            (params ^. #rate == Just RatePace)
            ps

    displayConvert ::
      forall t b r.
      (Display r) =>
      -- Normal conversion function e.g. (SomePace a -> SomePace a).
      -- Actually (SomePace a -> Displayable).
      t ->
      -- Swapped conversion function e.g. (SomePace a -> SomeSpeed a).
      -- Actually (SomePace a -> Displayable).
      t ->
      -- Lifts our conversion function into one that acts on the input, b
      -- to some Displayable output, r.
      (t -> b -> r) ->
      -- If true, uses the swap convert. Otherwise uses the normal convert.
      Bool ->
      -- Input e.g. SomePace, SomeSpeed, [(TextBuilderLinear, SomeSpeed a)].
      b ->
      Eff es Unit
    displayConvert convNormal convSwap k = \case
      True -> Utils.putDisplayLn . k convSwap
      False -> Utils.putDisplayLn . k convNormal

    handleDisplayPaces :: forall x. (Display x) => List (Tuple2 TextBuilderLinear x) -> Eff es Unit
    handleDisplayPaces = putTextLn . display . MkRateList

    -- Handle the scale factor, either by multiplying it or using our
    -- built-ins.
    scaleFactor :: forall x. (MSemiSpace x (Positive a)) => x -> Either x (List (Tuple2 TextBuilderLinear x))
    scaleFactor val = case params ^. #factor of
      Just k -> Left (val .* k)
      Nothing -> Right (second (val .*) <$> paceFactors)

    -- Would be nice to do this with TH, but sadly typeclasses strike again.
    paceFactors :: List (Tuple2 TextBuilderLinear (Positive a))
    paceFactors =
      second (unsafePositive . fromℚ)
        <$> [ ("0.80: ", 0.80),
              ("0.85: ", 0.85),
              ("0.90: ", 0.90),
              ("0.95: ", 0.95),
              ("1.00: ", 1.00),
              ("1.05: ", 1.05),
              ("1.10: ", 1.10),
              ("1.15: ", 1.15),
              ("1.20: ", 1.20)
            ]

requireFactor :: Maybe (Positive a) -> Eff es (Positive a)
requireFactor = \case
  Just k -> pure k
  Nothing -> throwM PEx.CommandScaleFactorRequired

-------------------------------------------------------------------------------
--                               Display helpers                             --
-------------------------------------------------------------------------------

-- | Align speed is used for when we are printing multiple speeds i.e. there
-- is no factor, and the final result is speeds. By default, Speed truncates
-- trailing zeroes, but this looks messy with multiple values as the results
-- will be unaligned.
--
-- This type uses a different builder which always prints out the full
-- 2-decimal value, hence we have alignment.
newtype AlignSpeed a = MkAlignSpeed (SomeSpeed a)

instance
  ( AMonoid a,
    Display a,
    Fromℤ a,
    MetricSpace a,
    MSemigroup a,
    Ord a,
    Show a,
    Toℚ a
  ) =>
  Display (AlignSpeed a)
  where
  displayBuilder (MkAlignSpeed speed) = Speed.applySomeSpeed Speed.displayBuilderFull speed

-- | Adds Display instance for a list.
newtype RateList a = MkRateList (List (Tuple2 TextBuilderLinear a))

instance (Display a) => Display (RateList a) where
  displayBuilder (MkRateList xs) =
    intercalateBuilder "\n" $ displayPaces <$> xs
    where
      displayPaces (s, p) = s <> displayBuilder p

intercalateBuilder :: TextBuilderLinear -> List TextBuilderLinear -> TextBuilderLinear
intercalateBuilder c = go
  where
    go [] = mempty
    go [x] = x
    go (x1 : x2 : xs) = x1 <> c <> go (x2 : xs)

-- | Existential for Display.
data Displayable where
  MkDisplayable :: forall a. (Display a) => a -> Displayable

instance Display Displayable where
  displayBuilder (MkDisplayable x) = displayBuilder x
