{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Provide distance types.
module Pacer.Data.Distance
  ( -- * Distance
    Distance (..),

    -- ** Aliases
    Meters,
    Kilometers,
    Miles,

    -- ** Functions
    DisplayCustom (..),
    displayBuilderCustom,
    liftDist,
    liftDist2,
    liftDistLeft2,
    forceUnit,
    paceDistance,

    -- ** Distances
    marathon,
    halfMarathon,
    k_10,
    k_5,

    -- * Some Distance
    SomeDistance (..),

    -- ** Functions
    applySomeDist,
    liftSomeDist,
    liftSomeDist2,
    liftSomeDistLeft2,

    -- * Units
    DistanceUnit (..),

    -- * Hiding Distance
    HasDistance (..),

    -- * Misc
    roundDec1DropZ,
    roundDec2,
    roundDec2DropZ,
  )
where

import Data.Text qualified as T
import Pacer.Class.Parser (MParser, Parser (parser))
import Pacer.Class.Units (singFactor)
import Pacer.Data.Distance.Units
  ( ConvertDistance (ConvertedDistance, ToConstraints, convertDistance_),
    DistanceUnit (Kilometer, Meter, Mile),
    SDistanceUnit (SKilometer, SMeter, SMile),
    convertDistance,
    convertToMeters,
  )
import Pacer.Prelude
import Text.Megaparsec ((<?>))
import Text.Megaparsec.Char qualified as MPC
import Text.Printf (printf)

-------------------------------------------------------------------------------
--                                  Distance                                 --
-------------------------------------------------------------------------------

-- | Represents a numeric distance with units.
type Distance :: DistanceUnit -> Type -> Type
newtype Distance d a = MkDistance {unDistance :: Positive a}
  deriving stock (Generic)
  deriving newtype (MetricSpace)
  deriving anyclass (NFData)

makeFieldLabelsNoPrefix ''Distance

-------------------------------------------------------------------------------
--                                Base Classes                               --
-------------------------------------------------------------------------------

instance (MetricSpace a, SingI d) => Eq (Distance d a) where
  (==) :: forall e. (SingI e) => Distance e a -> Distance e a -> Bool
  (==) @e = ɛEq ɛ
    where
      ɛ = 1 / singFactor @_ @e

instance (MetricSpace a, Ord a, SingI d) => Ord (Distance d a) where
  dx@(MkDistance x) <= dy@(MkDistance y) = dx == dy || x < y

instance (Show a, SingI d) => Show (Distance d a) where
  showsPrec :: forall e. (SingI e) => Int -> Distance e a -> String -> String
  showsPrec @e i (MkDistance x) =
    showParen
      (i >= 11)
      ( showString "MkDistance "
          . showsPrec 11 x
          . showSpace
          . showsPrec 11 d
      )
    where
      d = fromSingI @_ @e

instance (Display a, SingI d, Toℝ a) => Display (Distance d a) where
  displayBuilder :: forall e. (SingI e) => Distance e a -> TextBuilderLinear
  displayBuilder @e (MkDistance x) =
    mconcat
      [ x',
        " ",
        displayBuilder d
      ]
    where
      d = fromSingI @_ @e

      xDouble = toℝ x
      x' = case d of
        Meter -> displayBuilder $ round @Double @Int xDouble
        Kilometer -> displayBuilder @String $ printf "%.2f" xDouble
        Mile -> displayBuilder @String $ printf "%.2f" xDouble

-------------------------------------------------------------------------------
--                                   Algebra                                 --
-------------------------------------------------------------------------------

instance (ASemigroup a) => ASemigroup (Distance d a) where
  (.+.) = liftDist2 (.+.)

instance (MSemigroup a) => MSemiSpace (Distance d a) (Positive a) where
  MkDistance x .* k = MkDistance (x .*. k)

instance (MGroup a) => MSpace (Distance d a) (Positive a) where
  MkDistance x .% k = MkDistance (x .%. k)

-------------------------------------------------------------------------------
--                                    Units                                  --
-------------------------------------------------------------------------------

instance
  ( Fromℤ a,
    Ord a,
    Semifield a,
    Show a,
    SingI d
  ) =>
  ConvertDistance (Distance d a)
  where
  type ConvertedDistance (Distance d a) e = Distance e a
  type ToConstraints (Distance d a) _ = CUnit

  convertDistance_ :: forall d1 d2. (SingI d1, SingI d2) => Distance d1 a -> Distance d2 a
  convertDistance_ @d1 @d2 = MkDistance . (.%. fromBase) . (.*. toBase) . view #unDistance
    where
      toBase = singFactor @_ @d1
      fromBase = singFactor @_ @d2

instance (SingI d) => HasDistance (Distance d a) where
  type DistanceVal (Distance d a) = Distance d a
  type HideDistance (Distance d a) = SomeDistance a

  distanceUnitOf :: forall e. (SingI e) => Distance e a -> DistanceUnit
  distanceUnitOf @e _ = fromSingI @_ @e

  distanceOf = id

  hideDistance :: forall e. (SingI e) => Distance e a -> SomeDistance a
  hideDistance @e = MkSomeDistance (sing @e)

-------------------------------------------------------------------------------
--                                   Parsing                                 --
-------------------------------------------------------------------------------

-- NOTE: [Distance Parsing]
--
-- No units, simply reuses Double's instances in Parser.hs.
--
-- Normally this is just a wrapper over Double's instance in Parser.hs i.e.
-- a number with no units. However, we also parse some hardcoded strings
-- e.g. marathon.
--
-- See NOTE: [SomeDistance Parsing]

instance
  ( AMonoid a,
    Fromℚ a,
    Parser a,
    Ord a,
    Show a,
    SingI d
  ) =>
  Parser (Distance d a)
  where
  parser =
    distanceParser <&> \case
      DistParseMarathon -> marathon
      DistParseHalfMarathon -> halfMarathon
      DistParseNumeric x -> MkDistance x

-------------------------------------------------------------------------------
--                                    Misc                                   --
-------------------------------------------------------------------------------

liftDist ::
  (Positive a -> Positive b) ->
  Distance d a ->
  Distance d b
liftDist f (MkDistance x) = MkDistance (f x)

liftDist2 ::
  (Positive a -> Positive a -> Positive a) ->
  Distance d a ->
  Distance d a ->
  Distance d a
liftDist2 f (MkDistance x) (MkDistance y) = MkDistance (f x y)

liftDistLeft2 ::
  forall d1 d2 a.
  (Fromℤ a, Ord a, Semifield a, Show a, SingI d1, SingI d2) =>
  (forall d. Distance d a -> Distance d a -> Distance d a) ->
  Distance d1 a ->
  Distance d2 a ->
  Distance d1 a
liftDistLeft2 @d1 f x = f x . convertDistance_ @_ @d1

-- | Custom display builder settings.
data DisplayCustom = MkDisplayCustom
  { -- | If true, leading 1 is dropped.
    dropOne :: Bool,
    -- | If true, drops trailing zeroes on non-ints. Can truncate floats
    -- to ints e.g. 20.00 -> 20.
    dropZeroes :: Bool,
    -- | If true, rounds meters to the nearest Int. Otherwise, rounds to 2
    -- decimal places, taking dropZeroes into account.
    roundMeters :: Bool,
    -- | Whether to separate units by whitespace.
    spaceUnit :: Bool
  }

-- | Custom display builder.
displayBuilderCustom ::
  forall d a.
  ( AMonoid a,
    Fromℤ a,
    MetricSpace a,
    Ord a,
    Show a,
    SingI d,
    Toℝ a
  ) =>
  DisplayCustom ->
  Distance d a ->
  TextBuilderLinear
displayBuilderCustom @d settings dist@(MkDistance d) =
  mconcat
    [ xBuilder,
      spaceTxt,
      displayBuilder dunit
    ]
  where
    MkDisplayCustom {dropOne, dropZeroes, roundMeters, spaceUnit} = settings

    handleMeters
      | roundMeters = roundInt
      | dropZeroes = roundDec2DropZ
      | otherwise = roundDec2

    handleOther =
      if dropZeroes
        then roundDec2DropZ
        else roundDec2

    dunit = distanceUnitOf dist
    distNorm = paceDistance @d

    spaceTxt = if spaceUnit then " " else ""

    xBuilder = case dunit of
      -- Handle meters specifically, potentially rounding to nearest int.
      Meter -> handleMeters xDouble
      -- Km and Mi will drop the quantity if it is the norm (1). Otherwise
      -- they drop tailing zeroes. No space between quantity and units.
      Kilometer ->
        if dropOne && dist == distNorm
          then mempty
          else xDoubleTxt
      Mile ->
        if dropOne && dist == distNorm
          then mempty
          else xDoubleTxt

    xDouble = toℝ d

    xDoubleTxt = handleOther xDouble

roundInt :: ℝ -> TextBuilderLinear
roundInt = displayBuilder @Int . round

roundDec2DropZ :: ℝ -> TextBuilderLinear
roundDec2DropZ =
  displayBuilder
    . dropTrailingZeroes
    . packText
    . printf "%.2f"

roundDec1DropZ :: ℝ -> TextBuilderLinear
roundDec1DropZ =
  displayBuilder
    . dropTrailingZeroes
    . packText
    . printf "%.1f"

roundDec2 :: ℝ -> TextBuilderLinear
roundDec2 =
  displayBuilder
    . packText
    . printf "%.2f"

dropTrailingZeroes :: Text -> Text
dropTrailingZeroes t
  -- If post' is empty then there were no decimals
  | T.null post' = pre
  -- post' could be a single dot (hence should be removed) if t ended in
  -- '.' or trailing zeroes '.000...'.
  | post' == "." = pre
  -- post' is non-trivial, add it back in.
  | otherwise = pre <> post'
  where
    -- pre is everything before the '.'
    -- post is '.' and everything after
    (pre, post) = T.break (== '.') t
    -- post' is post, dropping trailing zeroes
    post' = T.dropWhileEnd (== '0') post

-- | Gives the default distance when creating Paces.
paceDistance ::
  forall d a.
  ( AMonoid a,
    Fromℤ a,
    Ord a,
    Show a,
    SingI d
  ) =>
  Distance d a
paceDistance @d = MkDistance . fromℤ $ case dunit of
  Meter -> 400
  Kilometer -> 1
  Mile -> 1
  where
    dunit = fromSing (sing @d)

-------------------------------------------------------------------------------
--                                SomeDistance                               --
-------------------------------------------------------------------------------

-- | Distance, existentially quantifying the units.
type SomeDistance :: Type -> Type
data SomeDistance a where
  MkSomeDistance :: Sing d -> Distance d a -> SomeDistance a

-------------------------------------------------------------------------------
--                                Base Classes                               --
-------------------------------------------------------------------------------

instance (NFData a) => NFData (SomeDistance a) where
  rnf (MkSomeDistance s d) = s `deepseq` d `deepseq` ()

instance
  ( Fromℤ a,
    MetricSpace a,
    MGroup a,
    Ord a,
    Semifield a,
    Show a
  ) =>
  Eq (SomeDistance a)
  where
  t1 == t2 = convertToMeters t1 == convertToMeters t2

instance
  ( Fromℤ a,
    MetricSpace a,
    MGroup a,
    Ord a,
    Semifield a,
    Show a
  ) =>
  Ord (SomeDistance a)
  where
  t1 <= t2 = convertToMeters t1 <= convertToMeters t2

instance HasField "unSomeDistance" (SomeDistance a) (Positive a) where
  getField (MkSomeDistance _ (MkDistance x)) = x

instance (Show a) => Show (SomeDistance a) where
  showsPrec i (MkSomeDistance u x) =
    showParen
      (i >= 11)
      ( showString "MkSomeDistance "
          . showsPrec 11 u
          . showSpace
          . withSingI u showsPrec 11 x
      )

instance (Display a, Toℝ a) => Display (SomeDistance a) where
  displayBuilder (MkSomeDistance u x) = withSingI u displayBuilder x

-------------------------------------------------------------------------------
--                                   Algebra                                 --
-------------------------------------------------------------------------------

instance
  ( Fromℤ a,
    Ord a,
    Semifield a,
    Show a
  ) =>
  ASemigroup (SomeDistance a)
  where
  (.+.) = liftSomeDist2 (.+.)

instance (MSemigroup a) => MSemiSpace (SomeDistance a) (Positive a) where
  MkSomeDistance u x .* k = MkSomeDistance u (x .* k)

instance (MGroup a) => MSpace (SomeDistance a) (Positive a) where
  MkSomeDistance u x .% k = MkSomeDistance u (x .% k)

-------------------------------------------------------------------------------
--                                    Units                                  --
-------------------------------------------------------------------------------

instance
  ( Fromℤ a,
    Ord a,
    Semifield a,
    Show a
  ) =>
  ConvertDistance (SomeDistance a)
  where
  type ConvertedDistance (SomeDistance a) e = Distance e a
  type ToConstraints (SomeDistance a) _ = CUnit

  convertDistance_ :: (SingI e) => SomeDistance a -> Distance e a
  convertDistance_ (MkSomeDistance s x) = withSingI s convertDistance_ x

instance HasDistance (SomeDistance a) where
  type DistanceVal (SomeDistance a) = SomeDistance a
  type HideDistance (SomeDistance a) = SomeDistance a

  distanceUnitOf (MkSomeDistance sd _) = fromSing sd

  distanceOf = id

  hideDistance = id

-------------------------------------------------------------------------------
--                                   Parsing                                 --
-------------------------------------------------------------------------------

-- NOTE: [SomeDistance Parsing]
--
-- Uses Distance's instance and adds units e.g. '4 km'.
-- See NOTE: [Distance Parsing]
instance
  ( AMonoid a,
    Fromℚ a,
    Ord a,
    Parser a,
    Show a
  ) =>
  Parser (SomeDistance a)
  where
  parser =
    distanceParser >>= \case
      DistParseMarathon -> pure $ MkSomeDistance SKilometer marathon
      DistParseHalfMarathon -> pure $ MkSomeDistance SKilometer halfMarathon
      DistParseNumeric x -> do
        _ <- MPC.space
        unit <- parser

        pure $ case unit of
          Meter -> MkSomeDistance SMeter (MkDistance x)
          Kilometer -> MkSomeDistance SKilometer (MkDistance x)
          Mile -> MkSomeDistance SMile (MkDistance x)

data DistParse a
  = DistParseMarathon
  | DistParseHalfMarathon
  | DistParseNumeric a

-- | Normal parsing w/ special cases
distanceParser :: (Parser a) => MParser (DistParse a)
distanceParser = do
  asum
    [ MPC.string "marathon" $> DistParseMarathon,
      MPC.string "half-marathon" $> DistParseHalfMarathon,
      MPC.string "half" $> DistParseHalfMarathon,
      DistParseNumeric <$> parser <?> "digits_unit"
    ]

-------------------------------------------------------------------------------
--                                    Misc                                   --
-------------------------------------------------------------------------------

applySomeDist ::
  (forall d. (SingI d) => Distance d a -> b) ->
  SomeDistance a ->
  b
applySomeDist f (MkSomeDistance u dist) = withSingI u $ f dist

liftSomeDist ::
  (Fromℤ a, Ord a, Semifield a, Show a) =>
  (forall d. Distance d a -> Distance d b) ->
  SomeDistance a ->
  SomeDistance b
liftSomeDist f x = hideDistance (f $ convertToMeters x)

-- | Lifts a binary 'Distance' function to 'SomeDistance' by converting both
-- arguments to meters.
liftSomeDist2 ::
  (Fromℤ a, Ord a, Semifield a, Show a) =>
  (forall d. Distance d a -> Distance d a -> Distance d a) ->
  SomeDistance a ->
  SomeDistance a ->
  SomeDistance a
liftSomeDist2 f x y =
  hideDistance (convertToMeters x `f` convertToMeters y)

-- | Like 'liftSomeDist2', except we convert to the LHS units.
liftSomeDistLeft2 ::
  (Fromℤ a, Ord a, Semifield a, Show a) =>
  (forall d. Distance d a -> Distance d a -> Distance d a) ->
  SomeDistance a ->
  SomeDistance a ->
  SomeDistance a
liftSomeDistLeft2 f (MkSomeDistance sx x) (MkSomeDistance sy y) =
  withSingI sy $ case sx of
    SMeter -> MkSomeDistance sx (x `f` convertToMeters y)
    SKilometer -> MkSomeDistance sx (x `f` convertDistance Kilometer y)
    SMile -> MkSomeDistance sx (x `f` convertDistance Mile y)

-- NOTE: Values hardcoded rather than multiplied by factor to avoid some
-- (minor) float rounding.
--
-- Also, it might be nice to use TH here instead of the unsafe fromℚ.
-- Alas, typed TH does not work with class constraints, apparently:
--
-- https://stackoverflow.com/a/65406350
--
-- Fleeting attempts with untyped TH do not work either.

-- | Marathon.
marathon :: forall d a. (AMonoid a, Fromℚ a, Ord a, Show a, SingI d) => Distance d a
marathon @d = case sing @d of
  SMeter -> MkDistance $ fromℚ 42_195
  SKilometer -> MkDistance $ fromℚ 42.195
  SMile -> MkDistance $ fromℚ 26.2188

-- | Half marathon.
halfMarathon :: forall d a. (AMonoid a, Fromℚ a, Ord a, Show a, SingI d) => Distance d a
halfMarathon @d = case sing @d of
  SMeter -> MkDistance $ fromℚ 21_097.5
  SKilometer -> MkDistance $ fromℚ 21.0975
  SMile -> MkDistance $ fromℚ 13.1094

-- | 10 km.
k_10 :: forall d a. (AMonoid a, Fromℚ a, Ord a, Show a, SingI d) => Distance d a
k_10 @d = case sing @d of
  SMeter -> MkDistance $ fromℚ 10_000
  SKilometer -> MkDistance $ fromℚ 10
  SMile -> MkDistance $ fromℚ 6.21371

-- | 5 km.
k_5 :: forall d a. (AMonoid a, Fromℚ a, Ord a, Show a, SingI d) => Distance d a
k_5 @d = case sing @d of
  SMeter -> MkDistance $ fromℚ 5_000
  SKilometer -> MkDistance $ fromℚ 5
  SMile -> MkDistance $ fromℚ 3.10686

-- | Alias for 'Distance Meters'.
type Meters a = Distance Meter a

-- | Alias for 'Distance Kilometers'.
type Kilometers a = Distance Kilometer a

-- | Alias for 'Distance Miles'.
type Miles a = Distance Mile a

-- | Changes the distance __without__ doing any conversions. Internal tool
-- intended for forcing a universally quantified value to be a specific
-- distance.
forceUnit :: Distance d a -> Distance e a
forceUnit (MkDistance x) = MkDistance x

-------------------------------------------------------------------------------
--                                Units classes                              --
-------------------------------------------------------------------------------

-- | Class that provides a unified interface for handling distance units.
class HasDistance a where
  type DistanceVal a
  type HideDistance a

  -- | Retrieves the type of distance unit.
  distanceUnitOf :: a -> DistanceUnit

  distanceOf :: a -> DistanceVal a

  -- | Hides the distance unit.
  hideDistance :: a -> HideDistance a

makeFieldLabelsNoPrefix ''DisplayCustom
