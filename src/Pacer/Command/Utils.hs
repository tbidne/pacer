module Pacer.Command.Utils
  ( convert,
    displayConvert,
    putDisplayLn,
    foldlFlip',
  )
where

import Pacer.Data.Distance (HasDistance (HideDistance, hideDistance))
import Pacer.Data.Distance.Units
  ( ConvertDistance (ConvertedDistance, ToConstraints),
    DistanceUnit (Kilometer, Meter, Mile),
    convertDistance,
  )
import Pacer.Prelude

displayConvert ::
  ( ConvertDistance x,
    Display x,
    HasCallStack,
    HasDistance (ConvertedDistance x Meter),
    HasDistance (ConvertedDistance x Kilometer),
    HasDistance (ConvertedDistance x Mile),
    HideDistance (ConvertedDistance x Meter) ~ x,
    HideDistance (ConvertedDistance x Kilometer) ~ x,
    HideDistance (ConvertedDistance x Mile) ~ x,
    Terminal :> es,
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
    HasDistance (ConvertedDistance x Meter),
    HasDistance (ConvertedDistance x Kilometer),
    HasDistance (ConvertedDistance x Mile),
    HideDistance (ConvertedDistance x Meter) ~ x,
    HideDistance (ConvertedDistance x Kilometer) ~ x,
    HideDistance (ConvertedDistance x Mile) ~ x,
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

foldlFlip' :: (Foldable t) => b -> t a -> (b -> a -> b) -> b
foldlFlip' acc xs f = foldl' f acc xs
