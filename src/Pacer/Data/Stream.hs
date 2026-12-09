module Pacer.Data.Stream
  ( Stream (..),
    toList,
    zipL,
  )
where

import Pacer.Prelude (List, Tuple2)

data Stream a = a :> ~(Stream a)

infixr 5 :>

toList :: Stream a -> List a
toList (x :> xs) = x : toList xs

zipL :: Stream a -> List b -> List (Tuple2 a b)
zipL _ [] = []
zipL (x :> xs) (y : ys) = (x, y) : zipL xs ys
