module Data.OrdI
  ( module Data.OrdI
  , Dict(..)
  ) where

import Data.Constraint
import Data.Type.Ord


liftOrdI :: OrderingI a b -> Either Ordering (Dict (a ~ b))
liftOrdI LTI = Left LT
liftOrdI GTI = Left GT
liftOrdI EQI = Right Dict

