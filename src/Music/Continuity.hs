module Music.Continuity where

import Data.Foldable
import Data.List (inits, tails)
import Data.Group

nowhere :: Group a => [a] -> [a]
nowhere as = scanl (<>) mempty $ as <> fmap invert as


window :: Monoid a => Int -> [a] -> [a]
window n as = fmap fold $ init $ mconcat
  [ filter ((< n) . length) $ inits as
  , fmap (take n) $ filter ((>= n) . length) $ tails as
  , filter ((< n) . length) $ tails as
  ]


windowG :: Group a => Int -> [a] -> [a]
windowG n as = fmap fold $ init $ mconcat
  [ filter ((< n) . length) $ inits as
  , do
      xs <- fmap (take n) $ filter ((>= n) . length) $ tails as
      (a : _) <- pure xs
      xs : (xs <> [invert a]) : []
  , drop 1 $ filter ((< n) . length) $ tails as
  ]

