module Ex.BlogPost where

import Data.Foldable
import DenoMusic.Play
import FRP
import Music.Harmony
import Music.Types
import DenoMusic.Notation


motif3 :: Horizontal r () (Note 3) ()
motif3 = do
  traverse_ (hit (1/4)) $ fmap fromIntegral [0..14]

main :: IO ()
main = do
  toPdf' defaultNotationOptions {no_staves = IntrinsicStaff @3} $ horizontal $ do
    motif3


