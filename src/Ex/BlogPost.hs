module Ex.BlogPost where

import DenoMusic.Play
import FRP
import Music.Harmony
import Music.Types
import DenoMusic.Notation


motif3 :: Horizontal r () (Note 3) ()
motif3 = do
  hit (1/4) 0
  hit (1/4) 1
  hit (1/8) $ stepIn @7 1 1
  hit (1/8) $ stepIn @12 (-1) 2
  hit (1/4) $ 2

main :: IO ()
main = do
  toPdf' defaultNotationOptions {no_staves = DiatonicStaff} $ horizontal $ mapOut (applyScale triad) $ do
    motif3
    mapOut (+1) motif3
    mapOut (+2) motif3


