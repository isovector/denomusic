module Ex.BlogPost where

import Data.Foldable
import DenoMusic.Play
import FRP
import Music.Harmony
import Music.Types
import DenoMusic.Notation


motif3 :: Horizontal r () (Note 3) ()
motif3 = do
  traverse_ (hit (1/4)) $ fmap fromIntegral [(-3)..11]

main :: IO ()
main = do
  toPdf'
    defaultNotationOptions
      { no_staves = DiatonicStaff
      , no_timesignature = Nothing
      } $ horizontal
        $ mapOut (applyScale triad)
        $ do
    motif3


