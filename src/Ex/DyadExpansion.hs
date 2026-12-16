module Ex.DyadExpansion where

import Music.Schillinger
import DenoMusic.Notation
import DenoMusic.Play
import FRP hiding (msumE)
import Music.Harmony
import Music.Types
import Music.Primitives
import Data.Semigroup


divergence :: Music (Attacks (VoiceLeading (Vertical 2) 7))
divergence = stimes @_ @Int 24 $ foldMap (note 0.25)
  [ voiceLead 0 3
  , expand 0 1
  ]


song :: Music (Vertical 2 (Attacks (Note 7)))
song = proc _ -> do
  vl <- holdAccumM <<< divergence
  b <- stimes 2 $ scale (1/8) $ fraction (<>) (hit 4) (hit 3)
  [: n <- applyVoiceLeading vl (chord triad)
     | clampOctave (-9, 0) 0.5 -< n <$ b
     , clampOctave (0, 7)  0.5 -< n <$ b
     :]


main :: IO ()
main = do
  toPdf $ song
  play $ song

