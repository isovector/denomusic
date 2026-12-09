module Ex.DyadExpansion where

import DenoMusic.Notation
import DenoMusic.Play
import FRP hiding (msumE)
import Music.Harmony
import Music.Types
import Music.Primitives
import Data.Semigroup


divergence :: Music (VoiceLeading (Vertical 2) 7)
divergence = stimes @_ @Int 12 $ foldMap (note 0.25)
  [ voiceLead 0 3
  , expand 0 1
  ]


msumE' :: Monoid a => MusicF a a
msumE' = MusicF $ pure $ proc (a, ats) -> do
  a' <- hold mempty <<< accum mempty -< (<> a) <$ a_attacks ats
  returnA -< (a', mempty)

msumE :: Monoid b => MusicF a b -> MusicF a b
msumE sf = fresh $ msumE' <<< sf

song :: Music (Vertical 2 (Note 7))
song = proc _ -> do
  vl <- msumE divergence
  b <- stimes 12 $ use 0.25 -< vl
  -- b <- fmap (fmap getSpan) $ horizontal $ stimes 12 $ hit 0.25 ()
  -- let ns = applyVoiceLeading vl (chord triad)
  [: n <- applyVoiceLeading b (chord triad)
     | returnA -< n -- clampOctave (-9, 0) 0.5 -< n <$ b
     , returnA -< n -- clampOctave (0, 7)  0.5 -< n <$ b
     :]
  -- returnA -< fmap (Span 0.5) ns'


main :: IO ()
main = do
  toPdf $ song
  play $ song

