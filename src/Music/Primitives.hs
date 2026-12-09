module Music.Primitives where

import Music.Types.Music
import FRP


note :: Time -> a -> Music a
note t a = MusicF $ (Duration t,) $ proc (_, as) -> do
  att <- at 0 ()
  rel <- at t ()
  returnA -< (a, Attacks att rel <> as)


use :: Time -> MusicF a a
use t = MusicF $ (Duration t,) $ proc (a, as) -> do
  att <- at 0 ()
  rel <- at t ()
  returnA -< (a, Attacks att rel <> as)


hit :: Time -> Music ()
hit = flip note ()


rest :: Monoid a => Time -> Music a
rest t = MusicF $ (Duration t,) $ proc (_, as) -> do
  rel <- at 0 ()
  returnA -< (mempty, Attacks NoEvent rel <> as)


duration :: MusicF a b -> Time
duration = unDuration . fst . unMusicF


scale :: Rational -> MusicF x a -> MusicF x a
scale t (MusicF (Duration d, sf)) =
  MusicF (Duration (d * Time t), stretch t sf)

