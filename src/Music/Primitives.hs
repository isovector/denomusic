module Music.Primitives where

import Music.Types.Music
import FRP


note :: Time -> a -> Music (Attacks a)
note t a = proc _ -> use t -< a


use :: Time -> MusicF a (Attacks a)
use t = MusicF $ (Duration t,) $ proc a -> do
  att <- at 0 ()
  rel <- at t ()
  returnA -< Attacks (a <$ att) rel


hit :: Time -> Music (Attacks ())
hit = flip note ()


rest :: Time -> Music (Attacks a)
rest t = MusicF $ (Duration t,) $ proc _ -> do
  rel <- at 0 ()
  returnA -< Attacks NoEvent rel


duration :: MusicF a b -> Time
duration = unDuration . fst . unMusicF


scale :: Rational -> MusicF x a -> MusicF x a
scale t (MusicF (Duration d, sf)) =
  MusicF (Duration (d * Time t), stretch t sf)


holdM :: Monoid a => MusicF (Attacks a) a
holdM = MusicF $ pure $ proc x -> do
  a <- hold mempty <<< accum mempty -< fmap (<>) $ a_attacks x
  returnA -< a

