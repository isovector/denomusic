module Music.Primitives
  ( module Music.Primitives
  , duration
  ) where

import Control.Lens hiding (at, use)
import Data.Generics.Labels ()
import Music.Types.Music
import FRP hiding (Span(..))


note :: Time -> a -> Music (Attacks a)
note t a = proc _ -> use t -< a


use :: Time -> MusicF a (Attacks a)
use t = MusicF $ (Duration t,) $ proc a -> do
  att <- at 0 ()
  rel <- at t ()
  returnA -< Attacks (a <$ att) rel


using :: Time -> (a -> b) -> MusicF a (Attacks b)
using t f = MusicF $ (Duration t,) $ proc a -> do
  att <- at 0 ()
  rel <- at t ()
  returnA -< Attacks (f a <$ att) rel


hit :: Time -> Music (Attacks ())
hit = flip note ()


rest :: Time -> Music (Attacks a)
rest t = MusicF $ (Duration t,) $ proc _ -> do
  rel <- at 0 ()
  returnA -< Attacks NoEvent rel


scale :: Rational -> MusicF x a -> MusicF x a
scale t (MusicF (Duration d, sf)) =
  MusicF (Duration (d * Time t), stretch t sf)


class IsEvent t where
  eventL :: Lens (t a) (t b) (Event a) (Event b)

instance IsEvent Event where
  eventL = id

instance IsEvent Attacks where
  eventL = #a_attacks


holdM :: (IsEvent f) => a -> MusicF (f a) a
holdM a = MusicF $ pure $ proc x ->
  hold a -< view eventL x


holdAccumM :: (IsEvent f, Monoid a) => MusicF (f a) a
holdAccumM = MusicF $ pure $ proc x ->
  hold mempty <<< accum mempty -< fmap (<>) $ view eventL x

