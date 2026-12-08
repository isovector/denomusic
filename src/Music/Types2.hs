{-# LANGUAGE DeepSubsumption #-}

module Music.Types2 where

import Control.Arrow.Transformer.Static
import Control.Arrow.Transformer.Writer
import Control.Category (Category)
import Data.Semigroup
import FRP hiding (duration)
import GHC.Generics
import Music.Types (spanning)


newtype Duration = Duration
  { unDuration :: Time
  }
  deriving newtype (Eq, Ord, Show)
  deriving Semigroup via Max Time
  deriving Monoid via Sum Time


data Attacks a = Attacks
  { a_attacks :: Event a
  , a_releases :: Event ()
  }
  deriving stock (Eq, Ord, Show, Generic, Generic1, Functor)
  deriving (Semigroup, Monoid) via Generically (Attacks a)
  deriving Applicative via Generically1 Attacks


newtype MusicF a b = MusicF
  { unMusicF :: (Duration, SF a (b, Attacks ()))
  }
  deriving (Category, Arrow, ArrowLoop)
    via StaticArrow ((,) Duration) (WriterArrow (Attacks ()) SF)
  deriving (Functor, Applicative)
    via StaticArrow ((,) Duration) (WriterArrow (Attacks ()) SF) a

instance Semigroup (MusicF a b) where
  MusicF (Duration t1, m1) <> MusicF (Duration t2, m2) = MusicF
    ( Duration (t1 + t2)
    , flip switch (const m2) $ liftA2 (,) m1 $ at t1 ()
    )


type Music a = forall x. MusicF x a


getMusic :: MusicF x a -> SF x (Event (Span a))
getMusic m = proc x -> do
  (a, ats) <- snd $ unMusicF m -< x
  spanning -< (a_releases ats, a <$ a_attacks ats)


note :: Time -> a -> Music a
note t a = MusicF $ (Duration t,) $ proc _ -> do
  att <- at 0 ()
  rel <- at t ()
  returnA -< (a, Attacks att rel)


hit :: Time -> Music ()
hit = flip note ()


rest :: Monoid a => Time -> Music a
rest t = MusicF $ (Duration t,) $ proc _ -> do
  rel <- at 0 ()
  returnA -< (mempty, Attacks NoEvent rel)


duration :: MusicF a b -> Time
duration = unDuration . fst . unMusicF


scale :: Rational -> MusicF x a -> MusicF x a
scale t (MusicF (Duration d, sf)) =
  MusicF (Duration (d * Time t), stretch t sf)

