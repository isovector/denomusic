{-# LANGUAGE DeepSubsumption #-}

module Music.Types.Music where

import Control.Arrow.Transformer.State
import Control.Arrow.Transformer.Static
import Control.Category (Category)
import Data.Maybe
import Data.Semigroup
import FRP hiding (duration)
import GHC.Generics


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
  { unMusicF :: (Duration, SF (a, Attacks ()) (b, Attacks ()))
  }
  deriving (Category, Arrow, ArrowLoop)
    via StaticArrow ((,) Duration) (StateArrow (Attacks ()) SF)
  deriving (Functor, Applicative)
    via StaticArrow ((,) Duration) (StateArrow (Attacks ()) SF) a

instance Semigroup (MusicF a b) where
  MusicF (Duration t1, m1) <> MusicF (Duration t2, m2) = MusicF
    ( Duration (t1 + t2)
    , flip switch (const m2) $ liftA2 (,) m1 $ at t1 ()
    )

instance Monoid b => Monoid (MusicF a b) where
  mempty = pure mempty


type Music a = forall x. MusicF x a


-- | Add a duration for each event that lasts until the next clocked time
-- (regardless of whether that clocked time is 'Event' or 'NoEvent'.)
spanning :: SF (Event a, Event ()) (Event (Span a))
spanning = proc (a, end) ->
  ev2ev
    (\es -> catMaybes
      $ zipWith
          (\(t1, ema) (t2, _) -> case ema of
            Just a -> Just (t1, Span (t2 - t1) a)
            Nothing -> Nothing
          )
          es
      $ drop 1 es
    ) -< fmap Just a <|> Nothing <$ end


getMusic :: MusicF x a -> SF x (Event (Span a))
getMusic m = proc x -> do
  (a, ats) <- snd $ unMusicF m -< (x, mempty)
  spanning -< (a <$ a_attacks ats, a_releases ats)


fresh :: MusicF x a -> MusicF x a
fresh (MusicF (d, sf)) = MusicF $ (d,) $ proc (a, as) -> do
  (b, _) <- sf -< (a, mempty)
  returnA -< (b, as)


preserve :: MusicF x a -> MusicF x a
preserve (MusicF (d, sf)) = MusicF $ (d,) $ proc (a, as) -> do
  (b, _) <- sf -< (a, as)
  returnA -< (b, as)


