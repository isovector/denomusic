{-# LANGUAGE DeepSubsumption #-}

module Music.Types.Music where

import Data.Map qualified as M
import Data.Map (Map)
import Control.Applicative
import Control.Arrow.Transformer.Static
import Control.Category (Category)
import Data.Align
import Data.Maybe
import Data.Semigroup
import Data.These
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
  deriving (Applicative) via Generically1 Attacks

instance Alternative Attacks where
  empty = Attacks empty empty
  Attacks a1 r1 <|> Attacks a2 r2 = Attacks (a1 <|> a2) (r1 <|> r2)

instance Semialign Attacks where
  align (Attacks a1 r1) (Attacks a2 r2) = Attacks (align a1 a2) (r1 <> r2)

instance Unalign Attacks where
  unalign (Attacks a r) =
    let (x, y) = unalign a
     in (Attacks x r, Attacks y r)


newtype MusicF a b = MusicF
  { unMusicF :: (Duration, SF a b)
  }
  deriving (Category, Arrow, ArrowLoop)
    via StaticArrow ((,) Duration) SF
  deriving (Functor, Applicative)
    via StaticArrow ((,) Duration) SF a

-- | Sequential concatenation; @m1 <> m2@ runs @m1@ for @duration m1@ before
-- switching to @m2@.
instance Semigroup (MusicF a b) where
  MusicF (Duration t1, m1) <> MusicF (Duration t2, m2) = MusicF
    ( Duration (t1 + t2)
    , flip switch (const m2) $ liftA2 (,) m1 $ at t1 ()
    )

-- | This instance is hardcoded over 'Attacks' since that ensures we have
-- a unit without requiring any additional structure on @b@ (many musical ideas
-- are not themselves monoids!)
instance b ~ Attacks x => Monoid (MusicF a b) where
  mempty = pure $ Attacks NoEvent NoEvent


type Music a = forall x. MusicF x a


-- | Add a duration for each event that lasts until the next clocked time
-- (regardless of whether that clocked time is 'Event' or 'NoEvent'.)
spanning :: SF (Attacks a) (Event (Span a))
spanning = proc (Attacks a end) ->
  ev2ev
    (\(M.assocs -> es) -> M.fromList $ catMaybes
      $ zipWith
          (\(t1, ema) (t2, _) -> case ema of
            Just a -> Just (t1, Span (t2 - t1) a)
            Nothing -> Nothing
          )
          es
      $ drop 1 es
    ) -< fmap Just a <|> Nothing <$ end


duration :: MusicF a b -> Time
duration = unDuration . fst . unMusicF


getMusic :: MusicF x (Attacks a) -> SF x (Event (Span a))
getMusic m = spanning <<< proc x -> do
  Attacks as rs <- snd $ unMusicF m -< x
  end <- at (duration m) ()
  returnA -< Attacks as $ rs <|> end

