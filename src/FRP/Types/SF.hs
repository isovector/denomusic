{-# OPTIONS_GHC -Wno-orphans #-}

module FRP.Types.SF where

import Data.Map (Map)
import Control.Applicative (WrappedArrow(..))
import Control.Arrow
import Control.Category
import Data.Functor
import Data.Monoid
import FRP.Types.Time
import FRP.Types.Signal
import Prelude hiding (id, (.))


newtype SF a b = SF
  { runSF :: Signal a -> Signal b
  }
  deriving (Functor, Applicative) via WrappedArrow SF a
  deriving (Semigroup, Monoid) via Ap (SF a) b

instance Category SF where
  id = SF id
  SF g . SF f = SF (g . f)

instance Arrow SF where
  arr = SF . fmap
  SF f *** SF g = SF $ \sg ->
    liftA2 (,) (f $ fmap fst sg) (g $ fmap snd sg)

instance ArrowLoop SF where
  loop (SF f) = SF $ \a -> do
    let b = Signal (snd . sample out) mempty
        out = f $ liftA2 (,) a b
    fmap fst out

instance ArrowApply SF where
  app = SF $ \s -> do
    let sf' = fmap fst s
        sb = fmap snd s
        cc = fmap (flip runSF sb) sf'
    Signal (\t -> sample (sample cc t) t) mempty

instance Foldable (SF ()) where
  foldMap f = foldMap f . observeV

observeV :: SF () (a) -> Map Time a
observeV sf = values $ runSF sf $ pure ()

