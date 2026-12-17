module FRP.Types.Signal
  ( Signal(..)
  , events
  , buildSignal
  , mkDiscrete
  , mkDiscrete'
  , mkSteps
  , fmkSteps
  , unionClock
  , invmapTime
  , spliceAt
  ) where

import Data.Align
import Data.Map (Map)
import Data.Map qualified as M
import Data.Maybe
import Data.MemoTrie (memo)
import Data.Monoid (Ap(..))
import Data.Set (Set)
import Data.These
import FRP.Types.Event
import FRP.Types.Time

data Signal a = Signal
  { sample :: Time -> a
  , values :: Map Time a
  }
  deriving stock Functor
  deriving (Semigroup, Monoid) via Ap Signal a

instance Applicative Signal where
  pure a = Signal (const a) mempty
  liftA2 f (Signal sa ma) (Signal sb mb) =
    Signal (liftA2 f sa sb)
      $ flip M.mapWithKey (align ma mb) $ \t ->
          \case
            This a -> f a (sb t)
            That b -> f (sa t) b
            These a b -> f a b

instance Foldable Signal where
  foldMap f = foldMap f . values


-- | Get the eventful values out of a 'Signal'.
events :: Signal (Event a) -> Map Time a
events = M.mapMaybe eventToMaybe . values


-- | Build a 'Signal' out of discrete values.
mkDiscrete :: Map Time a -> Signal (Event a)
mkDiscrete = mkDiscrete' . fmap Event


-- | Build a 'Signal' out of discrete values.
mkDiscrete' :: Map Time (Event a) -> Signal (Event a)
mkDiscrete' m = Signal (\t -> fromMaybe NoEvent $ M.lookup t m) m

-- | Construct a 'Signal' with a generating function and a set of interesting
-- times.
buildSignal :: (Time -> a) -> Set Time -> Signal a
buildSignal f = Signal f . M.fromSet f

-- | Build a 'Signal' as a stepwise function running forwards in time.
mkSteps :: a -> Map Time a -> Signal a
mkSteps a m = buildSignal (memo $ \t -> maybe a snd $ M.lookupLE t m) $ M.keysSet m

-- | Build a 'Signal' as a stepwise function running backwards in time.
fmkSteps :: a -> Map Time a -> Signal a
fmkSteps a m = buildSignal (memo $ \t -> maybe a snd $ M.lookupGT t m) $ M.keysSet m

addSamples :: Set Time -> Signal a -> Signal a
addSamples ts (Signal a m) = Signal a $ M.fromSet a ts <> m

-- | Use the values from the second signal while retaining update times from both.
unionClock :: Signal a -> Signal b -> Signal b
unionClock = addSamples . M.keysSet . values


-- | Map a function over time. Since time is represented both co- and
-- contravariantly inside of 'Signal's, we must take both directions of the
-- function. This function must be monotonic.
invmapTime
  :: (Time -> Time)  -- ^ covariant
  -> (Time -> Time)  -- ^ contravariant
  -> Signal a
  -> Signal a
invmapTime co contra (Signal a m) = Signal (a . contra) $ M.mapKeys co m


-- | @'spliceAt' s1 t s2@ replaces the portion of @s1@ that occurs after @t@
-- with the portion of @s2@ that begins after @t=0@.
spliceAt :: Signal a -> Time -> Signal a -> Signal a
spliceAt (Signal a as) t0 (Signal b bs) =
  Signal
    (\t ->
      case t < t0 of
        True -> a t
        False -> b t
    )
    $ M.filterWithKey (\t _ -> t < t0) as <> M.filterWithKey (\t _ -> t >= t0) bs

