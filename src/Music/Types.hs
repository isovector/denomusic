{-# LANGUAGE ApplicativeDo   #-}
{-# LANGUAGE MultiWayIf      #-}
{-# LANGUAGE RoleAnnotations #-}

module Music.Types
  ( module Music.Types
  , module Music.Types.Note
  , module Music.Types.Deg
  , module Music.Types.Accidentals
  , module Music.Types.Scale
  , module Music.Types.Vertical
  ) where

import Control.Applicative
import Control.Arrow
import Control.Category
import Control.Monad.Cont
import Data.Bifunctor
import Data.Bool (bool)
import Data.Coerce
import Data.Functor
import Data.Functor.Compose
import Data.Kind
import Data.Maybe (catMaybes)
import Data.Monoid (Ap(..))
import Data.Semigroup
import DenoMusic.Types (Reg(..))
import FRP
import GHC.Generics
import Music.Harmony
import Music.Types.Deg
import Music.Types.Note
import Music.Types.Accidentals
import Music.Types.Scale
import Music.Types.Vertical
import Prelude hiding (id, (.))


divModNote :: forall n. KnownNat n => Note n -> Reg (Note n)
divModNote (Note d as)
  = uncurry Reg
  . fmap (flip Note as)
  $ coerce (flip divMod $ scaleSize @n @Int) d


undivModNote :: forall n. KnownNat n => Reg (Note n) -> Note n
undivModNote (Reg n d) = d + fromIntegral (n * scaleSize @n)


-- | Add a duration for each event that lasts until the next clocked time
-- (regardless of whether that clocked time is 'Event' or 'NoEvent'.)
spanning :: SF (Event (), Event a) (Event (Span a))
spanning = proc (end, a) ->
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


latestOf :: SF (Event a) (Event a)
latestOf = ev2ev $ \case
  [] -> []
  xs -> [last xs]

dropShorterThan :: Time -> SF (Event a) (Event a)
dropShorterThan dt = evByEv $ \(t, a) (t', _) ->
  case t' - t >= dt of
    True -> pure (t, a)
    False -> mempty

clampOctave :: forall s. KnownNat s => (Note s, Note s) -> Time -> SF (Event (Note s)) (Event (Note s))
clampOctave (lo, hi) dt = proc e -> do
  let sz = max 1 $ round $ fromIntegral (getDeg $ noteDeg hi - noteDeg lo) / scaleSize @s
  t <- localTime -< ()
  ef <- futureE -< e
  rec
    eprev <- hold 0 <<< offset epsilon -< e'
    oprev <- hold mempty <<< offset epsilon -< fmap fst eo
    let eo = ef <&> \(n, fut) -> do
          let window = fmap snd $ takeWhile ((<= t + dt) . fst) fut
              n0 = addOctave oprev n
              tryJump o' ok =
                -- Only jump if no upcoming input note (within dt) would
                -- cross back over the opposite bound under the new octave.
                bool oprev o' $ all (ok . addOctave o') window
              o | eprev <= hi && n0 > hi = tryJump (oprev <> Octave (-sz)) (>= lo)
                | eprev >= lo && n0 < lo = tryJump (oprev <> Octave sz)    (<= hi)
                | otherwise              = oprev
          (o, addOctave o n)
        e' = fmap snd eo
  returnA -< e'

-- | Annotate each event with every input event strictly after it (lazily).
-- Purely a reverse-time fold over the input, so it never depends on feedback.
futureE :: SF (Event a) (Event (a, [(Time, a)]))
futureE = proc e -> do
  t <- localTime -< ()
  rec
    fut <- fhold [] -< fmap (\a -> (t, a) : fut) e
  returnA -< fmap (, fut) e


data HState a = HState
  { hs_out :: a
  , hs_starts :: Event ()
  , hs_stops :: Event ()
  }
  deriving stock (Functor, Generic)
  deriving (Semigroup, Monoid) via Generically (HState a)



newtype Yo f o a = Yo
  { unYo :: forall b. (o -> b) -> Cont (f b) a
  }
  deriving stock Functor
  deriving (Semigroup, Monoid) via Ap (Yo f o) a

instance Applicative (Yo r o) where
  pure a = Yo $ const $ pure a
  liftA2 f (Yo a) (Yo b) = Yo $ \k -> liftA2 f (a k) (b k)

instance Monad (Yo r o) where
  Yo m >>= f = Yo $ \k -> m k >>= \a -> unYo (f a) k

instance Bifunctor (Yo f) where
  bimap f g (Yo y) = Yo $ \k -> fmap g $ y $ k . f


data Restful = HasRests

type role Horizontal nominal nominal representational representational
type Horizontal :: Restful -> Type -> Type -> Type -> Type
newtype Horizontal r i o a = Horizontal
  { unHorizontal :: forall b. (o -> b) -> Cont (SF i (HState b)) a
  }
  deriving (Functor, Applicative, Monad) via Yo (Compose (SF i) HState) o
  deriving (Semigroup, Monoid) via Yo (Compose (SF i) HState) o a
  deriving (Bifunctor) via Yo (Compose (SF i) HState)

mkHorizontal :: SF i o -> Time -> a -> Horizontal r i o a
mkHorizontal so t a = Horizontal $ \k -> cont $ switch $ do
  o <- so
  start <- at 0 ()
  stop <- at t ()
  ea <- at t a
  pure (HState (k o) start stop, ea)

fill :: Time -> a -> Horizontal r i a a
fill t a = mkHorizontal (pure a) t a

hit :: Time -> a -> Horizontal r i a ()
hit t = void . fill t

rest :: Time -> Horizontal HasRests i a ()
rest t = Horizontal $ const $ cont $ switch $ do
  stop <- at 0 ()
  ea <- at t ()
  pure (HState (error "impossible: rest can't be sampled") NoEvent stop, ea)

unsafeRunHorizontal :: Horizontal r i o a -> (a -> SF i o) -> SF i (HState o)
unsafeRunHorizontal (Horizontal f) k =
  runCont (f id) $ \a -> do
    stop <- at 0 ()
    o <- k a
    pure $ HState o NoEvent stop

getHState :: Horizontal r i x a -> SF i (HState ())
getHState h
  = fmap void
  $ unsafeRunHorizontal h
  $ const
  $ pure
  $ error "impossible: horizontal sampled too late"


switchHorizontal :: (forall r. Horizontal r i o a) -> (a -> SF i o) -> SF i (HState o)
switchHorizontal h = unsafeRunHorizontal h

getHorizontal :: Horizontal r i o a -> SF i (Event o)
getHorizontal = fmap (fmap getSpan) . horizontal

horizontal :: Horizontal r i o a -> SF i (Event (Span o))
horizontal h = proc i -> do
  HState o starts stops
    <- unsafeRunHorizontal h
         $ const
         $ pure
         $ error "impossible: horizontal sampled too late"
    -< i
  spanning -< (stops, o <$ starts)

mapOut :: (o -> o') -> Horizontal r i o a -> Horizontal r i o' a
mapOut = flip bimap id

