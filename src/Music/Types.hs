{-# LANGUAGE MultiWayIf #-}

module Music.Types
  ( module Music.Types
  , module Music.Types.Chroma
  , module Music.Types.Note
  , module Music.Types.Deg
  , module Music.Types.Accidentals
  , module Music.Types.Scale
  , module Music.Types.Martyria
  , module Music.Types.Music
  , module Music.Types.Vertical
  ) where

import Control.Lens (view, (+~))
import Data.Monoid
import Control.Arrow
import Data.Bool (bool)
import Data.Functor
import FRP
import Music.Harmony
import Music.Types.Accidentals
import Music.Types.Chroma
import Music.Types.Deg
import Music.Types.Martyria
import Music.Types.Music
import Music.Types.Note
import Music.Types.Scale
import Music.Types.Vertical


latestOf :: SF (Event a) (Event a)
latestOf = ev2ev $ \case
  [] -> []
  xs -> [last xs]


dropShorterThan :: Time -> SF (Event a) (Event a)
dropShorterThan dt = evByEv $ \(t, a) (t', _) ->
  case t' - t >= dt of
    True -> pure (t, a)
    False -> mempty

liftSF :: SF a b -> MusicF a b
liftSF = MusicF . pure


newtype Octave = Octave Int
  deriving stock (Eq, Ord, Show)
  deriving (Semigroup, Monoid) via Sum Int


addOctave :: forall n a. (KnownNat n, HasChroma n a) => Octave -> a -> a
addOctave (Octave o) = chromaL +~ fromIntegral (scaleSize @n * o)


clampOctave :: forall s. KnownNat s => (Chroma s, Chroma s) -> Time -> MusicF (Attacks (Note s)) (Attacks (Note s))
clampOctave (lo, hi) dt = liftSF $ proc (Attacks e rel) -> do
  let sz = max 1 $ round @Double @Int $ fromIntegral (getDeg $ chromaDeg hi - chromaDeg lo) / scaleSize @s
  t <- localTime -< ()
  ef <- futureE -< e
  rec
    eprev <- hold (chroma 0) <<< offset epsilon -< e'
    oprev <- hold mempty <<< offset epsilon -< fmap fst eo
    let eo = ef <&> \(n, fut) -> do
          let window = fmap snd $ takeWhile ((<= t + dt) . fst) fut
              n0 = addOctave oprev n
              c0 = view chromaL n0
              cprev = view chromaL eprev
              tryJump o' ok =
                -- Only jump if no upcoming input note (within dt) would
                -- cross back over the opposite bound under the new octave.
                bool oprev o' $ all (ok . view chromaL . addOctave o') window
              o | cprev <= hi && c0 > hi = tryJump (oprev <> Octave (-sz)) (>= lo)
                | cprev >= lo && c0 < lo = tryJump (oprev <> Octave sz)    (<= hi)
                | otherwise              = oprev
          (o, addOctave o n)
        e' = fmap snd eo
  returnA -< Attacks e' rel


-- | Annotate each event with every input event strictly after it (lazily).
-- Purely a reverse-time fold over the input, so it never depends on feedback.
futureE :: SF (Event a) (Event (a, [(Time, a)]))
futureE = proc e -> do
  t <- localTime -< ()
  rec
    fut <- fhold [] -< fmap (\a -> (t, a) : fut) e
  returnA -< fmap (, fut) e

