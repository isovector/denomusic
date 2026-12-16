module Music.Schillinger
  ( Rhythm(..)
  , syncF
  , sync2
  , msync
  , fraction
  , lcmRat
  , gcdRat
  ) where

import Control.Category
import Control.Lens (non, view, to, from)
import Data.Coerce (coerce)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Monoid (Ap(..))
import Data.Ratio
import Data.Semigroup
import FRP hiding (duration)
import GHC.Generics (Generic)
import Music.Primitives
import Music.Types
import Prelude hiding (id, (.))


newtype Rhythm a b = Rhythm
  { getRhythm :: MusicF a b
  }
  deriving stock (Functor, Generic)
  deriving newtype (Category, Arrow, ArrowLoop)
  deriving (Semigroup, Monoid) via Ap (Rhythm a) b

instance Applicative (Rhythm a) where
  pure = Rhythm . pure
  liftA2 f (Rhythm a) (Rhythm b) = Rhythm $ do
    let unT :: MusicF x y -> Maybe Rational
        unT = view (to (unTime . duration) . from (non 0))
    case (unT a, unT b) of
      (Just ta, Just tb) -> do
        let z = lcmRat ta tb
        liftA2 f
          (stimes (round $ z / ta) a)
          (stimes (round $ z / tb) b)
      _ -> do
        liftA2 f a b


lcmRat :: Rational -> Rational -> Rational
lcmRat x y
  = lcm (numerator x)   (numerator y)
  % gcd (denominator x) (denominator y)


gcdRat :: Rational -> Rational -> Rational
gcdRat x y
  = gcd (numerator x)   (numerator y)
  % lcm (denominator x) (denominator y)


syncF :: Traversable f => f (MusicF x a) -> MusicF x (f a)
syncF = getRhythm . traverse Rhythm


sync2
  :: forall a b c x
   . (a -> b -> c)
  -> MusicF x a
  -> MusicF x b
  -> MusicF x c
sync2 f = coerce $ liftA2 @(Rhythm x) f


msync
    :: forall a x
     . Semigroup a
    => MusicF x a
    -> MusicF x a
    -> MusicF x a
msync = coerce $ (<>) @(Rhythm x a)


-- | Schillinger-style fractioning. @long@ is first repeated until it is at
-- least as long as @short@ (a no-op if it already is).
--
-- If either voice has zero duration, the two are simply synced.
fraction
  :: Semigroup b
  => (a -> b -> c)
  -> MusicF x a  -- ^ long voice
  -> MusicF x b  -- ^ short voice, overlaid at each offset
  -> MusicF x c
fraction f long short
  | duration long == 0 || duration short == 0
  = sync2 f long short
fraction f long short = do
  let dl = unTime $ duration long
      db = unTime $ duration short
      k = max 1 $ ceiling $ db / dl
      da = dl * fromIntegral k
      u = 1 % lcm (denominator da) (denominator db)
      m = numerator $ da / u
      n = numerator $ db / u
      (d, ma) = unMusicF $ stimes (k * m) long
      mb = snd $ unMusicF $ stimes m short
  MusicF $ (d, ) $ liftA2 f ma $ sconcat $ do
    x <- 0 :| [1 .. m - n]
    pure $ offset (Time da * fromIntegral x) <<< mb

