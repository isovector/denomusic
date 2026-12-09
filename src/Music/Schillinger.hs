module Music.Schillinger
  ( sync
  , sync'
  , binSync
  , fraction
  , lcmRat
  , gcdRat
  ) where

import Data.Foldable
import Data.Ord
import Data.Ratio
import Data.Semigroup
import Data.Traversable
import Data.Vec qualified as V
import FRP hiding (duration)
import Music.Primitives
import Music.Types


lcmRat :: Rational -> Rational -> Rational
lcmRat x y
  = lcm (numerator x)   (numerator y)
  % gcd (denominator x) (denominator y)


gcdRat :: Rational -> Rational -> Rational
gcdRat x y
  = gcd (numerator x)   (numerator y)
  % lcm (denominator x) (denominator y)


sync' :: [MusicF x (Attacks a)] -> MusicF x [Attacks a]
sync' ms = do
  let z = foldr lcmRat 1 $ fmap (unTime . duration) ms
  for ms $ \m -> stimes (round @_ @Int $ z / (unTime $ duration m)) m


sync :: KnownNat n => Vec n (MusicF x (Attacks a)) -> MusicF x (Vec n (Attacks a))
sync = fmap V.unsafeFromList . sync' . V.toList


binSync
    :: MusicF x (Attacks a)
    -> MusicF x (Attacks a)
    -> MusicF x (Attacks a)
binSync fa fb = fmap asum $ sync (fa :> fb :> Nil)


minMaxBy :: (a -> a -> Ordering) -> a -> a -> (a, a)
minMaxBy cmp a1 a2 =
  case cmp a1 a2 of
    LT -> (a1, a2)
    _ -> (a2, a1)


fraction :: MusicF x (Attacks a) -> MusicF x (Attacks a) -> MusicF x (Attacks a)
fraction m1 m2 = do
  let (b, a) = minMaxBy (comparing duration) m1 m2
      da = unTime $ duration a
      db = unTime $ duration b
      u = 1 % lcm (denominator da) (denominator db)
      m = numerator $ da / u
      n = numerator $ db / u
  fmap asum $ sequenceA $ stimes m a : do
    x <- [0 .. m - n]
    pure $ rest (Time da * fromIntegral x) <> stimes m b

