{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Music.Schillinger where

import Data.Foldable
import Data.Ord
import Data.Ratio
import Data.Semigroup
import Data.Traversable
import Data.Vec qualified as V
import DenoMusic.Notation
import DenoMusic.Play
import FRP hiding (duration)
import Music.Types hiding (hit, rest)
import Music.Types2


main :: IO ()
main = do
  let s = fmap (const $ id @(Note 7) 2) $
            scale 0.25 $
              fraction @_ @()
                (hit 1.5 <> rest 1.5)
                (hit 2 <> rest 1 <> hit 1)
  toPdf' defaultNotationOptions s
  play s


lcmRat :: Rational -> Rational -> Rational
lcmRat x y
  = lcm (numerator x)   (numerator y)
  % gcd (denominator x) (denominator y)


gcdRat :: Rational -> Rational -> Rational
gcdRat x y
  = gcd (numerator x)   (numerator y)
  % lcm (denominator x) (denominator y)


sync' :: [MusicF x a] -> MusicF x [a]
sync' [] = pure []
sync' ms = do
  let z = foldr1 lcmRat $ fmap (unTime . duration) ms
  for ms $ \m -> stimes (round @_ @Int $ z / (unTime $ duration m)) m


sync :: KnownNat n => Vec n (MusicF x a) -> MusicF x (Vec n a)
sync = fmap V.unsafeFromList . sync' . V.toList


binSync :: MusicF x a -> MusicF x a -> MusicF x (a, a)
binSync fa fb = fmap (\(a :> b :> Nil) -> (a, b)) $ sync (fa :> fb :> Nil)


minMaxBy :: (a -> a -> Ordering) -> a -> a -> (a, a)
minMaxBy cmp a1 a2 =
  case cmp a1 a2 of
    LT -> (a1, a2)
    _ -> (a2, a1)


fraction :: Monoid a => MusicF x a -> MusicF x a -> MusicF x a
fraction m1 m2 = do
  let (b, a) = minMaxBy (comparing duration) m1 m2
      da = unTime $ duration a
      db = unTime $ duration b
      u = 1 % lcm (denominator da) (denominator db)
      m = numerator $ da / u
      n = numerator $ db / u
  fmap fold $ sequenceA $ stimes m a : do
    x <- [0 .. m - n]
    pure $ rest (Time da * fromIntegral x) <> stimes m b

