module Music.Schillinger where

import DenoMusic.Play
import Control.Applicative
import Data.Vec qualified as V
import Data.Vec (Vec(..))
import DenoMusic.Notation
import Music.Types
import FRP
import Control.Monad


binSync :: Time -> Int -> Int -> SF x (Event (Span ()))
binSync t x y = do
  let z = lcm x y
  synchronize
    [ replicateM_ (div z x) $ hit (t * fromIntegral x) ()
    , replicateM_ (div z y) $ hit (t * fromIntegral y) ()
    ]


synchronize :: [Horizontal r x o a] -> SF x (Event (Span ()))
synchronize hs = do
  proc x -> do
    hss <- traverse getHState hs -< x
    spanning -< (asum $ fmap hs_stops hss, asum $ fmap hs_starts hss)


fraction :: Time -> Int -> Int -> SF x (Event (Span ()))
fraction t a1 a2 = do
  let (a, b) = (max a1 a2, min a1 a2)
  synchronize
    $ replicateM_ a (hit (t * fromIntegral a) ()) : do
        x <- [0 .. a - b]
        pure $ do
          rest $ t * fromIntegral (a * x)
          replicateM_ a $ hit (t * fromIntegral b) ()


main :: IO ()
main = do
  let s = fmap (fmap (id @(Note 7) 3 <$)) $ binSync @() (1/4) 3 7
  toPdf' defaultNotationOptions s
  play s
