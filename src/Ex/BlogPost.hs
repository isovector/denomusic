{-# LANGUAGE BlockArguments #-}

module Ex.BlogPost where

import Debug.Trace
import Data.Vec qualified as V
import Data.List (sort)
import Data.Functor
import GHC.IsList
import Data.Foldable
import DenoMusic.Play
import FRP
import Music.Harmony
import Music.Types
import DenoMusic.Notation


motif3 :: Horizontal r () (Note 3) ()
motif3 = do
  hit (1/4) $ 0
  hit (1/4) $ 1
  hit (1/8) $ stepIn @7 1 1
  hit (1/8) $ stepIn @12 (-1) 2
  hit (1/4) $ 2

mo = mapOut (fmap (+ 3)) . mapOut (fmap $ applyScale $ invertScale Below diatonic)

remap (Note 8 _) = stepIn @12 1 7
remap x = x

scales :: Horizontal r () (Vec 4 (Note 7)) ()
scales = do
  let v = chord $ compScale diatonic sevens
  mo $ hit 1 $ applyVoiceLeading (voiceLead 0 8) v
  mo $ hit 1 $ applyVoiceLeading (voiceLead 0 8 <> neoriemannian 0 3) v
  mapOut (fmap remap) $ mo $ hit 1 $ applyVoiceLeading (voiceLead 0 8 <> neoriemannian 0 3 <> neoriemannian 1 3) v


main :: IO ()
main = do
  toPdf'
    defaultNotationOptions
      { no_staves = IntrinsicStaff @5
      -- , no_timesignature = Nothing
      }
      $ mapOut (applyScale tri5) $ motif3 *> mapOut (+1) motif3 *> mapOut (+2) motif3
      -- $ proc () -> do
      --     f <- hold id <<< getHorizontal do
      --       hit 1 (+ 2)
      --       hit 1 (+ 1)
      --       hit 1 (+ 1)
      --     sc <- horizontal scales
      --     returnA -< sc
      --     -- returnA -< sc <&> fmap \v ->
      --     --   intrinsic v $ \_ m _ -> fmap (m . fromIntegral . f) $ 0 :> 1 :> 2 :> 3 :> Nil

        -- mapOut (\v ->
      -- $ scales

--       $ proc () -> do
--     sc <- hold (pure 0) <<< getHorizontal scales
--     n <- horizontal $ motif3 *> mapOut (+1) motif3 *> mapOut (+2) motif3
--     returnA -< n <&> fmap (\x ->
--       intrinsic sc $ \_ m v -> m (coerceNote x + minimum v)
--       )

--         horizontal
--         $ scales
--         -- $ mapOut (applyScale pentatonicM)
--         -- $ mapOut (applyScale tri5)
--         -- $ do
--     -- motif3
--     -- mapOut (+ 1) motif3
--     -- mapOut (+ 2) motif3

coerceNote :: forall b a. Note a -> Note b
coerceNote (Note (Deg d) a) = Note(Deg d) a

pentatonic :: Scale 5 7
pentatonic = mkScale $ fromList [0, 1, 2, 4, 5]

pentatonicM :: Scale 5 7
pentatonicM = mkScale $ fromList [0, stepIn @12 (-1) 2, 3, 4, stepIn @12 (-1) 6]

tri5 :: Scale 3 5
tri5 = mkScale $ fromList [0, 3, 4]

trisev :: Scale 3 4
trisev = mkScale $ fromList [0, 2, 3]

sevens :: Scale 4 7
sevens = mkScale $ fromList [0, 2, 4, 6]

