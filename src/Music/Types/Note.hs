{-# LANGUAGE TypeAbstractions             #-}
{-# OPTIONS_GHC -Wno-overlapping-patterns #-}

module Music.Types.Note
  ( Note (..)
  , chroma
  , noteDeg
  , stepIn
  , up
  , down
  , pull
  , alignWithNote
  , (.+)
  , (.-)
  , (.*)
  , KnownNat
  , type (<)
  ) where

import Data.Function (on)
import Data.Generics.Labels ()
import Data.Group (invert)
import Data.Kind
import Data.Proxy
import Data.These
import Data.Type.Ord
import GHC.Generics (Generic)
import GHC.TypeLits
import Music.Types.Accidentals
import Music.Types.Chroma
import Music.Types.Deg
import Music.Types.Martyria
import Music.Types.Scale


-- | A 'Note' is a 'Chroma', as well as its martyria (derivation). The martyria
-- is necessary for correctly determining enharmonic spellings, but this is an
-- implementation detail.
type Note :: Nat -> Type
data Note n = Note
  { n_chroma :: Chroma n
  , n_martyria :: Martyria n
    -- ^ Derivation of this note. This tracks the note's provenance through
    -- scale transformatios, which is necessary for computing a proper spelling
    -- of it. Invariant: all keys in this map are less than @n@.
  }
  deriving stock (Generic)

instance Eq (Note n) where
  (==) = on (==) n_chroma

instance Ord (Note n) where
  compare = on compare n_chroma

instance KnownNat n => Show (Note n) where
  showsPrec p = showsPrec p . n_chroma

instance HasChroma n (Note n) where
  chromaL = #n_chroma


chroma :: Chroma n -> Note n
chroma = flip Note Primitive

noteDeg :: Note n -> Deg n
noteDeg (Note (Chroma d _) _) = d


-- | Transform a smaller-scale note into a larger-scale one. This pushes the
-- old degree into the derivation, maps the old pc by the function, and
-- preserves the octave.
up
    :: forall m n
     . Scale m n
    -> Note m
    -> Note n
up (Composed g f) = up g . up f
up sc =
  case scaleDict sc of
    Left Dict -> id
    Right Dict -> \(Note c@(Chroma d _) m) ->
      Note
        { n_martyria = Derived m sc d
        , n_chroma = upChroma (scaleMap sc) c
        }


-- | Attempt to pullback on 'up'. When the note cannot be cleanly projected
-- down into the smaller scale, it will be re-spelled in terms of the derived
-- note (adding accidentals to scale @n@.)
pull
    :: forall m n
     . KnownNat m
    => Note n
    -> Maybe (Note m)
pull (Note _ Primitive) = Nothing
pull n@(Note (Chroma (Deg y) a) (Derived @x m sc (Deg x))) =
  case scaleDict sc of
    Left Dict ->
      -- NOTE(sandy): GHC says this is an overlapping pattern, but says it's incomplete without it smh
      error "impossible!"
    Right Dict ->
      case cmpNat (Proxy @x) (Proxy @m) of
        EQI -> do
          let Chroma (Deg z) acc = upChroma (scaleMap sc) $ Chroma (Deg x) mempty
              dz = y - z
              (dq, a') = quotRem dz $ scaleSize @n
          pure $
            Note
              (Chroma
                (Deg $ x + dq * scaleSize @m) $
                  mconcat
                    [ accidental @n a'
                    , weaken a
                    , weaken $ invert acc
                    ]
              )
              m
        _ ->
          -- Otherwise maybe we're looking for something deeper in the
          -- martyria; so pull back to @x@ and try again.
          pull @x n >>= pull


-- | Attempt to pullback a 'Note' (which would preserve its spelling). If
-- that's not possible (because the note wasn't derived via the scale), find
-- the nearest note in the scale.
down :: KnownNat m => Scale m n -> Note n -> Note m
down sc n@(Note c _) =
  case pull n of
    Just m -> m
    Nothing -> Note (invertScale sc c) Primitive

alignWithNote :: (forall a. Num a => These a a -> a) -> Note n -> Note n -> Note n
alignWithNote k (Note c1 m1) (Note c2 m2) =
  Note (k $ These c1 c2) $ alignWithMartyria k m1 m2

