{-# LANGUAGE AllowAmbiguousTypes           #-}
{-# LANGUAGE FunctionalDependencies        #-}
{-# LANGUAGE ViewPatterns                  #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

module Music.Types.Note
  ( Note (Note)
  , chroma
  , noteDeg
  , noteChroma
  , stepIn
  , up
  , pull
  , (.+)
  , (.-)
  , (.*)
  , KnownNat
  ) where

import Data.Group (invert)
import Data.IntMap qualified as IM
import Data.Kind
import Data.Type.Ord
import GHC.Generics (Generic)
import GHC.TypeLits
import Music.Types.Accidentals
import Music.Types.Chroma
import Music.Types.Deg
import Data.Generics.Labels ()


-- | A 'Note' is a 'Chroma', as well as its martyria (derivation). The martyria
-- is necessary for correctly determining enharmonic spellings, but this is an
-- implementation detail.
type Note :: Nat -> Type
data Note n = UnsafeNote
  { n_chroma :: Chroma n
  , n_martyria :: IM.IntMap Int
    -- ^ Derivation of this note. This tracks the note's provenance through
    -- scale transformatios, which is necessary for computing a proper spelling
    -- of it. Invariant: all keys in this map are less than @n@.
  }
  deriving stock (Generic, Eq, Ord)

instance KnownNat n => Show (Note n) where
  showsPrec p = showsPrec p . n_chroma

instance HasChroma n (Note n) where
  chromaL = #n_chroma


chroma :: Chroma n -> Note n
chroma = flip UnsafeNote mempty

pattern Note :: Deg n -> Accidentals n Int -> Note n
pattern Note n a <- UnsafeNote (Chroma n a) _
  where
    Note n a = UnsafeNote (Chroma n a) mempty
{-# COMPLETE Note #-}


noteChroma :: Note n -> Chroma n
noteChroma (UnsafeNote c _) = c

noteDeg :: Note n -> Deg n
noteDeg (UnsafeNote (Chroma d _) _) = d


-- | Transform a smaller-scale note into a larger-scale one. This pushes the
-- old degree into the derivation, maps the old pc by the function, and
-- preserves the octave.
up
    :: forall m n
     . (KnownNat m, KnownNat n, m < n)
    => (Deg m -> Chroma n)
    -> Note m
    -> Note n
up f (UnsafeNote c@(Chroma (Deg m) _) d) = do
  UnsafeNote
    { n_martyria = IM.insert (scaleSize @m) m d
    , n_chroma = upChroma f c
    }


-- | Attempt to pullback on 'up'. When the note cannot be cleanly projected
-- down into the smaller scale, it will be re-spelled in terms of the derived
-- note (adding accidentals to scale @n@.)
pull
    :: forall m n
     . (KnownNat m, KnownNat n, m < n)
    => (Deg m -> Chroma n)
    -> Note n
    -> Maybe (Note m)
pull f (UnsafeNote (Chroma (Deg y) a) d) = do
  x <- IM.lookup (scaleSize @m) d
  let Chroma (Deg z) acc = upChroma f $ Chroma (Deg x) mempty
      dz = y - z
      (dq, a') = quotRem dz $ scaleSize @n
  pure $
    UnsafeNote
      (Chroma
        (Deg $ x + dq * scaleSize @m) $
          mconcat
            [ accidental @n a'
            , weaken a
            , weaken $ invert acc
            ]
      )
      (IM.delete (scaleSize @m) d)

