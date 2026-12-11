{-# LANGUAGE TypeAbstractions             #-}
{-# OPTIONS_GHC -Wno-overlapping-patterns #-}

module Music.Types.Note
  ( Note (..)
  , chroma
  , noteDeg
  , stepIn
  , up
  , pull
  , (.+)
  , (.-)
  , (.*)
  , KnownNat
  , type (<)
  ) where

import Data.Proxy
import Data.Group (invert)
import Data.Kind
import Data.Type.Ord
import GHC.Generics (Generic)
import GHC.TypeLits
import Music.Types.Accidentals
import Music.Types.Chroma
import Music.Types.Martyria
import Music.Types.Scale
import Music.Types.Deg
import Data.Generics.Labels ()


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
  deriving stock (Generic, Eq, Ord)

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
pull (Note (Chroma (Deg y) a) (Derived @x m sc (Deg x))) =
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
        _ -> Nothing

