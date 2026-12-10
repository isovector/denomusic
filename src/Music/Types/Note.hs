{-# LANGUAGE AllowAmbiguousTypes           #-}
{-# LANGUAGE ViewPatterns                  #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

module Music.Types.Note
  ( Note (Note)
  , noteDeg
  , stepIn
  , up
  , pull
  , (.+)
  , (.-)
  , (.*)
  , KnownNat
  ) where

import Data.Fin
import Data.Group (invert)
import Data.IntMap qualified as IM
import Data.Kind
import GHC.Generics (Generic)
import GHC.TypeLits
import Music.Types.Accidentals
import Music.Types.Deg


type Note :: Nat -> Type
data Note n = UnsafeNote
  { n_deriv :: IM.IntMap Int
    -- ^ Derivation of this note; invariant: all keys in this map are less than
    -- @n@.
  , n_deg :: Deg n
  , n_acc :: Accidentals Int
    -- ^ Accidentals attached to this note; invariant: all keys are greater
    -- than @n@.
  }
  deriving stock (Generic, Eq)
  deriving stock Show

instance KnownNat n => Ord (Note n) where
  compare (UnsafeNote d1 (Deg n1) a1) (UnsafeNote d2 (Deg n2) a2) =
    mconcat
      [ compare (a1 <> accidental @n n1) (a2 <> accidental @n n2)
      , compare d1 d2
      ]

pattern Note :: Deg n -> Accidentals Int -> Note n
pattern Note n a <- UnsafeNote _ n a
{-# COMPLETE Note #-}

instance Num (Note n) where
  fromInteger n = UnsafeNote mempty (fromInteger n) mempty
  (+) = error "Note doesn't support Num"
  (*) = error "Note doesn't support Num"
  (-) = error "Note doesn't support Num"
  abs = error "Note doesn't support Num"
  signum = error "Note doesn't support Num"

-- instance Show (Note n) where
--   showsPrec p (Note n (Accidentals m))
--     | IM.null m = showsPrec p n
--     | otherwise = showParen (p >= 11)
--         $ showString "stepsIn "
--         . showsPrec 11 (IM.toList m)
--         . showChar ' '
--         . showsPrec 11 n


noteDeg :: Note n -> Deg n
noteDeg (Note d _) = d

infixl 6 .+, .-
infixl 7 .*
(.+), (.-), (.*) :: Note n -> Deg n -> Note n
UnsafeNote d n a .+ n' = UnsafeNote d (n + n') a
UnsafeNote d n a .- n' = UnsafeNote d (n - n') a
UnsafeNote d n a .* n' = UnsafeNote d (n * n') a


-- | Transform a smaller-scale note into a larger-scale one. This pushes the
-- old degree into the derivation, maps the old pc by the function, and
-- preserves the octave.
up
    :: forall m n
     . (KnownNat m, KnownNat n, m + 1 <= n)
    => (Fin m -> (Fin n, Accidentals Int))
    -> Note m
    -> Note n
up f (UnsafeNote d (Deg m) a) = knownInduction @m $ knownInduction @n $ do
  let (a', n) = decompAccidental @n a
      (q, pc) = divMod m $ scaleSize @m
      (pc', a'') = f $ fromIntegral pc
  UnsafeNote
    { n_deriv = IM.insert (scaleSize @m) m d
    , n_deg = Deg q * scaleSize @n + fromIntegral pc'  + n
    , n_acc = a' <> a''
    }

-- | Attempt to pullback on 'up'. When the note cannot be cleanly projected
-- down into the smaller scale, it will be re-spelled in terms of the derived
-- note (adding accidentals to scale @n@.)
pull
    :: forall m n
     . (KnownNat m, KnownNat n, m + 1 <= n)
    => (Fin m -> (Fin n, Accidentals Int))
    -> Note n
    -> Maybe (Note m)
pull f (UnsafeNote d (Deg y) a) = do
  x <- IM.lookup (scaleSize @m) d
  let Note (Deg z) acc = up f $ UnsafeNote mempty (Deg x) mempty
      dz = y - z
      (dq, a') = quotRem dz $ scaleSize @n
  pure $
    UnsafeNote
      (IM.delete (scaleSize @m) d)
      (Deg $ x + dq * scaleSize @m) $
        mconcat
          [ accidental @n a'
          , a
          , invert acc
          ]


-- normalizeNote :: forall n. KnownNat n => Note n -> Note n
-- normalizeNote (Note (Deg a) as) = Note (Deg $ mod a $ scaleSize @n) as


stepIn :: forall m n. (KnownNat m, KnownNat n, m <= n) => Int -> Note m -> Note m
stepIn k (UnsafeNote d a as) =
  case scaleSize @m == scaleSize @n of
    True -> UnsafeNote d (a + Deg k) as
    False -> UnsafeNote d a $ as <> accidental @n k


-- stepsIn :: [(Int, Int)] -> Note n -> Note n
-- stepsIn ks (Note a as) = Note a $ as <> Accidentals (IM.fromListWith (+) ks)


-- dropAccidental :: forall c n. KnownNat c => Note n -> Note n
-- dropAccidental (Note n o) = Note n $ fst $ decompAccidental @c o


-- newtype Octave = Octave
--   { getOct :: Int
--   }
--   deriving stock (Generic)
--   deriving newtype (Eq, Ord, Show, Num, Enum, Real, Integral)
--   deriving (Semigroup, Monoid) via Sum Int


-- addOctave :: forall n. KnownNat n => Octave -> Note n -> Note n
-- addOctave o n = n + fromIntegral (getOct o * scaleSize @n)

-- inOctave :: forall n. KnownNat n => Octave -> Note n -> Note n
-- inOctave o = addOctave o . normalizeNote

