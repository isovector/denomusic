{-# LANGUAGE AllowAmbiguousTypes           #-}
{-# LANGUAGE ViewPatterns                  #-}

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

import Data.Type.Ord
import Data.Proxy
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
  , n_acc :: Accidentals n Int
    -- ^ Accidentals attached to this note; invariant: all keys are greater
    -- than @n@.
  }
  deriving stock (Generic, Eq)
  deriving stock Show


instance KnownNat n => Ord (Note n) where
  compare (UnsafeNote d1 (Deg n1) a1) (UnsafeNote d2 (Deg n2) a2) =
    mconcat
      [ compare (a1 <> unsafeAccidental @n n1) (a2 <> unsafeAccidental @n n2)
      , compare d1 d2
      ]


pattern Note :: Deg n -> Accidentals n Int -> Note n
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
     . (KnownNat m, KnownNat n, m < n)
    => (Fin m -> (Fin n, Accidentals n Int))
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
     . (KnownNat m, KnownNat n, m < n)
    => (Fin m -> (Fin n, Accidentals n Int))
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
          , weaken a
          , weaken $ invert acc
          ]


stepIn :: forall a n. (KnownNat a, KnownNat n, n <= a) => Int -> Note n -> Note n
stepIn k (UnsafeNote d a as) =
  case cmpNat (Proxy @n) (Proxy @a) of
    LTI -> UnsafeNote d a $ as <> accidental @a k
    EQI -> UnsafeNote d (a + Deg k) as


