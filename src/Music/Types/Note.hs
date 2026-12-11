{-# LANGUAGE AllowAmbiguousTypes           #-}
{-# LANGUAGE ViewPatterns                  #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

module Music.Types.Note
  ( Note (Note)
  , Chroma (..)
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


-- | A 'Chroma' is the combination of a scale degree and accidentals it might
-- be carrying on higher scales.
type Chroma :: Nat -> Type
data Chroma n = Chroma
  { c_deg :: Deg n
  , c_acc :: Accidentals n Int
  }
  deriving stock (Generic, Eq)

instance KnownNat n => Ord (Chroma n) where
  compare (Chroma (Deg n1) a1) (Chroma (Deg n2) a2) =
    compare (a1 <> unsafeAccidental @n n1) (a2 <> unsafeAccidental @n n2)

-- | Renders the degree, tagged with its scale size as a superscript (@ᶜ@ for
-- the 12-scale), followed by its accidentals in brackets, coarsest scale
-- first. Each accidental is a count (omitted when it is 1), a sign, and a
-- subscript scale size, which is omitted for the 12-scale; e.g. @3⁷[2♭]@ is
-- degree 3 of the 7-scale, two steps down in the 12-scale. The brackets are
-- omitted when there are no accidentals. The derivation is not shown.
instance KnownNat n => Show (Chroma n) where
  showsPrec p (Chroma (Deg d) a) =
    showParen (p > 6 && d < 0)
      $ shows d
      . showString (degScale $ scaleSize @n)
      . showAccs accs
    where
      accs = filter ((/= 0) . snd) $ IM.toAscList $ getAccidentals a

      showAccs [] = id
      showAccs (x : xs) =
        showChar '['
          . showAcc x
          . foldr (\y f -> showChar ' ' . showAcc y . f) id xs
          . showChar ']'

      showAcc (k, c) =
        (if abs c == 1 then id else showString $ show $ abs c)
          . showChar (if c > 0 then '♯' else '♭')
          . showString (scaleName k)

      degScale :: Int -> String
      degScale 12 = "ᶜ"
      degScale k  = superscript k

      scaleName 12 = ""
      scaleName k  = subscript k

      superscript = fmap (digitIn "⁰¹²³⁴⁵⁶⁷⁸⁹") . show
      subscript   = fmap (digitIn "₀₁₂₃₄₅₆₇₈₉") . show
      digitIn ds ch = ds !! (fromEnum ch - fromEnum '0')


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

instance Num (Note n) where
  fromInteger n = UnsafeNote (Chroma (fromInteger n) mempty) mempty
  (+) = error "Note doesn't support Num"
  (*) = error "Note doesn't support Num"
  (-) = error "Note doesn't support Num"
  abs = error "Note doesn't support Num"
  signum = error "Note doesn't support Num"

pattern Note :: Deg n -> Accidentals n Int -> Note n
pattern Note n a <- UnsafeNote (Chroma n a) _
  where
    Note n a = UnsafeNote (Chroma n a) mempty
{-# COMPLETE Note #-}


noteChroma :: Note n -> Chroma n
noteChroma (UnsafeNote c _) = c

noteDeg :: Note n -> Deg n
noteDeg (UnsafeNote (Chroma d _) _) = d


infixl 6 .+, .-
infixl 7 .*
(.+), (.-), (.*) :: Note n -> Deg n -> Note n
UnsafeNote (Chroma n a) d .+ n' = UnsafeNote (Chroma (n + n') a) d
UnsafeNote (Chroma n a) d .- n' = UnsafeNote (Chroma (n - n') a) d
UnsafeNote (Chroma n a) d .* n' = UnsafeNote (Chroma (n * n') a) d


-- | Transform a smaller-scale note into a larger-scale one. This pushes the
-- old degree into the derivation, maps the old pc by the function, and
-- preserves the octave.
up
    :: forall m n
     . (KnownNat m, KnownNat n, m < n)
    => (Deg m -> Chroma n)
    -> Note m
    -> Note n
up f (UnsafeNote (Chroma dm@(Deg m) a) d) = knownInduction @m $ knownInduction @n $ do
  let (a', n) = decompAccidental @n a
      Chroma dn a'' = f dm
  UnsafeNote
    { n_martyria = IM.insert (scaleSize @m) m d
    , n_chroma = Chroma (dn + n) $ a' <> a''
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
  let UnsafeNote (Chroma (Deg z) acc) _ = up f $ UnsafeNote (Chroma (Deg x) mempty) mempty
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


stepIn :: forall a n. (KnownNat a, KnownNat n, n <= a) => Int -> Note n -> Note n
stepIn k (UnsafeNote (Chroma a as) d) =
  case cmpNat (Proxy @n) (Proxy @a) of
    LTI -> UnsafeNote (Chroma a $ as <> accidental @a k) d
    EQI -> UnsafeNote (Chroma (a + Deg k) as) d

