{-# LANGUAGE AllowAmbiguousTypes           #-}
{-# LANGUAGE FunctionalDependencies        #-}
{-# LANGUAGE ViewPatterns                  #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

module Music.Types.Note
  ( Note (Note)
  , Chroma (..)
  , HasChroma (..)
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

import Control.Lens (Lens', (+~))
import Data.Functor.Apply (liftF2)
import Data.Group (invert)
import Data.IntMap qualified as IM
import Data.Kind
import Data.Proxy
import Data.Type.Ord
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

instance Num (Chroma n) where
  fromInteger n = Chroma (fromInteger n) mempty
  Chroma a as + Chroma b bs = Chroma (a + b) $ as <> bs
  Chroma a as - Chroma b bs = Chroma (a - b) $ as <> fmap negate bs
  Chroma a (as) * Chroma b (bs) = Chroma (a * b) $ liftF2 (*) as bs
  abs    (Chroma a as) = Chroma (abs a)    $ fmap abs    as
  signum (Chroma a as) = Chroma (signum a) $ fmap signum as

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

class HasChroma n a | a -> n where
  chromaL :: Lens' a (Chroma n)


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


upChroma
    :: forall m n
     . (KnownNat m, KnownNat n, m < n)
    => (Deg m -> Chroma n)
    -> Chroma m
    -> Chroma n
upChroma f (Chroma dm a) = do
  let (a', n) = decompAccidental @n a
      Chroma dn a'' = f dm
  Chroma (dn + n) $ a' <> a''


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


stepIn :: forall a n t. (HasChroma n t, KnownNat a, KnownNat n, n <= a) => Int -> t -> t
stepIn k = chromaL +~
  case cmpNat (Proxy @n) (Proxy @a) of
    LTI -> Chroma 0 $ accidental @a k
    EQI -> Chroma (Deg k) mempty

