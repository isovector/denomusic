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
    -- ^ Derivation of this note; invariant: all keys in this fmap are less than
    -- @n@.
  , n_deg :: Deg n
  , n_acc :: Accidentals n Int
    -- ^ Accidentals attached to this note; invariant: all keys are greater
    -- than @n@.
  }
  deriving stock (Generic, Eq)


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


-- | Renders the degree, tagged with its scale size as a superscript (@ᶜ@ for
-- the 12-scale), followed by its accidentals in brackets, coarsest scale
-- first. Each accidental is a count (omitted when it is 1), a sign, and a
-- subscript scale size, which is omitted for the 12-scale; e.g. @3⁷[2♭]@ is
-- degree 3 of the 7-scale, two steps down in the 12-scale. The brackets are
-- omitted when there are no accidentals. The derivation is not shown.
instance KnownNat n => Show (Note n) where
  showsPrec p (Note (Deg d) a) =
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

