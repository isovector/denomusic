{-# LANGUAGE AllowAmbiguousTypes    #-}
{-# LANGUAGE FunctionalDependencies #-}

module Music.Types.Chroma where

import Control.Lens (Lens', (+~), (%~), (&))
import Data.Functor.Apply (liftF2)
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

instance HasChroma n (Chroma n) where
  chromaL = id


infixl 6 .+, .-
infixl 7 .*
(.+), (.-), (.*) :: HasChroma n t => t -> Deg n -> t
t .+ n' = t & chromaL %~ \(Chroma n a) -> Chroma (n + n') a
t .- n' = t & chromaL %~ \(Chroma n a) -> Chroma (n - n') a
t .* n' = t & chromaL %~ \(Chroma n a) -> Chroma (n * n') a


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

chromaDeg :: Chroma m -> Deg m
chromaDeg (Chroma d _) = d

stepIn :: forall a n t. (HasChroma n t, KnownNat a, KnownNat n, n <= a) => Int -> t -> t
stepIn k = chromaL +~
  case cmpNat (Proxy @n) (Proxy @a) of
    LTI -> Chroma 0 $ accidental @a k
    EQI -> Chroma (Deg k) mempty


normalizeChroma :: forall n. KnownNat n => Chroma n -> Chroma n
normalizeChroma (Chroma (Deg a) as) = Chroma (Deg $ mod a $ scaleSize @n) as

