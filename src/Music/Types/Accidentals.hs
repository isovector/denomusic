{-# LANGUAGE AllowAmbiguousTypes           #-}
{-# LANGUAGE RoleAnnotations               #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

module Music.Types.Accidentals
  ( Accidentals
  , accidental
  , getAccidentals
  , getAccidental
  , weaken
  , decompAccidental
  , unsafeAccidental
  ) where

import Data.Functor.Apply
import Data.Function (on)
import Data.Group
import Data.IntMap (IntMap)
import Data.IntMap qualified as IM
import Data.IntMap.Monoidal (MonoidalIntMap(..))
import Data.Kind
import Data.Semigroup (Sum(..))
import Data.Type.Ord
import GHC.Generics (Generic)
import GHC.TypeLits
import Music.Types.Deg


-- | @'Accidentals' n@ is a generalized notion of accidentals; the invariant
-- here is that you may only have accidentals in scales that are larger than
-- @n@.
type Accidentals :: Nat -> Type -> Type
type role Accidentals nominal representational
newtype Accidentals n a = Accidentals
  { getAccidentals :: IntMap a
  }
  deriving stock (Generic, Functor)
  deriving newtype (Show)
  deriving (Semigroup, Monoid) via MonoidalIntMap (Sum a)
  deriving Apply via IntMap

instance Num a => Group (Accidentals n a) where
  invert = fmap negate

normalizeAccidentals :: (Num a, Eq a) => Accidentals n a -> Accidentals n a
normalizeAccidentals = Accidentals . IM.filter (/= 0) . getAccidentals

instance (Eq a, Num a) => Eq (Accidentals n a) where
  (==) = on (==) (getAccidentals . normalizeAccidentals)

instance (Ord a, Num a) => Ord (Accidentals n a) where
  compare a b =
    maybe EQ (flip compare 0 . snd)
      $ IM.lookupMin
      $ getAccidentals
      $ normalizeAccidentals
      $ a <> fmap negate b


-- | Shift an @Accidentals m@ into an @Accidentals n@, pulling out any degree
-- @n@ which might have existed in the accidental at the time.
decompAccidental
  :: forall n m
   . (KnownNat m, KnownNat n, m < n)
  => Accidentals m Int
  -> (Accidentals n Int, Deg n)
decompAccidental o
  = maybe
      (strengthen o, 0)
      ( (strengthen o,)
      . Deg
      )
  $ IM.lookup (scaleSize @n)
  $ getAccidentals o


getAccidental :: forall n m. (KnownNat m, KnownNat n, m < n) => Accidentals m Int -> Deg n
getAccidental = snd . decompAccidental

weaken :: forall n m. (m < n) => Accidentals n Int -> Accidentals m Int
weaken (Accidentals a) = Accidentals a

strengthen :: forall m n. (KnownNat n, m < n) => Accidentals m Int -> Accidentals n Int
strengthen (Accidentals a) = Accidentals $ IM.filterWithKey (\k _ -> k > scaleSize @n) a

accidental :: forall n m a. (KnownNat m, KnownNat n, m < n) => a -> Accidentals m a
accidental = unsafeAccidental @n

unsafeAccidental :: forall n m a. KnownNat n => a -> Accidentals m a
unsafeAccidental = Accidentals . IM.singleton (scaleSize @n)

