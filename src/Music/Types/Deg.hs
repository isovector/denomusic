{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ViewPatterns        #-}

module Music.Types.Deg where

import Data.Fin (Fin, knownInduction)
import Data.Kind
import Data.Proxy
import GHC.Generics
import GHC.TypeLits


type Deg :: Nat -> Type
newtype Deg n = Deg
  { getDeg :: Int
  }
  deriving stock (Generic)
  deriving newtype (Eq, Ord, Show, Num, Enum, Real, Integral)


pattern OctPC :: forall n. KnownNat n => Int -> Fin n -> Deg n
pattern OctPC q n
  <- Deg (flip divMod (scaleSize @n) -> (q, knownInduction @n fromIntegral -> n))
  where
    OctPC q n
      = knownInduction @n
      $ Deg
      $ fromIntegral n + q * scaleSize @n

{-# COMPLETE OctPC #-}


scaleSize :: forall n a. (KnownNat n, Num a) => a
scaleSize = fromInteger $ natVal $ Proxy @n

