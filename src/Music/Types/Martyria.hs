{-# LANGUAGE TypeAbstractions #-}

module Music.Types.Martyria
  ( Martyria (..)
  , alignWithMartyria
  ) where

import Data.Kind
import Data.OrdI
import Data.Proxy
import Data.These
import Data.Type.Ord
import GHC.TypeLits
import Music.Types.Deg
import Music.Types.Scale


type Martyria :: Nat -> Type
data Martyria n where
  Primitive :: Martyria n
  Derived
    :: (KnownNat m, m < n)
    => Martyria m
    -> Scale m n
    -> Deg m
    -> Martyria n

instance Eq (Martyria n) where
  m1 == m2 = compare m1 m2 == EQ

instance Ord (Martyria n) where
  compare Primitive Primitive = EQ
  compare (Derived @m1 m1 s1 d1) (Derived @m2 m2 s2 d2) = either id id $ do
    Dict <- liftOrdI $ cmpNat (Proxy @m1) (Proxy @m2)
    pure $ compare d1 d2 <> compare s1 s2 <> compare m1 m2
  compare Primitive Derived{} = LT
  compare Derived{} Primitive = GT

instance Show (Martyria n) where
  show = show . collectDegs


data SomeDeg where
  SomeDeg :: KnownNat n => Deg n -> SomeDeg

instance Show SomeDeg where
  showsPrec n (SomeDeg d) = showsPrec n d


collectDegs :: Martyria n -> [SomeDeg]
collectDegs Primitive = []
collectDegs (Derived m _ d) = SomeDeg d : collectDegs m


alignWithMartyria
  :: (forall m. (KnownNat m) => These (Deg m) (Deg m) -> Deg m)
  -> Martyria n
  -> Martyria n
  -> Martyria n
alignWithMartyria _ Primitive Primitive = Primitive
alignWithMartyria k (Derived m1 s1 d1) Primitive = Derived (alignWithMartyria k m1 Primitive) s1 $ k $ This d1
alignWithMartyria k Primitive (Derived m2 s2 d2) = Derived (alignWithMartyria k Primitive m2) s2 $ k $ That d2
alignWithMartyria k (Derived @m1 m1 s1 d1) (Derived @m2 m2 s2 d2) =
  case cmpNat (Proxy @m1) (Proxy @m2) of
    LTI -> error "dropping m1"
    GTI -> error "dropping m2"
    EQI ->
      case s1 == s2 of
        True -> Derived (alignWithMartyria k m1 m2) s1 $ k $ These d1 d2
        False ->
          -- TODO(sandy): is this actually a problem?
          error "aligning two notes with different scales"

