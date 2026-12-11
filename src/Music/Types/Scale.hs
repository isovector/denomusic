{-# LANGUAGE AllowAmbiguousTypes           #-}
{-# LANGUAGE TypeAbstractions              #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

module Music.Types.Scale
  ( Scale (Inject, Periodic, Id, Composed)
  , scaleMap
  , scaleDict
  , mkScale
  , mkSomeScale
  , Dict(..)
  , periodicMap
  , invertScale
  ) where

import Data.Typeable
import Data.SNat
import Data.Map qualified as M
import Data.Set qualified as S
import Data.Set (Set)
import Control.Category
import Data.Fin
import Data.Foldable
import Data.Kind
import Data.MVec
import Data.Ord (Down(..), comparing)
import Data.OrdI
import Data.Type.Ord
import GHC.TypeLits hiding (SNat)
import Music.Types.Accidentals
import Music.Types.Chroma
import Music.Types.Deg
import Prelude hiding (id, (.))

type Scale :: Nat -> Nat -> Type
data Scale a b where
  Id :: Scale a a
  Inject
    :: (KnownNat a, KnownNat b, a < b)
    => Scale a b
  Periodic
    :: (KnownNat a, KnownNat b, 1 <= a, a < b)
    => MVec b a (Accidentals b Int) -> Scale a b
  Compose
    :: forall b a c
     . (KnownNat a, KnownNat b, KnownNat c, a < b, b < c)
    => Scale b c -> Scale a b -> Scale a c

pattern Composed :: () => (KnownNat a, KnownNat b, KnownNat c, a < b, b < c) => Scale b c -> Scale a b -> Scale a c
pattern Composed g f <- Compose g f

{-# COMPLETE Id, Inject, Periodic, Composed #-}

instance Category Scale where
  id = Id
  Id . f = f
  f . Id = f
  g . Compose f2 f1 = composeNonId (g . f2) f1
  g . f@Inject = composeNonId g f
  g . f@Periodic{} = composeNonId g f

instance Eq (Scale a b) where
  s1 == s2 = compare s1 s2 == EQ

instance Ord (Scale a b) where
  compare Id Id = EQ
  compare Id Compose{} = LT
  compare Inject Inject = EQ
  compare Inject Periodic{} = LT
  compare Inject Compose{} = LT
  compare Periodic{} Inject = GT
  compare (Periodic m1) (Periodic m2) = compare m1 m2
  compare Periodic{} Compose{} = LT
  compare Compose{} Id = GT
  compare Compose{} Inject = GT
  compare (Compose @b1 f1 g1) (Compose @b2 f2 g2) = either id id $ do
    Dict <- liftOrdI $ cmpNat (Proxy @b1) (Proxy @b2)
    pure $ compare f1 f2 <> compare g1 g2
  compare Compose{} Periodic{} = GT

instance Show (Scale a b) where
  showsPrec _ Id = showString "id"
  showsPrec d Inject =
    showParen (d > 10) $
      showString "Inject @" . shows (scaleSize @a)
        . showString " @" . shows (scaleSize @b)
  showsPrec d (Periodic m) =
    showParen (d > 10) $ showString "Periodic " . showsPrec 11 m
  showsPrec d (Compose g f) =
    showParen (d > 9) $ showsPrec 9 g . showString " . " . showsPrec 9 f

periodicMap
    :: forall m n
     . (KnownNat m, KnownNat n, m < n)
    => (Fin m -> Chroma n)
    -> Chroma m
    -> Chroma n
periodicMap f (Chroma (Deg dm) o)
  = knownInduction @m
  $ let (oct, pc) = divMod dm $ scaleSize @m
        (Chroma (Deg dn) o') = f $ toEnum pc
        (o'', od) = decompAccidental @n o
    in Chroma (od + Deg (dn + oct * scaleSize @n)) $ o' <> o''

scaleMap :: forall a b. Scale a b -> Deg a -> Chroma b
scaleMap Id d = Chroma d mempty
scaleMap (Periodic slots) d =
  knownInduction @b
    $ periodicMap
        ((\(pc, a) -> Chroma (fromIntegral pc) a) . mlookup slots)
    $ Chroma d mempty
scaleMap Inject (Deg d) = Chroma (Deg d) mempty
scaleMap (Compose g f) d = do
  let Chroma d' a = scaleMap f d
      (a', dx) = decompAccidental a
      Chroma d'' a'' = scaleMap g d'
  Chroma (d'' + dx) $ a' <> a''


mkScale :: forall c s. (KnownNat c, KnownNat s, 1 <= s) => Set (Chroma s) -> Scale c s
mkScale ss = mkSomeScale ss $ \(s :: Scale c' s) ->
  case scaleDict s of
    Left Dict ->
      -- NOTE(sandy): This pattern match ought not be necessary, since the Dict
      -- shows us that c ~ s. But GHC spins on this evidence for whatever
      -- reason.
      case eqT @c @c' of
        Just Refl -> s
        Nothing -> error "mkScale very much impossible"
    Right Dict ->
      case eqT @c @c' of
        Just Refl -> s
        Nothing -> error "mkScale was given the wrong size!"


mkSomeScale :: forall s r. (KnownNat s, 1 <= s) => Set (Chroma s) -> (forall c. Scale c s -> r) -> r
mkSomeScale ss k = knownInduction @s $ do
  let pcs = M.fromList $ do
              Chroma (Deg d) as <- S.toList $ S.map normalizeChroma ss
              pure $ (fromIntegral @_ @(Fin s) d, as)
  case makeSomeMVec pcs of
    SomeMVec (mv :: MVec s c (Accidentals s Int)) ->
      case mvecSizeC mv of
        Dict ->
          case toUNat $ SNat @c of
            UZero -> error "mkSomeScale was given an empty set"
            USucc _ ->
              case cmpNat (Proxy @c) (Proxy @s) of
                LTI -> k $ Periodic mv
                EQI -> k Id

invertScale :: Scale a b -> Chroma b -> Chroma a
invertScale Id c = c
invertScale (Periodic slots) (Chroma d a) = undefined -- inverting (choosing Nearest) slots
invertScale Inject (Chroma (Deg d) a) = Chroma (Deg d) $ weaken a
invertScale (Compose g f) c = invertScale f $ invertScale g c

inverting
    :: forall a b
     . (KnownNat a, KnownNat b, 1 <= a, a < b)
    => (forall x. (Ord x, KnownNat b) => Fin b -> [(Fin b, x)] -> (Int, x))
       -- ^ Given the target pitch class and the (non-empty) image of the
       -- scale, choose a candidate along with an octave offset to apply to
       -- it. Parametricity in @x@ guarantees the result came from the image.
    -> MVec b a (Accidentals b Int)
    -> Fin b -> Chroma a
inverting choose sc = knownInduction @a $ knownInduction @b $ do
  let img :: [(Fin b, Chroma a)]
      img = do
        a <- [0 .. maxBound @(Fin a)]
        let (b, accs) = mlookup sc a
        pure (b, Chroma (fromIntegral a) $ weaken $ fmap negate accs)
  \b ->
    case lookup b img of
      Just a -> a
      Nothing -> do
        let (ox, chosen) = choose b img
            (b', Chroma da os) =
              case find ((== chosen) . snd) img of
                Just c -> c
                Nothing -> error "invertScale: impossible; chooser escaped the image"
            -- How far (in steps of @b@) the requested pitch class is from
            -- the chosen candidate, accounting for any octave wraparound.
            diff = fromIntegral b - (fromIntegral b' + ox * scaleSize @b)
        Chroma (da + Deg (ox * scaleSize @a)) $ os <> accidental @b diff


data Quantization = Below | Above | Nearest
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Build a chooser that prefers candidates satisfying @acceptable@, picking
-- among them with @getBest@. If none are acceptable, wrap around by
-- @octOffset@ octaves and pick from the whole image.
directional
    :: Ord x
    => (Fin b -> Fin b -> Bool)
    -> (forall y. Ord y => [y] -> y)
    -> Int
    -> Fin b
    -> [(Fin b, x)]
    -> (Int, x)
directional acceptable getBest octOffset b img =
  case filter (flip acceptable b . fst) img of
    [] -> (octOffset, snd $ getBest img)
    cs -> (0, snd $ getBest cs)


choosing
  :: forall b
   . Quantization
  -> (forall x. (Ord x, KnownNat b) => Fin b -> [(Fin b, x)] -> (Int, x))
choosing Below = directional (>=) minimum 1
choosing Above = directional (<=) maximum (-1)
choosing Nearest = \b img -> knownInduction @b $ fmap snd $ do
  let key (ox, (cb, n)) =
        let d = fromIntegral b - (fromIntegral cb + ox * scaleSize @b) :: Int
         in (abs d, d < 0, Down n)
  minimumBy (comparing key) $ do
    c <- img
    ox <- [-1, 0, 1]
    pure (ox, c)


-- | Compose onto a primitive-or-'Compose' @f@. If @g@ turns out to be an
-- identity, the result is just @f@.
composeNonId
    :: (KnownNat a, KnownNat b, a < b)
    => Scale b c -> Scale a b -> Scale a c
composeNonId g f =
  case scaleDict g of
    Left Dict -> f
    Right Dict -> Compose g f

-- | GHC can't chain @<@ on its own, so check it at runtime. The failure
-- branches are unreachable when the premises hold.
ltTrans
    :: forall a b c
     . (KnownNat a, KnownNat c, a < b, b < c)
    => Dict (KnownNat a, KnownNat c, a < c)
ltTrans =
  case cmpNat (Proxy @a) (Proxy @c) of
    LTI -> Dict
    _ -> error "ltTrans: impossible; < is transitive"


scaleDict :: forall a b. Scale a b -> Either (Dict (a ~ b)) (Dict (KnownNat a, KnownNat b, a < b))
scaleDict Id = Left Dict
scaleDict Inject = Right Dict
scaleDict Periodic{} = Right Dict
scaleDict (Compose @m _ _) = Right $ ltTrans @a @m @b

