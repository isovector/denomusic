# A History of Representations in denomusic

This repository is a long-running experiment in writing a music combinator
library in Haskell. This document lists the main representations of
`Music` / `Signal` / `SF` / etc. that it has gone through, as recorded in the
git history (July 2025 – December 2026). Harmony is mentioned only where its
kinds changed. Scales are omitted.

---

## Era 1: Rhythm trees over step functions (Jul 2025)

### 1. Interval-tree rhythm — `bdd95e8` (initial commit)

```haskell
data IntervalMap a = Empty | Full a | Interval [IntervalMap a]
data Durated a = Durated { getDuration :: Rational, getValue :: a }
```

Music is a tree that splits a span into equal parts. There is also a
Euterpea-based `Legacy.hs`.

### 2. `Rhythm` over step functions — `79dae6f` … `81bdd78`

```haskell
data Rhythm a
  = Empty
  | Full a
  | Seq (SF Rational (Rhythm a))   -- divides [0,1)
  | Par (Rhythm a) (Rhythm a)
```

Here `SF` is `Data.Function.Step`, a step function, not yet a signal function.
A child is a step function from position in `[0,1)` to a sub-rhythm. `Durated`
was removed in `c8ea626`.

### 3. `Score` / `Music` over rhythms — `81bdd78`

```haskell
data Score a = Score { duration :: Rational, unScore :: IntervalMap Rational (Rhythm a) }
newtype Music a = Music [Rhythm a]   -- bars
```

---

## Era 2: Tiles and DUAL trees (Nov 2025)

### 4. DUALTree `Score` with matrix transforms — `02b9d73`

```haskell
newtype Score a = Score
  { unScore :: DUALTree (Matrix Rational) (Envelope Rational) Void a }
```

### 5. `Tile`: duration plus a heap of events, in the style of Hudak's temporal tiled music — `1c9a417` … `9b1891c`

```haskell
data Tile a = Tile Rational (SHeap a)
data Events a = Events { e_events :: Seq (Rational, a), e_at :: Rational }
```

A monadic interface was tried (`bbe910a`) and then dropped ("Not actually a
monad", `57b5022`).

### 6. DUAL `Score` with affine envelopes — `17fb08c`

```haskell
newtype Score a = Score
  { unScore :: DUALTree (Envelope Rational) (Sum Rational) Ann a }
```

This replaced `Tile`. Voices were added to the envelope later (`e80f3d9`).

---

## Era 3: Monads and DUAL music (Nov – Dec 2025)

### 7. "Mad Music" / Music monad — `b69e8b6`, `4c45f94`

```haskell
newtype Music gbl lcl w a = Music
  { unMusic :: RWS (Rational -> gbl, gbl -> lcl) (Score w) Rational a }
type Voice lcl = Music (Chord lcl) lcl
```

The reader holds a time-varying global context (harmony) and a projection to
local context. The writer is a `Score` and the state is the current time.

*Harmony kinds:* `T { extrinsic, intrinsic :: Int }`, a pair of offsets (one
against the scale, one inside the chord).

### 8. Monomorphic DUAL `Music` — around `dea0826`

```haskell
newtype Music = Music { unMusic :: DUALTree Envelope UpAnnot Annotation T }
```

The tree's leaves are harmonic motions (`T`). The envelope carries duration,
offset and the current scale. Annotations carry time signatures and similar.

---

## Era 4: "Back to denotations" — voices of step functions (Dec 2025 – Jan 2026)

### 9. Voices of step functions — `e825cd1`, `7cffd40`

```haskell
data Music v a = Everywhere a | Voices (MonoidalMap v (Voice a))
data Voice a = Voice (Sum Rational) (SF Rational a) | Always a
```

### 10. Music as a function to voices — `890e5ce`, `1522e94`

```haskell
newtype Music v a = Music { getVoices :: v -> Voice a }
data Voice a
  = Voice (Sum Rational) (SF Rational (Maybe a))
  | Drone a
  | Empty
```

This became Applicative, Traversable and Alternative, with tests checked by the
`checkers` library.

### 11. Duration-tagged monoidal map — `71c7d73` ("Second Great Refactor"), `649738b`

```haskell
data Music v a = Music { duration :: Rational, getVoices :: MonoidalMap v (Voice a) }
newtype Voice a = Voice { unVoice :: SF Rational (Maybe a) }
  -- Applicative via Compose (SF Rational) Maybe
```

Voice purposes (melodic, root, harmonic) were added in `75df99e`.

*Harmony kinds:* `T` gains a type-level hierarchy,
`T :: [Hierarchy] -> Type` with `Subchord | Chord | Scale | Chroma` (the
"Quadruple hierarchy" commit, `edff59f`). `1522e94` "Length-parametric T" also
lands here.

### 12. Interval map over extended reals — `1ee2e04` (Jun 2026, a brief experiment)

```haskell
data Bounds = NegInf | Bound Rational | PosInf
newtype Music a = Music { unMusic :: IntervalMap Bounds a }
```

---

## Era 5: FRP (Sep 2026 – present)

### 13. Arrowized FRP with a clocked, writer-based signal — `b052d72`

```haskell
newtype Clock = Clock { getClock :: [Time] }
data Signal a = Signal { clock :: Clock, sample :: Time -> Writer (Set Music) a }
newtype SF a b = SF { runSF :: Signal a -> Signal b }
newtype Event a = MkEvent { eventToMaybe :: Maybe a }
```

How this evolved:

- A symbolic `Clock = Never | At Time | Every Rational` was tried (`f5eaa16`)
  and later deleted (`9ce07a6`).
- The writer output was generalised to `SF m a b` (`61075df`), then to
  `Writer (Set (Time, m))`.
- Music became just `type Music = SF (Reg PitchClass)` (`b921d25`).
- The writer was removed (`3ed2630`), giving
  `Signal a = { clock, sample :: Time -> a }`, with notes as
  `Notes a = Set (Time, a)`.

*Harmony kinds:* `T [4,7,12]`, a type-level list of scale sizes, used as
`(MetaScale 4, T [4,7,12])`.

### 14. Structured signal GADTs — `b54804d` … `8167594`

```haskell
-- af1b250
data Sig2 a = Const a | Continuous (Time -> a) | Discrete (b -> a) [(Time, b)]

-- 385eb48 / 8167594
data Signal a where
  Discrete :: (Time -> b -> a) -> (Time -> a) -> [(Time, b)] -> Signal a
  Stepwise :: (Time -> b -> a) -> b -> [(Time, b)] -> Signal a
  Hybrid   :: Signal a -> [(Time, Signal a)] -> Signal a

-- sequencing monad over SF
newtype Seq i o a = Seq { unSeq :: Cont (SF i o) a }
```

### 15. Segmented signal (the current core) — `2773caa` ("Much simpler Signal type")

```haskell
data Step a = Step { stepVal :: Maybe a, step :: Time -> a }  -- renamed Segment in 292fbb1
data Signal a = Signal (Time -> a) [(Time, Step a)]
newtype SF a b = SF { runSF :: Signal a -> Signal b }
```

This has survived to HEAD. Additions since then:

- `ArrowLoop` (`c3813e2`)
- a `Time` newtype (`7795745`)
- Foldable instances for `Signal` and `SF` (`9322004`, `2b85f48`)
- Semigroup/Monoid instances for `Signal` (`a9acf57`)

*Harmony kinds:*

- `T xs` became a functor, `T xs a` (`a241e5e`).
- `Vertical v a = v -> a` (`62e3fe1`), then `Vertical = Vec n` (`22c7b04`).
- `Note n = Note (Deg n) (Accidentals Int)`.
- `VoiceLeading` became an invertible iso (`AnIso'`).

---

## Era 5b: Layers on top of `SF`

### 16. `Horizontal`, a sequencing layer

| Commit    | Representation |
|-----------|----------------|
| `9e02638` | `Horizontal i o = Timed (SF i o)` |
| `d4c7b15` | `Timed (SF i (Event (Timed o)))`, duration "baked in" |
| `4cb8698` | `SF i (o, Event ())`, outputs with an end event |
| `f71a2c8` | `Horizontal r o a = forall b. (o -> b) -> Cont (Signal (HState b)) a`: CPS monad over `Signal`, indexed by `Restful` |
| `254c529` | defined via a generic `Yo f o a = forall b. (o -> b) -> Cont (f b) a` |
| `aa0f613` | "Bring back SF!": `Horizontal r i o a = forall b. (o -> b) -> Cont (SF i (HState b)) a` |

`HState` holds the output plus start and stop events. `Timed` was renamed to
`Span` (`c61f4c5`).

### 17. `MusicF` — `7fc1aea` (`Music/Types2.hs`)

```haskell
newtype MusicF a b = MusicF { unMusicF :: (Duration, SF a (b, Attacks ())) }
  -- Arrow via StaticArrow ((,) Duration) (WriterArrow (Attacks ()) SF)
data Attacks a = Attacks { a_attacks :: Event a, a_releases :: Event () }
type Music a = forall x. MusicF x a
```

This is a static duration paired with a signal function that writes attack and
release events. `getMusic` turns it into `SF x (Event (Span a))`.

In `0a83911` it moved to `Music/Types/Music.hs`. In `18f0533` the
`Horizontal` layer (and `Ex/BlogPost.hs`, `Ex/Tintinnabuli.hs`) was removed,
so `MusicF` became the only sequencing representation.

### 18. `MusicF` with `State` — `5590eb7`

```haskell
newtype MusicF a b = MusicF
  { unMusicF :: (Duration, SF (a, Attacks ()) (b, Attacks ())) }
  -- via StaticArrow ((,) Duration) (StateArrow (Attacks ()) SF)
```

The writer became a state, so a piece could read incoming attacks. `fresh`
and `preserve` controlled whether the state was passed through.

### 19. `MusicF` as plain `SF` (latest) — `af18acf`

```haskell
newtype MusicF a b = MusicF { unMusicF :: (Duration, SF a b) }
  -- via StaticArrow ((,) Duration) SF
instance b ~ Attacks x => Semigroup (MusicF a b)
instance Alternative Attacks
getMusic :: MusicF x (Attacks a) -> SF x (Event (Span a))
```

The arrow transformer is gone. The threaded `Attacks` state caused spooky
action at a distance: any piece could see, and change, attacks it had not
produced, so the rhythm of one part leaked into unrelated parts. `Attacks`
now lives in the output type (`Attacks a` carries both attack payloads and
releases), so each piece's rhythm is just its own value.

The `Semigroup`/`Monoid` instances are now over `Attacks x` (via
`b ~ Attacks x`), not `Monoid b`. Rhythm generators can still be multiplied
out, and `MusicF` is a monoid without needing a `Monoid` on the payload type.

---

## Recurring themes

- **Step function → signal function.** `SF` started as `Data.Function.Step` (a
  function of time) and ended as an arrow `Signal a -> Signal b`.
- **Where duration lives.**
  1. A field of `Score` or `Music`.
  2. A `Sum` in the DUAL tree's up-annotation.
  3. A `Timed` wrapper.
  4. A stop event.
  5. A static `Duration` in `MusicF` (current).
- **How voices are handled.**
  1. A field in the envelope.
  2. `v -> Voice a`.
  3. `MonoidalMap v`.
  4. `Vertical = Vec n` built on top of a single-voice `SF` (current).
- **Sequencing.**
  1. RWS monad (era 3).
  2. `Cont (SF i o)` (`Seq`).
  3. A CPS `Horizontal` / `Yo`.
  4. The arrow-based `MusicF`: writer (`7fc1aea`), then state (`5590eb7`),
     then a plain `SF` producing `Attacks` (`af18acf`, current).
