{-# LANGUAGE DeriveAnyClass       #-}
{-# OPTIONS_GHC -Wno-orphans      #-}

module DenoMusic.Play (play, toPitches, toEPitch) where

import Control.DeepSeq (NFData(rnf))
import DenoMusic.NotationBackend (note7ToReg)
import DenoMusic.ToNotes
import DenoMusic.Types (PitchClass (..), Reg (..))
import Euterpea qualified as E
import FRP.Types
import Music.Types


-- | Flatten music into spelled Euterpea pitches, where @0 :: Note 7@ is
-- middle C. Goes through the same 'ToNotes' instances and spelling
-- ('note7ToReg') used for notation, so enharmonics (e.g. @Ef@ vs @Ds@) are
-- preserved.
toPitches :: ToNotes 7 a => a -> E.Music E.Pitch
toPitches = fmap toEPitch . toNotesMusic @7

-- | Spell a diatonic note as a Euterpea pitch.
toEPitch :: Note 7 -> E.Pitch
toEPitch n =
  let Reg o pc = note7ToReg n
   in (toEPitchClass pc, o)

toEPitchClass :: PitchClass -> E.PitchClass
toEPitchClass = \case
  C  -> E.C
  Cs -> E.Cs
  Df -> E.Df
  D  -> E.D
  Ds -> E.Ds
  Ef -> E.Ef
  E  -> E.E
  F  -> E.F
  Fs -> E.Fs
  Gf -> E.Gf
  G  -> E.G
  Gs -> E.Gs
  Af -> E.Af
  A  -> E.A
  As -> E.As
  Bf -> E.Bf
  B  -> E.B


deriving anyclass instance NFData (Deg n)
deriving anyclass instance NFData a => NFData (Accidentals n a)
instance NFData (Martyria n) where
  rnf Primitive = ()
  rnf (Derived _ _ _) = ()
deriving anyclass instance NFData (Chroma n)
deriving anyclass instance NFData (Note n)
deriving anyclass instance NFData a => NFData (Span a)
deriving anyclass instance NFData Time


-- | Play a piece of music by converting it to MIDI.
play :: ToNotes 7 a => a -> IO ()
play = E.playDev 2 . toPitches
