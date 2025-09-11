{-# LANGUAGE OverloadedStrings #-}

{-|
Module      : Wolfgang.Core.Pitch
Description : Pitch manipulation and conversion functions
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides functions for working with pitches, including creation,
conversion between different representations, and pitch arithmetic.
-}

module Wolfgang.Core.Pitch
  ( -- * Pitch Creation
    mkPitch
  , mkPitchClass
  , mkOctave
    -- * Pitch Conversion
  , pitchToMidi
  , midiToPitch
  , pitchToFreq
  , freqToPitch
    -- * Pitch Arithmetic
  , transposePitch
  , intervalBetween
  , enharmonicEquiv
    -- * Pitch Class Operations
  , pitchClassToInt
  , intToPitchClass
  , pitchClassAdd
  , pitchClassSub
    -- * Common Pitches
  , c, cs, d, ds, e, f, fs, g, gs, a, as, b
  , c4, d4, e4, f4, g4, a4, b4
  , c5, d5, e5, f5, g5, a5, b5
    -- * Validation
  , isValidMidiNote
  , isValidOctave
  ) where

import Wolfgang.Core.Types
import Data.Maybe (isJust, fromJust)
import Text.Read (readMaybe)

-- | Create a pitch from string notation (e.g., "C4", "F#5", "Bb3")
-- | Also supports pitch classes without octaves, defaulting to octave 4 (middle C)
mkPitch :: String -> Maybe Pitch
mkPitch s = case s of
  [pc, acc, oct] -> do  -- Three chars: pitch + accidental + octave (e.g., "G#4")
    pitchClass <- parsePitchClassWithAcc [pc, acc]
    octave <- parseOctave [oct]
    return $ Pitch pitchClass octave
  [pc, acc] -> do  -- Two chars: try pitch + accidental first (e.g., "G#")
    case parsePitchClassWithAcc [pc, acc] of
      Just pitchClass -> return $ Pitch pitchClass (Octave 4)
      Nothing -> do  -- If that fails, try pitch + octave (e.g., "C4")
        pitchClass <- parsePitchClass [pc]
        octave <- parseOctave [acc]
        return $ Pitch pitchClass octave
  [pc] -> do  -- Just pitch class - default to octave 4 (e.g., "G")
    pitchClass <- parsePitchClass [pc]
    return $ Pitch pitchClass (Octave 4)
  _ -> Nothing
  where
    parsePitchClass "C" = Just (PitchClass 0)
    parsePitchClass "D" = Just (PitchClass 2)
    parsePitchClass "E" = Just (PitchClass 4)
    parsePitchClass "F" = Just (PitchClass 5)
    parsePitchClass "G" = Just (PitchClass 7)
    parsePitchClass "A" = Just (PitchClass 9)
    parsePitchClass "B" = Just (PitchClass 11)
    parsePitchClass _ = Nothing
    
    parsePitchClassWithAcc "C#" = Just (PitchClass 1)
    parsePitchClassWithAcc "Db" = Just (PitchClass 1)
    parsePitchClassWithAcc "D#" = Just (PitchClass 3)
    parsePitchClassWithAcc "Eb" = Just (PitchClass 3)
    parsePitchClassWithAcc "F#" = Just (PitchClass 6)
    parsePitchClassWithAcc "Gb" = Just (PitchClass 6)
    parsePitchClassWithAcc "G#" = Just (PitchClass 8)
    parsePitchClassWithAcc "Ab" = Just (PitchClass 8)
    parsePitchClassWithAcc "A#" = Just (PitchClass 10)
    parsePitchClassWithAcc "Bb" = Just (PitchClass 10)
    parsePitchClassWithAcc _ = Nothing
    
    parseOctave s = case readMaybe s of
      Just n | n >= 0 && n <= 10 -> Just (Octave n)
      _ -> Nothing

-- | Create a pitch class from integer (0-11)
mkPitchClass :: Int -> Maybe PitchClass
mkPitchClass n 
  | n >= 0 && n <= 11 = Just (PitchClass n)
  | otherwise = Nothing

-- | Create an octave from integer (0-10)
mkOctave :: Int -> Maybe Octave
mkOctave n
  | n >= 0 && n <= 10 = Just (Octave n)
  | otherwise = Nothing

-- | Convert pitch to MIDI note number
pitchToMidi :: Pitch -> MidiNote
pitchToMidi (Pitch (PitchClass pc) (Octave oct)) = 
  MidiNote (oct * 12 + pc + 12)  -- +12 because MIDI C0 = 12

-- | Convert MIDI note number to pitch
midiToPitch :: MidiNote -> Maybe Pitch
midiToPitch (MidiNote n)
  | n >= 0 && n <= 127 = 
      let adjustedN = n - 12  -- Adjust for MIDI offset
          octave = adjustedN `div` 12
          pitchClass = adjustedN `mod` 12
      in Just $ Pitch (PitchClass pitchClass) (Octave octave)
  | otherwise = Nothing

-- | Convert pitch to frequency (Hz) using equal temperament
pitchToFreq :: Pitch -> Double
pitchToFreq pitch = 
  let MidiNote n = pitchToMidi pitch
  in 440.0 * (2.0 ** ((fromIntegral n - 69.0) / 12.0))

-- | Convert frequency to nearest pitch
freqToPitch :: Double -> Maybe Pitch
freqToPitch freq
  | freq > 0 = 
      let midiFloat = 69.0 + 12.0 * logBase 2 (freq / 440.0)
          midiRounded = round midiFloat
      in midiToPitch (MidiNote midiRounded)
  | otherwise = Nothing

-- | Transpose a pitch by semitones
transposePitch :: Int -> Pitch -> Maybe Pitch
transposePitch semitones pitch = 
  let MidiNote n = pitchToMidi pitch
      newMidi = n + semitones
  in if newMidi >= 0 && newMidi <= 127
     then midiToPitch (MidiNote newMidi)
     else Nothing

-- | Calculate interval between two pitches in semitones
intervalBetween :: Pitch -> Pitch -> Int
intervalBetween p1 p2 = 
  let MidiNote n1 = pitchToMidi p1
      MidiNote n2 = pitchToMidi p2
  in n2 - n1

-- | Check if two pitches are enharmonic equivalents
enharmonicEquiv :: Pitch -> Pitch -> Bool
enharmonicEquiv p1 p2 = pitchToMidi p1 == pitchToMidi p2

-- | Extract integer from pitch class
pitchClassToInt :: PitchClass -> Int
pitchClassToInt (PitchClass n) = n

-- | Create pitch class from integer (with modular arithmetic)
intToPitchClass :: Int -> PitchClass
intToPitchClass n = PitchClass (n `mod` 12)

-- | Add interval to pitch class
pitchClassAdd :: PitchClass -> Int -> PitchClass
pitchClassAdd (PitchClass pc) interval = PitchClass ((pc + interval) `mod` 12)

-- | Subtract interval from pitch class
pitchClassSub :: PitchClass -> Int -> PitchClass
pitchClassSub (PitchClass pc) interval = PitchClass ((pc - interval) `mod` 12)

-- | Validation functions
isValidMidiNote :: Int -> Bool
isValidMidiNote n = n >= 0 && n <= 127

isValidOctave :: Int -> Bool
isValidOctave n = n >= 0 && n <= 10

-- | Common pitch classes
c, cs, d, ds, e, f, fs, g, gs, a, as, b :: PitchClass
c  = PitchClass 0   -- C
cs = PitchClass 1   -- C#/Db  
d  = PitchClass 2   -- D
ds = PitchClass 3   -- D#/Eb
e  = PitchClass 4   -- E
f  = PitchClass 5   -- F
fs = PitchClass 6   -- F#/Gb
g  = PitchClass 7   -- G
gs = PitchClass 8   -- G#/Ab
a  = PitchClass 9   -- A
as = PitchClass 10  -- A#/Bb
b  = PitchClass 11  -- B

-- | Common pitches in octave 4 (middle octave)
c4, d4, e4, f4, g4, a4, b4 :: Pitch
c4 = Pitch c (Octave 4)
d4 = Pitch d (Octave 4)
e4 = Pitch e (Octave 4)
f4 = Pitch f (Octave 4)
g4 = Pitch g (Octave 4)
a4 = Pitch a (Octave 4)  -- A440
b4 = Pitch b (Octave 4)

-- | Common pitches in octave 5
c5, d5, e5, f5, g5, a5, b5 :: Pitch
c5 = Pitch c (Octave 5)
d5 = Pitch d (Octave 5)
e5 = Pitch e (Octave 5)
f5 = Pitch f (Octave 5)
g5 = Pitch g (Octave 5)
a5 = Pitch a (Octave 5)
b5 = Pitch b (Octave 5)



