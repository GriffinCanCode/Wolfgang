{-|
Module      : Wolfgang.Theory.Keys
Description : Key signatures, pitch class parsing, and key-based operations
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides key signature representations, pitch class parsing utilities,
and operations for working with musical keys and modes. It complements the
Chords and Scales modules to provide comprehensive music theory support.
-}

module Wolfgang.Theory.Keys
  ( -- * Key Signatures
    KeySignature(..)
  , Mode(..)
    -- * Pitch Class Parsing
  , parsePitchClass
  , parsePitchClassWithAccidentals
  , parsePitchClassFromString
    -- * Mode Parsing
  , parseModeFromString
  , parseMode
    -- * Key Operations
  , keySignature
  , tonicOf
  , dominantOf
  , subdominantOf
  , relativeMinor
  , relativeMajor
  , parallelMinor
  , parallelMajor
    -- * Key Analysis
  , keyOf
  , inKey
  , accidentalsInKey
  , keyDistance
    -- * Utility Functions
  , enharmonicEquivalent
  , preferredSpelling
  ) where

import Wolfgang.Core.Types
import Wolfgang.Core.Pitch
import Data.Maybe (catMaybes)

-- Re-export KeySignature and Mode from Core.Types for convenience
-- (they're already defined there, so we don't redefine them)

-- * Pitch Class Parsing

-- | Parse pitch class from string (basic version, no accidentals)
parsePitchClassFromString :: String -> Maybe PitchClass
parsePitchClassFromString "C" = Just c
parsePitchClassFromString "D" = Just d
parsePitchClassFromString "E" = Just e
parsePitchClassFromString "F" = Just f
parsePitchClassFromString "G" = Just g
parsePitchClassFromString "A" = Just a
parsePitchClassFromString "B" = Just b
parsePitchClassFromString _ = Nothing

-- | Parse pitch class from string (alias for consistency)
parsePitchClass :: String -> Maybe PitchClass
parsePitchClass = parsePitchClassFromString

-- | Parse pitch class with accidentals (comprehensive version)
parsePitchClassWithAccidentals :: String -> Maybe PitchClass
parsePitchClassWithAccidentals str = case str of
  "C" -> Just (PitchClass 0)
  "C#" -> Just (PitchClass 1)
  "Db" -> Just (PitchClass 1)
  "D" -> Just (PitchClass 2)
  "D#" -> Just (PitchClass 3)
  "Eb" -> Just (PitchClass 3)
  "E" -> Just (PitchClass 4)
  "F" -> Just (PitchClass 5)
  "F#" -> Just (PitchClass 6)
  "Gb" -> Just (PitchClass 6)
  "G" -> Just (PitchClass 7)
  "G#" -> Just (PitchClass 8)
  "Ab" -> Just (PitchClass 8)
  "A" -> Just (PitchClass 9)
  "A#" -> Just (PitchClass 10)
  "Bb" -> Just (PitchClass 10)
  "B" -> Just (PitchClass 11)
  _ -> Nothing

-- * Mode Parsing

-- | Parse mode from string
parseModeFromString :: String -> Maybe Mode
parseModeFromString "major" = Just Major
parseModeFromString "minor" = Just Minor
parseModeFromString "dorian" = Just Dorian
parseModeFromString "phrygian" = Just Phrygian
parseModeFromString "lydian" = Just Lydian
parseModeFromString "mixolydian" = Just Mixolydian
parseModeFromString "locrian" = Just Locrian
parseModeFromString _ = Nothing

-- | Parse mode from string (alias for consistency)
parseMode :: String -> Maybe Mode
parseMode = parseModeFromString

-- * Key Operations

-- | Create a key signature from root and mode
keySignature :: PitchClass -> Mode -> KeySignature
keySignature root mode = KeySignature root mode

-- | Get the tonic (root) of a key signature
tonicOf :: KeySignature -> PitchClass
tonicOf (KeySignature root _) = root

-- | Get the dominant (fifth degree) of a key signature
dominantOf :: KeySignature -> PitchClass
dominantOf (KeySignature root _) = transposePC 7 root

-- | Get the subdominant (fourth degree) of a key signature
subdominantOf :: KeySignature -> PitchClass
subdominantOf (KeySignature root _) = transposePC 5 root

-- | Get the relative minor of a major key (or relative major of a minor key)
relativeMinor :: KeySignature -> Maybe KeySignature
relativeMinor (KeySignature root Major) = Just $ KeySignature (transposePC (-3) root) Minor
relativeMinor (KeySignature root Minor) = Just $ KeySignature (transposePC 3 root) Major
relativeMinor _ = Nothing  -- Only works for major/minor keys

-- | Get the relative major of a minor key
relativeMajor :: KeySignature -> Maybe KeySignature
relativeMajor = relativeMinor  -- Same function works both ways

-- | Get the parallel minor of a major key
parallelMinor :: KeySignature -> Maybe KeySignature
parallelMinor (KeySignature root Major) = Just $ KeySignature root Minor
parallelMinor _ = Nothing

-- | Get the parallel major of a minor key
parallelMajor :: KeySignature -> Maybe KeySignature
parallelMajor (KeySignature root Minor) = Just $ KeySignature root Major
parallelMajor _ = Nothing

-- * Key Analysis

-- | Analyze what key a collection of pitch classes might be in
keyOf :: [PitchClass] -> [KeySignature]
keyOf pitches = 
  let majorKeys = [KeySignature pc Major | pc <- [c, cs, d, ds, e, f, fs, g, gs, a, as, b]]
      minorKeys = [KeySignature pc Minor | pc <- [c, cs, d, ds, e, f, fs, g, gs, a, as, b]]
      allKeys = majorKeys ++ minorKeys
  in filter (keyContainsPitches pitches) allKeys

-- | Check if a pitch class is in a given key
inKey :: PitchClass -> KeySignature -> Bool
inKey pc key = pc `elem` keyPitches key

-- | Get all pitch classes in a key
keyPitches :: KeySignature -> [PitchClass]
keyPitches (KeySignature root Major) = majorScalePitches root
keyPitches (KeySignature root Minor) = minorScalePitches root
keyPitches (KeySignature root mode) = modalScalePitches root mode

-- | Check if a key contains all the given pitches
keyContainsPitches :: [PitchClass] -> KeySignature -> Bool
keyContainsPitches pitches key = all (`inKey` key) pitches

-- | Get the accidentals (sharps/flats) in a key signature
accidentalsInKey :: KeySignature -> [PitchClass]
accidentalsInKey (KeySignature root Major) = majorKeyAccidentals root
accidentalsInKey (KeySignature root Minor) = minorKeyAccidentals root
accidentalsInKey _ = []  -- Modal keys not implemented for accidentals yet

-- | Calculate the distance between two keys (in fifths)
keyDistance :: KeySignature -> KeySignature -> Int
keyDistance (KeySignature root1 mode1) (KeySignature root2 mode2) = 
  let pc1 = if mode1 == Minor then transposePC 3 root1 else root1  -- Convert minor to relative major
      pc2 = if mode2 == Minor then transposePC 3 root2 else root2
      distance = circleOfFifthsDistance pc1 pc2
  in distance

-- * Utility Functions

-- | Get enharmonic equivalent of a pitch class
enharmonicEquivalent :: PitchClass -> [PitchClass]
enharmonicEquivalent pc = [pc]  -- Simplified - in full implementation would return all enharmonics

-- | Get preferred spelling of pitch class in context
preferredSpelling :: KeySignature -> PitchClass -> String
preferredSpelling key pc = show pc  -- Simplified - would use key context for proper spelling

-- * Helper Functions

-- | Transpose a pitch class by semitones
transposePC :: Int -> PitchClass -> PitchClass
transposePC semitones (PitchClass n) = PitchClass ((n + semitones) `mod` 12)

-- | Get major scale pitches from root
majorScalePitches :: PitchClass -> [PitchClass]
majorScalePitches root = map (transposePC' root) [0, 2, 4, 5, 7, 9, 11]

-- | Get minor scale pitches from root
minorScalePitches :: PitchClass -> [PitchClass]
minorScalePitches root = map (transposePC' root) [0, 2, 3, 5, 7, 8, 10]

-- | Get modal scale pitches
modalScalePitches :: PitchClass -> Mode -> [PitchClass]
modalScalePitches root Major = majorScalePitches root
modalScalePitches root Minor = minorScalePitches root
modalScalePitches root Dorian = map (transposePC' root) [0, 2, 3, 5, 7, 9, 10]
modalScalePitches root Phrygian = map (transposePC' root) [0, 1, 3, 5, 7, 8, 10]
modalScalePitches root Lydian = map (transposePC' root) [0, 2, 4, 6, 7, 9, 11]
modalScalePitches root Mixolydian = map (transposePC' root) [0, 2, 4, 5, 7, 9, 10]
modalScalePitches root Locrian = map (transposePC' root) [0, 1, 3, 5, 6, 8, 10]

-- | Helper for transposing from root
transposePC' :: PitchClass -> Int -> PitchClass
transposePC' (PitchClass root) semitones = PitchClass ((root + semitones) `mod` 12)

-- | Get accidentals for major key
majorKeyAccidentals :: PitchClass -> [PitchClass]
majorKeyAccidentals root = case root of
  _ | root == c -> []  -- C major - no accidentals
  _ | root == g -> [fs]  -- G major - F#
  _ | root == d -> [fs, cs]  -- D major - F#, C#
  _ | root == a -> [fs, cs, gs]  -- A major - F#, C#, G#
  _ | root == e -> [fs, cs, gs, ds]  -- E major - F#, C#, G#, D#
  _ | root == b -> [fs, cs, gs, ds, as]  -- B major - F#, C#, G#, D#, A#
  _ | root == fs -> [fs, cs, gs, ds, as, es]  -- F# major - all sharps
  _ | root == f -> [as]  -- F major - Bb
  _ | root == as -> [as, ds]  -- Bb major - Bb, Eb
  _ | root == ds -> [as, ds, gs]  -- Eb major - Bb, Eb, Ab
  _ | root == gs -> [as, ds, gs, cs]  -- Ab major - Bb, Eb, Ab, Db
  _ | root == cs -> [as, ds, gs, cs, fs]  -- Db major - Bb, Eb, Ab, Db, Gb
  _ | root == fs -> [as, ds, gs, cs, fs, bs]  -- Gb major - all flats
  _ -> []

-- | Get accidentals for minor key (relative to major)
minorKeyAccidentals :: PitchClass -> [PitchClass]
minorKeyAccidentals root = 
  case relativeMinor (KeySignature root Minor) of
    Just (KeySignature majorRoot Major) -> majorKeyAccidentals majorRoot
    _ -> []

-- | Calculate distance in circle of fifths
circleOfFifthsDistance :: PitchClass -> PitchClass -> Int
circleOfFifthsDistance (PitchClass pc1) (PitchClass pc2) = 
  let fifthsPC1 = pcToFifths pc1
      fifthsPC2 = pcToFifths pc2
  in (fifthsPC2 - fifthsPC1) `mod` 12

-- | Convert pitch class to position in circle of fifths
pcToFifths :: Int -> Int
pcToFifths pc = case pc of
  0 -> 0   -- C
  7 -> 1   -- G
  2 -> 2   -- D
  9 -> 3   -- A
  4 -> 4   -- E
  11 -> 5  -- B
  6 -> 6   -- F#
  1 -> 7   -- C#
  8 -> 8   -- G#
  3 -> 9   -- D#
  10 -> 10 -- A#
  5 -> 11  -- F
  _ -> 0

-- Helper pitch class constants (if not already imported)
es :: PitchClass  
es = PitchClass 3

bs :: PitchClass
bs = PitchClass 11
