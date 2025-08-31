{-|
Module      : Wolfgang.Theory.Scales
Description : Musical scales and scale-based operations
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides definitions and operations for musical scales,
including major and minor scales, modes, and scale-based transformations.
-}

module Wolfgang.Theory.Scales
  ( -- * Scale Types
    Scale(..)
  , ScaleType(..)
    -- * Common Scales
  , majorScale
  , minorScale
  , harmonicMinor
  , melodicMinor
    -- * Modal Scales
  , ionian, dorian, phrygian, lydian, mixolydian, aeolian, locrian
    -- * Scale Operations
  , scaleFromRoot
  , scaleNotes
  , scaleChords
  , scaleDegree
    -- * Scale Analysis
  , identifyScale
  , scaleIntervals
  , scalePattern
    -- * Utility Functions
  , inScale
  , tonicOf
  , dominantOf
  , subdominantOf
  ) where

import Wolfgang.Core.Types hiding (Mode, Major, Minor, Dorian, Phrygian, Lydian, Mixolydian, Locrian)
import qualified Wolfgang.Core.Types as Core
import Wolfgang.Core.Pitch
import Wolfgang.Core.Duration (quarter)
import Data.Maybe (catMaybes)

-- | Scale representation
data Scale = Scale
  { scaleRoot     :: PitchClass    -- Root note of the scale
  , scaleType     :: ScaleType     -- Type of scale
  , scalePattern  :: [Int]         -- Interval pattern in semitones
  } deriving (Eq, Show)

-- | Types of scales
data ScaleType
  = Major
  | Minor  
  | HarmonicMinor
  | MelodicMinor
  | Dorian
  | Phrygian
  | Lydian
  | Mixolydian
  | Locrian
  | Chromatic
  | WholeTone
  | Pentatonic
  deriving (Eq, Show, Enum)

-- | Major scale interval pattern (W-W-H-W-W-W-H)
majorScale :: [Int]
majorScale = [0, 2, 4, 5, 7, 9, 11]

-- | Natural minor scale interval pattern (W-H-W-W-H-W-W)
minorScale :: [Int]
minorScale = [0, 2, 3, 5, 7, 8, 10]

-- | Harmonic minor scale interval pattern
harmonicMinor :: [Int]
harmonicMinor = [0, 2, 3, 5, 7, 8, 11]

-- | Melodic minor scale interval pattern (ascending)
melodicMinor :: [Int]
melodicMinor = [0, 2, 3, 5, 7, 9, 11]

-- | Modal scales (modes of the major scale)
ionian, dorian, phrygian, lydian, mixolydian, aeolian, locrian :: [Int]

-- Ionian (same as major)
ionian = majorScale

-- Dorian (natural minor with raised 6th)
dorian = [0, 2, 3, 5, 7, 9, 10]

-- Phrygian (natural minor with lowered 2nd)
phrygian = [0, 1, 3, 5, 7, 8, 10]

-- Lydian (major with raised 4th)
lydian = [0, 2, 4, 6, 7, 9, 11]

-- Mixolydian (major with lowered 7th)
mixolydian = [0, 2, 4, 5, 7, 9, 10]

-- Aeolian (same as natural minor)
aeolian = minorScale

-- Locrian (natural minor with lowered 2nd and 5th)
locrian = [0, 1, 3, 5, 6, 8, 10]

-- | Create a scale from a root pitch class
scaleFromRoot :: PitchClass -> ScaleType -> Scale
scaleFromRoot root scaleType = Scale root scaleType (getScaleIntervals scaleType)
  where
    getScaleIntervals Major = majorScale
    getScaleIntervals Minor = minorScale
    getScaleIntervals HarmonicMinor = harmonicMinor
    getScaleIntervals MelodicMinor = melodicMinor
    getScaleIntervals Dorian = dorian
    getScaleIntervals Phrygian = phrygian
    getScaleIntervals Lydian = lydian
    getScaleIntervals Mixolydian = mixolydian
    getScaleIntervals Locrian = locrian
    getScaleIntervals Chromatic = [0..11]
    getScaleIntervals WholeTone = [0, 2, 4, 6, 8, 10]
    getScaleIntervals Pentatonic = [0, 2, 4, 7, 9]

-- | Get all pitch classes in a scale
scaleNotes :: Scale -> [PitchClass]
scaleNotes (Scale root _ intervals) = 
  map (\interval -> pitchClassAdd root interval) intervals

-- | Get scale notes in a specific octave
scaleNotesInOctave :: Scale -> Octave -> [Pitch]
scaleNotesInOctave scale octave = 
  map (\pc -> Pitch pc octave) (scaleNotes scale)

-- | Get triads built on each scale degree
scaleChords :: Scale -> [Chord]
scaleChords scale = 
  let notes = scaleNotes scale
      buildTriad root = 
        let third = notes !! ((getIndex root notes + 2) `mod` length notes)
            fifth = notes !! ((getIndex root notes + 4) `mod` length notes)
            chordNotes = [Note (Pitch root (Octave 4)) quarter (Velocity 80) MF,
                         Note (Pitch third (Octave 4)) quarter (Velocity 80) MF,
                         Note (Pitch fifth (Octave 4)) quarter (Velocity 80) MF]
        in Chord chordNotes quarter
  in map buildTriad notes
  where
    getIndex x xs = case lookup x (zip xs [0..]) of
      Just i -> i
      Nothing -> 0

-- | Get the nth degree of a scale (1-indexed)
scaleDegree :: Scale -> Int -> Maybe PitchClass  
scaleDegree scale degree
  | degree >= 1 && degree <= length (scaleNotes scale) = 
      Just $ (scaleNotes scale) !! (degree - 1)
  | otherwise = Nothing

-- | Check if a pitch class is in the scale
inScale :: PitchClass -> Scale -> Bool
inScale pc scale = pc `elem` scaleNotes scale

-- | Get the tonic (first degree) of a scale
tonicOf :: Scale -> PitchClass
tonicOf = scaleRoot

-- | Get the dominant (fifth degree) of a scale
dominantOf :: Scale -> Maybe PitchClass
dominantOf scale = scaleDegree scale 5

-- | Get the subdominant (fourth degree) of a scale  
subdominantOf :: Scale -> Maybe PitchClass
subdominantOf scale = scaleDegree scale 4

-- | Identify scale type from interval pattern
identifyScale :: [Int] -> Maybe ScaleType
identifyScale intervals
  | intervals == majorScale = Just Major
  | intervals == minorScale = Just Minor
  | intervals == harmonicMinor = Just HarmonicMinor
  | intervals == melodicMinor = Just MelodicMinor
  | intervals == dorian = Just Dorian
  | intervals == phrygian = Just Phrygian
  | intervals == lydian = Just Lydian
  | intervals == mixolydian = Just Mixolydian
  | intervals == locrian = Just Locrian
  | otherwise = Nothing

-- | Get intervals of a scale
scaleIntervals :: Scale -> [Int]
scaleIntervals (Scale _ _ intervals) = intervals

-- | Get scale pattern as string for debugging
showScalePattern :: Scale -> String
showScalePattern scale = 
  let intervals = scaleIntervals scale
      steps = zipWith (-) (tail intervals ++ [12]) intervals
      stepToChar 1 = 'H'  -- Half step
      stepToChar 2 = 'W'  -- Whole step  
      stepToChar n = show n !! 0  -- Other intervals
  in map stepToChar steps
