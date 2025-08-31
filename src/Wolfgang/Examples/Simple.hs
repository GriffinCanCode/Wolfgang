{-|
Module      : Wolfgang.Examples.Simple
Description : Simple musical examples demonstrating Wolfgang DSL
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides simple musical examples to demonstrate the capabilities
of the Wolfgang DSL, showcasing basic note sequences, scales, and melodies.
-}

module Wolfgang.Examples.Simple
  ( -- * Basic Examples
    twinkleTwinkle
  , majorScale
  , minorScale
  , simpleChord
    -- * Melodic Examples
  , fuerElise
  , odeToJoy
  , marysLittleLamb
    -- * Harmonic Examples
  , simpleProgression
  , jazzProgression
    -- * Rhythmic Examples
  , rhythmPattern
  , waltz
    -- * Utility Functions
  , playExample
  , saveExample
  ) where

import Wolfgang.Core.Types
import Wolfgang.Core.Music
import Wolfgang.Core.Pitch
import Wolfgang.Core.Duration
import Wolfgang.Combinators.Sequential
import Wolfgang.Combinators.Parallel
import Wolfgang.Theory.Scales hiding (Major, Minor, majorScale, minorScale)
import qualified Wolfgang.Theory.Scales as Scales
import Wolfgang.Theory.Chords
import Wolfgang.MIDI.Output

-- | Twinkle, Twinkle, Little Star
twinkleTwinkle :: Music
twinkleTwinkle = seqM
  [ mkNote "C4" quarter, mkNote "C4" quarter, mkNote "G4" quarter, mkNote "G4" quarter
  , mkNote "A4" quarter, mkNote "A4" quarter, mkNote "G4" half
  , mkNote "F4" quarter, mkNote "F4" quarter, mkNote "E4" quarter, mkNote "E4" quarter
  , mkNote "D4" quarter, mkNote "D4" quarter, mkNote "C4" half
  ]

-- | C Major scale
majorScale :: Music
majorScale = 
  let scale = scaleFromRoot c Scales.Major
      pitches = map (\pc -> Pitch pc (Octave 4)) (scaleNotes scale)
  in seqM $ map (\p -> note p quarter (Velocity 80) MF) pitches

-- | A Minor scale  
minorScale :: Music
minorScale =
  let scale = scaleFromRoot a Scales.Minor
      pitches = map (\pc -> Pitch pc (Octave 4)) (scaleNotes scale)
  in seqM $ map (\p -> note p quarter (Velocity 80) MF) pitches

-- | Simple C Major chord
simpleChord :: Music
simpleChord = 
  let cMajorChord = major c (Octave 4) whole (Velocity 80) MF
  in Harmony cMajorChord

-- | Für Elise opening
fuerElise :: Music
fuerElise = seqM
  [ mkNote "E5" eighth, mkNote "D#5" eighth, mkNote "E5" eighth, mkNote "D#5" eighth
  , mkNote "E5" eighth, mkNote "B4" eighth, mkNote "D5" eighth, mkNote "C5" eighth
  , mkNote "A4" quarter, rest eighth, mkNote "C4" eighth, mkNote "E4" eighth, mkNote "A4" eighth
  , mkNote "B4" quarter, rest eighth, mkNote "E4" eighth, mkNote "G#4" eighth, mkNote "B4" eighth
  , mkNote "C5" quarter, rest eighth, mkNote "E4" eighth
  ]

-- | Ode to Joy theme
odeToJoy :: Music
odeToJoy = seqM
  [ mkNote "E4" quarter, mkNote "E4" quarter, mkNote "F4" quarter, mkNote "G4" quarter
  , mkNote "G4" quarter, mkNote "F4" quarter, mkNote "E4" quarter, mkNote "D4" quarter
  , mkNote "C4" quarter, mkNote "C4" quarter, mkNote "D4" quarter, mkNote "E4" quarter
  , mkNote "E4" dottedQuarter, mkNote "D4" eighth, mkNote "D4" half
  ]

-- | Mary Had a Little Lamb
marysLittleLamb :: Music
marysLittleLamb = seqM
  [ mkNote "E4" quarter, mkNote "D4" quarter, mkNote "C4" quarter, mkNote "D4" quarter
  , mkNote "E4" quarter, mkNote "E4" quarter, mkNote "E4" half
  , mkNote "D4" quarter, mkNote "D4" quarter, mkNote "D4" half
  , mkNote "E4" quarter, mkNote "G4" quarter, mkNote "G4" half
  ]

-- | Simple chord progression (I-vi-IV-V)
simpleProgression :: Music
simpleProgression = 
  let cMajor = major c (Octave 4) whole (Velocity 70) MF
      aMinor = minor a (Octave 4) whole (Velocity 70) MF  
      fMajor = major f (Octave 4) whole (Velocity 70) MF
      gMajor = major g (Octave 4) whole (Velocity 70) MF
  in seqM [Harmony cMajor, Harmony aMinor, Harmony fMajor, Harmony gMajor]

-- | Jazz progression (ii-V-I)
jazzProgression :: Music
jazzProgression =
  let dMinor7 = minor7 d (Octave 4) whole (Velocity 75) MF
      g7 = dominant7 g (Octave 4) whole (Velocity 75) MF
      cMajor7 = major7 c (Octave 4) whole (Velocity 75) MF
  in seqM [Harmony dMinor7, Harmony g7, Harmony cMajor7]

-- | Simple rhythm pattern
rhythmPattern :: Music
rhythmPattern = seqM
  [ mkNote "C4" quarter, mkNote "C4" eighth, mkNote "C4" eighth
  , mkNote "C4" quarter, mkNote "C4" quarter
  , mkNote "C4" eighth, mkNote "C4" eighth, mkNote "C4" quarter
  , mkNote "C4" half
  ]

-- | Waltz pattern (3/4 time)
waltz :: Music  
waltz = seqM $ concat $ replicate 4
  [ mkNote "C4" quarter, mkNote "E4" quarter, mkNote "G4" quarter ]

-- | Play an example (prints info and saves to file)
playExample :: String -> Music -> IO ()
playExample name music = do
  putStrLn $ "Playing example: " ++ name
  putStrLn $ "Duration: " ++ show (musicDuration music)
  putStrLn $ "Note count: " ++ show (length (musicNotes music))
  let filename = name ++ ".mid"
  writeMidiFile filename music
  putStrLn $ "Saved to: " ++ filename

-- | Save an example to MIDI file
saveExample :: String -> Music -> IO ()
saveExample name music = do
  let filename = name ++ ".mid"
  writeMidiFile filename music
  putStrLn $ "Saved " ++ name ++ " to " ++ filename
