{-|
Module      : Wolfgang.Core.Music
Description : Core music representation and basic operations
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides the core Music type and fundamental operations for
building and manipulating musical structures.
-}

module Wolfgang.Core.Music
  ( -- * Music Construction
    note
  , rest
  , chord
  , empty
    -- * Smart Constructors
  , mkNote
  , mkRest
  , mkChord
  , mkChordFromStrings
    -- * Music Analysis
  , musicDuration
  , musicNotes
  , musicIsEmpty
    -- * Music Traversal
  , mapNotes
  , filterNotes
  , collectNotes
    -- * Music Properties
  , HasDuration(..)
  , Transposable(..)
  , Invertible(..)
  ) where

import Wolfgang.Core.Types
import Wolfgang.Core.Pitch
import Wolfgang.Core.Duration
import Data.Maybe (catMaybes, isNothing)

-- | Create a music note
note :: Pitch -> Duration -> Velocity -> Dynamic -> Music
note p d v dyn = Tone $ Note p d v dyn

-- | Create a rest (silence)
rest :: Duration -> Music
rest d = Silence $ Rest d

-- | Create a chord from a list of notes
chord :: [Note] -> Duration -> Music
chord notes d = Harmony $ Chord notes d

-- | Empty music (silence with zero duration)
empty :: Music
empty = Empty

-- | Smart constructor for notes with default velocity and dynamic
mkNote :: String -> Duration -> Music
mkNote pitchStr dur = case mkPitch pitchStr of
  Just p -> note p dur (Velocity 80) MF  -- Default to mezzo-forte
  Nothing -> error $ "Invalid pitch: " ++ pitchStr

-- | Smart constructor for rests
mkRest :: Duration -> Music
mkRest = rest

-- | Smart constructor for chords with uniform duration
mkChord :: [Note] -> Duration -> Music  
mkChord notes dur = chord notes dur

-- | Create chord from pitch strings
mkChordFromStrings :: [String] -> Duration -> Velocity -> Dynamic -> Music
mkChordFromStrings pitchStrs dur vel dyn = 
  let pitches = catMaybes $ map mkPitch pitchStrs
      notes = map (\p -> Note p dur vel dyn) pitches
  in if length notes == length pitchStrs
     then chord notes dur
     else error $ "Invalid pitches in chord: " ++ show pitchStrs

-- | Type class for things that have duration
class HasDuration a where
  duration :: a -> Duration

instance HasDuration Note where
  duration (Note _ d _ _) = d

instance HasDuration Rest where  
  duration (Rest d) = d

instance HasDuration Chord where
  duration (Chord _ d) = d

instance HasDuration Music where
  duration = musicDuration

-- | Type class for transposable musical elements
class Transposable a where
  transpose :: Int -> a -> a

instance Transposable Pitch where
  transpose semitones p = case transposePitch semitones p of
    Just newP -> newP
    Nothing -> error $ "Transposition out of range: " ++ show p ++ " + " ++ show semitones

instance Transposable Note where
  transpose semitones (Note p d v dyn) = Note (transpose semitones p) d v dyn

instance Transposable Chord where  
  transpose semitones (Chord notes d) = Chord (map (transpose semitones) notes) d

-- | Type class for invertible musical elements
class Invertible a where
  invert :: Pitch -> a -> a

instance Invertible Pitch where
  invert (Pitch (PitchClass pivot) _) (Pitch (PitchClass pc) oct) =
    let newPc = (2 * pivot - pc) `mod` 12
    in Pitch (PitchClass newPc) oct

instance Invertible Note where
  invert pivot (Note p d v dyn) = Note (invert pivot p) d v dyn

instance Invertible Chord where
  invert pivot (Chord notes d) = Chord (map (invert pivot) notes) d

-- | Calculate the total duration of a musical structure
musicDuration :: Music -> Duration
musicDuration Empty = Duration 0
musicDuration (Tone n) = duration n
musicDuration (Silence r) = duration r  
musicDuration (Harmony c) = duration c
musicDuration (Seq m1 m2) = addDuration (musicDuration m1) (musicDuration m2)
musicDuration (Par m1 m2) = max (musicDuration m1) (musicDuration m2)
musicDuration (Transform _ m) = musicDuration m  -- Transformations don't change duration
musicDuration (Repeat n m) = scaleDuration (fromIntegral n) (musicDuration m)

-- | Extract all notes from a musical structure (flattening)
musicNotes :: Music -> [Note]
musicNotes Empty = []
musicNotes (Tone n) = [n]
musicNotes (Silence _) = []
musicNotes (Harmony (Chord notes _)) = notes
musicNotes (Seq m1 m2) = musicNotes m1 ++ musicNotes m2
musicNotes (Par m1 m2) = musicNotes m1 ++ musicNotes m2
musicNotes (Transform _ m) = musicNotes m  -- Note: this simplification ignores the transform
musicNotes (Repeat n m) = concat $ replicate n (musicNotes m)

-- | Check if music structure is empty
musicIsEmpty :: Music -> Bool
musicIsEmpty Empty = True
musicIsEmpty (Silence (Rest (Duration 0))) = True
musicIsEmpty _ = False

-- | Map a function over all notes in a musical structure
mapNotes :: (Note -> Note) -> Music -> Music
mapNotes _ Empty = Empty
mapNotes f (Tone n) = Tone (f n)
mapNotes _ r@(Silence _) = r
mapNotes f (Harmony (Chord notes d)) = Harmony $ Chord (map f notes) d
mapNotes f (Seq m1 m2) = Seq (mapNotes f m1) (mapNotes f m2)
mapNotes f (Par m1 m2) = Par (mapNotes f m1) (mapNotes f m2)
mapNotes f (Transform t m) = Transform t (mapNotes f m)
mapNotes f (Repeat n m) = Repeat n (mapNotes f m)

-- | Filter notes in a musical structure based on a predicate
filterNotes :: (Note -> Bool) -> Music -> Music
filterNotes _ Empty = Empty
filterNotes p (Tone n) = if p n then Tone n else Empty
filterNotes _ r@(Silence _) = r
filterNotes p (Harmony (Chord notes d)) = 
  let filteredNotes = filter p notes
  in if null filteredNotes then Empty else Harmony $ Chord filteredNotes d
filterNotes p (Seq m1 m2) = Seq (filterNotes p m1) (filterNotes p m2)
filterNotes p (Par m1 m2) = Par (filterNotes p m1) (filterNotes p m2)
filterNotes p (Transform t m) = Transform t (filterNotes p m)
filterNotes p (Repeat n m) = Repeat n (filterNotes p m)

-- | Collect all notes from a musical structure into a list
collectNotes :: Music -> [Note]
collectNotes = musicNotes
