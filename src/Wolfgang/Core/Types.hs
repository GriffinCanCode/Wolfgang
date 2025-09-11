{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{-|
Module      : Wolfgang.Core.Types
Description : Core type definitions for the Wolfgang music DSL
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module defines the fundamental types used throughout the Wolfgang music DSL.
These types form the foundation for representing musical elements like pitches,
durations, notes, and complete musical structures.
-}

module Wolfgang.Core.Types
  ( -- * Pitch System
    PitchClass(..)
  , Octave(..)
  , Pitch(..)
  , MidiNote(..)
  , Accidental(..)
    -- * Duration System
  , Duration(..)
  , Beats(..)
    -- * Dynamic System
  , Velocity(..)
  , Dynamic(..)
    -- * Musical Elements
  , Note(..)
  , Rest(..)
  , Chord(..)
    -- * Musical Structure
  , Music(..)
    -- * Transformations
  , Transform(..)
    -- * Time Signature
  , TimeSignature(..)
    -- * Key Signature
  , KeySignature(..)
    -- * Utility Types
  , Channel(..)
  , Tempo(..)
  , Program(..)
  , Mode(..)
    -- * Articulations
  , Articulation(..)
    -- * Parsing Context
  , CompositionContext(..)
  , defaultContext
    -- * Statements and Directives  
  , Statement(..)
  , Directive(..)
  ) where

import GHC.Generics (Generic)
import Data.Ratio (Rational)

-- | Pitch class in the chromatic scale (0-11, where C=0)
newtype PitchClass = PitchClass Int
  deriving (Eq, Ord, Show, Generic)

-- | Octave number (Middle C is octave 4)
newtype Octave = Octave Int
  deriving (Eq, Ord, Show, Generic)

-- | Accidental modifier for pitches
data Accidental 
  = Natural
  | Sharp
  | Flat
  | DoubleSharp
  | DoubleFlat
  deriving (Eq, Ord, Show, Generic)

-- | Absolute pitch combining pitch class and octave
data Pitch = Pitch PitchClass Octave
  deriving (Eq, Ord, Show, Generic)

-- | MIDI note number (0-127)
newtype MidiNote = MidiNote Int
  deriving (Eq, Ord, Show, Generic)

-- | Duration in beats (rational for exact representation)
newtype Duration = Duration Rational
  deriving (Eq, Ord, Show, Generic)

-- | Number of beats (alias for clarity)
newtype Beats = Beats Rational
  deriving (Eq, Ord, Show, Generic)

-- | MIDI velocity (0-127)
newtype Velocity = Velocity Int
  deriving (Eq, Ord, Show, Generic)

-- | Musical dynamic marking
data Dynamic
  = PPP  -- pianississimo
  | PP   -- pianissimo  
  | P    -- piano
  | MP   -- mezzo-piano
  | MF   -- mezzo-forte
  | F    -- forte
  | FF   -- fortissimo
  | FFF  -- fortississimo
  deriving (Eq, Ord, Show, Enum, Generic)

-- | A musical note with pitch, duration, and dynamics
data Note = Note
  { notePitch    :: Pitch
  , noteDuration :: Duration  
  , noteVelocity :: Velocity
  , noteDynamic  :: Dynamic
  } deriving (Eq, Show, Generic)

-- | A rest (silence) with duration
newtype Rest = Rest Duration
  deriving (Eq, Show, Generic)

-- | A chord (simultaneous notes)
data Chord = Chord
  { chordNotes    :: [Note]
  , chordDuration :: Duration
  } deriving (Eq, Show, Generic)

-- | The main Music type representing musical structures
data Music
  = Tone Note                    -- Single note
  | Silence Rest                 -- Rest (silence)
  | Harmony Chord                -- Simultaneous notes (chord)
  | Seq Music Music             -- Sequential composition (a then b)
  | Par Music Music             -- Parallel composition (a and b together)
  | Transform Transform Music   -- Apply transformation
  | Repeat Int Music            -- Repeat n times
  | Empty                       -- Empty music
  deriving (Eq, Show, Generic)

-- | Musical transformations
data Transform
  = Transpose Int               -- Transpose by semitones
  | Invert Pitch               -- Invert around pivot pitch
  | Retrograde                 -- Reverse time order
  | Augment Rational           -- Stretch durations (rhythmic augmentation)
  | Diminish Rational          -- Compress durations (rhythmic diminution)
  | Crescendo                  -- Gradual increase in dynamics
  | Diminuendo                 -- Gradual decrease in dynamics
  | SetTempo Tempo             -- Change tempo
  | SetChannel Channel         -- Set MIDI channel
  | SetProgram Program         -- Set MIDI program/instrument
  deriving (Eq, Show, Generic)

-- | MIDI program/instrument (0-127, General MIDI)
newtype Program = Program Int
  deriving (Eq, Ord, Show, Generic)

-- | Time signature representation
data TimeSignature = TimeSignature
  { timeSigNumerator   :: Int  -- Beats per measure
  , timeSigDenominator :: Int  -- Note value that gets the beat
  } deriving (Eq, Show, Generic)

-- | Key signature representation
data KeySignature = KeySignature
  { keyRoot :: PitchClass      -- Root note of the key
  , keyMode :: Mode            -- Major or minor
  } deriving (Eq, Show, Generic)


-- | Musical mode for scales and key signatures
data Mode = Major | Minor | Dorian | Phrygian | Lydian | Mixolydian | Locrian
  deriving (Eq, Show, Enum, Generic)

-- | Articulation markings
data Articulation
  = Staccato
  | Tenuto  
  | Accent
  | Marcato
  | Legato
  | Tie
  | Slur
  deriving (Eq, Show, Enum, Generic)

-- | Composition context for parsing
data CompositionContext = CompositionContext
  { contextTempo        :: Maybe Tempo
  , contextTimeSignature :: Maybe TimeSignature
  , contextKeySignature :: Maybe KeySignature
  , contextTrackName    :: Maybe String
  , contextPickup       :: Maybe Duration
  , contextAssignments  :: [(String, Music)]  -- Variable assignments
  } deriving (Eq, Show, Generic)

-- | Default empty context
defaultContext :: CompositionContext
defaultContext = CompositionContext Nothing Nothing Nothing Nothing Nothing []

-- | Statement types for complete grammar support
data Statement
  = MusicStatement Music
  | Assignment String Music
  | DirectiveStatement Directive
  | CommentStatement String
  deriving (Eq, Show, Generic)

-- | Directive types
data Directive
  = TempoDirective Tempo
  | TimeSignatureDirective TimeSignature 
  | KeySignatureDirective KeySignature
  | PartDirective String Music
  | TrackNameDirective String
  | PickupDirective Duration
  deriving (Eq, Show, Generic)

-- | MIDI channel (0-15)
newtype Channel = Channel Int
  deriving (Eq, Ord, Show, Generic)

-- | Tempo in beats per minute
newtype Tempo = Tempo Rational
  deriving (Eq, Ord, Show, Generic)



-- | Make Music a Monoid for easy composition
instance Semigroup Music where
  (<>) = Seq

instance Monoid Music where
  mempty = Empty
