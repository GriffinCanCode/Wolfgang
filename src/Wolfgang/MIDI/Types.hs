{-|
Module      : Wolfgang.MIDI.Types
Description : MIDI-specific types and data structures  
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module defines MIDI-specific types and data structures for Wolfgang,
implementing a minimal but complete MIDI file format.
-}

module Wolfgang.MIDI.Types
  ( -- * MIDI File Structure
    MidiFile(..)
  , MidiTrack(..)
  , MidiHeader(..)
  , MidiEvent(..)
  , MidiMessage(..)
    -- * MIDI Parameters
  , MidiTime(..)
  , MidiChannel(..)
  , MidiNote(..)
  , MidiVelocity(..)
  , MidiController(..)
  , MidiProgram(..)
    -- * Meta Events
  , MetaMessage(..)
    -- * Timing
  , TicksPerQuarter(..)
  , MidiTempo(..)
    -- * Compilation Options
  , CompileOptions(..)
  , defaultCompileOptions
    -- * Utility functions
  , standardTPQ
  , standardTempo
  ) where

import Wolfgang.Core.Types (Channel(..), Velocity(..), Tempo(..), Dynamic(..), TimeSignature(..), KeySignature(..))
import qualified Wolfgang.Core.Types as Core
import Data.Word (Word8, Word16, Word32)

-- | MIDI file structure
data MidiFile = MidiFile
  { midiHeader :: MidiHeader
  , midiTracks :: [MidiTrack]
  } deriving (Eq, Show)

-- | MIDI file header  
data MidiHeader = MidiHeader
  { midiFormat     :: Word16           -- Format type (0, 1, or 2)
  , midiTrackCount :: Word16           -- Number of tracks
  , midiDivision   :: TicksPerQuarter  -- Time division
  } deriving (Eq, Show)

-- | MIDI track (sequence of events)
newtype MidiTrack = MidiTrack [MidiEvent]
  deriving (Eq, Show)

-- | Time in MIDI ticks (delta time)
newtype MidiTime = MidiTime Int
  deriving (Eq, Ord, Show)

-- | MIDI channel (0-15)
newtype MidiChannel = MidiChannel Int
  deriving (Eq, Ord, Show)

-- | MIDI note number (0-127)  
newtype MidiNote = MidiNote Int
  deriving (Eq, Ord, Show)

-- | MIDI velocity (0-127)
newtype MidiVelocity = MidiVelocity Int
  deriving (Eq, Ord, Show)

-- | MIDI controller number (0-127)
newtype MidiController = MidiController Word8
  deriving (Eq, Ord, Show)

-- | MIDI program number (0-127)
newtype MidiProgram = MidiProgram Word8
  deriving (Eq, Ord, Show)

-- | Ticks per quarter note
newtype TicksPerQuarter = TicksPerQuarter Word16
  deriving (Eq, Ord, Show)

-- | MIDI tempo (microseconds per quarter note)
newtype MidiTempo = MidiTempo Word32
  deriving (Eq, Ord, Show)

-- | A MIDI event with timing information
data MidiEvent = MidiEvent
  { midiEventTime    :: MidiTime     -- Delta time in ticks
  , midiEventMessage :: MidiMessage  -- The MIDI message
  } deriving (Eq, Show)

-- | MIDI message types
data MidiMessage
  = NoteOn MidiChannel MidiNote MidiVelocity       -- Note on message
  | NoteOff MidiChannel MidiNote MidiVelocity      -- Note off message
  | ControlChange MidiChannel MidiController Word8  -- Control change
  | ProgramChange MidiChannel MidiProgram          -- Program change
  | PitchBend MidiChannel Int                      -- Pitch bend (-8192 to 8191)
  | ChannelPressure MidiChannel Word8              -- Channel aftertouch
  | PolyPressure MidiChannel MidiNote Word8        -- Polyphonic aftertouch
  | SystemExclusive [Word8]                        -- SysEx message
  | MetaEvent MetaMessage                          -- Meta event
  deriving (Eq, Show)

-- | Meta messages for MIDI files
data MetaMessage
  = SetTempo Word32                    -- Microseconds per quarter note
  | TimeSignature Word8 Word8 Word8 Word8  -- Numerator, denominator, clocks, 32nds
  | KeySignature Int Int               -- Key signature and scale
  | TrackName String                   -- Track name
  | InstrumentName String              -- Instrument name
  | Marker String                      -- Marker text
  | CuePoint String                    -- Cue point
  | EndOfTrack                         -- End of track
  deriving (Eq, Show)

-- | Compilation options for Wolfgang to MIDI conversion
data CompileOptions = CompileOptions
  { optTicksPerQuarter :: TicksPerQuarter
  , optDefaultChannel  :: Channel  
  , optDefaultTempo    :: Tempo
  , optDefaultVelocity :: Velocity
  , optTimeSignature   :: Maybe Core.TimeSignature  -- Optional time signature
  , optKeySignature    :: Maybe Core.KeySignature   -- Optional key signature
  , optTrackName       :: String               -- Configurable track name
  } deriving (Eq, Show)

-- | Default compilation options
defaultCompileOptions :: CompileOptions
defaultCompileOptions = CompileOptions
  { optTicksPerQuarter = TicksPerQuarter 480
  , optDefaultChannel  = Channel 0
  , optDefaultTempo    = Tempo 120  -- 120 BPM
  , optDefaultVelocity = Velocity 80
  , optTimeSignature   = Nothing    -- Defaults to 4/4
  , optKeySignature    = Nothing    -- Defaults to C major
  , optTrackName       = "Wolfgang Music"
  }

-- | Standard ticks per quarter note
standardTPQ :: TicksPerQuarter
standardTPQ = TicksPerQuarter 480

-- | Standard tempo (120 BPM = 500,000 microseconds per quarter)
standardTempo :: MidiTempo
standardTempo = MidiTempo 500000

-- | Common MIDI controllers
volumeController, panController, expressionController :: MidiController
volumeController = MidiController 7     -- Main volume
panController = MidiController 10       -- Pan
expressionController = MidiController 11 -- Expression

-- | Common programs (General MIDI)
acousticGrandPiano, electricGrandPiano, harpsichord :: MidiProgram
acousticGrandPiano = MidiProgram 1
electricGrandPiano = MidiProgram 2
harpsichord = MidiProgram 7