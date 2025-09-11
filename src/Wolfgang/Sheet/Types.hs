{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{-|
Module      : Wolfgang.Sheet.Types
Description : Types for sheet music representation and output
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module defines types for representing music in sheet music notation format,
parallel to the MIDI types but focused on visual music representation.
-}

module Wolfgang.Sheet.Types
  ( -- * Basic Clef and Staff Types
    Clef(..)
  , StaffLine(..)
  , StaffSpace(..)
  , StaffPosition(..)
  , StemDirection(..)
    -- * Note Visual Elements
  , NoteHead(..)
  , Stem(..)
  , Beam(..)
  , Flag(..)
    -- * Rest and Accidental Symbols
  , RestSymbol(..)
  , AccidentalSymbol(..)
  , KeySignatureDisplay(..)
    -- * Notation Elements
  , NotationElement(..)
    -- * Barlines and Layout
  , BarlineType(..)
  , Barline(..)
  , HorizontalPosition(..)
  , Spacing(..)
    -- * Sheet Structure
  , Measure(..)
  , Staff(..)
  , StaffSystem(..)
  , SheetPage(..)
  , SheetMusic(..)
    -- * Output Options
  , OutputFormat(..)
  , SheetOptions(..)
  ) where

import Wolfgang.Core.Types (Pitch, Duration, Dynamic, Velocity)
import qualified Wolfgang.Core.Types as Core
import GHC.Generics (Generic)

-- | Musical clef types
data Clef 
  = TrebleClef
  | BassClef  
  | AltoClef
  | TenorClef
  | PercussionClef
  deriving (Eq, Show, Generic)

-- | Staff line position (numbered from bottom)
newtype StaffLine = StaffLine Int
  deriving (Eq, Ord, Show, Generic)

-- | Staff space position (numbered from bottom)
newtype StaffSpace = StaffSpace Int
  deriving (Eq, Ord, Show, Generic)

-- | Position on the staff (line or space)
data StaffPosition
  = OnLine StaffLine
  | InSpace StaffSpace
  | Above Int        -- Above the staff (ledger lines)
  | Below Int        -- Below the staff (ledger lines)
  deriving (Eq, Show, Generic)

-- | Direction of note stems
data StemDirection = StemUp | StemDown
  deriving (Eq, Show, Generic)

-- | Note head shapes for different durations and styles
data NoteHead
  = WholeNoteHead      -- Open oval
  | HalfNoteHead       -- Open oval  
  | QuarterNoteHead    -- Filled oval
  | DiamondHead        -- For harmonics
  | XHead              -- For percussion/muted
  deriving (Eq, Show, Generic)

-- | Stem information for notes
data Stem = Stem
  { stemDirection :: StemDirection
  , stemLength :: Double  -- In staff spaces
  } deriving (Eq, Show, Generic)

-- | Beam connecting eighth notes and smaller
data Beam
  = SingleBeam [NotationElement]  -- Connect multiple notes
  | DoubleBeam [NotationElement]  -- For sixteenth notes
  | TripleBeam [NotationElement]  -- For thirty-second notes
  deriving (Eq, Show, Generic)

-- | Flags for individual eighth notes and smaller (when not beamed)
data Flag
  = SingleFlag StemDirection
  | DoubleFlag StemDirection  
  | TripleFlag StemDirection
  deriving (Eq, Show, Generic)

-- | Rest symbol types
data RestSymbol
  = WholeRest
  | HalfRest
  | QuarterRest  
  | EighthRest
  | SixteenthRest
  | ThirtySecondRest
  deriving (Eq, Show, Generic)

-- | Accidental symbols  
data AccidentalSymbol
  = Sharp
  | Flat
  | Natural
  | DoubleSharp
  | DoubleFlat
  deriving (Eq, Show, Generic)

-- | Key signature representation for display
data KeySignatureDisplay = KeySignatureDisplay
  { keySigSharps :: [StaffPosition]  -- Positions of sharps
  , keySigFlats :: [StaffPosition]   -- Positions of flats
  } deriving (Eq, Show, Generic)

-- | Individual notation elements that appear on the staff
data NotationElement
  = NotatedNote
    { notePosition :: StaffPosition
    , noteHead :: NoteHead
    , noteStem :: Maybe Stem
    , noteAccidental :: Maybe AccidentalSymbol
    , noteDots :: Int              -- For dotted notes
    , noteFlag :: Maybe Flag
    , noteTied :: Bool            -- If this note is tied to the next
    }
  | NotatedRest
    { restSymbol :: RestSymbol
    , restDots :: Int
    }
  | NotatedChord [NotationElement]  -- Multiple simultaneous notes
  deriving (Eq, Show, Generic)

-- | Types of barlines
data BarlineType
  = SingleBarline
  | DoubleBarline  
  | FinalBarline
  | RepeatStart
  | RepeatEnd
  deriving (Eq, Show, Generic)

-- | Barline with optional type
data Barline = Barline
  { barlineType :: BarlineType
  , barlinePosition :: HorizontalPosition
  } deriving (Eq, Show, Generic)

-- | Horizontal position on the page
newtype HorizontalPosition = HorizontalPosition Double
  deriving (Eq, Ord, Show, Generic)

-- | Spacing configuration for layout
data Spacing = Spacing
  { noteSpacing :: Double      -- Space between notes
  , measureSpacing :: Double   -- Space between measures  
  , staffSpacing :: Double     -- Space between staff systems
  } deriving (Eq, Show, Generic)

-- | A measure (bar) of music
data Measure = Measure
  { measureElements :: [NotationElement]
  , measureBarline :: Maybe Barline
  , measureNumber :: Maybe Int
  } deriving (Eq, Show, Generic)

-- | A single staff (5 lines)
data Staff = Staff
  { staffClef :: Clef
  , staffKeySignature :: Maybe KeySignatureDisplay
  , staffMeasures :: [Measure]
  } deriving (Eq, Show, Generic)

-- | A system of staves (like grand staff for piano)
data StaffSystem = StaffSystem
  { systemStaves :: [Staff]
  , systemSpacing :: Spacing
  } deriving (Eq, Show, Generic)

-- | A page of sheet music  
data SheetPage = SheetPage
  { pageSystems :: [StaffSystem]
  , pageNumber :: Int
  } deriving (Eq, Show, Generic)

-- | Complete sheet music document
data SheetMusic = SheetMusic
  { sheetTitle :: Maybe String
  , sheetComposer :: Maybe String
  , sheetKeySignature :: Maybe KeySignatureDisplay
  , sheetTimeSignature :: Maybe Core.TimeSignature
  , sheetTempo :: Maybe Core.Tempo
  , sheetPages :: [SheetPage]
  } deriving (Eq, Show, Generic)

-- | Output format options
data OutputFormat
  = SVG FilePath        -- SVG file output
  | LilyPond FilePath   -- LilyPond source file
  | MusicXML FilePath   -- MusicXML interchange format
  | PNG FilePath        -- Raster image output
  deriving (Eq, Show, Generic)

-- | Compilation options for sheet music
data SheetOptions = SheetOptions
  { optTitle :: Maybe String
  , optComposer :: Maybe String
  , optDefaultClef :: Clef
  , optDefaultKeySignature :: Maybe KeySignatureDisplay
  , optDefaultTimeSignature :: Maybe Core.TimeSignature
  , optDefaultTempo :: Maybe Core.Tempo
  , optSpacing :: Spacing
  , optPageLayout :: (Int, Int)  -- (width, height) in some unit
  , optOutputFormat :: OutputFormat
  } deriving (Eq, Show, Generic)

-- | Default options for sheet music compilation
defaultSheetOptions :: SheetOptions
defaultSheetOptions = SheetOptions
  { optTitle = Nothing
  , optComposer = Nothing
  , optDefaultClef = TrebleClef
  , optDefaultKeySignature = Nothing
  , optDefaultTimeSignature = Nothing
  , optDefaultTempo = Nothing
  , optSpacing = Spacing 1.0 2.0 3.0
  , optPageLayout = (round (8.5 * 72), 11 * 72)  -- 8.5x11 inches at 72 DPI
  , optOutputFormat = SVG "output.svg"
  }