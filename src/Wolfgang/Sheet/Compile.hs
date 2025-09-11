{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

{-|
Module      : Wolfgang.Sheet.Compile
Description : Compilation from Wolfgang Music to sheet music notation
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides compilation from Wolfgang's core Music types
to visual sheet music representation.
-}

module Wolfgang.Sheet.Compile
  ( -- * Main Compilation
    compileToSheet
  , musicToNotation  
    -- * Note/Rest Conversion
  , noteToNotation
  , chordToNotation
  , restToNotation
    -- * Staff Utilities
  , pitchToStaffPosition
  , calculateAccidental
  , durationToNoteHead
  , durationToRestSymbol
    -- * Layout
  , groupElementsByDuration
  , layoutMeasures
  , SheetOptions(..)
  , defaultSheetOptions
  ) where

import Wolfgang.Core.Types hiding (Dynamic(..), noteDynamic, chordNotes, Accidental(..))
import qualified Wolfgang.Core.Types as Core
import Wolfgang.Core.Music 
import Wolfgang.Core.Pitch
import Wolfgang.Core.Duration
import Wolfgang.Sheet.Types

import Data.List (sortBy)
import Data.Maybe (catMaybes, listToMaybe)
import Data.Ratio

-- Utility function for chunking lists (missing import)
chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)

-- | Default sheet options 
defaultSheetOptions :: SheetOptions
defaultSheetOptions = SheetOptions
  { optTitle = Nothing
  , optComposer = Nothing
  , optDefaultClef = TrebleClef
  , optDefaultKeySignature = Nothing
  , optDefaultTimeSignature = Nothing
  , optDefaultTempo = Nothing
  , optSpacing = Spacing 1.0 2.0 3.0
  , optPageLayout = (round (8.5 * 72), 11 * 72)
  , optOutputFormat = SVG "output.svg"
  }

-- | Main compilation function
compileToSheet :: Music -> SheetOptions -> SheetMusic
compileToSheet music opts = 
  let elements = musicToNotation opts music
      measuredElements = groupElementsByDuration 4 elements
      measures = map (\(elems, barlines) -> Measure elems (listToMaybe barlines) Nothing) measuredElements
      staves = [Staff (optDefaultClef opts) (optDefaultKeySignature opts) measures]
      systems = [StaffSystem staves (optSpacing opts)]
      pages = [SheetPage systems 1]
  in SheetMusic
    { sheetTitle = optTitle opts
    , sheetComposer = optComposer opts
    , sheetKeySignature = optDefaultKeySignature opts
    , sheetTimeSignature = optDefaultTimeSignature opts
    , sheetTempo = optDefaultTempo opts
    , sheetPages = pages
    }

-- | Group elements by duration into measure-sized chunks
groupElementsByDuration :: Rational -> [NotationElement] -> [([NotationElement], [Barline])]
groupElementsByDuration measureLength elements = 
  let chunked = chunksOf 8 elements
      withBarlines = map (\chunk -> (chunk, [Barline SingleBarline (HorizontalPosition (fromRational measureLength))])) chunked
  in withBarlines

-- | Convert Wolfgang Music to notation elements
musicToNotation :: SheetOptions -> Music -> [NotationElement]
musicToNotation opts music = case music of
  Empty -> []
  
  Tone note -> [noteToNotation opts note]
  
  Silence rest -> [restToNotation opts rest]
  
  Harmony chord -> [chordToNotation opts chord]
  
  Seq m1 m2 -> musicToNotation opts m1 ++ musicToNotation opts m2
  
  Par m1 m2 -> 
    -- For parallel music, we need to carefully merge the elements
    -- For now, just concatenate (proper voice separation would be more complex)
    musicToNotation opts m1 ++ musicToNotation opts m2
  
  Transform _ m -> musicToNotation opts m  -- Ignore transforms for sheet music for now
  
  Repeat n m -> concat $ replicate n (musicToNotation opts m)

-- | Convert a Wolfgang note to sheet notation
noteToNotation :: SheetOptions -> Note -> NotationElement
noteToNotation opts (Note pitch duration velocity dynamic) =
  let staffPos = pitchToStaffPosition (optDefaultClef opts) pitch
      noteHead = durationToNoteHead duration
      stem = if needsStem noteHead 
             then Just $ Stem (calculateStemDirection staffPos) 2.5
             else Nothing
      accidental = calculateAccidental pitch (optDefaultKeySignature opts)
  in NotatedNote
     { notePosition = staffPos
     , noteHead = noteHead
     , noteStem = stem
     , noteAccidental = accidental
     , noteDots = 0
     , noteFlag = Nothing
     , noteTied = False
     }

-- | Convert a Wolfgang chord to sheet notation
chordToNotation :: SheetOptions -> Chord -> NotationElement
chordToNotation opts (Chord notes duration) =
  let positions = map (pitchToStaffPosition (optDefaultClef opts) . notePitch) notes
      noteHead = durationToNoteHead duration
      sortedPositions = sortBy compareStaffPosition positions
      stem = if needsStem noteHead
             then Just $ Stem (calculateStemDirection (head sortedPositions)) 2.5  
             else Nothing
      accidentals = catMaybes $ zipWith (\note pos -> 
                      fmap (pos,) (calculateAccidental (notePitch note) (optDefaultKeySignature opts)))
                    notes positions
      accidentalAt pos = lookup pos accidentals
  in NotatedChord 
     [ NotatedNote pos noteHead stem (accidentalAt pos) 0 Nothing False
     | pos <- sortedPositions ]

-- | Convert a Wolfgang rest to sheet notation
restToNotation :: SheetOptions -> Rest -> NotationElement
restToNotation opts (Rest duration) =
  NotatedRest
  { restSymbol = durationToRestSymbol duration
  , restDots = 0
  }

-- | Convert pitch to staff position
pitchToStaffPosition :: Clef -> Pitch -> StaffPosition
pitchToStaffPosition clef (Pitch (PitchClass pc) (Octave oct)) =
  let staffLinePosition = case clef of
        TrebleClef -> (oct - 4) * 7 + (pc * 7 `div` 12) + 1
        BassClef   -> (oct - 2) * 7 + (pc * 7 `div` 12) + 1
        AltoClef   -> (oct - 3) * 7 + (pc * 7 `div` 12) + 1
        _          -> (oct - 4) * 7 + (pc * 7 `div` 12) + 1
  in if staffLinePosition >= 1 && staffLinePosition <= 5
        then if even staffLinePosition
               then InSpace (StaffSpace (staffLinePosition `div` 2))
               else OnLine (StaffLine ((staffLinePosition + 1) `div` 2))
        else if staffLinePosition > 5
          then Above (staffLinePosition - 5)
          else Below (1 - staffLinePosition)

-- | Calculate accidental needed for a pitch given key signature
calculateAccidental :: Pitch -> Maybe KeySignatureDisplay -> Maybe AccidentalSymbol
calculateAccidental pitch Nothing = 
  case pitch of
    Pitch (PitchClass pc) _ | pc `mod` 12 `elem` [1, 3, 6, 8, 10] -> Just Sharp
    _ -> Nothing
calculateAccidental _ (Just _) = Nothing  -- Simplified - would check against key signature

-- | Convert duration to note head type
durationToNoteHead :: Duration -> NoteHead
durationToNoteHead (Duration d) 
  | d >= 4    = WholeNoteHead
  | d >= 2    = HalfNoteHead  
  | d >= 1    = QuarterNoteHead
  | d >= 1%2  = QuarterNoteHead
  | d >= 1%4  = QuarterNoteHead
  | d >= 1%8  = QuarterNoteHead
  | otherwise = QuarterNoteHead

-- | Convert duration to rest symbol
durationToRestSymbol :: Duration -> RestSymbol
durationToRestSymbol (Duration d)
  | d >= 4    = WholeRest
  | d >= 2    = HalfRest
  | d >= 1    = QuarterRest
  | d >= 1%2  = EighthRest
  | d >= 1%4  = SixteenthRest  
  | d >= 1%8  = ThirtySecondRest
  | otherwise = ThirtySecondRest

-- | Determine if a note head needs a stem
needsStem :: NoteHead -> Bool
needsStem WholeNoteHead = False
needsStem _ = True

-- | Calculate stem direction based on staff position
calculateStemDirection :: StaffPosition -> StemDirection
calculateStemDirection pos = case pos of
  OnLine (StaffLine n) | n >= 3 -> StemDown
  InSpace (StaffSpace n) | n >= 3 -> StemDown  
  Above _ -> StemDown
  _ -> StemUp

-- | Compare staff positions for ordering
compareStaffPosition :: StaffPosition -> StaffPosition -> Ordering
compareStaffPosition pos1 pos2 = compare (staffPositionToInt pos1) (staffPositionToInt pos2)
  where
    staffPositionToInt :: StaffPosition -> Int
    staffPositionToInt pos = case pos of
      Below n -> -(n * 2)
      OnLine (StaffLine n) -> n * 2 - 1
      InSpace (StaffSpace n) -> n * 2
      Above n -> 10 + (n * 2)

-- | Layout measures into staff systems
layoutMeasures :: [Measure] -> [StaffSystem]
layoutMeasures measures = 
  let chunked = chunksOf 4 measures  -- 4 measures per system
      systems = map (\measureChunk -> 
        let staff = Staff TrebleClef Nothing measureChunk
        in StaffSystem [staff] (Spacing 1.0 2.0 3.0)) chunked
  in systems

-- | Layout multiple staves (for piano, etc.)
layoutMultipleStaves :: [Clef] -> [Measure] -> [StaffSystem] 
layoutMultipleStaves clefs measures =
  let chunked = chunksOf 4 measures
      systems = map (\measureChunk ->
        let staves = map (\clef -> Staff clef Nothing measureChunk) clefs
        in StaffSystem staves (Spacing 1.0 2.0 3.0)) chunked
  in systems

-- | Helper function to convert dynamic to string
dynamicToString :: Core.Dynamic -> String
dynamicToString Core.PP = "pp"
dynamicToString Core.P = "p" 
dynamicToString Core.MP = "mp"
dynamicToString Core.MF = "mf"
dynamicToString Core.F = "f"
dynamicToString Core.FF = "ff"