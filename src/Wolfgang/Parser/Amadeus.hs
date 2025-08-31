{-|
Module      : Wolfgang.Parser.Amadeus
Description : Parser for .amadeus files - Wolfgang music notation
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides parsing functionality for .amadeus files, which contain
musical compositions written in Wolfgang's domain-specific language.

.amadeus file syntax:
  - Notes: C4 quarter, D#5 half, Bb3 eighth
  - Rests: rest quarter, rest half
  - Chords: chord [C4, E4, G4] half
  - Sequential: seq [note1, note2, note3]
  - Parallel: par [melody, harmony]
  - Transformations: transpose 2 melody, invert C4 melody
  - Repeats: repeat 4 pattern
-}

module Wolfgang.Parser.Amadeus
  ( -- * Parsing
    parseAmadeusFile
  , parseAmadeusString
    -- * File Operations  
  , loadAmadeusFile
  , compileAmadeusFile
    -- * Error Types
  , AmadeusParseError(..)
  ) where

import Wolfgang.Core.Types
import Wolfgang.Core.Music
import Wolfgang.Core.Pitch
import Wolfgang.Core.Duration
import Wolfgang.Combinators.Sequential
import Wolfgang.Combinators.Parallel
import Wolfgang.Theory.Scales hiding (Major, Minor)
import qualified Wolfgang.Theory.Scales as Scales
import Wolfgang.Theory.Chords
import Wolfgang.MIDI.Output

import Data.Char (isAlpha, isAlphaNum, isSpace)
import Data.Maybe (catMaybes)
import Control.Monad (guard)

-- | Parse errors for .amadeus files
data AmadeusParseError
  = InvalidNote String
  | InvalidDuration String  
  | InvalidChord String
  | InvalidTransform String String  -- Transform name and error details
  | InvalidParameter String String String  -- Parameter name, value, and acceptable range
  | SyntaxError String Int  -- Error message and line number
  | UnknownConstruct String
  | ParseContextError String String Int  -- Context, error message, and line number
  deriving (Eq, Show)

-- | Parse a .amadeus file from disk
parseAmadeusFile :: FilePath -> IO (Either AmadeusParseError Music)
parseAmadeusFile filepath = do
  content <- readFile filepath
  return $ parseAmadeusString content

-- | Parse .amadeus content from a string
parseAmadeusString :: String -> Either AmadeusParseError Music
parseAmadeusString content = 
  case parseLines (lines content) 1 of
    Left err -> Left err
    Right music -> Right music

-- | Load and validate a .amadeus file
loadAmadeusFile :: FilePath -> IO (Either AmadeusParseError Music)
loadAmadeusFile = parseAmadeusFile

-- | Compile a .amadeus file to MIDI
compileAmadeusFile :: FilePath -> FilePath -> IO (Either AmadeusParseError ())
compileAmadeusFile amadeusPath midiPath = do
  result <- parseAmadeusFile amadeusPath
  case result of
    Left err -> return $ Left err
    Right music -> do
      writeMidiFile midiPath music
      return $ Right ()

-- Internal parsing functions

-- | Parse lines with line number tracking
parseLines :: [String] -> Int -> Either AmadeusParseError Music
parseLines [] _ = Right Empty
parseLines (line:rest) lineNum = do
  let cleanLine = strip line
  if null cleanLine || isComment cleanLine
    then parseLines rest (lineNum + 1)
    else do
      currentMusic <- parseLine cleanLine lineNum
      if null rest
        then return currentMusic
        else do
          restMusic <- parseLines rest (lineNum + 1)
          return $ Seq currentMusic restMusic

-- | Parse a single line
parseLine :: String -> Int -> Either AmadeusParseError Music
parseLine line lineNum = case parseTokens (tokenize line) of
  Left (SyntaxError msg _) -> Left $ SyntaxError (msg ++ " on line " ++ show lineNum) lineNum
  Left err -> Left $ SyntaxError (show err ++ " on line " ++ show lineNum) lineNum
  Right music -> Right music

-- | Tokenize a line into words, handling chord syntax specially
tokenize :: String -> [String]
tokenize line = 
  case words line of
    ("chord":rest) -> "chord" : tokenizeChordNotes rest
    tokens -> tokens

-- | Handle chord note tokenization  
tokenizeChordNotes :: [String] -> [String]
tokenizeChordNotes tokens = 
  let joined = unwords tokens
      (chordPart, durPart) = break (not . (`elem` "[]CDEFGAB#b45678, ")) joined
  in if null durPart 
     then tokens  -- Fall back to normal tokenization
     else [chordPart, strip durPart]

-- | Parse tokens into music
parseTokens :: [String] -> Either AmadeusParseError Music
parseTokens [] = Right Empty
parseTokens tokens = case tokens of
  -- Rest: rest quarter  
  ["rest", durStr] -> parseRest durStr
  
  -- Chord: chord [C4,E4,G4] quarter  
  ("chord":"[":rest) -> parseChordTokens rest
  ["chord", chordNotesStr, durStr] -> parseChordFromTokens chordNotesStr durStr
  
  -- Sequential: seq [item1, item2, ...]
  ("seq":"[":rest) -> parseSequential rest
  
  -- Parallel: par [item1, item2, ...]  
  ("par":"[":rest) -> parseParallel rest
  
  -- Transpose: transpose 2 music
  ["transpose", semiStr, musicStr] -> parseTranspose semiStr musicStr
  
  -- Repeat: repeat 4 music
  ["repeat", nStr, musicStr] -> parseRepeat nStr musicStr
  
  -- Scale: scale C major
  ["scale", rootStr, modeStr] -> parseScale rootStr modeStr
  
  -- Accelerando: accelerando 2 music
  ["accelerando", factorStr, musicStr] -> parseAccelerando factorStr musicStr
  
  -- Ritardando: ritardando 2 music
  ["ritardando", factorStr, musicStr] -> parseRitardando factorStr musicStr
  
  -- Set channel: channel 1 music
  ["channel", chanStr, musicStr] -> parseSetChannel chanStr musicStr
  
  -- Set program: program 42 music  
  ["program", progStr, musicStr] -> parseSetProgram progStr musicStr
  
  -- Retrograde: retrograde music
  ["retrograde", musicStr] -> parseRetrograde musicStr
  
  -- Augment: augment 2 music
  ["augment", factorStr, musicStr] -> parseAugment factorStr musicStr
  
  -- Diminish: diminish 0.5 music
  ["diminish", factorStr, musicStr] -> parseDiminish factorStr musicStr
  
  -- Try chord by name first: Cmaj quarter, Dmin half
  [chordStr, durStr] -> parseChordByName chordStr durStr
  
  _ -> Left $ UnknownConstruct $ unwords tokens

-- | Parse a single note
parseNote :: String -> String -> Either AmadeusParseError Music  
parseNote noteStr durStr = do
  dur <- parseDurationString durStr
  case mkPitch noteStr of
    Just pitch -> Right $ note pitch dur (Velocity 80) MF
    Nothing -> Left $ InvalidNote noteStr

-- | Parse a rest
parseRest :: String -> Either AmadeusParseError Music
parseRest durStr = do
  dur <- parseDurationString durStr
  Right $ rest dur

-- | Parse chord tokens like [C4,E4,G4] quarter
parseChordTokens :: [String] -> Either AmadeusParseError Music
parseChordTokens tokens = 
  let (noteStrs, durTokens) = break (== "]") tokens
      cleanNoteStrs = map (filter (\c -> c /= ',' && c /= '[' && c /= ']')) noteStrs
  in case durTokens of
    ("]":durStr:_) -> do
      dur <- parseDurationString durStr
      notes <- mapM parseNoteString cleanNoteStrs
      Right $ chord notes dur
    _ -> Left $ SyntaxError "Invalid chord syntax" 0

-- | Parse chord from tokens like "[C4,E4,G4]" "whole"
parseChordFromTokens :: String -> String -> Either AmadeusParseError Music
parseChordFromTokens chordNotesStr durStr = 
  let cleanNotes = filter (\c -> c /= '[' && c /= ']' && c /= ' ') chordNotesStr
      noteStrs = splitOn "," cleanNotes
  in if null noteStrs || null durStr
     then Left $ SyntaxError "Invalid chord format" 0
     else do
       dur <- parseDurationString durStr
       notes <- mapM parseNoteString noteStrs
       Right $ chord notes dur

-- | Parse a chord by name like Cmaj, Dmin (with fallback to note parsing)
parseChordByName :: String -> String -> Either AmadeusParseError Music
parseChordByName chordStr durStr = do
  dur <- parseDurationString durStr
  case parseChordNameWithDuration chordStr dur of
    Just music -> Right music
    Nothing -> parseNote chordStr durStr  -- Fall back to note parsing

-- | Parse sequential composition
parseSequential :: [String] -> Either AmadeusParseError Music
parseSequential tokens = do
  items <- parseList tokens
  Right $ seqM items

-- | Parse parallel composition  
parseParallel :: [String] -> Either AmadeusParseError Music
parseParallel tokens = do
  items <- parseList tokens
  Right $ foldr1 (|||) items

-- | Parse transpose transformation
parseTranspose :: String -> String -> Either AmadeusParseError Music
parseTranspose semiStr musicStr = do
  semitones <- case reads semiStr of
    [(n, "")] -> Right n
    _ -> Left $ SyntaxError ("Invalid semitones: " ++ semiStr) 0
  music <- parseSimpleMusic musicStr
  Right $ Transform (Transpose semitones) music

-- | Parse repeat
parseRepeat :: String -> String -> Either AmadeusParseError Music  
parseRepeat nStr musicStr = do
  n <- case reads nStr of
    [(num, "")] -> Right num
    _ -> Left $ SyntaxError ("Invalid repeat count: " ++ nStr) 0
  music <- parseSimpleMusic musicStr
  Right $ Repeat n music

-- | Parse scale
parseScale :: String -> String -> Either AmadeusParseError Music
parseScale rootStr modeStr = do
  root <- case parsePitchClass rootStr of
    Just pc -> Right pc
    Nothing -> Left $ SyntaxError ("Invalid root: " ++ rootStr) 0
  mode <- case modeStr of
    "major" -> Right Scales.Major
    "minor" -> Right Scales.Minor
    _ -> Right Scales.Major  -- Default to major
  let scale = scaleFromRoot root mode
      pitches = map (\pc -> Pitch pc (Octave 4)) (scaleNotes scale)
      notes = map (\p -> Note p quarter (Velocity 80) MF) pitches
  Right $ seqM $ map Tone notes

-- | Parse accelerando
parseAccelerando :: String -> String -> Either AmadeusParseError Music
parseAccelerando factorStr musicStr = do
  factor <- case reads factorStr of
    [(f, "")] -> Right f
    _ -> Left $ SyntaxError ("Invalid accelerando factor: " ++ factorStr) 0
  music <- parseSimpleMusic musicStr
  Right $ Transform (Augment (1 / factor)) music  -- Accelerando implemented as inverse augmentation

-- | Parse ritardando
parseRitardando :: String -> String -> Either AmadeusParseError Music
parseRitardando factorStr musicStr = do
  factor <- case reads factorStr of
    [(f, "")] -> Right f
    _ -> Left $ SyntaxError ("Invalid ritardando factor: " ++ factorStr) 0
  music <- parseSimpleMusic musicStr
  Right $ Transform (Augment factor) music

-- | Parse set channel
parseSetChannel :: String -> String -> Either AmadeusParseError Music
parseSetChannel chanStr musicStr = do
  channel <- case reads chanStr of
    [(c, "")] | c >= 0 && c <= 15 -> Right (Channel c)
    _ -> Left $ InvalidParameter "channel" chanStr "0-15"
  music <- parseSimpleMusic musicStr
  Right $ Transform (SetChannel channel) music

-- | Parse set program
parseSetProgram :: String -> String -> Either AmadeusParseError Music
parseSetProgram progStr musicStr = do
  program <- case reads progStr of
    [(p, "")] | p >= 0 && p <= 127 -> Right (Program p)
    _ -> Left $ InvalidParameter "program" progStr "0-127"
  music <- parseSimpleMusic musicStr
  Right $ Transform (SetProgram program) music

-- | Parse retrograde
parseRetrograde :: String -> Either AmadeusParseError Music
parseRetrograde musicStr = do
  music <- parseSimpleMusic musicStr
  Right $ Transform Retrograde music

-- | Parse augment
parseAugment :: String -> String -> Either AmadeusParseError Music
parseAugment factorStr musicStr = do
  factor <- case reads factorStr of
    [(f, "")] -> Right f
    _ -> Left $ SyntaxError ("Invalid augment factor: " ++ factorStr) 0
  music <- parseSimpleMusic musicStr
  Right $ Transform (Augment factor) music

-- | Parse diminish
parseDiminish :: String -> String -> Either AmadeusParseError Music
parseDiminish factorStr musicStr = do
  factor <- case reads factorStr of
    [(f, "")] -> Right f
    _ -> Left $ SyntaxError ("Invalid diminish factor: " ++ factorStr) 0
  music <- parseSimpleMusic musicStr
  Right $ Transform (Diminish factor) music

-- Helper functions

-- | Parse a list of items between [ ]
parseList :: [String] -> Either AmadeusParseError [Music]
parseList tokens = 
  let cleanTokens = filter (/= "[") $ takeWhile (/= "]") tokens
      items = splitOn "," $ unwords cleanTokens
  in mapM parseSimpleMusic items

-- | Parse simple music expressions (used in lists)
parseSimpleMusic :: String -> Either AmadeusParseError Music
parseSimpleMusic str = parseTokens (tokenize str)

-- | Parse a note string to Note
parseNoteString :: String -> Either AmadeusParseError Note
parseNoteString noteStr = case mkPitch noteStr of
  Just pitch -> Right $ Note pitch quarter (Velocity 80) MF
  Nothing -> Left $ InvalidNote noteStr

-- | Parse duration from string
parseDurationString :: String -> Either AmadeusParseError Duration
parseDurationString "whole" = Right whole
parseDurationString "half" = Right half  
parseDurationString "quarter" = Right quarter
parseDurationString "eighth" = Right eighth
parseDurationString "sixteenth" = Right sixteenth
parseDurationString "w" = Right whole
parseDurationString "h" = Right half
parseDurationString "q" = Right quarter  
parseDurationString "e" = Right eighth
parseDurationString "s" = Right sixteenth
parseDurationString str = Left $ InvalidDuration str

-- | Parse chord name with duration like Cmaj, Dmin, etc.
parseChordNameWithDuration :: String -> Duration -> Maybe Music  
parseChordNameWithDuration chordStr dur = case chordStr of
  -- Major chords
  "Cmaj" -> Just $ Harmony $ major c (Octave 4) dur (Velocity 80) MF
  "Dmaj" -> Just $ Harmony $ major d (Octave 4) dur (Velocity 80) MF  
  "Emaj" -> Just $ Harmony $ major e (Octave 4) dur (Velocity 80) MF
  "Fmaj" -> Just $ Harmony $ major f (Octave 4) dur (Velocity 80) MF
  "Gmaj" -> Just $ Harmony $ major g (Octave 4) dur (Velocity 80) MF
  "Amaj" -> Just $ Harmony $ major a (Octave 4) dur (Velocity 80) MF
  "Bmaj" -> Just $ Harmony $ major b (Octave 4) dur (Velocity 80) MF
  -- Minor chords
  "Cmin" -> Just $ Harmony $ minor c (Octave 4) dur (Velocity 80) MF
  "Dmin" -> Just $ Harmony $ minor d (Octave 4) dur (Velocity 80) MF
  "Emin" -> Just $ Harmony $ minor e (Octave 4) dur (Velocity 80) MF
  "Fmin" -> Just $ Harmony $ minor f (Octave 4) dur (Velocity 80) MF
  "Gmin" -> Just $ Harmony $ minor g (Octave 4) dur (Velocity 80) MF
  "Amin" -> Just $ Harmony $ minor a (Octave 4) dur (Velocity 80) MF
  "Bmin" -> Just $ Harmony $ minor b (Octave 4) dur (Velocity 80) MF
  _ -> Nothing

-- | Parse pitch class from string  
parsePitchClass :: String -> Maybe PitchClass
parsePitchClass "C" = Just c
parsePitchClass "D" = Just d
parsePitchClass "E" = Just e
parsePitchClass "F" = Just f
parsePitchClass "G" = Just g
parsePitchClass "A" = Just a
parsePitchClass "B" = Just b
parsePitchClass _ = Nothing

-- Utility functions

-- | Strip whitespace from string
strip :: String -> String
strip = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Check if line is a comment (starts with #)
isComment :: String -> Bool
isComment ('#':_) = True
isComment _ = False

-- | Split string on delimiter  
splitOn :: String -> String -> [String]
splitOn _ "" = [""]
splitOn delim str = 
  let (before, after) = break (`elem` delim) str
  in before : case after of
    [] -> []
    (_:rest) -> splitOn delim rest
