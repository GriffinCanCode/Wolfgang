{-|
Module      : Wolfgang.Parser.Amadeus
Description : Complete parser for .amadeus files - Wolfgang music notation
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides a complete parsing implementation for .amadeus files, supporting
the full Wolfgang grammar specification including assignments, directives, transforms,
articulations, dynamics, and advanced musical constructs.
-}

module Wolfgang.Parser.Amadeus
  ( -- * Parsing Functions
    parseAmadeusFile
  , parseAmadeusString
  , parseStatements
    -- * File Operations  
  , loadAmadeusFile
  , compileAmadeusFile
    -- * Error Types
  , AmadeusParseError(..)
    -- * Context Management
  , parseWithContext
  , evaluateStatements
    -- * Token Types
  , Token(..)
  , tokenize
  , ParserState(..)
  , runParser
    -- * Chord Parsing Functions
  , parseSlashChord
  , parseChordStructure
  ) where

import Wolfgang.Core.Types
import Wolfgang.Core.Music
import Wolfgang.Core.Pitch
import Wolfgang.Core.Duration
import Wolfgang.Combinators.Sequential
import Wolfgang.Combinators.Parallel
import Wolfgang.Combinators.Transform
import qualified Wolfgang.Theory.Scales as Scales
import Wolfgang.Theory.Chords
import Wolfgang.Theory.Keys hiding (parseMode)
import Wolfgang.MIDI.Output
import Wolfgang.Parser.Grammar
import qualified Wolfgang.Parser.Grammar as Grammar

import Data.Char (isAlpha, isAlphaNum, isSpace, isDigit)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.Ratio
import Data.Ratio (numerator, denominator)
import Control.Monad (guard, foldM)
import Control.Monad.State
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)
import Debug.Trace (trace)

-- | Comprehensive parse errors for .amadeus files
data AmadeusParseError
  = InvalidSyntax String Int                    -- Error message and line number
  | InvalidNote String Int                      -- Invalid note and line
  | InvalidDuration String Int                  -- Invalid duration and line
  | InvalidChord String Int                     -- Invalid chord and line
  | InvalidTransform String String Int          -- Transform name, error, line
  | InvalidDirective String String Int          -- Directive name, error, line
  | InvalidAssignment String String Int         -- Variable name, error, line
  | UnknownVariable String Int                  -- Unknown variable and line
  | TypeError String Int                        -- Type error and line
  | UnknownConstruct String Int                 -- Unknown construct and line
  | IncompleteExpression String Int             -- Incomplete expression and line
  | ParseContextError String String Int         -- Context, error, line
  | UnexpectedToken String String Int           -- Expected, got, line
  | UnexpectedEOF Int                           -- Line number
  | InvalidMode String                          -- Invalid mode name
  | InvalidScaleDegree String Int               -- Invalid scale degree and line
  deriving (Eq)

instance Show AmadeusParseError where
  show (InvalidSyntax msg line) = "SyntaxError \"" ++ msg ++ "\" " ++ show line
  show (InvalidNote note line) = "SyntaxError \"InvalidNote " ++ show note ++ " on line " ++ show line ++ "\" " ++ show line
  show (InvalidDuration dur line) = "SyntaxError \"InvalidDuration " ++ show dur ++ " on line " ++ show line ++ "\" " ++ show line
  show (InvalidChord chord line) = "SyntaxError \"InvalidChord " ++ show chord ++ " on line " ++ show line ++ "\" " ++ show line
  show (InvalidTransform name err line) = "SyntaxError \"InvalidTransform " ++ name ++ " " ++ err ++ " on line " ++ show line ++ "\" " ++ show line
  show (InvalidDirective name err line) = "SyntaxError \"InvalidDirective " ++ name ++ " " ++ err ++ " on line " ++ show line ++ "\" " ++ show line
  show (InvalidAssignment var err line) = "SyntaxError \"InvalidAssignment " ++ var ++ " " ++ err ++ " on line " ++ show line ++ "\" " ++ show line
  show (UnknownVariable var line) = "SyntaxError \"UnknownVariable " ++ var ++ " on line " ++ show line ++ "\" " ++ show line
  show (TypeError msg line) = "SyntaxError \"TypeError " ++ msg ++ " on line " ++ show line ++ "\" " ++ show line
  show (UnknownConstruct msg line) = "SyntaxError \"UnknownConstruct " ++ show msg ++ " on line " ++ show line ++ "\" " ++ show line
  show (IncompleteExpression expr line) = "SyntaxError \"IncompleteExpression " ++ expr ++ " on line " ++ show line ++ "\" " ++ show line
  show (ParseContextError context err line) = "SyntaxError \"ParseContextError " ++ context ++ " " ++ err ++ " on line " ++ show line ++ "\" " ++ show line
  show (UnexpectedToken expected actual line) = "SyntaxError \"UnexpectedToken expected " ++ expected ++ " but got " ++ actual ++ " on line " ++ show line ++ "\" " ++ show line
  show (UnexpectedEOF line) = "SyntaxError \"UnexpectedEOF on line " ++ show line ++ "\" " ++ show line
  show (InvalidMode mode) = "SyntaxError \"InvalidMode " ++ mode ++ "\""
  show (InvalidScaleDegree degree line) = "SyntaxError \"InvalidScaleDegree " ++ degree ++ " on line " ++ show line ++ "\" " ++ show line

-- | Token types for the Amadeus language
data Token
  = TokenIdentifier String    -- Variable names, chord names, etc.
  | TokenKeyword String       -- Reserved keywords
  | TokenNumber Rational      -- Numbers (integers and floats)
  | TokenString String        -- Quoted strings
  | TokenNote String          -- Note literals like "C4", "F#5"
  | TokenDuration String      -- Duration literals like "quarter", "h"
  | TokenLeftBracket          -- [
  | TokenRightBracket         -- ]
  | TokenLeftBrace            -- {
  | TokenRightBrace           -- }
  | TokenLeftParen            -- (
  | TokenRightParen           -- )
  | TokenComma                -- ,
  | TokenEquals               -- =
  | TokenPipe                 -- |
  | TokenHash                 -- # (for comments)
  | TokenEOL                  -- End of line
  | TokenEOF                  -- End of file
  deriving (Eq, Show)

-- | Parser state containing variable assignments and context
data ParserState = ParserState
  { psVariables :: [(String, Music)]  -- Variable assignments
  , psContext :: CompositionContext   -- Current composition context
  , psLineNumber :: Int               -- Current line number for error reporting
  } deriving (Eq, Show)

-- | Parser monad
type Parser = State ParserState

-- | Run a parser with initial state
runParser :: Parser a -> ParserState -> (a, ParserState)
runParser = runState

-- | Initial parser state
initialParserState :: ParserState
initialParserState = ParserState [] defaultContext 1

-- | Tokenize input string into tokens
tokenize :: String -> [Token]
tokenize input = tokenizeLine input 1
  where
    tokenizeLine [] _ = [TokenEOF]
    tokenizeLine ('#':rest) lineNum = TokenHash : tokenizeComment rest lineNum
    tokenizeLine (c:rest) lineNum
      | isSpace c = if c == '\n' then TokenEOL : tokenizeLine rest (lineNum + 1) 
                    else tokenizeLine rest lineNum
      | c == '[' = TokenLeftBracket : tokenizeLine rest lineNum
      | c == ']' = TokenRightBracket : tokenizeLine rest lineNum
      | c == '{' = TokenLeftBrace : tokenizeLine rest lineNum  
      | c == '}' = TokenRightBrace : tokenizeLine rest lineNum
      | c == '(' = TokenLeftParen : tokenizeLine rest lineNum
      | c == ')' = TokenRightParen : tokenizeLine rest lineNum
      | c == ',' = TokenComma : tokenizeLine rest lineNum
      | c == '=' = TokenEquals : tokenizeLine rest lineNum
      | c == '|' = TokenPipe : tokenizeLine rest lineNum
      | c == '"' = let (str, remaining) = tokenizeString rest ""
                   in TokenString str : tokenizeLine remaining lineNum
      | isAlpha c = let (word, remaining) = tokenizeWord (c:rest) ""
                    in classifyWord word : tokenizeLine remaining lineNum
      | isDigit c || c == '.' = let (numStr, remaining) = tokenizeNumber (c:rest) ""
                                in TokenNumber (parseNumber numStr) : tokenizeLine remaining lineNum
      | otherwise = tokenizeLine rest lineNum
    
    tokenizeComment rest lineNum = 
      let (comment, remaining) = break (== '\n') rest
      in TokenEOL : tokenizeLine remaining (lineNum + 1)
    
    tokenizeString [] acc = (reverse acc, [])
    tokenizeString ('"':rest) acc = (reverse acc, rest)
    tokenizeString (c:rest) acc = tokenizeString rest (c:acc)
    
    tokenizeWord [] acc = (reverse acc, [])
    tokenizeWord (c:rest) acc
      | isAlphaNum c || c == '_' || c == '#' || c == '/' = tokenizeWord rest (c:acc)
      | otherwise = (reverse acc, c:rest)
    
    tokenizeNumber [] acc = (reverse acc, [])
    tokenizeNumber (c:rest) acc
      | isDigit c || c == '.' || c == '/' = tokenizeNumber rest (c:acc)
      | otherwise = (reverse acc, c:rest)
    
    parseNumber str = case readMaybe str :: Maybe Double of
      Just d -> toRational d
      Nothing -> case readMaybe str :: Maybe Int of
        Just i -> fromIntegral i
        Nothing -> 1 -- default fallback
    
    classifyWord word
      | isDurationWord word = TokenDuration word
      | isNoteWord word = TokenNote word
      | word `elem` Grammar.articulationKeywords = TokenKeyword word
      | word `elem` Grammar.dynamicKeywords = TokenKeyword word
      | word `elem` Grammar.coreKeywords = TokenKeyword word
      | word `elem` Grammar.directiveKeywords = TokenKeyword word
      | word `elem` Grammar.transformKeywords = TokenKeyword word
      | word `elem` Grammar.modeKeywords = TokenKeyword word
      | otherwise = TokenIdentifier word
    
    isDurationWord w = w `elem` Grammar.durationKeywords
    isNoteWord w = case w of
      (pc:rest) | pc `elem` ("CDEFGAB" :: String) -> 
        case rest of
          [] -> True  -- Just pitch class - we'll default to octave 4
          (acc:oct) | acc `elem` ("#b" :: String) -> 
            if null oct then True  -- Sharp/flat without octave - default to 4
            else all isDigit oct
          oct -> all isDigit oct && not (null oct)
      _ -> False

-- | Parse a .amadeus file from disk
parseAmadeusFile :: FilePath -> IO (Either AmadeusParseError Music)
parseAmadeusFile filepath = do
  content <- readFile filepath
  return $ parseAmadeusString content

-- | Parse .amadeus content from string
parseAmadeusString :: String -> Either AmadeusParseError Music
parseAmadeusString content = 
  let tokens = filter (/= TokenEOL) $ tokenize content  -- Remove line breaks for easier parsing
  in case parseComposition tokens of
    Left err -> Left err
    Right music -> Right music

-- | Parse content into statements (legacy interface)
parseStatementsLegacy :: String -> Either AmadeusParseError [Statement]
parseStatementsLegacy content = do
  let tokens = filter (/= TokenEOL) $ tokenize content
  parseStatementList tokens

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

-- | Parse with explicit context
parseWithContext :: CompositionContext -> String -> Either AmadeusParseError Music
parseWithContext ctx content = do
  let tokens = filter (/= TokenEOL) $ tokenize content
  let initialState = initialParserState { psContext = ctx }
  case runParser (parseCompositionWithState tokens) initialState of
    (Left err, _) -> Left err
    (Right music, _) -> Right music

-- | Evaluate statements in context to produce final Music
evaluateStatements :: [Statement] -> CompositionContext -> Either AmadeusParseError Music
evaluateStatements statements ctx = do
  (_, musicPieces) <- foldM processStatement (ctx, []) statements
  Right $ if null musicPieces then Empty else seqM musicPieces
  where
    processStatement (context, pieces) stmt = case stmt of
      MusicStatement music -> do
        resolved <- resolveVariables context music
        Right (context, pieces ++ [resolved])
      Assignment var music -> 
        Right (context { contextAssignments = (var, music) : contextAssignments context }, pieces)
      DirectiveStatement directive -> do
        newContext <- applyDirective context directive
        Right (newContext, pieces)
      CommentStatement _ -> Right (context, pieces)

-- | Core parsing functions for the comprehensive parser

-- | Parse a complete composition from tokens
parseComposition :: [Token] -> Either AmadeusParseError Music
parseComposition tokens = 
  let initialState = initialParserState
  in case runParser (parseCompositionWithState tokens) initialState of
    (Left err, _) -> Left err
    (Right music, _) -> Right music

-- | Parse composition with state management
parseCompositionWithState :: [Token] -> Parser (Either AmadeusParseError Music)
parseCompositionWithState tokens = do
  result <- parseStatements tokens
  case result of
    Left err -> return $ Left err
    Right statements -> do
      music <- evaluateStatementsInParser statements
      return $ Right music

-- | Parse a list of statements from tokens
parseStatements :: [Token] -> Parser (Either AmadeusParseError [Statement])
parseStatements [] = return $ Right []
parseStatements tokens = do
  result <- parseStatement tokens
  case result of
    Left err -> return $ Left err
    Right (stmt, remaining) -> do
      restResult <- parseStatements remaining
      case restResult of
        Left err -> return $ Left err
        Right stmts -> return $ Right (stmt : stmts)

-- | Parse a single statement from tokens
parseStatement :: [Token] -> Parser (Either AmadeusParseError (Statement, [Token]))
parseStatement [] = return $ Right (CommentStatement "", [])
parseStatement tokens = do
  case tokens of
    (TokenHash:rest) -> do
      -- Skip comment token; EOLs are removed upstream, so just continue
      return $ Right (CommentStatement "", rest)
    tokens@(TokenKeyword "tempo":_) -> parseDirective tokens
    tokens@(TokenKeyword kw:_) | kw `elem` Grammar.directiveKeywords -> parseDirective tokens
    tokens@(TokenKeyword kw:_) -> parseStatementExpression tokens
    tokens@(TokenIdentifier var:TokenEquals:rest) -> parseAssignment tokens  
    tokens -> parseStatementExpression tokens

-- | Parse statement expression (music or assignment)  
parseStatementExpression :: [Token] -> Parser (Either AmadeusParseError (Statement, [Token]))
parseStatementExpression tokens = do
  result <- parseMusicExpression tokens
  case result of
    Left err -> return $ Left err
    Right (music, remaining) -> return $ Right (MusicStatement music, remaining)

-- | Parse assignment statement
parseAssignment :: [Token] -> Parser (Either AmadeusParseError (Statement, [Token]))
parseAssignment (TokenIdentifier var:TokenEquals:rest) = do
  result <- parseMusicExpression rest
  case result of
    Left err -> return $ Left err
    Right (music, remaining) -> do
      -- Add variable to parser state
      modify $ \ps -> ps { psVariables = (var, music) : psVariables ps }
      return $ Right (Assignment var music, remaining)
parseAssignment tokens = return $ Left $ InvalidSyntax "Invalid assignment syntax" 0

-- | Parse directive statements  
parseDirective :: [Token] -> Parser (Either AmadeusParseError (Statement, [Token]))
parseDirective (TokenKeyword "tempo":TokenNumber bpm:rest) = do
  modify $ \ps -> ps { psContext = (psContext ps) { contextTempo = Just (Tempo bpm) } }
  return $ Right (DirectiveStatement (TempoDirective (Tempo bpm)), rest)
parseDirective (TokenKeyword "tempo":TokenIdentifier bpmStr:rest) = do
  -- Handle case where number is tokenized as identifier
  case readMaybe bpmStr :: Maybe Double of
    Just bpm -> do
      let tempo = Tempo (toRational bpm)
      modify $ \ps -> ps { psContext = (psContext ps) { contextTempo = Just tempo } }
      return $ Right (DirectiveStatement (TempoDirective tempo), rest)
    Nothing -> return $ Left $ InvalidDirective "tempo" ("Expected number after tempo, got: " ++ bpmStr) 0
parseDirective (TokenKeyword "tempo":rest) = 
  return $ Left $ InvalidDirective "tempo" ("Expected number after tempo, got: " ++ show (take 2 rest)) 0
parseDirective (TokenKeyword "timesig":TokenNumber nd:rest) = do
  -- Handle both "N/D" as single number and "N D" as separate numbers
  case nd of
    frac | denominator frac /= 1 -> do
      let n = fromIntegral (numerator frac)
          d = fromIntegral (denominator frac)
          timeSig = TimeSignature n d
      modify $ \ps -> ps { psContext = (psContext ps) { contextTimeSignature = Just timeSig } }
      return $ Right (DirectiveStatement (TimeSignatureDirective timeSig), rest)
    _ -> case rest of
      (TokenNumber d:remaining) -> do
        let timeSig = TimeSignature (floor nd) (floor d)
        modify $ \ps -> ps { psContext = (psContext ps) { contextTimeSignature = Just timeSig } }
        return $ Right (DirectiveStatement (TimeSignatureDirective timeSig), remaining)
      _ -> return $ Left $ InvalidDirective "timesig" "Expected N/D or N D format" 0
parseDirective (TokenKeyword "key":TokenIdentifier pc:TokenKeyword mode:rest) = do
  case (parsePitchClassText pc, parseModeFromString mode) of
    (Just pitchClass, Just musicMode) -> do
      let keySig = KeySignature pitchClass musicMode
      modify $ \ps -> ps { psContext = (psContext ps) { contextKeySignature = Just keySig } }
      return $ Right (DirectiveStatement (KeySignatureDirective keySig), rest)
    _ -> return $ Left $ InvalidDirective "key" ("Invalid key: " ++ pc ++ " " ++ mode) 0
parseDirective tokens = return $ Left $ InvalidDirective "directive" "Unknown directive" 0

-- | Parse musical expressions
parseMusicExpression :: [Token] -> Parser (Either AmadeusParseError (Music, [Token]))
parseMusicExpression [] = return $ Right (Empty, [])
parseMusicExpression [TokenEOF] = return $ Right (Empty, [TokenEOF])
parseMusicExpression tokens = 
  case tokens of
  -- Sequential expression: seq [...]
  (TokenKeyword "seq":TokenLeftBracket:rest) -> parseSeqExpression rest
  
  -- Parallel expression: par [...]  
  (TokenKeyword "par":TokenLeftBracket:rest) -> parseParExpression rest
  
  -- Chord expression: chord [...]
  (TokenKeyword "chord":TokenLeftBracket:rest) -> parseChordExpression rest
  
  -- Scale degree: 1 C major quarter
  (TokenNumber degree:TokenNote root:TokenKeyword mode:TokenDuration dur:rest) 
    | mode `elem` Grammar.modeKeywords -> parseScaleDegreeToken degree root mode dur rest
  -- Scale degree with identifier root: 1 G# major quarter
  (TokenNumber degree:TokenIdentifier root:TokenKeyword mode:TokenDuration dur:rest)
    | mode `elem` Grammar.modeKeywords -> parseScaleDegreeToken degree root mode dur rest
  
  -- Roman numeral chord: I C major quarter
  (TokenIdentifier roman:TokenNote root:TokenKeyword mode:TokenDuration dur:rest)
    | isRomanNumeral roman && mode `elem` Grammar.modeKeywords -> parseRomanChordToken roman root mode dur rest
  -- Roman numeral chord with identifier root
  (TokenIdentifier roman:TokenIdentifier root:TokenKeyword mode:TokenDuration dur:rest)
    | isRomanNumeral roman && mode `elem` Grammar.modeKeywords -> parseRomanChordToken roman root mode dur rest
  
  -- Progression: progression C major I-vi-IV-V
  (TokenKeyword "progression":TokenNote root:TokenKeyword mode:TokenIdentifier prog:rest)
    | mode `elem` Grammar.modeKeywords -> parseProgressionToken root mode prog rest
  -- Progression with identifier root
  (TokenKeyword "progression":TokenIdentifier root:TokenKeyword mode:TokenIdentifier prog:rest)
    | mode `elem` Grammar.modeKeywords -> parseProgressionToken root mode prog rest
  
  -- Scale: scale C major (accept both TokenNote and TokenIdentifier for root)
  (TokenKeyword "scale":TokenNote root:TokenKeyword mode:rest) -> 
    if mode `elem` Grammar.modeKeywords 
    then parseScaleToken root mode rest 
    else return $ Left $ InvalidSyntax ("Invalid mode: " ++ mode) 0
  (TokenKeyword "scale":TokenIdentifier root:TokenKeyword mode:rest) -> 
    if mode `elem` Grammar.modeKeywords 
    then parseScaleToken root mode rest 
    else return $ Left $ InvalidSyntax ("Invalid mode: " ++ mode) 0
    
  -- Transform expressions: transpose N expr
  (TokenKeyword transform:rest) | transform `elem` Grammar.transformKeywords -> parseTransform transform rest
  
  -- Rest: rest duration
  (TokenKeyword "rest":TokenDuration dur:rest) -> parseRest dur rest
  
  -- Note: C4 quarter [articulations] [dynamic]
  (TokenNote note:TokenDuration dur:rest) -> parseNoteWithArticulationsAndDynamics note dur rest
  
  -- Chord name: Cmaj quarter  
  (TokenIdentifier chord:TokenDuration dur:rest) -> parseChordName chord dur rest
  
  -- Variable reference
  (TokenIdentifier var:rest) -> parseVariable var rest
  
  _ -> return $ Left $ UnknownConstruct "Unknown musical construct" 0

-- Parse scale-based composition
parseScaleDegreeToken :: Rational -> String -> String -> String -> [Token] -> Parser (Either AmadeusParseError (Music, [Token]))
parseScaleDegreeToken degreeRat rootStr modeStr durStr rest = do
  case parseScaleDegree' (floor degreeRat) rootStr modeStr durStr of
    Right music -> return $ Right (music, rest)
    Left err -> return $ Left err

parseRomanChordToken :: String -> String -> String -> String -> [Token] -> Parser (Either AmadeusParseError (Music, [Token]))
parseRomanChordToken romanStr rootStr modeStr durStr rest = do
  case parseRomanChord' romanStr rootStr modeStr durStr of
    Right music -> return $ Right (music, rest)
    Left err -> return $ Left err

parseProgressionToken :: String -> String -> String -> [Token] -> Parser (Either AmadeusParseError (Music, [Token]))
parseProgressionToken rootStr modeStr progStr rest = do
  case parseProgression' rootStr modeStr progStr of
    Right music -> return $ Right (music, rest)
    Left err -> return $ Left err

parseScaleToken :: String -> String -> [Token] -> Parser (Either AmadeusParseError (Music, [Token]))
parseScaleToken rootStr modeStr rest = do
  case parseScale' rootStr modeStr of
    Right music -> return $ Right (music, rest)
    Left err -> return $ Left err

-- Helper functions for scale-based composition
parseScaleDegree' :: Int -> String -> String -> String -> Either AmadeusParseError Music
parseScaleDegree' degree rootStr modeStr durStr = do
  root <- case parseRootPitchClass rootStr of
    Just pc -> Right pc
    Nothing -> Left $ InvalidNote rootStr 0
  mode <- parseMode' modeStr
  dur <- parseDuration' durStr
  if degree >= 1 && degree <= 7
    then case Scales.scaleDegree (Scales.scaleFromRoot root mode) degree of
      Just degreePc -> 
        let pitch = Pitch degreePc (Octave 4)
        in Right $ note pitch dur (Velocity 80) MF
      Nothing -> Left $ InvalidScaleDegree (show degree) 0
    else Left $ InvalidScaleDegree (show degree) 0

parseRomanChord' :: String -> String -> String -> String -> Either AmadeusParseError Music
parseRomanChord' romanStr rootStr modeStr durStr = do
  root <- case parseRootPitchClass rootStr of
    Just pc -> Right pc
    Nothing -> Left $ InvalidNote rootStr 0
  mode <- parseMode' modeStr
  dur <- parseDuration' durStr
  let scale = Scales.scaleFromRoot root mode
  case romanNumeralToDegree romanStr of
    Just degree -> case romanNumeral scale degree of
      Just chordType -> 
        let chord = buildChord chordType (Octave 4) dur (Velocity 80) MF
        in Right $ Harmony chord
      Nothing -> Left $ InvalidChord romanStr 0
    Nothing -> Left $ InvalidChord romanStr 0

parseProgression' :: String -> String -> String -> Either AmadeusParseError Music
parseProgression' rootStr modeStr progStr = do
  root <- case parseRootPitchClass rootStr of
    Just pc -> Right pc
    Nothing -> Left $ InvalidNote rootStr 0
  mode <- parseMode' modeStr
  let scale = Scales.scaleFromRoot root mode
      chordNames = parseProgressionString progStr
  chords <- mapM (\roman -> case romanNumeralToDegree roman of
    Just degree -> case romanNumeral scale degree of
      Just chordType -> 
        let chord = buildChord chordType (Octave 4) quarter (Velocity 80) MF
        in Right $ Harmony chord
      Nothing -> Left $ InvalidChord roman 0
    Nothing -> Left $ InvalidChord roman 0) chordNames
  Right $ seqM chords

parseScale' :: String -> String -> Either AmadeusParseError Music
parseScale' rootStr modeStr = do
  root <- case parseRootPitchClass rootStr of
    Just pc -> Right pc
    Nothing -> Left $ InvalidSyntax ("Invalid root: " ++ rootStr) 0
  mode <- parseMode' modeStr
  let scale = Scales.scaleFromRoot root mode
      pitches = map (\pc -> Pitch pc (Octave 4)) (Scales.scaleNotes scale)
      notes = map (\p -> Note p quarter (Velocity 80) MF) pitches
  Right $ seqM $ map Tone notes

-- Roman numeral parsing utilities
isRomanNumeral :: String -> Bool
isRomanNumeral str = str `elem` 
  ["I", "II", "III", "IV", "V", "VI", "VII",
   "i", "ii", "iii", "iv", "v", "vi", "vii",
   "I°", "ii°", "vii°", "i°", "ii°", "v°"]

romanNumeralToDegree :: String -> Maybe Int
romanNumeralToDegree roman = case roman of
  "I" -> Just 1; "i" -> Just 1
  "II" -> Just 2; "ii" -> Just 2; "ii°" -> Just 2
  "III" -> Just 3; "iii" -> Just 3
  "IV" -> Just 4; "iv" -> Just 4
  "V" -> Just 5; "v" -> Just 5
  "VI" -> Just 6; "vi" -> Just 6
  "VII" -> Just 7; "vii" -> Just 7; "vii°" -> Just 7
  _ -> Nothing

parseProgressionString :: String -> [String]
parseProgressionString progStr = 
  let cleaned = filter (/= ' ') progStr  -- Remove spaces
      tokens = splitOn '-' cleaned       -- Split on dashes
  in tokens
  where
    splitOn _ [] = []
    splitOn delim str = case break (== delim) str of
      (chunk, []) -> [chunk]
      (chunk, _:rest) -> chunk : splitOn delim rest

-- Robust pitch-class parsing (local) to avoid any hidden-module issues at runtime
parsePitchClassText :: String -> Maybe PitchClass
parsePitchClassText str = case str of
  "C"  -> Just (PitchClass 0)
  "C#" -> Just (PitchClass 1)
  "Db" -> Just (PitchClass 1)
  "D"  -> Just (PitchClass 2)
  "D#" -> Just (PitchClass 3)
  "Eb" -> Just (PitchClass 3)
  "E"  -> Just (PitchClass 4)
  "Fb" -> Just (PitchClass 4)
  "E#" -> Just (PitchClass 5)
  "F"  -> Just (PitchClass 5)
  "F#" -> Just (PitchClass 6)
  "Gb" -> Just (PitchClass 6)
  "G"  -> Just (PitchClass 7)
  "G#" -> Just (PitchClass 8)
  "Ab" -> Just (PitchClass 8)
  "A"  -> Just (PitchClass 9)
  "A#" -> Just (PitchClass 10)
  "Bb" -> Just (PitchClass 10)
  "B"  -> Just (PitchClass 11)
  "Cb" -> Just (PitchClass 11)
  "B#" -> Just (PitchClass 0)
  _ -> Nothing

-- | Parse a root that may be a pitch class (e.g., "G#", "Bb") or a full note (e.g., "G#4").
-- Returns the pitch class only; if a full note is provided, its octave is ignored.
parseRootPitchClass s =
  case parsePitchClassText s of
    Just pc -> Just pc
    Nothing -> case mkPitch s of
      Just (Pitch pc _) -> Just pc
      Nothing -> Nothing

-- Simplified mode parsing without line numbers
parseMode' :: String -> Either AmadeusParseError Scales.ScaleType
parseMode' modeStr = case modeStr of
  "major" -> Right Scales.Major
  "minor" -> Right Scales.Minor
  "dorian" -> Right Scales.Dorian
  "phrygian" -> Right Scales.Phrygian
  "lydian" -> Right Scales.Lydian
  "mixolydian" -> Right Scales.Mixolydian
  "locrian" -> Right Scales.Locrian
  "harmonic" -> Right Scales.HarmonicMinor
  "melodic" -> Right Scales.MelodicMinor
  "chromatic" -> Right Scales.Chromatic
  "wholetone" -> Right Scales.WholeTone
  "pentatonic" -> Right Scales.Pentatonic
  _ -> Left $ InvalidMode modeStr

-- Simplified duration parsing without line numbers
parseDuration' :: String -> Either AmadeusParseError Duration
parseDuration' durStr = case durStr of
  "whole" -> Right whole
  "half" -> Right half
  "quarter" -> Right quarter
  "eighth" -> Right eighth
  "sixteenth" -> Right sixteenth
  "thirtysecond" -> Right thirtysecond
  "w" -> Right whole
  "h" -> Right half
  "q" -> Right quarter
  "e" -> Right eighth
  "s" -> Right sixteenth
  "dottedWhole" -> Right $ multiplyDuration (3 % 2) whole
  "dottedHalf" -> Right dottedHalf
  "dottedQuarter" -> Right dottedQuarter
  "dottedEighth" -> Right dottedEighth
  "dw" -> Right $ multiplyDuration (3 % 2) whole
  "dh" -> Right dottedHalf
  "dq" -> Right dottedQuarter
  "de" -> Right dottedEighth
  "tripletQuarter" -> Right tripletQuarter
  "tripletEighth" -> Right tripletEighth
  "tripletSixteenth" -> Right tripletSixteenth
  _ -> case readMaybe durStr :: Maybe Double of
    Just d -> Right $ fromDouble d
    Nothing -> Left $ InvalidDuration durStr 0

-- Parse specific expression types
parseSeqExpression :: [Token] -> Parser (Either AmadeusParseError (Music, [Token]))
parseSeqExpression tokens = do
  result <- parseExpressionList tokens []
  case result of
    Left err -> return $ Left err
    Right (exprs, remaining) -> do
      let music = if null exprs then Empty else seqM exprs
      return $ Right (music, remaining)

parseParExpression :: [Token] -> Parser (Either AmadeusParseError (Music, [Token]))  
parseParExpression tokens = do
  result <- parseExpressionList tokens []
  case result of
    Left err -> return $ Left err
    Right (exprs, remaining) -> do
      let music = if null exprs then Empty else combineParallel exprs
      return $ Right (music, remaining)

parseChordExpression :: [Token] -> Parser (Either AmadeusParseError (Music, [Token]))
parseChordExpression tokens = do
  result <- parseNoteList tokens []
  case result of
    Left err -> return $ Left err  
    Right (notes, TokenRightBracket:TokenDuration dur:rest) -> do
      case parseDurationFromString dur of
        Left err -> return $ Left err
        Right d -> do
          let chord = Chord notes d
          return $ Right (Harmony chord, rest)
    Right (_, remaining) -> return $ Left $ UnexpectedToken "] duration" (show $ take 3 remaining) 0

parseTransform :: String -> [Token] -> Parser (Either AmadeusParseError (Music, [Token]))
parseTransform "transpose" (TokenNumber n:rest) = do
  result <- parseMusicExpression rest
  case result of
    Left err -> return $ Left err
    Right (music, remaining) -> return $ Right (Transform (Transpose (floor n)) music, remaining)
parseTransform "invert" (TokenNote pivot:rest) = do
  case mkPitch pivot of
    Just pitch -> do
      result <- parseMusicExpression rest
      case result of
        Left err -> return $ Left err
        Right (music, remaining) -> return $ Right (Transform (Invert pitch) music, remaining)
    Nothing -> return $ Left $ InvalidNote pivot 0
parseTransform transformName rest = do
  result <- parseMusicExpression rest
  case result of
    Left err -> return $ Left err
    Right (music, remaining) -> do
      let transform = case transformName of
            "retrograde" -> Retrograde
            "crescendo" -> Crescendo
            "diminuendo" -> Diminuendo
            _ -> Transpose 0  -- Default fallback
      return $ Right (Transform transform music, remaining)

-- Helper parsing functions for the new parser

-- | Parse a rest token  
parseRest :: String -> [Token] -> Parser (Either AmadeusParseError (Music, [Token]))
parseRest durStr remaining = do
  case parseDurationFromString durStr of
    Left err -> return $ Left err
    Right duration -> return $ Right (rest duration, remaining)

-- | Parse a note token with articulations and dynamics
parseNoteWithArticulationsAndDynamics :: String -> String -> [Token] -> Parser (Either AmadeusParseError (Music, [Token]))
parseNoteWithArticulationsAndDynamics noteStr durStr remaining = do
  case (mkPitch noteStr, parseDurationFromString durStr) of
    (Just pitch, Right duration) -> do
      -- Parse articulations and dynamic from remaining tokens
      (articulations, dynamic, finalRemaining) <- parseArticulationsAndDynamic remaining
      let finalDynamic = fromMaybe MF dynamic  -- Default to MF if no dynamic specified
          velocity = dynamicToVelocity finalDynamic
          -- For now, we'll create a basic note and ignore articulations in the core representation
          -- Future: extend Note type to include articulations
          noteMusic = note pitch duration velocity finalDynamic
      return $ Right (noteMusic, finalRemaining)
    (Nothing, _) -> return $ Left $ InvalidNote noteStr 0
    (_, Left err) -> return $ Left err

-- | Parse articulations and optional dynamic from token stream
parseArticulationsAndDynamic :: [Token] -> Parser ([Articulation], Maybe Dynamic, [Token])
parseArticulationsAndDynamic tokens = do
  let (articulationTokens, afterArticulations) = span isArticulationToken tokens
      articulations = mapMaybe tokenToArticulation articulationTokens
  case afterArticulations of
    (token:rest) | isDynamicToken token -> do
      let dynamic = tokenToDynamic token
      return (articulations, dynamic, rest)
    _ -> return (articulations, Nothing, afterArticulations)
  where
    isArticulationToken (TokenKeyword kw) = kw `elem` Grammar.articulationKeywords
    isArticulationToken _ = False
    
    isDynamicToken (TokenKeyword kw) = kw `elem` Grammar.dynamicKeywords
    isDynamicToken _ = False

-- | Convert articulation token to Articulation value  
tokenToArticulation :: Token -> Maybe Articulation
tokenToArticulation (TokenKeyword "staccato") = Just Staccato
tokenToArticulation (TokenKeyword "tenuto") = Just Tenuto
tokenToArticulation (TokenKeyword "accent") = Just Accent
tokenToArticulation (TokenKeyword "marcato") = Just Marcato
tokenToArticulation (TokenKeyword "legato") = Just Legato
tokenToArticulation _ = Nothing

-- | Convert dynamic token to Dynamic value
tokenToDynamic :: Token -> Maybe Dynamic
tokenToDynamic (TokenKeyword "ppp") = Just PPP
tokenToDynamic (TokenKeyword "pp") = Just PP
tokenToDynamic (TokenKeyword "p") = Just P
tokenToDynamic (TokenKeyword "mp") = Just MP
tokenToDynamic (TokenKeyword "mf") = Just MF
tokenToDynamic (TokenKeyword "f") = Just F
tokenToDynamic (TokenKeyword "ff") = Just FF
tokenToDynamic (TokenKeyword "fff") = Just FFF
tokenToDynamic _ = Nothing

-- | Convert dynamic to velocity for MIDI output
dynamicToVelocity :: Dynamic -> Velocity
dynamicToVelocity PPP = Velocity 16
dynamicToVelocity PP = Velocity 32
dynamicToVelocity P = Velocity 48
dynamicToVelocity MP = Velocity 64
dynamicToVelocity MF = Velocity 80
dynamicToVelocity F = Velocity 96
dynamicToVelocity FF = Velocity 112
dynamicToVelocity FFF = Velocity 127

-- | Legacy parseNote function for compatibility
parseNote :: String -> String -> [Token] -> Parser (Either AmadeusParseError (Music, [Token]))
parseNote noteStr durStr remaining = parseNoteWithArticulationsAndDynamics noteStr durStr remaining

-- | Parse a chord name token
parseChordName :: String -> String -> [Token] -> Parser (Either AmadeusParseError (Music, [Token]))
parseChordName chordStr durStr remaining = do
  case parseDurationFromString durStr of
    Left err -> return $ Left err
    Right duration -> 
      case parseChordNameWithDuration chordStr duration of
        Just music -> return $ Right (music, remaining)
        Nothing -> 
          -- Try as single note with octave first
          case mkPitch chordStr of
            Just pitch -> return $ Right (note pitch duration (Velocity 80) MF, remaining)
            Nothing -> 
              -- Try as pitch class without octave (default to octave 4)
              case parsePitchClassWithAccidentals chordStr of
                Just pitchClass -> 
                  let pitch = Pitch pitchClass (Octave 4)
                  in return $ Right (note pitch duration (Velocity 80) MF, remaining)
                Nothing -> return $ Left $ InvalidNote chordStr 0

-- | Parse variable reference
parseVariable :: String -> [Token] -> Parser (Either AmadeusParseError (Music, [Token]))
parseVariable varName remaining = do
  state <- get
  case lookup varName (psVariables state) of
    Just music -> return $ Right (music, remaining)
    Nothing -> return $ Left $ UnknownVariable varName 0

-- | Parse list of musical expressions separated by commas
parseExpressionList :: [Token] -> [Music] -> Parser (Either AmadeusParseError ([Music], [Token]))
parseExpressionList (TokenRightBracket:rest) acc = return $ Right (reverse acc, rest)
parseExpressionList [] acc = return $ Right (reverse acc, [])
parseExpressionList tokens acc = do
  result <- parseMusicExpression tokens
  case result of
    Left err -> return $ Left err
    Right (music, remaining) -> case remaining of
      (TokenComma:rest) -> parseExpressionList rest (music:acc)
      _ -> parseExpressionList remaining (music:acc)

-- | Parse list of notes for chord expressions
parseNoteList :: [Token] -> [Note] -> Parser (Either AmadeusParseError ([Note], [Token]))
parseNoteList (TokenRightBracket:rest) acc = return $ Right (reverse acc, rest)
parseNoteList [] acc = return $ Right (reverse acc, [])  
parseNoteList (TokenNote noteStr:remaining) acc = do
  case mkPitch noteStr of
    Just pitch -> do
      let note = Note pitch quarter (Velocity 80) MF  -- Default duration and velocity
      case remaining of
        (TokenComma:rest) -> parseNoteList rest (note:acc)
        _ -> parseNoteList remaining (note:acc)
    Nothing -> return $ Left $ InvalidNote noteStr 0
parseNoteList tokens _ = return $ Left $ UnexpectedToken "note" (show $ take 3 tokens) 0

-- | Parse statement list (legacy interface)
parseStatementList :: [Token] -> Either AmadeusParseError [Statement]
parseStatementList tokens = 
  let initialState = initialParserState
  in case runParser (parseStatements tokens) initialState of
    (Left err, _) -> Left err
    (Right statements, _) -> Right statements

-- | Evaluate statements within parser monad
evaluateStatementsInParser :: [Statement] -> Parser Music
evaluateStatementsInParser statements = do
  musicPieces <- mapM processStatement statements
  return $ if null musicPieces then Empty else seqM (catMaybes musicPieces)
  where
    processStatement stmt = case stmt of
      MusicStatement music -> return $ Just music
      Assignment _ _ -> return Nothing  -- Already handled during parsing
      DirectiveStatement _ -> return Nothing  -- Already handled during parsing  
      CommentStatement _ -> return Nothing

-- Helper functions for parsing primitives
-- (Key-related functions moved to Wolfgang.Theory.Keys)

-- | Parallel composition of multiple music pieces
combineParallel :: [Music] -> Music
combineParallel [] = Empty
combineParallel [m] = m  
combineParallel (m:ms) = Par m (combineParallel ms)

-- | Parse duration from string (new version)
parseDurationFromString :: String -> Either AmadeusParseError Duration
parseDurationFromString durStr = case durStr of
  "whole"         -> Right whole
  "half"          -> Right half
  "quarter"       -> Right quarter
  "eighth"        -> Right eighth
  "sixteenth"     -> Right sixteenth
  "thirtysecond"  -> Right thirtysecond
  "w"             -> Right whole
  "h"             -> Right half
  "q"             -> Right quarter
  "e"             -> Right eighth
  "s"             -> Right sixteenth
  -- dotted durations
  "dottedWhole"   -> Right $ multiplyDuration (3 % 2) whole
  "dottedHalf"    -> Right dottedHalf
  "dottedQuarter" -> Right dottedQuarter
  "dottedEighth"  -> Right dottedEighth
  "dw"            -> Right $ multiplyDuration (3 % 2) whole
  "dh"            -> Right dottedHalf
  "dq"            -> Right dottedQuarter
  "de"            -> Right dottedEighth
  -- triplet shorthand durations
  "tripletQuarter"   -> Right tripletQuarter
  "tripletEighth"    -> Right tripletEighth
  "tripletSixteenth" -> Right tripletSixteenth
  _ -> case readMaybe durStr :: Maybe Double of
    Just d -> Right $ fromDouble d
    Nothing -> Left $ InvalidDuration durStr 0

-- Legacy functions (keeping for compatibility)

parseSimpleNote :: String -> String -> Int -> Either AmadeusParseError Music
parseSimpleNote noteStr durStr lineNum = do
  pitch <- parsePitch noteStr lineNum
  dur <- parseDuration durStr lineNum
  Right $ note pitch dur (Velocity 80) MF

-- | Parse scale expression - supports all modes
parseScale :: String -> String -> Int -> Either AmadeusParseError Music
parseScale rootStr modeStr lineNum = do
  root <- case parsePitchClassWithAccidentals rootStr of
    Just pc -> Right pc
    Nothing -> Left $ InvalidNote rootStr lineNum
  mode <- parseMode modeStr
  let scale = Scales.scaleFromRoot root mode
      pitches = map (\pc -> Pitch pc (Octave 4)) (Scales.scaleNotes scale)
      notes = map (\p -> Note p quarter (Velocity 80) MF) pitches
  Right $ seqM $ map Tone notes

-- | Parse mode with full support for all modes
parseMode :: String -> Either AmadeusParseError Scales.ScaleType
parseMode modeStr = case modeStr of
  "major" -> Right Scales.Major
  "minor" -> Right Scales.Minor
  "dorian" -> Right Scales.Dorian
  "phrygian" -> Right Scales.Phrygian
  "lydian" -> Right Scales.Lydian
  "mixolydian" -> Right Scales.Mixolydian
  "locrian" -> Right Scales.Locrian
  "harmonic" -> Right Scales.HarmonicMinor
  "melodic" -> Right Scales.MelodicMinor
  "chromatic" -> Right Scales.Chromatic
  "wholetone" -> Right Scales.WholeTone
  "pentatonic" -> Right Scales.Pentatonic
  _ -> Left $ InvalidMode modeStr

-- | Parse chord by name
parseChordByName :: String -> String -> Int -> Either AmadeusParseError Music
parseChordByName chordStr durStr lineNum = do
  dur <- parseDuration durStr lineNum
  case parseChordNameWithDuration chordStr dur of
    Just music -> Right music
    Nothing -> 
      -- Try as single note instead
      case mkPitch chordStr of
        Just pitch -> Right $ note pitch dur (Velocity 80) MF
        Nothing -> Left $ InvalidNote chordStr lineNum

parseAssignmentStatement :: String -> Int -> Either AmadeusParseError Statement
parseAssignmentStatement line lineNum = 
  case break (== '=') line of
    (varPart, '=':musicPart) -> do
      let varName = strip varPart
      if isValidIdentifier varName
        then 
          let tokens = tokenize musicPart
              initialState = ParserState { psVariables = [], psContext = defaultContext, psLineNumber = lineNum }
              (parseResult, _) = runState (parseMusicExpression tokens) initialState
          in case parseResult of
               Left err -> Left err
               Right (music, _) -> Right $ Assignment varName music
        else Left $ InvalidAssignment varName "Invalid identifier" lineNum
    _ -> Left $ InvalidSyntax "Invalid assignment syntax" lineNum

parseDirectiveStatement :: String -> Int -> Either AmadeusParseError Statement
parseDirectiveStatement line lineNum = do
  let tokens = words (strip line)
  case tokens of
    ("tempo":bpmStr:_) -> do
      bpm <- parseNumber bpmStr lineNum
      Right $ DirectiveStatement $ TempoDirective (Tempo bpm)
    ("timesig":rest) -> do
      (n, d) <- parseTimeSigTokens rest
      Right $ DirectiveStatement $ TimeSignatureDirective (TimeSignature n d)
    ("key":pcStr:modeStr:_) -> do
      pc <- case parsePitchClassText pcStr of
        Just p -> Right p
        Nothing -> Left $ InvalidDirective "key" ("Invalid pitch class: " ++ pcStr) lineNum
      mode <- case parseModeFromString modeStr of
        Just m -> Right m
        Nothing -> Left $ InvalidDirective "key" ("Invalid mode: " ++ modeStr) lineNum
      Right $ DirectiveStatement $ KeySignatureDirective (KeySignature pc mode)
    ("pickup":durStr:_) -> do
      dur <- parseDuration durStr lineNum
      Right $ DirectiveStatement $ PickupDirective dur
    _ -> Left $ InvalidDirective (head tokens) "Unknown directive" lineNum

-- | Parse time signature tokens supporting "N/D" or "N / D"
parseTimeSigTokens :: [String] -> Either AmadeusParseError (Int, Int)
parseTimeSigTokens ts =
  case ts of
    (nd:_) | '/' `elem` nd ->
      let (nStr, rest) = break (=='/') nd
          dStr = drop 1 rest
      in toPair nStr dStr
    (nStr:"/":dStr:_) -> toPair nStr dStr
    (nStr:dStr:_) -> toPair nStr dStr
    _ -> Left $ InvalidDirective "timesig" "Expected N/D" 0
  where
    toPair nStr dStr = case (readMaybe nStr :: Maybe Int, readMaybe dStr :: Maybe Int) of
      (Just n, Just d) | n > 0 && d > 0 -> Right (n, d)
      _ -> Left $ InvalidDirective "timesig" ("Invalid values: " ++ nStr ++ "/" ++ dStr) 0

-- Core parsing primitives

parsePitch :: String -> Int -> Either AmadeusParseError Pitch
parsePitch pitchStr lineNum = case mkPitch pitchStr of
  Just pitch -> Right pitch
  Nothing -> Left $ InvalidNote pitchStr lineNum

parseDuration :: String -> Int -> Either AmadeusParseError Duration
parseDuration durStr lineNum = case durStr of
  "whole"         -> Right whole
  "half"          -> Right half
  "quarter"       -> Right quarter
  "eighth"        -> Right eighth
  "sixteenth"     -> Right sixteenth
  "thirtysecond"  -> Right thirtysecond
  "w"             -> Right whole
  "h"             -> Right half
  "q"             -> Right quarter
  "e"             -> Right eighth
  "s"             -> Right sixteenth
  -- dotted durations
  "dottedWhole"   -> Right $ multiplyDuration (3 % 2) whole
  "dottedHalf"    -> Right dottedHalf
  "dottedQuarter" -> Right dottedQuarter
  "dottedEighth"  -> Right dottedEighth
  "dw"            -> Right $ multiplyDuration (3 % 2) whole
  "dh"            -> Right dottedHalf
  "dq"            -> Right dottedQuarter
  "de"            -> Right dottedEighth
  -- triplet shorthand durations
  "tripletQuarter"   -> Right tripletQuarter
  "tripletEighth"    -> Right tripletEighth
  "tripletSixteenth" -> Right tripletSixteenth
  _ -> case readMaybe durStr :: Maybe Double of
    Just d -> Right $ fromDouble d
    Nothing -> Left $ InvalidDuration durStr lineNum

parseNumber :: String -> Int -> Either AmadeusParseError Rational
parseNumber str lineNum = case readMaybe str :: Maybe Double of
  Just d -> Right (toRational d)
  Nothing -> case readMaybe str :: Maybe Int of
    Just n -> Right (fromIntegral n)
    Nothing -> Left $ TypeError ("Expected number: " ++ str) lineNum

-- Helper functions for context management

applyDirective :: CompositionContext -> Directive -> Either AmadeusParseError CompositionContext
applyDirective ctx directive = case directive of
  TempoDirective tempo -> Right $ ctx { contextTempo = Just tempo }
  TimeSignatureDirective ts -> Right $ ctx { contextTimeSignature = Just ts }
  KeySignatureDirective ks -> Right $ ctx { contextKeySignature = Just ks }
  PickupDirective dur -> Right $ ctx { contextPickup = Just dur }
  _ -> Right ctx  -- Others not implemented yet

resolveVariables :: CompositionContext -> Music -> Either AmadeusParseError Music
resolveVariables _ music = Right music  -- Simplified for now

-- Utility functions

isValidIdentifier :: String -> Bool
isValidIdentifier [] = False
isValidIdentifier (c:cs) =
  isAlpha c
  && all (\x -> isAlphaNum x || x == '_') cs
  && not (isReservedKeyword (c:cs))

-- | Check if a token is a reserved keyword from the shared grammar
isReservedKeyword :: String -> Bool
isReservedKeyword tok = tok `elem` Grammar.reservedKeywords

isComment :: String -> Bool
isComment ('#':_) = True
isComment _ = False

-- Removed legacy tokenize function - using comprehensive tokenize above

strip :: String -> String
strip = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- (parsePitchClass moved to Wolfgang.Theory.Keys)

-- | Parse chord name with duration - comprehensive implementation
parseChordNameWithDuration :: String -> Duration -> Maybe Music
parseChordNameWithDuration chordStr dur = 
  case parseChordStructure chordStr of
    Just (root, quality, extensions, bassNote) -> 
      let chordType = ChordType root quality RootPosition extensions bassNote
          chord = buildChord chordType (Octave 4) dur (Velocity 80) MF
      in Just $ Harmony chord
    Nothing -> Nothing

-- | Parse chord name into components (root, quality, extensions, bass)
parseChordStructure :: String -> Maybe (PitchClass, ChordQuality, [Int], Maybe PitchClass)
parseChordStructure chordStr = 
  case parseSlashChord chordStr of
    Just (chord, bass) -> do
      (root, quality, extensions) <- parseSimpleChord chord
      return (root, quality, extensions, Just bass)
    Nothing -> do
      (root, quality, extensions) <- parseSimpleChord chordStr
      return (root, quality, extensions, Nothing)
  where
    parseSimpleChord str = do
      (rootStr, qualityStr) <- parseChordComponents str
      root <- parsePitchClassText rootStr
      (quality, extensions) <- parseChordQuality qualityStr
      return (root, quality, extensions)

-- | Parse slash chord notation (chord/bass)
parseSlashChord :: String -> Maybe (String, PitchClass)
parseSlashChord chordStr = 
  case break (== '/') chordStr of
    (chord, '/':bassStr) -> do
      bass <- parsePitchClassText bassStr
      return (chord, bass)
    _ -> Nothing

-- | Parse chord into root and quality components
parseChordComponents :: String -> Maybe (String, String)
parseChordComponents chordStr = 
  -- Try different split patterns for root vs quality
  case chordStr of
    -- Single letter roots
    (r:rest) | r `elem` ("CDEFGAB" :: String) -> 
      case rest of
        '#':qual -> Just ([r, '#'], qual)
        'b':qual -> Just ([r, 'b'], qual) 
        qual -> Just ([r], qual)
    -- Multi-character roots (for future extensions)
    _ -> Nothing

-- (parsePitchClassWithAccidentals moved to Wolfgang.Theory.Keys)

-- | Parse chord quality and extensions
parseChordQuality :: String -> Maybe (ChordQuality, [Int])
parseChordQuality qualStr = case qualStr of
  -- Major chords (various spellings)
  "" -> Just (MajorChord, [])
  "maj" -> Just (MajorChord, [])
  "major" -> Just (MajorChord, [])
  "M" -> Just (MajorChord, [])
  
  -- Minor chords (various spellings)
  "min" -> Just (MinorChord, [])
  "minor" -> Just (MinorChord, [])
  "m" -> Just (MinorChord, [])
  "-" -> Just (MinorChord, [])
  
  -- Diminished chords
  "dim" -> Just (DiminishedChord, [])
  "diminished" -> Just (DiminishedChord, [])
  "°" -> Just (DiminishedChord, [])
  "o" -> Just (DiminishedChord, [])
  
  -- Augmented chords
  "aug" -> Just (AugmentedChord, [])
  "augmented" -> Just (AugmentedChord, [])
  "+" -> Just (AugmentedChord, [])
  
  -- Seventh chords
  "7" -> Just (DominantChord, [])  -- Dominant 7th
  "dom7" -> Just (DominantChord, [])
  "maj7" -> Just (MajorChord, [11])  -- Major 7th
  "major7" -> Just (MajorChord, [11])
  "M7" -> Just (MajorChord, [11])
  "min7" -> Just (MinorChord, [10])  -- Minor 7th
  "minor7" -> Just (MinorChord, [10])
  "m7" -> Just (MinorChord, [10])
  "-7" -> Just (MinorChord, [10])
  "dim7" -> Just (DiminishedChord, [9])  -- Diminished 7th
  "°7" -> Just (DiminishedChord, [9])
  
  -- Extended chords
  "9" -> Just (DominantChord, [14])  -- Dominant 9th
  "maj9" -> Just (MajorChord, [11, 14])  -- Major 9th
  "M9" -> Just (MajorChord, [11, 14])
  "min9" -> Just (MinorChord, [10, 14])  -- Minor 9th  
  "m9" -> Just (MinorChord, [10, 14])
  
  "11" -> Just (DominantChord, [14, 17])  -- Dominant 11th
  "maj11" -> Just (MajorChord, [11, 14, 17])  -- Major 11th
  "min11" -> Just (MinorChord, [10, 14, 17])  -- Minor 11th
  
  "13" -> Just (DominantChord, [14, 17, 21])  -- Dominant 13th
  "maj13" -> Just (MajorChord, [11, 14, 17, 21])  -- Major 13th
  "min13" -> Just (MinorChord, [10, 14, 17, 21])  -- Minor 13th
  
  -- Add6 chords
  "6" -> Just (MajorChord, [9])  -- Major 6th
  "add6" -> Just (MajorChord, [9])
  "m6" -> Just (MinorChord, [9])  -- Minor 6th
  "min6" -> Just (MinorChord, [9])
  
  -- Sus chords (suspended)
  "sus2" -> Just (MajorChord, [2])  -- Suspended 2nd (replace 3rd with 2nd)
  "sus4" -> Just (MajorChord, [5])  -- Suspended 4th (replace 3rd with 4th)
  "sus" -> Just (MajorChord, [5])   -- Default to sus4
  
  -- Altered dominants and jazz extensions
  "7b5" -> Just (DominantChord, [6])      -- Dom 7th with flat 5th
  "7#5" -> Just (DominantChord, [8])      -- Dom 7th with sharp 5th
  "7b9" -> Just (DominantChord, [13])     -- Dom 7th with flat 9th
  "7#9" -> Just (DominantChord, [15])     -- Dom 7th with sharp 9th
  "7#11" -> Just (DominantChord, [18])    -- Dom 7th with sharp 11th
  "7b13" -> Just (DominantChord, [20])    -- Dom 7th with flat 13th
  "7alt" -> Just (DominantChord, [13, 15, 18, 20])  -- Altered dominant
  
  -- Half-diminished
  "m7b5" -> Just (MinorChord, [6, 10])    -- Half-diminished 7th
  "ø7" -> Just (MinorChord, [6, 10])      -- Half-diminished symbol
  "ø" -> Just (MinorChord, [6, 10])       -- Half-diminished 
  
  -- Add chords (no 7th)
  "add9" -> Just (MajorChord, [14])       -- Add 9th
  "add2" -> Just (MajorChord, [2])        -- Add 2nd
  "add11" -> Just (MajorChord, [17])      -- Add 11th
  "add4" -> Just (MajorChord, [5])        -- Add 4th
  "madd9" -> Just (MinorChord, [14])      -- Minor add 9th
  "madd2" -> Just (MinorChord, [2])       -- Minor add 2nd
  
  -- Advanced jazz extensions
  "6/9" -> Just (MajorChord, [9, 14])     -- 6th with added 9th
  "69" -> Just (MajorChord, [9, 14])      -- 6th with added 9th (alt)
  "maj7#11" -> Just (MajorChord, [11, 18]) -- Major 7th with sharp 11th
  "M7#11" -> Just (MajorChord, [11, 18])   -- Major 7th with sharp 11th
  "maj9#11" -> Just (MajorChord, [11, 14, 18]) -- Major 9th with sharp 11th
  "M9#11" -> Just (MajorChord, [11, 14, 18])   -- Major 9th with sharp 11th
  "13sus4" -> Just (DominantChord, [5, 21])    -- 13th suspended 4th
  
  -- Omit chords (use negative intervals to indicate omitted notes)
  -- Note: This requires special handling in buildChord function
  "(omit3)" -> Just (MajorChord, [-4])    -- Omit 3rd
  "(omit5)" -> Just (MajorChord, [-7])    -- Omit 5th
  "(no3)" -> Just (MajorChord, [-4])      -- No 3rd
  "(no5)" -> Just (MajorChord, [-7])      -- No 5th
  "m(no5)" -> Just (MinorChord, [-7])     -- Minor no 5th
  
  _ -> Nothing  -- Unknown quality
