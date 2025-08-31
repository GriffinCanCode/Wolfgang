{-|
Module      : REPL
Description : Interactive REPL for Wolfgang music DSL
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com

Interactive Read-Eval-Print Loop for experimenting with Wolfgang.
-}

module REPL where

import Wolfgang.Core.Types
import Wolfgang.Core.Music
import Wolfgang.Core.Pitch
import Wolfgang.Core.Duration
import Wolfgang.Combinators.Sequential
import Wolfgang.Combinators.Parallel
import Wolfgang.Combinators.Transform
import Wolfgang.Theory.Scales
import Wolfgang.Parser.Amadeus
import Wolfgang.MIDI.Output
import System.Console.Haskeline
import Control.Monad.IO.Class (liftIO)
import Text.Read (readMaybe)

main :: IO ()
main = runInputT defaultSettings $ do
  outputStrLn "Wolfgang Interactive Music REPL"
  outputStrLn "==============================="
  outputStrLn "Type musical expressions or commands."
  outputStrLn "Commands: :help, :quit, :play, :save"
  outputStrLn ""
  repl

repl :: InputT IO ()
repl = do
  minput <- getInputLine "wolfgang> "
  case minput of
    Nothing -> return ()  -- EOF
    Just ":quit" -> outputStrLn "Goodbye!"
    Just ":q" -> outputStrLn "Goodbye!"
    Just ":help" -> do
      showHelp
      repl
    Just ":h" -> do
      showHelp
      repl
    Just input 
      | take 5 input == ":play" -> do
          let expr = drop 6 input
          playExpression expr
          repl
      | take 5 input == ":save" -> do
          let parts = words (drop 6 input)
          case parts of
            [filename, expr] -> saveExpression filename expr
            _ -> outputStrLn "Usage: :save FILENAME EXPRESSION"
          repl
      | otherwise -> do
          evaluateExpression input
          repl

showHelp :: InputT IO ()
showHelp = outputStrLn $ unlines
  [ "Wolfgang REPL Commands:"
  , "======================"
  , ""
  , "Basic Commands:"
  , "  :help, :h          - Show this help"
  , "  :quit, :q          - Exit REPL"
  , ""
  , "Music Commands:"
  , "  :play EXPR         - Play musical expression"
  , "  :save FILE EXPR    - Save expression to MIDI file"
  , ""
  , "Wolfgang .amadeus Syntax (Full Support):"
  , "  rest quarter              - Rest (silence)"
  , "  chord [C4, E4, G4] half   - Chord with explicit notes"
  , "  seq [C4 quarter, D4 quarter, E4 quarter] - Sequential notes"
  , "  par [melody, harmony]     - Parallel composition"
  , "  transpose 2 melody        - Transpose by semitones"
  , "  repeat 4 pattern          - Repeat pattern"
  , "  scale C major             - Major scale"
  , "  scale D minor             - Minor scale"
  , "  Cmaj quarter              - Named chords (Cmaj, Dmin, etc.)"
  , ""
  , "REPL Shortcuts:"
  , "  C4 quarter                - Single note (shorthand)"
  , ""
  , "Available Notes: C, D, E, F, G, A, B (with octave numbers)"
  , "Available Durations: whole, half, quarter, eighth, sixteenth, w, h, q, e, s"
  , "Available Modes: major, minor, dorian, phrygian, lydian, mixolydian, locrian"
  , "Available Chords: Cmaj, Dmin, etc."
  ]

evaluateExpression :: String -> InputT IO ()
evaluateExpression input = case parseExpression input of
  Just music -> do
    outputStrLn $ "Parsed: " ++ show music
    outputStrLn $ "Duration: " ++ show (musicDuration music)
    let noteCount = length (musicNotes music)
    outputStrLn $ "Notes: " ++ show noteCount
  Nothing -> outputStrLn "Parse error: Invalid expression"

playExpression :: String -> InputT IO ()
playExpression input = case parseExpression input of
  Just music -> do
    outputStrLn "Playing expression..."
    liftIO $ writeMidiFile "temp.mid" music
    outputStrLn "Saved to temp.mid (play with external MIDI player)"
  Nothing -> outputStrLn "Parse error: Cannot play invalid expression"

saveExpression :: String -> String -> InputT IO ()
saveExpression filename input = case parseExpression input of
  Just music -> do
    liftIO $ writeMidiFile filename music
    outputStrLn $ "Saved to " ++ filename
  Nothing -> outputStrLn "Parse error: Cannot save invalid expression"

-- | Parse expression using the Amadeus parser with REPL-friendly extensions
parseExpression :: String -> Maybe Music
parseExpression input = 
  case parseAmadeusString input of
    Right music -> Just music
    Left _ -> parseReplExtensions input
  where
    -- Handle REPL-specific extensions and shortcuts
    parseReplExtensions expr = case words expr of
      -- Single note shorthand: C4 quarter (without "note" keyword)
      [noteStr, durStr] 
        | isNotePitch noteStr -> do
            pitch <- mkPitch noteStr
            dur <- parseDuration durStr
            return $ mkNote noteStr dur
      
      -- Chord shorthand: Cmaj quarter (already handled by Amadeus parser)
      [chordStr, durStr] -> parseChordShorthand chordStr durStr
      
      _ -> Nothing
    
    -- Check if a string looks like a note pitch (C4, D#5, etc.)
    isNotePitch str = case mkPitch str of
      Just _ -> True
      Nothing -> False

-- | Parse chord shorthand for REPL convenience
parseChordShorthand :: String -> String -> Maybe Music
parseChordShorthand chordStr durStr = do
  dur <- parseDuration durStr
  case chordStr of
    -- Try parsing as a simple chord name
    _ | Just pitch <- mkPitch chordStr -> return (note pitch dur (Velocity 80) MF)
      | otherwise -> Nothing

-- | Parse duration from string (reuse from Amadeus but keep simple for REPL)
parseDuration :: String -> Maybe Duration
parseDuration "whole" = Just whole
parseDuration "half" = Just half
parseDuration "quarter" = Just quarter
parseDuration "eighth" = Just eighth
parseDuration "sixteenth" = Just sixteenth
parseDuration "w" = Just whole
parseDuration "h" = Just half
parseDuration "q" = Just quarter
parseDuration "e" = Just eighth
parseDuration "s" = Just sixteenth
parseDuration _ = Nothing
