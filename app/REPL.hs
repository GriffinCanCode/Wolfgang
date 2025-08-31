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
  , "Example Expressions:"
  , "  note C4 quarter           - Single note"
  , "  scale C major            - C major scale"
  , "  chord Cmaj               - C major chord"
  , "  seq [C4, D4, E4]         - Sequential notes"
  , "  par [melody1, melody2]   - Parallel composition"
  , ""
  , "Available Notes: C, D, E, F, G, A, B (with octave numbers)"
  , "Available Durations: whole, half, quarter, eighth, sixteenth"
  , "Available Chords: maj, min, dim, aug, maj7, min7, dom7"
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

-- | Simple expression parser (placeholder implementation)
parseExpression :: String -> Maybe Music
parseExpression input = case words input of
  ["note", pitchStr, durStr] -> do
    pitch <- mkPitch pitchStr
    dur <- parseDuration durStr
    return $ mkNote pitchStr dur
  ["rest", durStr] -> do
    dur <- parseDuration durStr
    return $ rest dur
  ["scale", rootStr, "major"] -> do
    root <- parsePitchClass rootStr
    let scale = scaleFromRoot root Major
        pitches = map (\pc -> Pitch pc (Octave 4)) (scaleNotes scale)
    return $ seqM $ map (\p -> note p quarter (Velocity 80) MF) pitches
  _ -> Nothing

-- | Parse duration from string
parseDuration :: String -> Maybe Duration
parseDuration "whole" = Just whole
parseDuration "half" = Just half
parseDuration "quarter" = Just quarter
parseDuration "eighth" = Just eighth
parseDuration "sixteenth" = Just sixteenth
parseDuration _ = Nothing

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
