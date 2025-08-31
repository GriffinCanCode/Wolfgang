{-|
Module      : Main
Description : Main executable for Wolfgang music DSL
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com

Main executable demonstrating Wolfgang's capabilities.
-}

module Main where

import Wolfgang.Core.Types
import Wolfgang.Core.Music
import Wolfgang.Core.Pitch
import Wolfgang.Core.Duration
import Wolfgang.Combinators.Sequential
import Wolfgang.Combinators.Parallel
import Wolfgang.Combinators.Transform
import Wolfgang.Theory.Scales
import Wolfgang.Theory.Chords
import Wolfgang.MIDI.Compile
import Wolfgang.MIDI.Output
import Wolfgang.Parser.Amadeus
import System.Environment (getArgs)
import System.FilePath (takeExtension, replaceExtension)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> runExample
    ["--example", name] -> runNamedExample name
    ["--repl"] -> startRepl
    ["compose", filename] -> composeFile filename
    [filename] -> compileFile filename
    _ -> putStrLn usage

usage :: String
usage = unlines
  [ "Wolfgang - A Music Composition DSL"
  , ""
  , "Usage:"
  , "  wolfgang                    -- Run default example"
  , "  wolfgang --example NAME     -- Run named example"
  , "  wolfgang --repl             -- Start interactive REPL"
  , "  wolfgang compose FILE.amadeus -- Compile .amadeus file to MIDI"
  , "  wolfgang FILE               -- Legacy: Compile Wolfgang file to MIDI"
  , ""
  , "The 'compose' command transpiles .amadeus files into MIDI format"
  , "compatible with Logic Pro, Ableton Live, and other DAWs."
  ]

runExample :: IO ()
runExample = do
  putStrLn "Wolfgang Music DSL - Default Example"
  putStrLn "======================================"
  
  -- Create a simple melody
  let melody = createMelody
  putStrLn $ "Created melody with duration: " ++ show (musicDuration melody)
  
  -- Add harmony
  let harmonized = harmonizeExample melody
  putStrLn $ "Harmonized with duration: " ++ show (musicDuration harmonized)
  
  -- Generate MIDI
  putStrLn "Generating MIDI file: example.mid"
  writeMidiFile "example.mid" harmonized
  putStrLn "Done! Play example.mid with your favorite MIDI player."

createMelody :: Music
createMelody = seqM
  [ mkNote "C4" quarter
  , mkNote "D4" quarter  
  , mkNote "E4" quarter
  , mkNote "F4" quarter
  , mkNote "G4" half
  , mkNote "F4" quarter
  , mkNote "E4" quarter
  , mkNote "D4" quarter
  , mkNote "C4" half
  ]

harmonizeExample :: Music -> Music
harmonizeExample melody = 
  let bass = transposeBy (-12) melody  -- Bass line an octave lower
      harmony = melody ||| bass
  in harmony

runNamedExample :: String -> IO ()
runNamedExample name = case name of
  "scale" -> demonstrateScales
  "chords" -> demonstrateChords
  "canon" -> demonstrateCanon
  "variations" -> demonstrateVariations
  _ -> putStrLn $ "Unknown example: " ++ name

demonstrateScales :: IO ()
demonstrateScales = do
  putStrLn "Wolfgang - Scale Examples"
  putStrLn "========================"
  
  let cMajorScale = scaleFromRoot c Major
  putStrLn $ "C Major scale: " ++ show (scaleNotes cMajorScale)
  
  let scaleMusic = seqM $ map (\pc -> mkNote (showPitchClass pc ++ "4") quarter) (scaleNotes cMajorScale)
  writeMidiFile "scale.mid" scaleMusic
  putStrLn "Generated scale.mid"

demonstrateChords :: IO ()  
demonstrateChords = do
  putStrLn "Wolfgang - Chord Examples"
  putStrLn "========================="
  
  let cMajorChord = major c (Octave 4) whole (Velocity 80) MF
  writeMidiFile "chords.mid" (Harmony cMajorChord)
  putStrLn "Generated chords.mid"

demonstrateCanon :: IO ()
demonstrateCanon = do
  putStrLn "Wolfgang - Canon Example"  
  putStrLn "========================"
  
  let theme = createMelody
      canonMusic = canon quarter theme
  writeMidiFile "canon.mid" canonMusic
  putStrLn "Generated canon.mid"

demonstrateVariations :: IO ()
demonstrateVariations = do
  putStrLn "Wolfgang - Variations Example"
  putStrLn "============================="
  
  let theme = createMelody
      vars = variations theme
      allVariations = seqM $ take 4 vars  -- First 4 variations
  writeMidiFile "variations.mid" allVariations
  putStrLn "Generated variations.mid"

startRepl :: IO ()
startRepl = do
  putStrLn "Wolfgang Interactive REPL"
  putStrLn "========================="
  putStrLn "Type musical expressions and press Enter."
  putStrLn "Type :quit to exit."
  replLoop

replLoop :: IO ()
replLoop = do
  putStr "wolfgang> "
  input <- getLine
  case input of
    ":quit" -> putStrLn "Goodbye!"
    ":help" -> do
      putStrLn "Available commands:"
      putStrLn "  :quit - Exit REPL"
      putStrLn "  :help - Show this help"
      putStrLn "  play EXPR - Play musical expression"
      replLoop
    _ -> do
      putStrLn $ "You entered: " ++ input
      putStrLn "Expression evaluation not yet implemented."
      replLoop

compileFile :: FilePath -> IO ()
compileFile filename = do
  putStrLn $ "Compiling Wolfgang file: " ++ filename
  putStrLn "File compilation not yet implemented."

-- | Compose a .amadeus file into MIDI
composeFile :: FilePath -> IO ()
composeFile filename = do
  let ext = takeExtension filename
  if ext /= ".amadeus"
    then putStrLn "Error: File must have .amadeus extension"
    else do
      putStrLn $ "🎼 Composing " ++ filename ++ "..."
      let midiFile = replaceExtension filename ".mid"
      
      result <- compileAmadeusFile filename midiFile
      case result of
        Left err -> do
          putStrLn $ "❌ Composition failed: " ++ show err
        Right () -> do
          putStrLn $ "✅ Successfully composed to " ++ midiFile
          putStrLn "   Ready to import into Logic Pro, Ableton Live, or any DAW!"

-- Helper function to show pitch class
showPitchClass :: PitchClass -> String
showPitchClass (PitchClass 0) = "C"
showPitchClass (PitchClass 1) = "C#"
showPitchClass (PitchClass 2) = "D"
showPitchClass (PitchClass 3) = "D#"
showPitchClass (PitchClass 4) = "E"
showPitchClass (PitchClass 5) = "F"
showPitchClass (PitchClass 6) = "F#"
showPitchClass (PitchClass 7) = "G"
showPitchClass (PitchClass 8) = "G#"
showPitchClass (PitchClass 9) = "A"
showPitchClass (PitchClass 10) = "A#"
showPitchClass (PitchClass 11) = "B"
showPitchClass _ = "?"
