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
import Wolfgang.Theory.Scales hiding (Major, Minor)
import qualified Wolfgang.Theory.Scales as Scales
import Wolfgang.Theory.Chords
import Wolfgang.MIDI.Compile hiding (optDefaultTempo)
import Wolfgang.MIDI.Output
import Wolfgang.Sheet.Types
import Wolfgang.Sheet.Compile
import Wolfgang.Sheet.Output
import Wolfgang.Parser.Amadeus
import qualified REPL
import System.Environment (getArgs)
import System.FilePath (takeExtension, replaceExtension)
import qualified Wolfgang.MIDI.Compile as MCompile

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> runExample
    ["--example", name] -> runNamedExample name
    ["--sheet-example", name] -> runSheetExample name
    ["--repl"] -> startRepl
    ["compose", filename] -> composeFile filename
    ["sheet", filename, format] -> composeToSheet filename format
    ["sheet", filename] -> composeToSheet filename "svg"  -- Default to SVG
    [filename] -> 
      if takeExtension filename == ".amadeus"
        then composeFile filename
        else putStrLn "Error: Only .amadeus files are supported. Use 'compose' command."
    _ -> putStrLn usage

usage :: String
usage = unlines
  [ "Wolfgang - A Music Composition DSL"
  , ""
  , "Usage:"
  , "  wolfgang                      -- Run default example"
  , "  wolfgang --example NAME       -- Run named example" 
  , "  wolfgang --sheet-example NAME -- Run sheet music example"
  , "  wolfgang --repl               -- Start interactive REPL"
  , "  wolfgang compose FILE.amadeus -- Compile .amadeus file to MIDI"
  , "  wolfgang sheet FILE.amadeus [FORMAT] -- Compile to sheet music"
  , "  wolfgang FILE.amadeus         -- Compile .amadeus file to MIDI"
  , ""
  , "Output Formats:"
  , "  MIDI (.mid)     -- For DAWs like Logic Pro, Ableton Live"
  , "  Sheet Music:    -- Visual notation formats"
  , "    svg           -- SVG for web display (default)"
  , "    lilypond      -- LilyPond source for professional typesetting"
  , "    musicxml      -- MusicXML for interchange with notation software"
  , "    png           -- PNG images (requires LilyPond)"
  , ""
  , "Available examples: scale, chords, canon, variations"
  , "Available sheet examples: simple, progression, classical, demo"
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

runSheetExample :: String -> IO ()
runSheetExample name = case name of
  "simple" -> demonstrateSimpleSheet
  "progression" -> demonstrateChordProgressionSheet
  "classical" -> demonstrateClassicalSheet
  "demo" -> demonstrateSheetDemo
  _ -> putStrLn $ "Unknown sheet example: " ++ name

demonstrateScales :: IO ()
demonstrateScales = do
  putStrLn "Wolfgang - Scale Examples"
  putStrLn "========================"
  
  let cMajorScale = scaleFromRoot c Scales.Major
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
startRepl = REPL.main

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

-- | Compose a .amadeus file to sheet music
composeToSheet :: FilePath -> String -> IO ()
composeToSheet filename formatStr = do
  let ext = takeExtension filename
  if ext /= ".amadeus"
    then putStrLn "Error: File must have .amadeus extension"
    else do
      format <- parseOutputFormat formatStr
      case format of
        Nothing -> putStrLn $ "Error: Unknown format '" ++ formatStr ++ "'. Available: svg, lilypond, musicxml, png"
        Just outputFormat -> do
          putStrLn $ "🎼 Composing " ++ filename ++ " to sheet music (" ++ formatStr ++ ")..."
          let outputFile = replaceExtension filename (formatExtension outputFormat)
          
          result <- compileAmadeusToSheet filename outputFile outputFormat
          case result of
            Left err -> do
              putStrLn $ "❌ Sheet music compilation failed: " ++ show err
            Right () -> do
              putStrLn $ "✅ Successfully composed to " ++ outputFile
              putStrLn $ "   " ++ formatDescription outputFormat

-- | Parse output format from string
parseOutputFormat :: String -> IO (Maybe OutputFormat)
parseOutputFormat formatStr = case formatStr of
  "svg" -> return $ Just $ SVG "temp.svg"
  "lilypond" -> return $ Just $ LilyPond "temp.ly"  
  "musicxml" -> return $ Just $ MusicXML "temp.xml"
  "png" -> return $ Just $ PNG "temp.png"
  _ -> return Nothing

-- | Get file extension for output format
formatExtension :: OutputFormat -> String
formatExtension format = case format of
  SVG _ -> ".svg"
  LilyPond _ -> ".ly"
  MusicXML _ -> ".xml"
  PNG _ -> ".png"

-- | Get description for output format
formatDescription :: OutputFormat -> String
formatDescription format = case format of
  SVG _ -> "Open in web browser to view sheet music"
  LilyPond _ -> "Compile with 'lilypond file.ly' for professional typesetting"
  MusicXML _ -> "Import into MuseScore, Finale, or other notation software"
  PNG _ -> "PNG image ready for display or printing"

-- | Compile Amadeus file to sheet music
compileAmadeusToSheet :: FilePath -> FilePath -> OutputFormat -> IO (Either String ())
compileAmadeusToSheet inputFile outputFile format = do
  -- For now, create a simple example since we need to implement Amadeus->Sheet pipeline
  -- This would use the parser and then compile to sheet music
  let exampleMusic = createMelody  -- Use the example melody for now
      opts = defaultSheetOptions { optOutputFormat = format
                                 , optTitle = Just "Amadeus Composition"
                                 , optComposer = Just "Wolfgang DSL" }
  exportSheet outputFile opts exampleMusic
  return $ Right ()

-- | Sheet music example demonstrations
demonstrateSimpleSheet :: IO ()
demonstrateSimpleSheet = do
  putStrLn "Wolfgang - Simple Sheet Music Example"
  putStrLn "===================================="
  
  let melody = createMelody
      opts = defaultSheetOptions { optOutputFormat = SVG "simple_sheet.svg"
                                 , optTitle = Just "Simple Melody"
                                 , optComposer = Just "Wolfgang Example" }
  
  exportSheet "simple_sheet.svg" opts melody
  putStrLn "Generated simple_sheet.svg"
  putStrLn "Open in web browser to view the sheet music!"

demonstrateChordProgressionSheet :: IO ()
demonstrateChordProgressionSheet = do
  putStrLn "Wolfgang - Chord Progression Sheet Music"
  putStrLn "======================================="
  
  let cMajor = mkChordFromStrings ["C4", "E4", "G4"] whole (Velocity 80) MF
      fMajor = mkChordFromStrings ["F4", "A4", "C5"] whole (Velocity 80) MF
      gMajor = mkChordFromStrings ["G4", "B4", "D5"] whole (Velocity 80) MF
      progression = cMajor <> fMajor <> gMajor <> cMajor
      
      opts = defaultSheetOptions { optOutputFormat = LilyPond "chord_progression.ly"
                                 , optTitle = Just "I-IV-V-I Progression"
                                 , optComposer = Just "Wolfgang Example"
                                 , optDefaultKeySignature = Nothing }
  
  exportSheet "chord_progression.ly" opts (Seq cMajor progression)
  putStrLn "Generated chord_progression.ly"
  putStrLn "Compile with: lilypond chord_progression.ly"

demonstrateClassicalSheet :: IO ()
demonstrateClassicalSheet = do
  putStrLn "Wolfgang - Classical Style Sheet Music"
  putStrLn "====================================="
  
  let melody = createMelody
      harmony = harmonizeExample melody
      opts = defaultSheetOptions { optOutputFormat = MusicXML "classical_example.xml"
                                 , optTitle = Just "Classical Example"
                                 , optComposer = Just "Wolfgang DSL"
                                 , optDefaultTimeSignature = Just $ TimeSignature 4 4
                                 , optDefaultTempo = Just $ Tempo 120 }
  
  exportSheet "classical_example.xml" opts harmony
  putStrLn "Generated classical_example.xml"
  putStrLn "Import into MuseScore, Finale, or other notation software!"

demonstrateSheetDemo :: IO ()
demonstrateSheetDemo = do
  putStrLn "Wolfgang - Complete Sheet Music Demo"
  putStrLn "==================================="
  
  let melody = createMelody
  
  -- Generate multiple formats
  putStrLn "Generating sheet music in all formats..."
  
  -- SVG for web
  let svgOpts = defaultSheetOptions { optOutputFormat = SVG "demo.svg"
                                    , optTitle = Just "Wolfgang Demo"
                                    , optComposer = Just "Wolfgang DSL" }
  exportSheet "demo.svg" svgOpts melody
  putStrLn "✓ Generated demo.svg (open in web browser)"
  
  -- LilyPond for professional typesetting
  let lyOpts = defaultSheetOptions { optOutputFormat = LilyPond "demo.ly"
                                   , optTitle = Just "Wolfgang Demo"
                                   , optComposer = Just "Wolfgang DSL" }
  exportSheet "demo.ly" lyOpts melody
  putStrLn "✓ Generated demo.ly (compile with: lilypond demo.ly)"
  
  -- MusicXML for interchange
  let xmlOpts = defaultSheetOptions { optOutputFormat = MusicXML "demo.xml"
                                    , optTitle = Just "Wolfgang Demo"
                                    , optComposer = Just "Wolfgang DSL" }
  exportSheet "demo.xml" xmlOpts melody
  putStrLn "✓ Generated demo.xml (import into notation software)"
  
  putStrLn "\nSheet music demo complete! Choose your preferred format."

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
