#!/usr/bin/env runghc
{-|
Example demonstrating sheet music output capabilities in Wolfgang.

This example shows how to create music and output it to various sheet music formats:
- SVG for web display
- LilyPond for professional typesetting  
- MusicXML for interchange with other programs

Usage:
  runghc examples/sheet_music_example.hs
-}

{-# LANGUAGE OverloadedStrings #-}

module Main where

import Wolfgang.Core.Types
import Wolfgang.Core.Music
import Wolfgang.Core.Pitch
import Wolfgang.Core.Duration
import Wolfgang.Sheet.Types
import Wolfgang.Sheet.Compile
import Wolfgang.Sheet.Output

-- | Simple melody for demonstration
simpleMelody :: Music
simpleMelody = 
  let c4 = mkNote "C4" quarterNote
      d4 = mkNote "D4" quarterNote  
      e4 = mkNote "E4" quarterNote
      f4 = mkNote "F4" quarterNote
      g4 = mkNote "G4" halfNote
  in c4 <> d4 <> e4 <> f4 <> g4

-- | Simple chord progression
simpleChords :: Music
simpleChords =
  let cMajor = mkChordFromStrings ["C4", "E4", "G4"] wholeNote (Velocity 80) MF
      fMajor = mkChordFromStrings ["F4", "A4", "C5"] wholeNote (Velocity 80) MF
      gMajor = mkChordFromStrings ["G4", "B4", "D5"] wholeNote (Velocity 80) MF
      cMajor2 = mkChordFromStrings ["C4", "E4", "G4"] wholeNote (Velocity 80) MF
  in cMajor <> fMajor <> gMajor <> cMajor2

-- | Scale example
cMajorScale :: Music
cMajorScale = 
  let notes = ["C4", "D4", "E4", "F4", "G4", "A4", "B4", "C5"]
      scaleNotes = map (`mkNote` eighthNote) notes
  in foldr (<>) empty scaleNotes

-- | Mixed example with melody and accompaniment  
twinkleTwinkle :: Music
twinkleTwinkle = 
  let melody = simpleMelody
      accompaniment = Transform (SetChannel (Channel 1)) simpleChords
  in Par melody accompaniment

main :: IO ()
main = do
  putStrLn "Wolfgang Sheet Music Output Examples"
  putStrLn "====================================="
  
  -- Create output directory
  putStrLn "\nCreating sheet music outputs..."
  
  -- Example 1: Simple melody to SVG
  let svgOpts = defaultSheetOptions (SVG "output/simple_melody.svg")
      svgOptsWithTitle = svgOpts { optTitle = Just "Simple Melody"
                                 , optComposer = Just "Wolfgang Example" }
  
  putStrLn "1. Generating SVG: output/simple_melody.svg"
  exportSheet "output/simple_melody.svg" svgOptsWithTitle simpleMelody
  
  -- Example 2: Chord progression to LilyPond
  let lilyOpts = defaultSheetOptions (LilyPond "output/chord_progression.ly")
      lilyOptsWithTitle = lilyOpts { optTitle = Just "Simple Chords"
                                   , optComposer = Just "Wolfgang Example" }
  
  putStrLn "2. Generating LilyPond: output/chord_progression.ly"  
  exportSheet "output/chord_progression.ly" lilyOptsWithTitle simpleChords
  
  -- Example 3: Scale to MusicXML
  let xmlOpts = defaultSheetOptions (MusicXML "output/c_major_scale.xml")
      xmlOptsWithTitle = xmlOpts { optTitle = Just "C Major Scale"
                                 , optComposer = Just "Wolfgang Example" }
  
  putStrLn "3. Generating MusicXML: output/c_major_scale.xml"
  exportSheet "output/c_major_scale.xml" xmlOptsWithTitle cMajorScale
  
  -- Example 4: Complex piece with multiple parts 
  let complexOpts = defaultSheetOptions (SVG "output/twinkle_twinkle.svg")
      complexOptsWithTitle = complexOpts { optTitle = Just "Twinkle Twinkle" 
                                         , optComposer = Just "Traditional"
                                         , optDefaultKeySignature = Just $ KeySignatureDisplay (PitchClass 0) Major [] }
  
  putStrLn "4. Generating complex piece: output/twinkle_twinkle.svg"
  exportSheet "output/twinkle_twinkle.svg" complexOptsWithTitle twinkleTwinkle
  
  putStrLn "\nSheet music files generated successfully!"
  putStrLn "\nTo view the results:"
  putStrLn "- Open SVG files in a web browser"
  putStrLn "- Compile LilyPond files: lilypond output/chord_progression.ly" 
  putStrLn "- Import MusicXML files into music notation software"
  
  putStrLn "\nExample of programmatic sheet music analysis:"
  
  -- Show some analysis capabilities
  let sheetMusic = compileToSheetMusic svgOptsWithTitle simpleMelody
      pageCount = length (sheetPages sheetMusic)
      systemCount = length $ concatMap pageStaffSystems (sheetPages sheetMusic)
      
  putStrLn $ "- Compiled sheet music has " ++ show pageCount ++ " page(s)"
  putStrLn $ "- Contains " ++ show systemCount ++ " staff system(s)"
  
  case sheetPages sheetMusic of
    (page:_) -> do
      let systems = pageStaffSystems page
          staves = concatMap systemStaves systems
          measureCount = length $ concatMap staffMeasures staves
      putStrLn $ "- First page has " ++ show measureCount ++ " measures"
    [] -> putStrLn "- No pages generated"
