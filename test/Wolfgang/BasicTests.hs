{-|
Module      : Wolfgang.BasicTests
Description : Basic working tests for Wolfgang MIDI system
Copyright   : (c) 2025 Wolfgang  
License     : MIT
Stability   : experimental

Simple tests that verify the MIDI system works correctly.
-}

module Wolfgang.BasicTests (spec) where

import Test.Hspec
import Wolfgang.MIDI.Reader
import Wolfgang.MIDI.Types (MidiTime(..), MidiChannel(..), MidiVelocity(..), MidiFile(..), MidiHeader(..), TicksPerQuarter(..))
import qualified Wolfgang.MIDI.Types as MIDI
import Wolfgang.MIDI.Output
import Wolfgang.MIDI.Compile
import Wolfgang.Core.Types
import Wolfgang.Core.Music
import Wolfgang.Core.Pitch
import Wolfgang.Core.Duration

spec :: Spec
spec = describe "Basic Wolfgang MIDI Tests" $ do
  
  describe "MIDI Compilation" $ do
    it "compiles a simple note to MIDI" $ do
      let testNote = Note c4 quarter (Velocity 64) MF  -- Using predefined pitch c4
      let music = Tone testNote
      let midiFile = compileToMidiFile defaultCompileOptions music
      let midiBytes = convertToMidiBytes midiFile
      
      case parseMidiBytes midiBytes of
        Left err -> expectationFailure $ "Failed to parse MIDI: " ++ err
        Right analysis -> do
          analysisNumTracks analysis `shouldBe` 1
          length (analysisNotes analysis) `shouldBe` 1

    it "compiles a chord to MIDI" $ do
      let cNote = Note c4 quarter (Velocity 64) MF
      let eNote = Note e4 quarter (Velocity 64) MF  
      let gNote = Note g4 quarter (Velocity 64) MF
      let chord = Chord [cNote, eNote, gNote] quarter
      let music = Harmony chord
      let midiFile = compileToMidiFile defaultCompileOptions music
      let midiBytes = convertToMidiBytes midiFile
      
      case parseMidiBytes midiBytes of
        Left err -> expectationFailure $ "Failed to parse chord MIDI: " ++ err
        Right analysis -> do
          length (analysisNotes analysis) `shouldBe` 3

  describe "Sequential composition" $ do
    it "compiles two notes in sequence" $ do
      let cNote = Tone $ Note c4 quarter (Velocity 64) MF
      let dNote = Tone $ Note d4 quarter (Velocity 64) MF
      let music = Seq cNote dNote
      let midiFile = compileToMidiFile defaultCompileOptions music
      let midiBytes = convertToMidiBytes midiFile
      
      case parseMidiBytes midiBytes of
        Left err -> expectationFailure $ "Failed to parse sequence MIDI: " ++ err
        Right analysis -> do
          let notes = analysisNotes analysis
          length notes `shouldBe` 2
          -- First note should start at time 0
          eventStartTime (head notes) `shouldBe` MidiTime 0
          -- Second note should start after first note ends (480 ticks = quarter note)
          eventStartTime (notes !! 1) `shouldBe` MidiTime 480

  describe "MIDI Analysis" $ do
    it "correctly analyzes note pitches" $ do
      let cNote = Tone $ Note c4 quarter (Velocity 64) MF
      let midiFile = compileToMidiFile defaultCompileOptions cNote
      let midiBytes = convertToMidiBytes midiFile
      
      case parseMidiBytes midiBytes of
        Left err -> expectationFailure $ "Failed to parse MIDI for analysis: " ++ err
        Right analysis -> do
          let notes = analysisNotes analysis
          length notes `shouldBe` 1
          -- C4 = MIDI note 60
          eventNote (head notes) `shouldBe` MIDI.MidiNote 60

    it "correctly analyzes note durations" $ do
      let halfNote = Tone $ Note c4 half (Velocity 64) MF
      let midiFile = compileToMidiFile defaultCompileOptions halfNote
      let midiBytes = convertToMidiBytes midiFile
      
      case parseMidiBytes midiBytes of
        Left err -> expectationFailure $ "Failed to parse MIDI for duration analysis: " ++ err
        Right analysis -> do
          let notes = analysisNotes analysis
          length notes `shouldBe` 1
          -- Half note = 2 * 480 = 960 ticks
          eventDuration (head notes) `shouldBe` MidiTime 960

    it "correctly analyzes note velocities" $ do
      let loudNote = Tone $ Note c4 quarter (Velocity 100) MF
      let midiFile = compileToMidiFile defaultCompileOptions loudNote
      let midiBytes = convertToMidiBytes midiFile
      
      case parseMidiBytes midiBytes of
        Left err -> expectationFailure $ "Failed to parse MIDI for velocity analysis: " ++ err
        Right analysis -> do
          let notes = analysisNotes analysis
          length notes `shouldBe` 1
          eventVelocity (head notes) `shouldBe` MIDI.MidiVelocity 100
