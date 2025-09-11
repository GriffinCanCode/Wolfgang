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
import Wolfgang.Parser.Amadeus
import Wolfgang.Theory.Chords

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

  describe "Bass Notes and Slash Chords" $ do
    it "parses simple slash chord notation" $ do
      case parseSlashChord "Cmaj/E" of
        Just (chord, bass) -> do
          chord `shouldBe` "Cmaj"
          bass `shouldBe` e
        Nothing -> expectationFailure "Failed to parse slash chord"

    it "parses complex slash chord notation" $ do
      case parseSlashChord "Fmaj7/A" of
        Just (chord, bass) -> do
          chord `shouldBe` "Fmaj7"  
          bass `shouldBe` a
        Nothing -> expectationFailure "Failed to parse complex slash chord"

    it "returns Nothing for non-slash chords" $ do
      parseSlashChord "Cmaj" `shouldBe` Nothing

    it "parses chord structure with bass note" $ do
      case parseChordStructure "Cmaj/E" of
        Just (root, quality, extensions, bassNote) -> do
          root `shouldBe` c
          quality `shouldBe` MajorChord
          extensions `shouldBe` []
          bassNote `shouldBe` Just e
        Nothing -> expectationFailure "Failed to parse chord structure with bass"

    it "parses chord structure without bass note" $ do
      case parseChordStructure "Cmaj" of
        Just (root, quality, extensions, bassNote) -> do
          root `shouldBe` c
          quality `shouldBe` MajorChord
          extensions `shouldBe` []
          bassNote `shouldBe` Nothing
        Nothing -> expectationFailure "Failed to parse chord structure without bass"

    it "builds chord with bass note correctly" $ do
      let chordType = ChordType c MajorChord RootPosition [] (Just e)
      let chord = buildChord chordType (Octave 4) quarter (Velocity 80) MF
      let notes = chordNotes chord
      length notes `shouldBe` 4  -- 3 chord tones + 1 bass note
      -- Bass note should be in lower octave
      let bassNote = head notes
      let Pitch bassPc (Octave bassOct) = notePitch bassNote
      bassPc `shouldBe` e
      bassOct `shouldBe` 3  -- One octave lower

    it "compiles slash chord to MIDI correctly" $ do
      let result = parseAmadeusString "Cmaj/E quarter"
      case result of
        Left err -> expectationFailure $ "Failed to parse slash chord: " ++ show err
        Right music -> do
          let midiFile = compileToMidiFile defaultCompileOptions music
          let midiBytes = convertToMidiBytes midiFile
          case parseMidiBytes midiBytes of
            Left err -> expectationFailure $ "Failed to compile slash chord to MIDI: " ++ err
            Right analysis -> do
              let notes = analysisNotes analysis
              length notes `shouldBe` 4  -- Should have 4 notes (bass + chord tones)
              -- Check that we have the expected MIDI notes
              let midiNotes = map eventNote notes
              -- E3 (bass) = 52, C4 = 60, E4 = 64, G4 = 67
              midiNotes `shouldContain` [MIDI.MidiNote 52]  -- E in bass
              midiNotes `shouldContain` [MIDI.MidiNote 60]  -- C
              midiNotes `shouldContain` [MIDI.MidiNote 64]  -- E
              midiNotes `shouldContain` [MIDI.MidiNote 67]  -- G

    it "handles multiple slash chords in sequence" $ do
      let result = parseAmadeusString "seq [Cmaj/E quarter, Fmaj/A quarter, Gmaj/B quarter]"
      case result of
        Left err -> expectationFailure $ "Failed to parse chord sequence: " ++ show err  
        Right music -> do
          let midiFile = compileToMidiFile defaultCompileOptions music
          let midiBytes = convertToMidiBytes midiFile
          case parseMidiBytes midiBytes of
            Left err -> expectationFailure $ "Failed to compile chord sequence: " ++ err
            Right analysis -> do
              let notes = analysisNotes analysis
              length notes `shouldBe` 12  -- 3 chords * 4 notes each

    it "handles slash chords with seventh extensions" $ do
      let result = parseAmadeusString "Cmaj7/E quarter"
      case result of
        Left err -> expectationFailure $ "Failed to parse seventh slash chord: " ++ show err
        Right music -> do
          let midiFile = compileToMidiFile defaultCompileOptions music
          let midiBytes = convertToMidiBytes midiFile
          case parseMidiBytes midiBytes of
            Left err -> expectationFailure $ "Failed to compile seventh slash chord: " ++ err
            Right analysis -> do
              let notes = analysisNotes analysis
              length notes `shouldBe` 5  -- Bass + 4 chord tones (root, 3rd, 5th, 7th)

    it "preserves bass note with chord inversions" $ do
      let chordType = ChordType c MajorChord FirstInversion [] (Just e)
      let chord = buildChord chordType (Octave 4) quarter (Velocity 80) MF
      let notes = chordNotes chord
      -- Even with inversion, bass note should still be present and in lower octave
      let bassNote = head notes
      let Pitch bassPc (Octave bassOct) = notePitch bassNote
      bassPc `shouldBe` e
      bassOct `shouldBe` 3
