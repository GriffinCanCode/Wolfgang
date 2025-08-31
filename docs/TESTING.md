# Wolfgang MIDI Testing System

## Overview

The Wolfgang MIDI testing system provides comprehensive testing capabilities for MIDI generation, allowing you to verify exactly what each MIDI file contains after compilation. The system includes:

- **MIDI File Reader**: Parse and analyze generated MIDI files
- **Comprehensive Test Suite**: Unit, integration, property-based, and golden file tests  
- **Assertion Helpers**: Easy verification of musical content
- **Golden File Testing**: Regression prevention
- **Property Testing**: Invariant verification

## Quick Start

### Running All Tests

```bash
# Run the complete test suite
./run-tests.sh

# Or use stack directly
stack test
```

### Running Specific Test Categories

```bash
# Unit tests only
stack test --test-arguments='--match="MIDI Compilation"'

# Property tests only  
stack test --test-arguments='--match="Property Tests"'

# Golden file tests only
stack test --test-arguments='--match="Golden"'

# Integration tests with examples
stack test --test-arguments='--match="Example File Tests"'
```

## Test System Components

### 1. MIDI Reader (`Wolfgang.MIDI.Reader`)

The MIDI reader parses compiled MIDI files back into structured data for analysis:

```haskell
import Wolfgang.MIDI.Reader

-- Read and analyze a MIDI file
result <- readMidiFile "output.mid"
case result of
  Left err -> putStrLn $ "Parse error: " ++ err
  Right analysis -> do
    print $ analysisNumTracks analysis
    print $ length $ analysisNotes analysis
```

**Key Types:**
- `MidiAnalysis`: Complete analysis of a MIDI file
- `TrackAnalysis`: Analysis of individual tracks  
- `EventAnalysis`: Analysis of musical events (note on/off pairs)

### 2. Test Helpers (`Wolfgang.TestHelpers`)

Utility functions for creating test data and making assertions:

```haskell
import Wolfgang.TestHelpers

-- Create test data
let note = createTestNote C Natural 4 Quarter 64
let chord = createTestChord [(C,Natural,4), (E,Natural,4), (G,Natural,4)] Quarter 64

-- Make assertions
analysis <- compileTempMidi someMusic
assertNoteExists "C4 quarter note" (MidiNote 60) (MidiTime 0) (MidiTime 480) (analysisNotes analysis)
assertChordAtTime "C major chord" (MidiTime 0) [MidiNote 60, MidiNote 64, MidiNote 67] (analysisNotes analysis)
```

### 3. Assertion Functions

The system provides specialized assertions for common testing patterns:

- `assertNoteExists`: Verify specific notes exist
- `assertChordAtTime`: Verify chord notes at specific times
- `assertSequentialTiming`: Verify notes play in sequence
- `assertParallelTiming`: Verify notes play simultaneously
- `assertNoteRange`: Verify notes within MIDI range
- `assertDurationRange`: Verify note durations within range

### 4. Golden File Testing

Golden files capture expected output for regression testing:

```bash
# Update golden files after changes
stack exec wolfgang-test-helper -- update-golden

# Create new golden file
stack exec wolfgang-test-helper -- create-golden examples/new_file.amadeus test/golden/new_file.golden
```

## Writing Tests

### Basic Unit Test

```haskell
describe "Note Compilation" $ do
  it "compiles C4 quarter note correctly" $ do
    let note = Tone $ Note (Pitch C Natural 4) Quarter (Velocity 64) []
    analysis <- compileAndAnalyze note
    
    length (analysisNotes analysis) `shouldBe` 1
    let noteEvent = head (analysisNotes analysis)
    eventNote noteEvent `shouldBe` MidiNote 60  -- C4 = MIDI note 60
    eventDuration noteEvent `shouldBe` MidiTime 480  -- Quarter note = 480 ticks
```

### Property-Based Test

```haskell
it "every note has positive duration" $
  property $ forAll genValidNote $ \note -> monadicIO $ do
    analysis <- run $ compileAndAnalyze (Tone note)
    let notes = analysisNotes analysis
    assert $ all (\n -> let MidiTime d = eventDuration n in d > 0) notes
```

### Integration Test

```haskell
it "compiles simple scale example" $ do
  result <- parseAmadeusFile "examples/simple_scale.amadeus"
  case result of
    Left err -> expectationFailure $ "Parse failed: " ++ show err
    Right music -> do
      analysis <- compileAndAnalyze music
      analysisNumTracks analysis `shouldBe` 1
      length (analysisNotes analysis) `shouldSatisfy` (> 0)
```

## Testing Different Musical Elements

### Single Notes

```haskell
testSingleNote = do
  let note = Tone $ Note (Pitch C Natural 4) Quarter (Velocity 64) []
  analysis <- compileAndAnalyze note
  assertNoteExists "C4 quarter" (MidiNote 60) (MidiTime 0) (MidiTime 480) (analysisNotes analysis)
```

### Chords

```haskell
testChord = do
  let chord = Harmony $ Chord 
               [ Note (Pitch C Natural 4) Quarter (Velocity 64) []
               , Note (Pitch E Natural 4) Quarter (Velocity 64) []
               , Note (Pitch G Natural 4) Quarter (Velocity 64) []
               ] []
  analysis <- compileAndAnalyze chord
  assertChordAtTime "C major triad" (MidiTime 0) [MidiNote 60, MidiNote 64, MidiNote 67] (analysisNotes analysis)
```

### Sequences

```haskell
testSequence = do
  let seq = Seq 
             (Tone $ Note (Pitch C Natural 4) Quarter (Velocity 64) [])
             (Tone $ Note (Pitch D Natural 4) Quarter (Velocity 64) [])
  analysis <- compileAndAnalyze seq
  assertSequentialTiming "C-D sequence" [MidiTime 0, MidiTime 480] (analysisNotes analysis)
```

### Transformations

```haskell
testTranspose = do
  let original = Tone $ Note (Pitch C Natural 4) Quarter (Velocity 64) []
  let transposed = Transform (Transpose 2) original
  
  origAnalysis <- compileAndAnalyze original
  transpAnalysis <- compileAndAnalyze transposed
  
  let origNote = eventNote $ head $ analysisNotes origAnalysis
  let transpNote = eventNote $ head $ analysisNotes transpAnalysis
  
  let MidiNote origPitch = origNote
  let MidiNote transpPitch = transpNote
  transpPitch `shouldBe` origPitch + 2
```

## Debugging Failed Tests

### Pretty Printing Analysis

```haskell
analysis <- compileAndAnalyze someMusic
putStrLn $ prettyPrintAnalysis analysis
```

This outputs:
```
=== MIDI Analysis ===
Tracks: 1
Total Duration: MidiTime 960
Notes: 2

=== Notes ===
Note 60 (ch 0) start=0 dur=480 vel=64
Note 62 (ch 0) start=480 dur=480 vel=64
```

### Timing Analysis

```haskell
putStrLn $ prettyPrintTiming (analysisNotes analysis)
```

### Comparing Analyses

```haskell
let match = compareAnalyses 10 expectedAnalysis actualAnalysis  -- 10 tick tolerance
unless match $ putStrLn "Analyses don't match!"
```

## Test Categories and Their Purpose

1. **Unit Tests** (`Wolfgang.MIDI.ReaderSpec`, etc.)
   - Test individual components in isolation
   - Verify core compilation logic
   - Fast execution for quick feedback

2. **Integration Tests** (`Wolfgang.Examples.SimpleTests`)
   - Test complete pipeline from .amadeus to MIDI
   - Use real example files
   - Verify end-to-end functionality

3. **Property Tests** (`Wolfgang.PropertyTests`)
   - Test invariants and edge cases
   - Use random data generation
   - Catch unexpected behaviors

4. **Golden File Tests** (`Wolfgang.MidiTestSuite`)
   - Prevent regressions
   - Capture expected output
   - Detect unintended changes

## Continuous Testing

The test system is designed for continuous integration:

```bash
# In CI environment
./run-tests.sh

# Generate coverage report
stack test --coverage

# Performance benchmarks
stack bench
```

## Extending the Test System

### Adding New Test Categories

1. Create a new `*Spec.hs` file in the `test/` directory
2. Follow the existing pattern with `describe` and `it` blocks
3. Import necessary modules and helpers
4. Tests will be automatically discovered by `hspec-discover`

### Adding New Assertions

Add new assertion functions to `Wolfgang.TestHelpers`:

```haskell
assertTempoMatches :: String -> Word32 -> MidiAnalysis -> Assertion
assertTempoMatches msg expected analysis = do
  case extractTempo (trackEvents $ head $ analysisTrackAnalyses analysis) of
    Just tempo -> assertEqual msg expected tempo
    Nothing -> assertFailure $ msg ++ ": No tempo found"
```

### Creating Golden Files

```haskell
-- Create golden file for new test case
createGoldenTest "examples/new_example.amadeus" "test/golden/new_example.golden"
```

## Troubleshooting

### Common Issues

1. **Parse Errors**: Check that MIDI file is valid
2. **Timing Mismatches**: Use tolerance in comparisons
3. **Missing Notes**: Verify compilation options
4. **Golden File Mismatches**: Update golden files after intended changes

### Debug Mode

Enable verbose output:
```bash
stack test --test-arguments='--verbose'
```

This comprehensive testing system ensures that your MIDI generation is working correctly and provides confidence when making changes to the Wolfgang codebase.
