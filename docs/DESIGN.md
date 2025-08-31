# Wolfgang - Design Document

## Table of Contents
1. [Overview](#overview)
2. [Mathematical Foundations](#mathematical-foundations)
3. [DSL Design Goals](#dsl-design-goals)
4. [Core Abstractions](#core-abstractions)
5. [Type System Design](#type-system-design)
6. [Combinators and Composition](#combinators-and-composition)
7. [MIDI Integration](#midi-integration)
8. [Example Usage](#example-usage)
9. [Implementation Plan](#implementation-plan)

## Overview

Wolfgang is a domain-specific language for composing music in Haskell, designed to showcase the language's composability and functional programming paradigms. The DSL will enable users to create complex musical compositions through simple, combinable functions while maintaining type safety and mathematical rigor.

### Key Features
- **Compositional**: Functions combine naturally to build complex musical phrases
- **Type-safe**: Leverages Haskell's type system to prevent musical errors
- **Expressive**: Natural syntax that reflects musical thinking
- **Extensible**: Modular design allows for easy extension
- **Output-flexible**: Supports MIDI generation and potentially other formats

## Mathematical Foundations

### 1. Music Theory Foundations

#### Pitch and Frequency
- **Mathematical Relationship**: `f(n) = 440 * 2^((n-69)/12)`
- Where `n` is the MIDI note number, `f(n)` is frequency in Hz
- This represents equal temperament tuning

#### Intervals and Scales
- **Chromatic Scale**: 12 semitones per octave
- **Interval Classes**: Modular arithmetic mod 12
- **Scale Degrees**: Mathematical transformations based on interval patterns

#### Time and Duration
- **Temporal Structure**: Rational numbers for precise timing
- **Rhythm**: Based on subdivision of time units
- **Meter**: Mathematical patterns of strong/weak beats

### 2. Algebraic Structures

#### Monoids
Musical structures often form monoids:
```haskell
-- Sequential composition
instance Monoid Music where
  mempty = Rest 0  -- Empty music (silence)
  mappend = Seq    -- Sequential combination
```

#### Functors and Applicatives
For transformations and parallel application:
```haskell
-- Transform all notes in a piece
fmap (+12) music  -- Transpose up an octave

-- Parallel application
(<*>) :: Music (a -> b) -> Music a -> Music b
```

### 3. Category Theory Applications

#### Composition Laws
- **Associativity**: `(a ⊕ b) ⊕ c = a ⊕ (b ⊕ c)`
- **Identity**: `mempty ⊕ a = a ⊕ mempty = a`

#### Transformational Theory
- **Transposition**: `T_n(x) = x + n (mod 12)`
- **Inversion**: `I_n(x) = n - x (mod 12)`
- **Retrograde**: Time reversal operation

### 4. Temporal Logic

#### Duration Arithmetic
- Based on rational numbers for exact representation
- Common denominators for rhythmic alignment
- Beat subdivision as power-of-2 fractions

#### Synchronization
- Parallel composition requires temporal alignment
- Offset calculations for polyrhythmic structures

## DSL Design Goals

### Primary Goals
1. **Composability**: Small functions combine to create complex structures
2. **Type Safety**: Prevent common musical errors at compile time
3. **Expressiveness**: Natural syntax that mirrors musical thinking
4. **Performance**: Efficient representation and evaluation
5. **Extensibility**: Easy to add new musical concepts

### Design Principles
1. **Functional First**: Prefer pure functions and immutable data
2. **Combinatorial**: Emphasize function composition
3. **Declarative**: Describe what music should be, not how to create it
4. **Modular**: Separate concerns into focused modules
5. **Type-Driven**: Use types to encode musical constraints

## Core Abstractions

### 1. Pitch System
```haskell
-- Pitch class (0-11, C=0)
newtype PitchClass = PitchClass Int

-- Octave number (Middle C is octave 4)
newtype Octave = Octave Int

-- Absolute pitch
data Pitch = Pitch PitchClass Octave

-- MIDI note number (0-127)
newtype MidiNote = MidiNote Int
```

### 2. Duration System
```haskell
-- Duration in beats (rational for exact representation)
newtype Duration = Duration Rational

-- Common durations
whole, half, quarter, eighth, sixteenth :: Duration
whole = Duration 4
half = Duration 2
quarter = Duration 1
eighth = Duration (1/2)
sixteenth = Duration (1/4)
```

### 3. Musical Elements
```haskell
-- Basic musical element
data Note = Note
  { notePitch    :: Pitch
  , noteDuration :: Duration
  , noteVelocity :: Velocity  -- Dynamic level (0-127)
  }

-- Rest (silence)
data Rest = Rest Duration

-- Chord (simultaneous notes)
data Chord = Chord [Note] Duration

-- Musical phrase
data Music 
  = Note Note
  | Rest Rest
  | Chord Chord
  | Seq Music Music      -- Sequential composition
  | Par Music Music      -- Parallel composition
  | Transform Transform Music
```

### 4. Transformations
```haskell
data Transform
  = Transpose Int           -- Semitone transposition
  | Invert Pitch           -- Inversion around pitch
  | Retrograde             -- Time reversal
  | Augment Rational       -- Rhythmic augmentation
  | Diminish Rational      -- Rhythmic diminution
  | Crescendo              -- Dynamic increase
  | Diminuendo             -- Dynamic decrease
```

## Type System Design

### 1. Phantom Types for Musical Properties
```haskell
-- Phantom type for key signatures
data Key = CMajor | GMajor | DMajor | -- ... etc

-- Phantom type for time signatures  
data TimeSignature = FourFour | ThreeEight | SixEight | -- ... etc

-- Music with additional type-level information
data TypedMusic key timeSig = TypedMusic Music
```

### 2. Type Classes for Musical Operations
```haskell
class Transposable a where
  transpose :: Int -> a -> a

class Invertible a where
  invert :: Pitch -> a -> a

class HasDuration a where
  duration :: a -> Duration

class Playable a where
  toMidi :: a -> [MidiEvent]
```

### 3. Smart Constructors
```haskell
-- Safe pitch construction
mkPitch :: String -> Maybe Pitch
mkPitch "C4" = Just (Pitch (PitchClass 0) (Octave 4))
mkPitch "F#5" = Just (Pitch (PitchClass 6) (Octave 5))
-- ... etc

-- Safe chord construction
mkChord :: [String] -> Duration -> Maybe Chord
```

## Combinators and Composition

### 1. Sequential Composition
```haskell
-- Infix operator for sequence
(+++) :: Music -> Music -> Music
(+++) = Seq

-- Multiple sequences
seqM :: [Music] -> Music
seqM = foldr (+++) (Rest (Duration 0))
```

### 2. Parallel Composition
```haskell
-- Infix operator for parallel
(|||) :: Music -> Music -> Music
(|||) = Par

-- Multiple parallel
parM :: [Music] -> Music
parM = foldr (|||) (Rest (Duration 0))
```

### 3. Repetition and Patterns
```haskell
-- Repeat n times
times :: Int -> Music -> Music
times n m = seqM (replicate n m)

-- Cycle pattern
cycle :: [Music] -> Music
cycle patterns = seqM (Prelude.cycle patterns)

-- Canon (delayed repetition)
canon :: Duration -> Music -> Music
canon delay m = m ||| (Rest delay +++ m)
```

### 4. Transformational Combinators
```haskell
-- Transform and compose
(~>) :: Transform -> Music -> Music
(~>) = Transform

-- Chain transformations
chain :: [Transform] -> Music -> Music
chain ts m = foldr Transform m ts

-- Conditional transformation
when :: Bool -> Transform -> Music -> Music
when True t m = Transform t m
when False _ m = m
```

## MIDI Integration

### 1. MIDI Event Generation
```haskell
data MidiEvent = MidiEvent
  { midiTime     :: Rational      -- Time in beats
  , midiChannel  :: Channel       -- MIDI channel (0-15)
  , midiMessage  :: MidiMessage   -- Note on/off, CC, etc.
  }

data MidiMessage
  = NoteOn MidiNote Velocity
  | NoteOff MidiNote Velocity
  | ControlChange Controller Value
  | ProgramChange Program
```

### 2. Compilation to MIDI
```haskell
-- Convert Music to MIDI events
compile :: Music -> [MidiEvent]

-- Write MIDI file
writeMidi :: FilePath -> Music -> IO ()

-- Play through MIDI device
playMidi :: DeviceID -> Music -> IO ()
```

### 3. Timing and Quantization
```haskell
-- Convert rational time to MIDI ticks
beatsToTicks :: Rational -> Rational -> Int
beatsToTicks bpm beat = round (beat * 480 * 4 / bpm)

-- Quantize durations to grid
quantize :: Duration -> Duration -> Duration
```

## Example Usage

### 1. Simple Melody
```haskell
-- Twinkle, Twinkle, Little Star
twinkle :: Music
twinkle = seqM
  [ c4 quarter, c4 quarter, g4 quarter, g4 quarter
  , a4 quarter, a4 quarter, g4 half
  , f4 quarter, f4 quarter, e4 quarter, e4 quarter
  , d4 quarter, d4 quarter, c4 half
  ]
  where
    c4 = mkNote "C4"
    g4 = mkNote "G4"
    -- ... etc
```

### 2. Harmonic Progression
```haskell
-- I-vi-IV-V progression in C major
progression :: Music
progression = seqM
  [ mkChord ["C4", "E4", "G4"] whole    -- I
  , mkChord ["A3", "C4", "E4"] whole    -- vi
  , mkChord ["F3", "A3", "C4"] whole    -- IV
  , mkChord ["G3", "B3", "D4"] whole    -- V
  ]
```

### 3. Compositional Techniques
```haskell
-- Canon at the fifth
cannonFifth :: Music -> Music
cannonFifth melody = melody ||| (rest quarter +++ transpose 7 melody)

-- Sequence (repetition at different pitch levels)
sequence :: [Int] -> Music -> Music
sequence intervals theme = 
  seqM $ map (\i -> transpose i theme) intervals

-- Inversion and retrograde
variations :: Music -> Music
variations theme = seqM
  [ theme
  , invert (mkPitch "C4") theme
  , retrograde theme
  , retrograde (invert (mkPitch "C4") theme)
  ]
```

## Implementation Plan

### Phase 1: Core Types and Basic Operations
1. Define basic types (Pitch, Duration, Note, etc.)
2. Implement sequential and parallel composition
3. Basic MIDI output functionality
4. Simple example compositions

### Phase 2: Advanced Features
1. Transformation system
2. Type classes and smart constructors
3. Pattern matching and analysis
4. Extended MIDI features

### Phase 3: High-Level Constructs
1. Scale and chord libraries
2. Rhythmic patterns
3. Compositional algorithms
4. Interactive features

### Phase 4: Optimization and Polish
1. Performance optimization
2. Error handling and validation
3. Documentation and examples
4. Testing suite

## Dependencies and Libraries

### Core Dependencies
- `base`: Standard Haskell library
- `containers`: For efficient data structures
- `mtl`: For monad transformers

### MIDI Dependencies
- `MIDI`: Pure Haskell MIDI library
- `jack`: For real-time audio/MIDI
- `portmidi`: Platform-independent MIDI I/O

### Optional Dependencies
- `QuickCheck`: Property-based testing
- `criterion`: Performance benchmarking
- `haddock`: Documentation generation

## Conclusion

This design provides a solid foundation for a compositional music DSL in Haskell. The emphasis on mathematical foundations, type safety, and functional composition will create a powerful and expressive tool for musical creation while showcasing Haskell's strengths in domain-specific language design.
