### Wolfgang — A Haskell Music DSL

Wolfgang is a pragmatic, composable music DSL implemented in Haskell. It lets you describe music structurally (notes, chords, sequential/parallel composition, transformations) and compile it to standard MIDI files that load in DAWs like Logic and Ableton.

This repo contains:
- Core music types (`Pitch`, `Duration`, `Note`, `Chord`, `Music`) and operations
- Combinator libraries for sequential, parallel, and transformational composition
- An internal MIDI writer (format 0/1 depending on channels)
- A lightweight `.amadeus` file format and parser
- Examples and a basic CLI/REPL for demoing the system


### Quick start

- **Requirements**: GHC + Stack (recommended) or Cabal
- **Build**:
```bash
stack build
```
- **Run examples** (executable is named `wolfgang`):
```bash
# Default example
stack run wolfgang

# Named examples: scale | chords | canon | variations
stack run wolfgang -- --example scale

# Start REPL (basic):
stack run wolfgang -- --repl
```
- **Compile .amadeus to MIDI**:
```bash
stack run wolfgang -- compose examples/twinkle_star.amadeus
# produces examples/twinkle_star.mid
```


### CLI usage
The CLI wiring lives in `app/Main.hs`.
```
Wolfgang - A Music Composition DSL

Usage:
  wolfgang                    -- Run default example
  wolfgang --example NAME     -- Run named example
  wolfgang --repl             -- Start interactive REPL
  wolfgang compose FILE.amadeus -- Compile .amadeus file to MIDI
  wolfgang FILE.amadeus       -- Compile .amadeus file to MIDI
```
Note: When running via Stack, the executable is `wolfgang`, so use `stack run wolfgang -- ...`.


### The Music model (Core)
Modules: `Wolfgang.Core.Types`, `Wolfgang.Core.Music`, `Wolfgang.Core.Pitch`, `Wolfgang.Core.Duration`

- **Types**:
  - **PitchClass, Octave, Pitch**: equal-tempered pitch system (C=0). Helpers for conversions to/from MIDI and Hz.
  - **Duration**: rational-beat durations with constructors for common values (whole, half, quarter, eighth, sixteenth, dotted, triplets) and arithmetic.
  - **Note, Rest, Chord**: basic musical elements with velocity and dynamic.
  - **Music**: structural tree: `Tone | Silence | Harmony | Seq | Par | Transform | Repeat | Empty`.
  - **Transform**: `Transpose Int | Invert Pitch | Retrograde | Augment Rational | Diminish Rational | Crescendo | Diminuendo | SetTempo Tempo | SetChannel Channel`.

- **Construction**:
  - `note`, `rest`, `chord`, `empty`
  - Smart constructors: `mkNote :: String -> Duration -> Music`, `mkChordFromStrings :: [String] -> Duration -> Velocity -> Dynamic -> Music`

- **Analysis/Traversal**:
  - `musicDuration`, `musicNotes`, `musicIsEmpty`
  - `mapNotes`, `filterNotes`, `collectNotes`


### Combinators
Modules: `Wolfgang.Combinators.Sequential`, `Wolfgang.Combinators.Parallel`, `Wolfgang.Combinators.Transform`

- **Sequential** (`Sequential.hs`):
  - `(+++) :: Music -> Music -> Music` (left-assoc)
  - `seqM`, `seqWith`, `times`, `timesM`, `cycle`, `cycleN`
  - Extras: `scale`, `arpeggio`, `glissando`, `before`, `after`, `between`

- **Parallel** (`Parallel.hs`):
  - `(|||) :: Music -> Music -> Music` (right-assoc)
  - `parM`, `parWith`, `harmonize`, `harmonizeWith`, `doubleAt`
  - Canon helpers: `canon delay melody` = `melody ||| (rest delay +++ melody)`

- **Transform** (`Transform.hs`):
  - Operator: `(~>) :: Transform -> Music -> Music` (alias of `Transform`)
  - Pitch: `transposeBy`, `transposeToKey`, `invertAround`
  - Temporal: `retrograde`, `augment`, `diminish`
  - Dynamics: `crescendo`, `diminuendo`, `setDynamic`, `setVelocity`
  - Rhythmic: `quantize`
  - Patterns: `variations :: Music -> [Music]`, `sequence :: [Int] -> Music -> Music`, `development`


### Theory helpers
Modules: `Wolfgang.Theory.Scales`, `Wolfgang.Theory.Chords`

- Scales: major/minor/modes, patterns, notes, triads, scale degrees, identification.
- Chords: types/qualities/inversions, constructors (triads, 7ths, 9ths), analysis, roman-numeral progressions.


### MIDI pipeline
Modules: `Wolfgang.MIDI.Types`, `Wolfgang.MIDI.Compile`, `Wolfgang.MIDI.Output`, `Wolfgang.MIDI.Reader`

- **Compilation** (`MIDI.Compile`):
  - `compileToMidiFile :: CompileOptions -> Music -> MidiFile`
  - Handles `Tone`, `Harmony`, `Seq`, `Par`, `Repeat`, and `Transform` at compile-time.
  - Transform handling is direct where possible (e.g., `Transpose`, `Invert`, `Augment`/`Diminish`). `Retrograde` reverses event order with a simple timing adjustment.
  - Multi-track output when parts are assigned different `Channel`s (via `SetChannel`); otherwise format 0 single-track. Events are time-sorted. Defaults: 480 TPQ, channel 0, 120 BPM, velocity 80.
  - Meta events at t=0: tempo (from options), time signature and key signature (optional in `CompileOptions`; default 4/4 and C major), and a track name.

- **Encoding** (`MIDI.Output`):
  - Internal byte-level encoder that writes standard MIDI (format 0/1).
  - Encodes Note On/Off, Program Change, common meta events, and supports additional message types. The compiler currently emits Note On/Off, Program Change (when `SetProgram` is used), and meta setup events.

- **Reading/Analysis** (`MIDI.Reader`):
  - Best-effort MIDI parser for testing/inspection; parses header/track chunks, Note On/Off, tempo and track-name meta events, and reconstructs note durations from On/Off pairs.


### The `.amadeus` format
Module: `Wolfgang.Parser.Amadeus`

High-level, line-based syntax compiled to `Music` and then to MIDI. Supported constructs:
```text
# Comments start with #

# Basic elements
rest quarter
chord [C4, E4, G4] half
seq [C4 quarter, D4 quarter, E4 quarter]
par [melody, harmony]

# Transformations
transpose 2 melody
repeat 4 pattern
accelerando 1.5 theme
ritardando 2.0 theme
retrograde melody
augment 2 pattern
diminish 0.5 pattern

# MIDI control
channel 1 piano_part
program 42 string_section

# Scales and chords
scale C major
Cmaj quarter
Dmin half
```

APIs:
- `parseAmadeusFile :: FilePath -> IO (Either AmadeusParseError Music)`
- `compileAmadeusFile :: FilePath -> FilePath -> IO (Either AmadeusParseError ())`

Notes:
- Parser is line-based and pragmatic; it covers the constructs above. Grouping/precedence is limited and nested structures are simple.
- `invert` is available in the Haskell API (`invertAround`) and compiler, but not yet parsed from `.amadeus`.
- `accelerando`/`ritardando` are implemented by segmenting and scaling durations; there is no runtime tempo track.

Examples are in `examples/` (e.g., `twinkle_star.amadeus`, `simple_scale.amadeus`). Running `compose` on these generates `.mid` counterparts.


### Haskell API examples

Create a melody, harmonize, and export to MIDI:
```haskell
import Wolfgang.Core.Music
import Wolfgang.Core.Duration
import Wolfgang.Combinators.Sequential (seqM)
import Wolfgang.Combinators.Parallel ((|||))
import Wolfgang.Combinators.Transform (transposeBy)
import Wolfgang.MIDI.Output (writeMidiFile)

main :: IO ()
main = do
  let melody = seqM [ mkNote "C4" quarter, mkNote "D4" quarter, mkNote "E4" half ]
      bass   = transposeBy (-12) melody
      piece  = melody ||| bass
  writeMidiFile "example.mid" piece
```


### Examples
Modules: `Wolfgang.Examples.Simple`, `Wolfgang.Examples.Classical`

- Simple: `twinkleTwinkle`, `majorScale`, `minorScale`, `simpleProgression`, etc.
- Classical: `bachInvention`, `bachChoral`, `wellTemperedPrelude`, `mozartSonata`, `beethovenSymphony5`, canons/fugues, form sketches, and transformation demos.


### What works well vs. what’s rough

- **Solid**:
  - Core data model and composition operators are consistent and predictable.
  - MIDI generation is deterministic and DAW-friendly (format 0, sorted events, standard TPQ).
  - `.amadeus` pipeline compiles straightforward cases to MIDI.

- **Recent Enhancements**:
  - REPL with `.amadeus` support plus a few shortcuts; basic evaluation and save/play to MIDI.
  - `accelerando`/`ritardando` via duration-scaling curves for smoother feel.
  - Configurable MIDI meta events via `CompileOptions` (time signature, key signature, track name).
  - Multi-track MIDI output when parts are assigned different channels.
  - Encoder supports a broader set of MIDI messages; current compiler emits a conservative subset.
  - Parser improved error messages; still intentionally limited and does not cover every transform.


### Roadmap (future enhancements)
- Live playback support in REPL (audio output)
- Advanced `.amadeus` grammar (articulations, ties, tuplets, per-note dynamics)
- Music analysis utilities (voice-leading, harmony analysis, rhythm detection)
- Performance optimizations for large compositions
- Plugin/extension system for custom transformations
- Interactive music editing interface


### Building and testing

- Stack (recommended):
```bash
stack build
stack test
```
- Cabal:
```bash
cabal build
cabal test
```

There is also a convenience script `run-tests.sh` that builds, runs unit/property/golden tests, and exercises example compilations. Some optional steps in that script reference provisional tooling; `stack test` is the authoritative check.


### License
MIT. See `LICENSE`.


### Repository metadata
Declared in `package.yaml` and `Wolfgang.cabal`. Library exposes core, combinators, MIDI, parser, theory, and examples modules for import.


