### Wolfgang — A Haskell Music DSL

Wolfgang is a pragmatic, composable music DSL implemented in Haskell. It lets you describe music structurally (notes, chords, sequential/parallel composition, transformations) and compile it to standard MIDI files that load in DAWs like Logic and Ableton.

This repo contains:
- Core music types (`Pitch`, `Duration`, `Note`, `Chord`, `Music`) and operations
- Combinator libraries for sequential, parallel, and transformational composition
- A minimal-but-complete MIDI writer (single-track, format 0)
- A lightweight `.amadeus` file format and parser
- Examples and a basic CLI/REPL for demoing the system


### Quick start

- **Requirements**: GHC + Stack (recommended) or Cabal
- **Build**:
```bash
stack build
```
- **Run examples** (executable is named `wolfgang-exe`):
```bash
# Default example
stack run wolfgang-exe

# Named examples: scale | chords | canon | variations
stack run wolfgang-exe -- --example scale

# Start REPL (basic):
stack run wolfgang-exe -- --repl
```
- **Compile .amadeus to MIDI**:
```bash
stack run wolfgang-exe -- compose examples/twinkle_star.amadeus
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
  wolfgang FILE               -- Legacy: Compile Wolfgang file to MIDI (not implemented)
```
Note: When running via Stack, the executable is `wolfgang-exe`, so use `stack run wolfgang-exe -- ...`.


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
  - Single-track output; events are sorted by time. Default options: 480 TPQ, channel 0, 120 BPM, velocity 80.
  - Meta events emitted at t=0: tempo (from `Tempo`), fixed 4/4 time-signature, fixed C-major key signature, and a track name.

- **Encoding** (`MIDI.Output`):
  - Writes standard MIDI (format 0) using a minimal internal encoder.
  - Encodes Note On/Off and a subset of meta events (tempo, track name, end-of-track). Others are currently no-ops.

- **Reading/Analysis** (`MIDI.Reader`):
  - Best-effort MIDI parser for testing/inspection; extracts events, tempo, track names, and reconstructs note durations from On/Off pairs.


### The `.amadeus` format
Module: `Wolfgang.Parser.Amadeus`

High-level, line-based syntax compiled to `Music` and then to MIDI. Supported constructs (subset):
```text
# Comments start with #

rest quarter
chord [C4, E4, G4] half
seq [C4 quarter, D4 quarter, E4 quarter]
par [melody, harmony]
transpose 2 melody
repeat 4 pattern
scale C major

# Shorthand chord names fall back to notes if unknown:
Cmaj quarter
Dmin half
```

APIs:
- `parseAmadeusFile :: FilePath -> IO (Either AmadeusParseError Music)`
- `compileAmadeusFile :: FilePath -> FilePath -> IO (Either AmadeusParseError ())`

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

- **Limitations (current code)**:
  - REPL is a scaffold: accepts input but doesn’t evaluate expressions into sound yet.
  - `compileFile` (legacy non-amadeus) is stubbed out; `.amadeus` path is the supported route.
  - Transformations like `accelerando`/`ritardando` are placeholders (implemented via coarse augmentation only).
  - Fixed meta: always writes 4/4 time signature and C-major key signature at t=0.
  - Single track only; no multi-track/instrument routing yet (channel defaults to 0).
  - MIDI encoder skips many message types; only Note On/Off and select Meta events are emitted.
  - Parser is intentionally simple; error messages include line numbers but grammar coverage is minimal.


### Roadmap (short list)
- Multi-track output and per-part channels/programs
- Richer transform semantics (tempo curves, proper retrograde timing, quantization at structure level)
- More complete MIDI encoding/decoding coverage
- REPL evaluation of expressions to live playback or immediate file output
- Expand `.amadeus` grammar (articulations, ties, tuplets, per-note dynamics)
- Better analysis utilities (voice-leading, harmony, rhythm)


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


### License
MIT. See `LICENSE`.


### Repository metadata
Declared in `package.yaml` and `Wolfgang.cabal`. Library exposes core, combinators, MIDI, parser, theory, and examples modules for import.


