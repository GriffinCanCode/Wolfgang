# Wolfgang

A domain-specific language for composing music in Haskell, showcasing functional programming's composability and elegance in musical creation.

## Features

- **Compositional**: Functions combine naturally to build complex musical phrases
- **Type-safe**: Leverages Haskell's type system to prevent musical errors
- **Expressive**: Natural syntax that reflects musical thinking
- **MIDI Support**: Generate MIDI files from compositions
- **Extensible**: Modular design allows for easy extension

## Quick Start

```haskell
import Wolfgang

-- Create a simple melody
melody :: Music
melody = seqM [c4 quarter, d4 quarter, e4 quarter, f4 quarter]

-- Add harmony
harmony :: Music
harmony = melody ||| (rest quarter +++ mkChord ["C4", "E4", "G4"] half)

-- Generate MIDI file
main :: IO ()
main = writeMidi "output.mid" harmony
```

## Installation

```bash
git clone https://github.com/GriffinCanCode/Wolfgang.git
cd Wolfgang
stack build
```

## Usage

### Interactive REPL
```bash
stack exec wolfgang-repl
```

### Compile and run examples
```bash
stack exec wolfgang-exe examples/twinkle.hs
```

## Documentation

- [Design Document](docs/DESIGN.md) - Mathematical foundations and architecture
- [API Documentation](docs/API.md) - Detailed API reference
- [Examples](examples/) - Example compositions and techniques

## Examples

See the `examples/` directory for various compositions demonstrating:
- Simple melodies
- Harmonic progressions
- Compositional techniques (canon, inversion, retrograde)
- Advanced patterns and structures

## Development

### Build
```bash
stack build
```

### Test
```bash
stack test
```

### Benchmark
```bash
stack bench
```

### Documentation
```bash
stack haddock
```

## Contributing

1. Fork the repository
2. Create a feature branch
3. Make your changes
4. Add tests for new functionality
5. Submit a pull request

## License

This project is licensed under the MIT License - see the LICENSE file for details.

## Acknowledgments

- Inspired by Paul Hudak's work on Haskell and music
- Built upon concepts from Euterpea and Haskore
- Thanks to the Haskell music computation community
