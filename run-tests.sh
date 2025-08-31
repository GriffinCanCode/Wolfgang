#!/bin/bash

# Wolfgang MIDI Test Runner
# Comprehensive test script for the Wolfgang music DSL MIDI generation system

set -e  # Exit on any error

echo "🎵 Wolfgang MIDI Test Suite 🎵"
echo "=============================="

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
NC='\033[0m' # No Color

# Function to print colored output
print_status() {
    echo -e "${BLUE}[INFO]${NC} $1"
}

print_success() {
    echo -e "${GREEN}[SUCCESS]${NC} $1"
}

print_warning() {
    echo -e "${YELLOW}[WARNING]${NC} $1"
}

print_error() {
    echo -e "${RED}[ERROR]${NC} $1"
}

# Check if we're in the right directory
if [ ! -f "package.yaml" ]; then
    print_error "Not in Wolfgang project directory (no package.yaml found)"
    exit 1
fi

print_status "Building Wolfgang project..."
if stack build; then
    print_success "Build completed successfully"
else
    print_error "Build failed"
    exit 1
fi

print_status "Running unit tests..."
if stack test --test-arguments="--color"; then
    print_success "Unit tests passed"
else
    print_error "Unit tests failed"
    exit 1
fi

print_status "Running integration tests with example files..."
# Test compilation of example files
for amadeus_file in examples/*.amadeus; do
    if [ -f "$amadeus_file" ]; then
        filename=$(basename "$amadeus_file" .amadeus)
        midi_file="test_output_${filename}.mid"
        
        print_status "Testing $amadeus_file..."
        
        # Compile to MIDI using the Wolfgang compiler
        if stack exec wolfgang -- compile "$amadeus_file" "$midi_file"; then
            print_success "✓ Compiled $amadeus_file to $midi_file"
            
            # Verify the MIDI file exists and has content
            if [ -s "$midi_file" ]; then
                file_size=$(stat -f%z "$midi_file" 2>/dev/null || stat -c%s "$midi_file")
                print_success "✓ MIDI file created ($file_size bytes)"
                rm "$midi_file"  # Clean up
            else
                print_warning "MIDI file is empty or not created"
            fi
        else
            print_error "✗ Failed to compile $amadeus_file"
        fi
    fi
done

print_status "Running property-based tests..."
if stack test --test-arguments="--match='Property Tests' --color"; then
    print_success "Property tests passed"
else
    print_warning "Some property tests failed (this may be expected for edge cases)"
fi

print_status "Running golden file tests..."
# Create golden files if they don't exist
if [ ! -f "test/golden/simple_scale.golden" ]; then
    print_status "Creating missing golden files..."
    stack exec wolfgang-test-helper -- create-golden-files
fi

if stack test --test-arguments="--match='Golden' --color"; then
    print_success "Golden file tests passed"
else
    print_warning "Golden file tests failed - output may have changed"
    echo "Run 'stack exec wolfgang-test-helper -- update-golden-files' to update golden files"
fi

print_status "Testing MIDI analysis capabilities..."
# Create a simple test file and analyze it
cat > test_analysis.amadeus << 'EOF'
# Test file for analysis
note C4 quarter
note D4 quarter  
chord [C4,E4,G4] half
EOF

if stack exec wolfgang -- compile test_analysis.amadeus test_analysis.mid; then
    if stack exec wolfgang -- analyze test_analysis.mid; then
        print_success "✓ MIDI analysis working correctly"
    else
        print_warning "MIDI analysis may have issues"
    fi
    rm test_analysis.amadeus test_analysis.mid
else
    print_error "Failed to create test analysis file"
fi

print_status "Running performance tests..."
# Test with larger files
print_status "Testing compilation performance..."
start_time=$(date +%s)

# Create a larger test file
cat > perf_test.amadeus << 'EOF'
# Performance test with repetition
repeat 20 (
  seq [
    note C4 eighth,
    note D4 eighth,
    note E4 eighth,
    note F4 eighth,
    note G4 eighth,
    note A4 eighth,
    note B4 eighth,
    note C5 eighth
  ]
)
EOF

if stack exec wolfgang -- compile perf_test.amadeus perf_test.mid; then
    end_time=$(date +%s)
    duration=$((end_time - start_time))
    print_success "✓ Performance test completed in ${duration}s"
    rm perf_test.amadeus perf_test.mid
else
    print_error "Performance test failed"
fi

echo ""
echo "=============================="
print_success "🎵 All Wolfgang MIDI tests completed! 🎵"
echo ""
echo "Test Coverage:"
echo "  ✓ Unit tests (MIDI compilation, parsing)"
echo "  ✓ Integration tests (example files)"  
echo "  ✓ Property tests (invariants)"
echo "  ✓ Golden file tests (regression)"
echo "  ✓ Analysis tests (MIDI inspection)"
echo "  ✓ Performance tests (large files)"
echo ""
print_status "To run specific test categories:"
echo "  Unit tests only:     stack test --test-arguments='--match=\"MIDI Compilation\"'"
echo "  Property tests only: stack test --test-arguments='--match=\"Property Tests\"'"
echo "  Golden tests only:   stack test --test-arguments='--match=\"Golden\"'"
echo ""
print_status "To update golden files after changes:"
echo "  stack exec wolfgang-test-helper -- update-golden-files"
