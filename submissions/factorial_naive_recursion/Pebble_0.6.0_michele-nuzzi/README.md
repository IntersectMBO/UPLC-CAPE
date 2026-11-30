# Benchmark Implementation Notes

**Scenario**: `factorial_naive_recursion`

**Submission ID**: `Pebble_0.6.0_michele-nuzzi`

## Implementation Details

- **Compiler**: `Pebble 0.6.0`
- **Implementation Approach**: `naive recursive`
- **Compilation Flags**: `none (default)`

## Performance Results

- See [metrics.json](metrics.json) for detailed performance measurements

## Source Code

- See [source/README.md](source/README.md) for source code and reproducibility instructions

## Notes

Naive recursive implementation targeting Plutus Core 1.1.0 and protocol version 11, which the `case` on built-in Bool requires. The source is the same as in the 0.5.0 submission; the build uses Pebble 0.6.0 and its locked toolchain. Source code maintained in external repository for reproducibility.
