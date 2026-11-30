# Benchmark Implementation Notes

**Scenario**: `factorial`

**Submission ID**: `Pebble_0.6.0_michele-nuzzi`

## Implementation Details

- **Compiler**: `Pebble 0.6.0`
- **Implementation Approach**: iterative accumulator (O(n) multiplications)
- **Compilation Flags**: `none (default)`

## Performance Results

- See [metrics.json](metrics.json) for detailed performance measurements

## Source Code

- See [source/README.md](source/README.md) for source code and reproducibility instructions

## Notes

The Pebble `for` loop lowers to a single tail-recursive UPLC function. The artifact uses UPLC 1.1.0 `case`/`constr`, including `case` on a built-in Bool, which requires protocol version 11 (van Rossem). Inputs `n <= 0` return 1, as the scenario specifies. The source is the same as in the 0.5.0 submission; the build uses Pebble 0.6.0 and its locked toolchain.
