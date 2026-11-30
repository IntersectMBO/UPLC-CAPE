# Benchmark Implementation Notes

**Scenario**: `fibonacci`

**Submission ID**: `Pebble_0.6.0_michele-nuzzi`

## Implementation Details

- **Compiler**: `Pebble 0.6.0`
- **Implementation Approach**: iterative pair accumulator (O(n) additions)
- **Compilation Flags**: `none (default)`

## Performance Results

- See [metrics.json](metrics.json) for detailed performance measurements

## Source Code

- See [source/README.md](source/README.md) for source code and reproducibility instructions

## Notes

The Pebble `for` loop lowers to a single tail-recursive UPLC function. The artifact uses UPLC 1.1.0 `case`/`constr`, including `case` on a built-in Bool, which requires protocol version 11 (van Rossem). Negative inputs return the input itself, as the harness expects (`fib(-1) = -1`). The source is the same as in the 0.5.0 submission; the build uses Pebble 0.6.0 and its locked toolchain.
