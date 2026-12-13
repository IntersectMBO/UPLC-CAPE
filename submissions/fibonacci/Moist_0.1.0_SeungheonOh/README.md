# Benchmark Implementation Notes

**Scenario**: `fibonacci`

**Submission ID**: `Moist_0.1.0_SeungheonOh` (Format: `Language_Version_GitHubHandle`)

## Implementation Details

- **Compiler**: Moist 0.1.0 (Lean 4 embedded Plutus compiler with formally verified MIR optimization pipeline)
- **Implementation Approach**: PV11 case-on-integer table (0..25) with linear tail-recursive fallback
- **Compilation Flags**: default optimization profile (`compile!`)

## Performance Results

- See [metrics.json](metrics.json) for detailed performance measurements

## Reproducibility

### Source Code

- **Source Available**: true

- **Direct Link**: [Fibonacci.lean](https://github.com/SeungheonOh/Moist/blob/eccb1983e86ec4a2bbe1e4623b8cf50511367ad2/Test/Comparison/Cape/Fibonacci.lean)
- **Repository**: https://github.com/SeungheonOh/Moist
- **Branch / Commit**: `opt/verified-passes` (commit: `eccb1983e86ec4a2bbe1e4623b8cf50511367ad2`)
- **Source Files**:
- [Fibonacci.lean](https://github.com/SeungheonOh/Moist/blob/eccb1983e86ec4a2bbe1e4623b8cf50511367ad2/Test/Comparison/Cape/Fibonacci.lean) (`Test/Comparison/Cape/Fibonacci.lean`)
- **Build Instructions**: See [source/README.md](source/README.md)

### Compilation Configuration

- **Optimization Level**: default
- **Compilation Flags**: none (`compile!` default profile)
- **Notable Configuration**: Targets Plutus Core 1.1.0 / Plutus V3, requiring Cardano protocol version 11 (van Rossem) for builtin casing (`Case` on `Bool`/`Integer`) and `dropList`.

## Notes

Compiled from Lean 4 (@[onchain]) through Moist's formally verified MIR pipeline targeting UPLC 1.1.0 (PV11 builtin casing). IntSwitchCase compiles the 0..25 guard chain into a single PV11 Case on Integer; n >= 26 uses an O(n) linear accumulator loop seeded from fib(24), fib(25), and n < 0 returns n.
