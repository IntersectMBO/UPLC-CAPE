# Benchmark Implementation Notes

**Scenario**: `ecd`

**Submission ID**: `Moist_0.1.0_SeungheonOh` (Format: `Language_Version_GitHubHandle`)

## Implementation Details

- **Compiler**: Moist 0.1.0 (Lean 4 embedded Plutus compiler with formally verified MIR optimization pipeline)
- **Implementation Approach**: compiler-only recursive divisor/exponent search
- **Compilation Flags**: default optimization profile (`compile!`)

## Performance Results

- See [metrics.json](metrics.json) for detailed performance measurements

## Reproducibility

### Source Code

- **Source Available**: true

- **Direct Link**: [ECD.lean](https://github.com/SeungheonOh/Moist/blob/eccb1983e86ec4a2bbe1e4623b8cf50511367ad2/Test/Comparison/Cape/ECD.lean)
- **Repository**: https://github.com/SeungheonOh/Moist
- **Branch / Commit**: `opt/verified-passes` (commit: `eccb1983e86ec4a2bbe1e4623b8cf50511367ad2`)
- **Source Files**:
- [ECD.lean](https://github.com/SeungheonOh/Moist/blob/eccb1983e86ec4a2bbe1e4623b8cf50511367ad2/Test/Comparison/Cape/ECD.lean) (`Test/Comparison/Cape/ECD.lean`)
- **Build Instructions**: See [source/README.md](source/README.md)

### Compilation Configuration

- **Optimization Level**: default
- **Compilation Flags**: none (`compile!` default profile)
- **Notable Configuration**: Targets Plutus Core 1.1.0 / Plutus V3, requiring Cardano protocol version 11 (van Rossem) for builtin casing (`Case` on `Bool`/`Integer`) and `dropList`.

## Notes

Compiled from Lean 4 (@[onchain]) through Moist's formally verified MIR pipeline targeting UPLC 1.1.0 (PV11 builtin casing). Exact prescribed recursive algorithm with loop partial builtin hoisting and verified MIR algebraic simplifications.
