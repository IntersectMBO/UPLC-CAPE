# Benchmark Implementation Notes

**Scenario**: `factorial`

**Submission ID**: `Moist_0.1.0_SeungheonOh` (Format: `Language_Version_GitHubHandle`)

## Implementation Details

- **Compiler**: Moist 0.1.0 (Lean 4 embedded Plutus compiler with formally verified MIR optimization pipeline)
- **Implementation Approach**: 4-step unrolled recursion with early small-n guard
- **Compilation Flags**: default optimization profile (`compile!`)

## Performance Results

- See [metrics.json](metrics.json) for detailed performance measurements

## Reproducibility

### Source Code

- **Source Available**: true

- **Direct Link**: [Factorial.lean](https://github.com/SeungheonOh/Moist/blob/eccb1983e86ec4a2bbe1e4623b8cf50511367ad2/Test/Comparison/Cape/Factorial.lean)
- **Repository**: https://github.com/SeungheonOh/Moist
- **Branch / Commit**: `opt/verified-passes` (commit: `eccb1983e86ec4a2bbe1e4623b8cf50511367ad2`)
- **Source Files**:
- [Factorial.lean](https://github.com/SeungheonOh/Moist/blob/eccb1983e86ec4a2bbe1e4623b8cf50511367ad2/Test/Comparison/Cape/Factorial.lean) (`Test/Comparison/Cape/Factorial.lean`)
- **Build Instructions**: See [source/README.md](source/README.md)

### Compilation Configuration

- **Optimization Level**: default
- **Compilation Flags**: none (`compile!` default profile)
- **Notable Configuration**: Targets Plutus Core 1.1.0 / Plutus V3, requiring Cardano protocol version 11 (van Rossem) for builtin casing (`Case` on `Bool`/`Integer`) and `dropList`.

## Notes

Compiled from Lean 4 (@[onchain]) through Moist's formally verified MIR pipeline targeting UPLC 1.1.0 (PV11 builtin casing). Handles n <= 5 directly before entering the 4-step unrolled Fix loop, enabling hoisted partial addInteger closures only on larger inputs.
