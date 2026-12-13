# Benchmark Implementation Notes

**Scenario**: `two_party_escrow`

**Submission ID**: `Moist_0.1.0_SeungheonOh` (Format: `Language_Version_GitHubHandle`)

## Implementation Details

- **Compiler**: Moist 0.1.0 (Lean 4 embedded Plutus compiler with formally verified MIR optimization pipeline)
- **Implementation Approach**: V3 Data state-machine validator
- **Compilation Flags**: default optimization profile (`compile!`)

## Performance Results

- See [metrics.json](metrics.json) for detailed performance measurements

## Reproducibility

### Source Code

- **Source Available**: true

- **Direct Link**: [TwoPartyEscrow.lean](https://github.com/SeungheonOh/Moist/blob/eccb1983e86ec4a2bbe1e4623b8cf50511367ad2/Test/Comparison/Cape/TwoPartyEscrow.lean)
- **Repository**: https://github.com/SeungheonOh/Moist
- **Branch / Commit**: `opt/verified-passes` (commit: `eccb1983e86ec4a2bbe1e4623b8cf50511367ad2`)
- **Source Files**:
- [TwoPartyEscrow.lean](https://github.com/SeungheonOh/Moist/blob/eccb1983e86ec4a2bbe1e4623b8cf50511367ad2/Test/Comparison/Cape/TwoPartyEscrow.lean) (`Test/Comparison/Cape/TwoPartyEscrow.lean`)
- [Helpers.lean](https://github.com/SeungheonOh/Moist/blob/eccb1983e86ec4a2bbe1e4623b8cf50511367ad2/Test/Comparison/Cape/Helpers.lean) (`Test/Comparison/Cape/Helpers.lean`)
- **Build Instructions**: See [source/README.md](source/README.md)

### Compilation Configuration

- **Optimization Level**: default
- **Compilation Flags**: none (`compile!` default profile)
- **Notable Configuration**: Targets Plutus Core 1.1.0 / Plutus V3, requiring Cardano protocol version 11 (van Rossem) for builtin casing (`Case` on `Bool`/`Integer`) and `dropList`.

## Notes

Compiled from Lean 4 (@[onchain]) through Moist's formally verified MIR pipeline targeting UPLC 1.1.0 (PV11 builtin casing and dropList). Handles deposit, accept/cancel/refund/dispute transitions with single-pass ScriptContext field extraction and verified MIR simplifications.
