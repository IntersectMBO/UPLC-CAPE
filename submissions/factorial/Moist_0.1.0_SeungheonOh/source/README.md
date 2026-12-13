# Moist `factorial` Source

**Repository**: <https://github.com/SeungheonOh/Moist>

**Branch**: `opt/verified-passes`

**Commit**: `eccb1983e86ec4a2bbe1e4623b8cf50511367ad2`

**Source Files**:

- [Factorial.lean](https://github.com/SeungheonOh/Moist/blob/eccb1983e86ec4a2bbe1e4623b8cf50511367ad2/Test/Comparison/Cape/Factorial.lean) (`Test/Comparison/Cape/Factorial.lean`)

## Reproducing the Compilation

1. Clone the Moist repository and check out the pinned commit:

```bash
git clone https://github.com/SeungheonOh/Moist.git
cd Moist
git checkout eccb1983e86ec4a2bbe1e4623b8cf50511367ad2
```

2. Build the UPLC-CAPE exporter and generate the `.uplc` artifacts:

```bash
lake -Kci=true build cape_export
.lake/build/bin/cape_export out/
```

3. Compare `out/factorial_unrolled_default.uplc` against `factorial.uplc` (up to `pretty-uplc` formatting via `treefmt`).
