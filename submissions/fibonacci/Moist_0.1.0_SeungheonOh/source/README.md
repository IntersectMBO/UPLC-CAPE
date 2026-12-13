# Moist `fibonacci` Source

**Repository**: <https://github.com/SeungheonOh/Moist>

**Branch**: `opt/verified-passes`

**Commit**: `eccb1983e86ec4a2bbe1e4623b8cf50511367ad2`

**Source Files**:

- [Fibonacci.lean](https://github.com/SeungheonOh/Moist/blob/eccb1983e86ec4a2bbe1e4623b8cf50511367ad2/Test/Comparison/Cape/Fibonacci.lean) (`Test/Comparison/Cape/Fibonacci.lean`)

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

3. Compare `out/fibonacci_table_default.uplc` against `fibonacci.uplc` (up to `pretty-uplc` formatting via `treefmt`).
