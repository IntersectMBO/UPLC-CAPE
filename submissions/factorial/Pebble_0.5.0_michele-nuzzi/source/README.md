# Pebble Factorial Implementation

**Source Code**: [factorial.pebble](https://github.com/Unisay/pebble-cape-submissions/blob/ac5e4f9ce5496498d2f353f6b08d1d2ec5af81f8/benchmarks/factorial/factorial.pebble)

**Repository**: <https://github.com/Unisay/pebble-cape-submissions>

**Branch**: `pebble-0.5.0`

**Commit**: `ac5e4f9ce5496498d2f353f6b08d1d2ec5af81f8`

**Path**: `benchmarks/factorial/factorial.pebble`

This submission uses Pebble compiler version 0.5.0 (`@harmoniclabs/pebble-cli` pinned to exactly `0.5.0` in `package.json`, with the dependency tree locked in `bun.lock`). The source is Michele Nuzzi's `examples/uplc-cape/src/factorial.pebble` from HarmonicLabs/pebble at `v0.5.0` (`4e0e403b81bd18033b55529eea3337747c06807c`), copied unchanged.

## Reproducing the Compilation

1. Clone the repository:

   ```bash
   git clone https://github.com/Unisay/pebble-cape-submissions
   cd pebble-cape-submissions
   ```

2. Check out the specific commit:

   ```bash
   git checkout ac5e4f9ce5496498d2f353f6b08d1d2ec5af81f8
   ```

3. Enter the Nix development environment:

   ```bash
   nix develop
   ```

4. Install dependencies:

   ```bash
   bun install --frozen-lockfile
   ```

5. Build the benchmark:

   ```bash
   bun run compile:factorial
   ```

6. Format the output with UPLC-CAPE's `pretty-uplc`, pinned to the UPLC-CAPE commit this submission was checked against. Run it in the same directory; it rewrites the file in place:

   ```bash
   nix run github:IntersectMBO/UPLC-CAPE/cd4fd32abe25ddd20b3fdf1b2cb7505a45dee59f#pretty-uplc -- benchmarks/factorial/factorial.uplc
   ```

   The result equals `factorial.uplc` in this submission.
