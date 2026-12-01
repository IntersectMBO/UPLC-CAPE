# Pebble Factorial Naive Recursion Implementation

**Source Code**: [factorial_naive_recursion.pebble](https://github.com/Unisay/pebble-cape-submissions/blob/3ae5aefaea71d4cdfbaf8c893f406242ca0d5730/benchmarks/factorial_naive_recursion/factorial_naive_recursion.pebble)

**Repository**: <https://github.com/Unisay/pebble-cape-submissions>

**Branch**: `pebble-0.6.0`

**Commit**: `3ae5aefaea71d4cdfbaf8c893f406242ca0d5730`

**Path**: `benchmarks/factorial_naive_recursion/factorial_naive_recursion.pebble`

This submission uses Pebble compiler version 0.6.0 (`@harmoniclabs/pebble-cli` pinned to exactly `0.6.0` in `package.json`, with the dependency tree locked in `bun.lock`).

## Reproducing the Compilation

1. Clone the repository:

   ```bash
   git clone https://github.com/Unisay/pebble-cape-submissions
   cd pebble-cape-submissions
   ```

2. Check out the specific commit:

   ```bash
   git checkout 3ae5aefaea71d4cdfbaf8c893f406242ca0d5730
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
   bun run compile:fact
   ```

6. Format the output with UPLC-CAPE's `pretty-uplc`, pinned to the UPLC-CAPE commit this submission was checked against. Run it in the same directory; it rewrites the file in place:

   ```bash
   nix run github:IntersectMBO/UPLC-CAPE/cd4fd32abe25ddd20b3fdf1b2cb7505a45dee59f#pretty-uplc -- benchmarks/factorial_naive_recursion/factorial_naive_recursion.uplc
   ```

   The result equals `factorial_naive_recursion.uplc` in this submission.
