# two_party_escrow Scalus 1.5.0 source

**Repository**: <https://github.com/scalus3/scalus>

**Commit**: `7f0d171797f0d705fef5bef38caa968116b45e65`

**Path**: [`scalus-examples/jvm/src/main/scala/scalus/examples/cape/twopartyescrow/TwoPartyEscrowValidator.scala`](https://github.com/scalus3/scalus/blob/7f0d171797f0d705fef5bef38caa968116b45e65/scalus-examples/jvm/src/main/scala/scalus/examples/cape/twopartyescrow/TwoPartyEscrowValidator.scala)

## Build

**Repository**: <https://github.com/Unisay/scalus-cape-submissions>

**Commit**: `9eee47bfdff62dfa36a27a6e94202b071cb375e4` (branch `main`)

**Path**: [`nau/two_party_escrow/`](https://github.com/Unisay/scalus-cape-submissions/tree/9eee47bfdff62dfa36a27a6e94202b071cb375e4/nau/two_party_escrow)

The validator is one self-contained file. The build is a [scala-cli](https://scala-cli.virtuslab.org/) project that compiles it with the released Scalus 1.5.0: `project.scala` pins the library `org.scalus::scalus:1.5.0` and the compiler plugin `org.scalus:::scalus-plugin:1.5.0` from Maven Central, so the compiler does not come from the source checkout. `Build.scala` compiles the validator with `Options.releaseUntagged` and writes the UPLC.

The compiler names binders with a counter that is global to the JVM, so the names change with the build environment while the Flat bytes do not. Before it writes the file, `Build.scala` converts the program to De Bruijn indices and back. This renames every binder to `i0`, `i1`, ... in the order the binders occur, so the text depends only on the program.

## Reproducing the compilation

Run from the root of a UPLC-CAPE checkout. Needs scala-cli, JDK 17 or later, and Nix.

```bash
git clone https://github.com/scalus3/scalus /tmp/scalus
git -C /tmp/scalus checkout --detach 7f0d171797f0d705fef5bef38caa968116b45e65
git clone https://github.com/Unisay/scalus-cape-submissions /tmp/scalus-cape-submissions
git -C /tmp/scalus-cape-submissions checkout --detach 9eee47bfdff62dfa36a27a6e94202b071cb375e4
scala-cli run /tmp/scalus-cape-submissions/nau/two_party_escrow \
  /tmp/scalus/scalus-examples/jvm/src/main/scala/scalus/examples/cape/twopartyescrow/TwoPartyEscrowValidator.scala \
  -- /tmp/two_party_escrow.uplc
nix run github:IntersectMBO/UPLC-CAPE/cd4fd32abe25ddd20b3fdf1b2cb7505a45dee59f#pretty-uplc -- /tmp/two_party_escrow.uplc
diff /tmp/two_party_escrow.uplc submissions/two_party_escrow/Scalus_1.5.0_nau/two_party_escrow.uplc
```

The build prints `1040 bytes`. `pretty-uplc` rewrites the file in place with the layout of the committed file. The binder names are already fixed by `Build.scala`, so `diff` prints nothing.
