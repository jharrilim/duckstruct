# sha1collisiondetection

Marc Stevens' and Dan Shumow's SHA-1 that detects the known collision attacks: the files of its
`lib` folder, unchanged, as libgit2 1.9.1 carries them (`src/util/hash/sha1dc`).

- Source: https://github.com/cr-marcstevens/sha1collisiondetection
- Taken from `libgit2-sys-0.18.2+1.9.1.crate`, on crates.io, whose SHA-256 is
  `1c42fe03df2bd3c53a3a9c7317ad91d80c81cd1fb0caec8d7cc4cd2bfa10c222`
- License: MIT, in `LICENSE`

`ds` carries them, and compiles them into programs that call the `crypto` module's
`Hasher::sha1_checked` (`crates/compile/src/link.rs`, with the list in
`crates/codegen/src/llvm/crypto.rs`). `crates/std/src/js/sha1dc.js` does the same in JavaScript, and
has the conditions of `ubc_check.c`: update both together.
