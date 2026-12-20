# zlib 1.4

The library's own files, unchanged, from `zlib-1.4.tar.gz` (the same as the `v1.4` tag of
https://github.com/madler/zlib). The `gz*.c` file functions, the examples and the build
files are left out: the `compress` module doesn't use them. `gzguts.h` is kept, as
`zutil.c` includes it.

- Source: https://github.com/madler/zlib/releases/download/v1.4/zlib-1.4.tar.gz
- SHA-256 of the tarball: `02dd159783677a749c04adbdd02b55b8a2bcc7e054f51b76b549199a916ad584`
- License: the zlib license, in `LICENSE`

`ds` carries them, and compiles them into programs that use the `compress` module
(`crates/compile/src/link.rs`, with the list in `crates/codegen/src/llvm/compress.rs`). To
update, replace these files with a newer release's, and this page.
