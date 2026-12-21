# Mbed TLS 4.1.2

The files of `mbedtls-4.1.2.tar.bz2` that a TLS client and server with our options need,
unchanged:

- Source: https://github.com/Mbed-TLS/mbedtls/releases/tag/mbedtls-4.1.2
- SHA-256 of the archive: `392215e5e4846df04e2f4c4516079303bd73edde837d8f3e68fb4d4d7ddf0126`
- License: Apache-2.0 OR GPL-2.0-or-later (`LICENSE`); used here under Apache-2.0
- Maintained until March 2029 (the 4.1 branch). Security advisories:
  https://mbed-tls.readthedocs.io/en/latest/security-advisories/

`ds` carries them, and compiles them into programs that make `https` requests or serve them
(`crates/compile/src/link.rs`). The options are ours: `mbedtls_config.h` and
`mbedtls_crypto_config.h` in `crates/codegen/src/llvm`.

## To update

After checking the new release's SHA-256 against the one on its release page, replace each
file here with the new release's (`NEW` is the folder it unpacks to):

```bash
cd crates/codegen/vendor/mbedtls && find . -type f ! -name README.md -exec cp NEW/{} {} \;
```

A release, or a change to the options, can need a file that isn't here: compiling or
linking then fails with its name, or with that of something it defines. Copy it from the
same release. Update this page, then run `runt docker test --llvm`.
