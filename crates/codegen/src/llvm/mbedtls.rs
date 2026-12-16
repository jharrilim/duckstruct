//! Mbed TLS, which gives the `net` runtime TLS (see docs/design/https.md). It's bundled:
//! the files it needs for our options are in `vendor/mbedtls`.

/// `tls.c`, which a program that can make a TLS connection is linked with, beside Mbed TLS
/// and the `net` runtime (compiled with `DS_TLS`).
pub const RUNTIME_C: &str = include_str!("tls.c");

/// Its C files and headers, by their paths in its source, and our options.
pub fn files() -> Vec<(&'static str, &'static str)> {
  let mut files = vec![
    ("mbedtls_config.h", include_str!("mbedtls_config.h")),
    (
      "mbedtls_crypto_config.h",
      include_str!("mbedtls_crypto_config.h"),
    ),
  ];
  files.extend_from_slice(FILES);
  files
}

const FILES: &[(&str, &str)] = include!(concat!(env!("OUT_DIR"), "/mbedtls_files.rs"));

/// Where its headers are, for its own files (`""`: where the options are).
pub const INCLUDES: [&str; 11] = [
  "",
  "include",
  "library",
  "tf-psa-crypto/include",
  "tf-psa-crypto/core",
  "tf-psa-crypto/extras",
  "tf-psa-crypto/platform",
  "tf-psa-crypto/utilities",
  "tf-psa-crypto/dispatch",
  "tf-psa-crypto/drivers/builtin/include",
  "tf-psa-crypto/drivers/builtin/src",
];

/// What tells its headers which options to use: for its own files, and any that use it.
pub const OPTIONS: [&str; 2] = [
  "-DMBEDTLS_CONFIG_FILE=\"mbedtls_config.h\"",
  "-DTF_PSA_CRYPTO_CONFIG_FILE=\"mbedtls_crypto_config.h\"",
];
