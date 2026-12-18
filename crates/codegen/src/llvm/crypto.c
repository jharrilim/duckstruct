/* The `crypto` module's leaves for programs compiled through LLVM (see
 * docs/design/crypto.md, and crates/codegen/src/llvm/crypto.rs, the program's side). Linked
 * into a program that uses `crypto`, with Mbed TLS.
 *
 * - Bytes from the program are counted blocks: a pointer to the payload, with the length 16
 *   bytes before it. They're only read, during the call.
 * - A digest or HMAC is made a new block with `ds_crypto_block`, which belongs to the
 *   program. Mbed TLS can't fail on these inputs; if it did, the bytes would be empty. */

#include <stdint.h>
#include <string.h>

#include "mbedtls/constant_time.h"
#include "mbedtls/md.h"
#include "psa/crypto.h"

/* The program's side (crypto.rs): a new counted block holding a copy of `data`. */
extern void *ds_crypto_block(const char *data, int64_t length);

static int64_t length_of(const char *block) { return *(const int64_t *)(block - 16); }

/* Mbed TLS's hashes may go through PSA, which must be started once. */
static void ready(void) {
  static int started;
  if (!started) {
    psa_crypto_init();
    started = 1;
  }
}

static void *digest(mbedtls_md_type_t type, const char *data) {
  unsigned char out[MBEDTLS_MD_MAX_SIZE];
  const mbedtls_md_info_t *info = mbedtls_md_info_from_type(type);
  ready();
  if (!info || mbedtls_md(info, (const unsigned char *)data, (size_t)length_of(data), out) != 0)
    return ds_crypto_block("", 0);
  return ds_crypto_block((const char *)out, mbedtls_md_get_size(info));
}

/* `data` hashed in two parts, `a` then `b`, into `out`: 0, or Mbed TLS's failure. */
static int hash2(const mbedtls_md_info_t *info, const unsigned char *a, size_t a_len,
                 const unsigned char *b, size_t b_len, unsigned char *out) {
  mbedtls_md_context_t ctx;
  mbedtls_md_init(&ctx);
  int rc = mbedtls_md_setup(&ctx, info, 0);
  if (rc == 0) rc = mbedtls_md_starts(&ctx);
  if (rc == 0) rc = mbedtls_md_update(&ctx, a, a_len);
  if (rc == 0) rc = mbedtls_md_update(&ctx, b, b_len);
  if (rc == 0) rc = mbedtls_md_finish(&ctx, out);
  mbedtls_md_free(&ctx);
  return rc;
}

/* RFC 2104: H((K ^ opad) || H((K ^ ipad) || data)), K the key padded with zeros to the
 * hash's block, or hashed first when it's longer. (Mbed TLS's own HMAC isn't in its public
 * interface any more.) */
static void *hmac(mbedtls_md_type_t type, const char *key, const char *data) {
  const mbedtls_md_info_t *info = mbedtls_md_info_from_type(type);
  size_t size = info ? mbedtls_md_get_size(info) : 0;
  size_t block = size > 32 ? 128 : 64;
  unsigned char k[128] = {0}, pad[128], inner[MBEDTLS_MD_MAX_SIZE], out[MBEDTLS_MD_MAX_SIZE];
  size_t key_len = (size_t)length_of(key);
  ready();
  if (!info) return ds_crypto_block("", 0);
  if (key_len > block) {
    if (mbedtls_md(info, (const unsigned char *)key, key_len, k) != 0)
      return ds_crypto_block("", 0);
  } else {
    memcpy(k, key, key_len);
  }
  for (size_t i = 0; i < block; i++) pad[i] = k[i] ^ 0x36;
  if (hash2(info, pad, block, (const unsigned char *)data, (size_t)length_of(data), inner) != 0)
    return ds_crypto_block("", 0);
  for (size_t i = 0; i < block; i++) pad[i] = k[i] ^ 0x5c;
  if (hash2(info, pad, block, inner, size, out) != 0) return ds_crypto_block("", 0);
  return ds_crypto_block((const char *)out, size);
}

void *ds_crypto_sha256(const char *data) { return digest(MBEDTLS_MD_SHA256, data); }
void *ds_crypto_sha512(const char *data) { return digest(MBEDTLS_MD_SHA512, data); }

void *ds_crypto_hmac_sha256(const char *key, const char *data) {
  return hmac(MBEDTLS_MD_SHA256, key, data);
}

void *ds_crypto_hmac_sha512(const char *key, const char *data) {
  return hmac(MBEDTLS_MD_SHA512, key, data);
}

/* 1 when `a` and `b` hold the same bytes, else 0. Every byte is looked at whatever they
 * hold, so how long it takes says only how long they are. */
double ds_crypto_equal(const char *a, const char *b) {
  int64_t n = length_of(a);
  if (n != length_of(b)) return 0;
  return mbedtls_ct_memcmp(a, b, (size_t)n) == 0 ? 1 : 0;
}
