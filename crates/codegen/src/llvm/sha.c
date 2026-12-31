/* SHA-1 and SHA-256 with the processor's own instructions for them, where it has them: several times
 * as quick as without. For `crypto.c`, which has Mbed TLS do them where it doesn't.
 *
 * - `ds_sha1_blocks` and `ds_sha256_blocks` take a hash on by whole blocks of 64 bytes, and give 0,
 *   having done nothing, where the processor can't.
 * - Whether it can is asked the first time: a program that's built here can run on another.
 * - On 64-bit ARM, Mbed TLS has SHA-256 with those instructions itself. */

#include <stdatomic.h>
#include <stddef.h>
#include <stdint.h>

int ds_sha1_blocks(uint32_t state[5], const unsigned char *data, size_t blocks);
int ds_sha256_blocks(uint32_t state[8], const unsigned char *data, size_t blocks);

/* 0 until it's asked, 1 if it can't, 2 if it can. (Two threads that ask at once get the same.) */
static atomic_int known;
static int asked(void);
static int can(void) {
  int k = atomic_load_explicit(&known, memory_order_relaxed);
  if (!k) atomic_store_explicit(&known, k = asked() ? 2 : 1, memory_order_relaxed);
  return k == 2;
}

#if defined(__x86_64__)

#include <cpuid.h>
#include <immintrin.h>

static int asked(void) {
  unsigned a, b, c, d;
  /* SSSE3 and SSE4.1, for moving bytes about, and then the hashes. */
  unsigned needed = 1u << 9 | 1u << 19;
  if (!__get_cpuid(1, &a, &b, &c, &d) || (c & needed) != needed) return 0;
  return __get_cpuid_count(7, 0, &a, &b, &c, &d) && (b & 1u << 29);
}

#define WITH_SHA __attribute__((target("sha,ssse3,sse4.1")))

/* Four rounds with function `f`, which has to be a constant, from words `i * 4` on. `e` is what the
 * rounds before were done to, and has the one word that they leave over. */
#define FOUR_ROUNDS(f)                                                                      \
  do {                                                                                      \
    if (i >= 4)                                                                             \
      w[i & 3] = _mm_sha1msg2_epu32(                                                        \
          _mm_xor_si128(_mm_sha1msg1_epu32(w[i & 3], w[(i + 1) & 3]), w[(i + 2) & 3]),      \
          w[(i + 3) & 3]);                                                                  \
    __m128i with = i == 0 ? _mm_add_epi32(e, w[0]) : _mm_sha1nexte_epu32(e, w[i & 3]);      \
    e = abcd;                                                                               \
    abcd = _mm_sha1rnds4_epu32(abcd, with, f);                                              \
  } while (0)

WITH_SHA int ds_sha1_blocks(uint32_t state[5], const unsigned char *data, size_t blocks) {
  if (!can()) return 0;
  const __m128i swap = _mm_set_epi64x(0x0001020304050607, 0x08090a0b0c0d0e0f);
  __m128i abcd = _mm_shuffle_epi32(_mm_loadu_si128((const __m128i *)state), 0x1b);
  __m128i e = _mm_set_epi32((int)state[4], 0, 0, 0);
  for (; blocks; blocks--, data += 64) {
    __m128i abcd_before = abcd, e_before = e, w[4];
    for (int i = 0; i < 4; i++)
      w[i] = _mm_shuffle_epi8(_mm_loadu_si128((const __m128i *)(data + 16 * i)), swap);
    int i = 0;
    for (; i < 5; i++) FOUR_ROUNDS(0);
    for (; i < 10; i++) FOUR_ROUNDS(1);
    for (; i < 15; i++) FOUR_ROUNDS(2);
    for (; i < 20; i++) FOUR_ROUNDS(3);
    e = _mm_sha1nexte_epu32(e, e_before);
    abcd = _mm_add_epi32(abcd, abcd_before);
  }
  _mm_storeu_si128((__m128i *)state, _mm_shuffle_epi32(abcd, 0x1b));
  state[4] = (uint32_t)_mm_extract_epi32(e, 3);
  return 1;
}

static const uint32_t K[64] = {
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2};

WITH_SHA int ds_sha256_blocks(uint32_t state[8], const unsigned char *data, size_t blocks) {
  if (!can()) return 0;
  const __m128i swap = _mm_set_epi64x(0x0c0d0e0f08090a0b, 0x0405060700010203);
  /* The instructions have the state as A, B, E, F and C, D, G, H. */
  __m128i low = _mm_shuffle_epi32(_mm_loadu_si128((const __m128i *)state), 0xb1);
  __m128i high = _mm_shuffle_epi32(_mm_loadu_si128((const __m128i *)(state + 4)), 0x1b);
  __m128i abef = _mm_alignr_epi8(low, high, 8);
  __m128i cdgh = _mm_blend_epi16(high, low, 0xf0);
  for (; blocks; blocks--, data += 64) {
    __m128i abef_before = abef, cdgh_before = cdgh, w[4];
    for (int i = 0; i < 16; i++) {
      __m128i *now = &w[i & 3];
      if (i < 4) {
        *now = _mm_shuffle_epi8(_mm_loadu_si128((const __m128i *)(data + 16 * i)), swap);
      } else {
        __m128i last = w[(i + 3) & 3];
        __m128i sum = _mm_add_epi32(_mm_sha256msg1_epu32(*now, w[(i + 1) & 3]),
                                    _mm_alignr_epi8(last, w[(i + 2) & 3], 4));
        *now = _mm_sha256msg2_epu32(sum, last);
      }
      __m128i with = _mm_add_epi32(*now, _mm_loadu_si128((const __m128i *)(K + 4 * i)));
      cdgh = _mm_sha256rnds2_epu32(cdgh, abef, with);
      abef = _mm_sha256rnds2_epu32(abef, cdgh, _mm_shuffle_epi32(with, 0x0e));
    }
    abef = _mm_add_epi32(abef, abef_before);
    cdgh = _mm_add_epi32(cdgh, cdgh_before);
  }
  low = _mm_shuffle_epi32(abef, 0x1b);
  high = _mm_shuffle_epi32(cdgh, 0xb1);
  _mm_storeu_si128((__m128i *)state, _mm_blend_epi16(low, high, 0xf0));
  _mm_storeu_si128((__m128i *)(state + 4), _mm_alignr_epi8(high, low, 8));
  return 1;
}

#elif defined(__aarch64__) || defined(__arm64__)

#if defined(__clang__)
/* (Older ones declare the instructions only if they're told that every function may use them.) */
#if !defined(__ARM_FEATURE_SHA2)
#define __ARM_FEATURE_SHA2 1
#endif
#if !defined(__ARM_FEATURE_CRYPTO)
#define __ARM_FEATURE_CRYPTO 1
#endif
#define WITH_SHA __attribute__((target("sha2")))
#else
#define WITH_SHA __attribute__((target("+crypto")))
#endif
#include <arm_neon.h>

/* The system says, as a program can't ask an ARM processor by itself. All of Apple's can. */
#if defined(__APPLE__)
static int asked(void) { return 1; }
#elif defined(__linux__)
#include <sys/auxv.h>
/* `HWCAP_SHA1`. */
static int asked(void) { return (getauxval(AT_HWCAP) & 1ul << 5) != 0; }
#else
static int asked(void) { return 0; }
#endif

WITH_SHA int ds_sha1_blocks(uint32_t state[5], const unsigned char *data, size_t blocks) {
  if (!can()) return 0;
  static const uint32_t k[4] = {0x5a827999, 0x6ed9eba1, 0x8f1bbcdc, 0xca62c1d6};
  uint32x4_t abcd = vld1q_u32(state);
  uint32_t e = state[4];
  for (; blocks; blocks--, data += 64) {
    uint32x4_t abcd_before = abcd, w[4];
    uint32_t e_before = e;
    for (int i = 0; i < 4; i++) w[i] = vreinterpretq_u32_u8(vrev32q_u8(vld1q_u8(data + 16 * i)));
    for (int i = 0; i < 20; i++) {
      if (i >= 4)
        w[i & 3] = vsha1su1q_u32(vsha1su0q_u32(w[i & 3], w[(i + 1) & 3], w[(i + 2) & 3]),
                                 w[(i + 3) & 3]);
      uint32x4_t with = vaddq_u32(w[i & 3], vdupq_n_u32(k[i / 5]));
      uint32_t next = vsha1h_u32(vgetq_lane_u32(abcd, 0));
      if (i < 5) abcd = vsha1cq_u32(abcd, e, with);
      else if (i >= 10 && i < 15) abcd = vsha1mq_u32(abcd, e, with);
      else abcd = vsha1pq_u32(abcd, e, with);
      e = next;
    }
    abcd = vaddq_u32(abcd, abcd_before);
    e += e_before;
  }
  vst1q_u32(state, abcd);
  state[4] = e;
  return 1;
}

int ds_sha256_blocks(uint32_t state[8], const unsigned char *data, size_t blocks) {
  (void)state;
  (void)data;
  (void)blocks;
  return 0;
}

#else

static int asked(void) { return 0; }

int ds_sha1_blocks(uint32_t state[5], const unsigned char *data, size_t blocks) {
  (void)state;
  (void)data;
  (void)blocks;
  return can();
}

int ds_sha256_blocks(uint32_t state[8], const unsigned char *data, size_t blocks) {
  (void)state;
  (void)data;
  (void)blocks;
  return can();
}

#endif
