// Sorting an array's elements (docs/design/array-methods.md), linked into a program that
// does: `sort.rs` is the program's side. Numbers alone are sorted themselves (`ds_sorted_...`).
// For anything else the elements stay where they are, and what's given is their positions in
// order, equal ones in the order they're in (`ds_sort_...`).
//
// Numbers go by a radix sort: put in order by their lowest byte, then the next, each time
// keeping the order there was, so that the highest decides last. Strings, bytes, and few numbers,
// go by a merge sort. Positions are sorted in pairs with their elements, so that those are read
// in turn rather than from all over the array.

#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#if defined(__SSE2__) && !defined(DS_SORT_COPIES)
#include <emmintrin.h>
#endif

// An element's key, and its position. Keys are in the order of their elements.
typedef struct {
  uint64_t key;
  int64_t at;
} Number;

typedef struct {
  const char *key;
  int64_t at;
} Text;

static void *room(int64_t n, size_t size) {
  void *p = malloc((size_t)n * size);
  if (!p) {
    fputs("out of memory\n", stderr);
    exit(1);
  }
  return p;
}

// `NAME(xs, n)`: the `n` pairs at `xs` in order, with room for as many after them. Gives
// where they are: there, or in the room. `BEFORE(a, b)` is whether `a`'s key must come
// before `b`'s, not being equal to it.
#define MERGE_SORT(NAME, PAIR, BEFORE)                                                         \
  static PAIR *NAME(PAIR *xs, int64_t n) {                                                     \
    enum { RUN = 8 };                                                                          \
    for (int64_t from = 0; from < n; from += RUN) {                                            \
      int64_t to = from + RUN < n ? from + RUN : n;                                            \
      for (int64_t i = from + 1; i < to; i++) {                                                \
        PAIR x = xs[i];                                                                        \
        int64_t j = i;                                                                         \
        for (; j > from && BEFORE(x.key, xs[j - 1].key); j--) xs[j] = xs[j - 1];               \
        xs[j] = x;                                                                             \
      }                                                                                        \
    }                                                                                          \
    PAIR *from = xs, *into = xs + n;                                                           \
    for (int64_t run = RUN; run < n; run *= 2) {                                               \
      for (int64_t a = 0; a < n; a += 2 * run) {                                               \
        int64_t i = a, mid = a + run < n ? a + run : n, j = mid;                               \
        int64_t to = mid + run < n ? mid + run : n, k = a;                                     \
        while (i < mid && j < to)                                                              \
          into[k++] = BEFORE(from[j].key, from[i].key) ? from[j++] : from[i++];                \
        while (i < mid) into[k++] = from[i++];                                                 \
        while (j < to) into[k++] = from[j++];                                                  \
      }                                                                                        \
      PAIR *was = from;                                                                        \
      from = into;                                                                             \
      into = was;                                                                              \
    }                                                                                          \
    return from;                                                                               \
  }

#define LESS(a, b) ((a) < (b))

// Strings, or bytes, in order as `<` puts them: byte by byte, unsigned, by the length in each one's
// header (the word before the characters), so a NUL inside one is a byte like any other.
static int text_order(const char *a, const char *b) {
  int64_t la = ((const int64_t *)a)[-2], lb = ((const int64_t *)b)[-2];
  int64_t common = la < lb ? la : lb;
  int c = common > 0 ? memcmp(a, b, (size_t)common) : 0;
  return c != 0 ? c : (la > lb) - (la < lb);
}

#define TEXT_LESS(a, b) (text_order(a, b) < 0)
#define TEXT_MORE(a, b) (text_order(a, b) > 0)

MERGE_SORT(merge_numbers, Number, LESS)
MERGE_SORT(texts_up, Text, TEXT_LESS)
MERGE_SORT(texts_down, Text, TEXT_MORE)

// A radix sort's pass puts elements at 256 places, which are far apart if there are many. Going to
// one after another costs more than gathering some for each first, and writing those at once
// (docs/design/large-pages.md). This is how many bytes at once, and from how many in all.
enum { GATHERED = 128 };
#ifndef GATHER_FROM
#define GATHER_FROM (1 << 21)
#endif

// Writes `GATHERED` bytes from `from` to `to`, which is a multiple of that. On x86-64 they go to
// memory without what's there being read first, or put in the cache. `wrote_all` is for after.
#if defined(__SSE2__) && !defined(DS_SORT_COPIES)
static void write_whole(void *to, const void *from) {
  for (int i = 0; i < GATHERED; i += 16) {
    __m128i some = _mm_loadu_si128((const __m128i *)((const char *)from + i));
    _mm_stream_si128((__m128i *)((char *)to + i), some);
  }
}
static void wrote_all(void) { _mm_sfence(); }
#else
static void write_whole(void *to, const void *from) { memcpy(to, from, GATHERED); }
static void wrote_all(void) {}
#endif

// `NAME(xs, n, flip, out, spare)`: the `n` elements at `xs` in the order of their `KEY(x)`s,
// which are of the unsigned type `UINT`, put at `out`, with `spare` as room for as many. `xs`
// is only read, unless it's `spare`. A byte that's the same in every key is passed over.
#define RADIX_SORT(NAME, ITEM, UINT, KEY)                                                      \
  static void NAME(const ITEM *xs, int64_t n, UINT flip, ITEM *out, ITEM *spare) {             \
    enum { BYTES = sizeof(UINT) };                                                             \
    int64_t counts[BYTES][256];                                                                \
    memset(counts, 0, sizeof counts);                                                          \
    for (int64_t i = 0; i < n; i++) {                                                          \
      UINT key = KEY(xs[i]);                                                                   \
      for (int b = 0; b < BYTES; b++) counts[b][(key >> (8 * b)) & 255]++;                     \
    }                                                                                          \
    UINT first = KEY(xs[0]);                                                                   \
    int passes[BYTES], count = 0;                                                              \
    for (int b = 0; b < BYTES; b++) {                                                          \
      if (counts[b][(first >> (8 * b)) & 255] != n) passes[count++] = b;                       \
    }                                                                                          \
    const ITEM *from = xs;                                                                     \
    /* So that the last pass is into `out`, where the first can choose. */                     \
    ITEM *into = count % 2 == 1 || xs == spare ? out : spare;                                  \
    for (int p = 0; p < count; p++) {                                                          \
      int shift = 8 * passes[p];                                                               \
      int64_t *places = counts[passes[p]], before = 0;                                         \
      for (int d = 0; d < 256; d++) {                                                          \
        int64_t here = places[d];                                                              \
        places[d] = before;                                                                    \
        before += here;                                                                        \
      }                                                                                        \
      if (n < GATHER_FROM / (int64_t)sizeof(ITEM)) {                                           \
        for (int64_t i = 0; i < n; i++) {                                                      \
          ITEM x = from[i];                                                                    \
          into[places[(KEY(x) >> shift) & 255]++] = x;                                         \
        }                                                                                      \
      } else {                                                                                 \
        enum { WHOLE = GATHERED / sizeof(ITEM) };                                              \
        ITEM gathered[256][WHOLE];                                                             \
        /* Each is where it will be in a whole one in memory: the first may start part way. */ \
        uint8_t start[256], end[256];                                                          \
        for (int d = 0; d < 256; d++) {                                                        \
          start[d] = end[d] = (uintptr_t)&into[places[d]] / sizeof(ITEM) % WHOLE;              \
        }                                                                                      \
        for (int64_t i = 0; i < n; i++) {                                                      \
          ITEM x = from[i];                                                                    \
          int d = (int)((KEY(x) >> shift) & 255);                                              \
          gathered[d][end[d]++] = x;                                                           \
          if (end[d] < WHOLE) continue;                                                        \
          ITEM *to = &into[places[d]];                                                         \
          if (start[d] == 0) {                                                                 \
            write_whole(to, gathered[d]);                                                      \
          } else {                                                                             \
            memcpy(to, &gathered[d][start[d]], (WHOLE - start[d]) * sizeof(ITEM));             \
          }                                                                                    \
          places[d] += WHOLE - start[d];                                                       \
          start[d] = end[d] = 0;                                                               \
        }                                                                                      \
        for (int d = 0; d < 256; d++) {                                                        \
          size_t left = end[d] - start[d];                                                     \
          memcpy(&into[places[d]], &gathered[d][start[d]], left * sizeof(ITEM));               \
        }                                                                                      \
        wrote_all();                                                                           \
      }                                                                                        \
      from = into;                                                                             \
      into = into == out ? spare : out;                                                        \
    }                                                                                          \
    if (from != out) memcpy(out, from, (size_t)n * sizeof(ITEM));                              \
  }

// `flip` turns an integer's bits into ones in order: the sign's for a signed one, as those
// below 0 have it, and all of them besides to go the other way.
#define FLIPPED(x) ((x) ^ flip)
#define PAIR_KEY(x) ((x).key ^ flip)

RADIX_SORT(radix_pairs, Number, uint64_t, PAIR_KEY)

// A float's bits in the order of the floats: the sign's bit turned round, and every bit of one
// below 0, which is less the more the rest is. `-0` goes as `0`, which it's equal to.
static uint64_t float_key(uint64_t bits) {
  uint64_t sign = UINT64_C(1) << 63;
  if (bits == sign) bits = 0;
  return bits & sign ? ~bits : bits | sign;
}
#define FLOAT_KEY(x) (float_key(x) ^ flip)

static uint32_t small_float_key(uint32_t bits) {
  uint32_t sign = UINT32_C(1) << 31;
  if (bits == sign) bits = 0;
  return bits & sign ? ~bits : bits | sign;
}
#define SMALL_FLOAT_KEY(x) (small_float_key(x) ^ flip)

// `NAME(xs, n, flip, out)`: the same, for elements that are numbers themselves, few or many,
// and in order already or not.
#define SORTED(NAME, RADIX, UINT, KEY, FEW)                                                    \
  RADIX_SORT(RADIX, UINT, UINT, KEY)                                                           \
  static void NAME(const UINT *xs, int64_t n, UINT flip, UINT *out) {                          \
    int64_t same = 1;                                                                          \
    while (same < n && KEY(xs[same - 1]) <= KEY(xs[same])) same++;                             \
    if (same >= n) {                                                                           \
      if (n > 0 && xs != out) memcpy(out, xs, (size_t)n * sizeof(UINT));                       \
    } else if (n <= FEW) {                                                                     \
      for (int64_t i = 0; i < n; i++) {                                                        \
        UINT x = xs[i], key = KEY(x);                                                          \
        int64_t j = i;                                                                         \
        for (; j > 0 && key < KEY(out[j - 1]); j--) out[j] = out[j - 1];                       \
        out[j] = x;                                                                            \
      }                                                                                        \
    } else {                                                                                   \
      UINT *spare = room(n, sizeof(UINT));                                                     \
      if (xs == out) {                                                                         \
        memcpy(spare, xs, (size_t)n * sizeof(UINT));                                           \
        xs = spare;                                                                            \
      }                                                                                        \
      RADIX(xs, n, flip, out, spare);                                                          \
      free(spare);                                                                             \
    }                                                                                          \
  }

SORTED(sorted_8, radix_8, uint8_t, FLIPPED, 32)
SORTED(sorted_16, radix_16, uint16_t, FLIPPED, 48)
SORTED(sorted_32, radix_32, uint32_t, FLIPPED, 64)
SORTED(sorted_64, radix_64, uint64_t, FLIPPED, 64)
SORTED(sorted_f32, radix_f32, uint32_t, SMALL_FLOAT_KEY, 64)
SORTED(sorted_f64, radix_f64, uint64_t, FLOAT_KEY, 64)

// The `n` integers of `bits` bits each, signed or not, at `xs`, in order at `out`.
void ds_sorted_integers(const void *xs, int32_t bits, int32_t is_signed, int64_t n,
                        bool descending, void *out) {
  uint64_t flip = (is_signed ? UINT64_C(1) << (bits - 1) : 0) ^ (descending ? ~UINT64_C(0) : 0);
  switch (bits) {
    case 8: sorted_8(xs, n, (uint8_t)flip, out); break;
    case 16: sorted_16(xs, n, (uint16_t)flip, out); break;
    case 32: sorted_32(xs, n, (uint32_t)flip, out); break;
    default: sorted_64(xs, n, flip, out);
  }
}

// The same for floats, of 32 or 64 bits. NaN, which has no place among the others, goes last
// either way.
#define SORTED_FLOATS(SORT, UINT, INFINITE)                                                    \
  {                                                                                            \
    const UINT *from = xs;                                                                     \
    UINT *into = out;                                                                          \
    int64_t nans = 0, sorted = 0;                                                              \
    for (int64_t i = 0; i < n; i++) nans += (from[i] & ((UINT)~(UINT)0 >> 1)) > (INFINITE);    \
    if (nans > 0) {                                                                            \
      int64_t last = n - nans;                                                                 \
      for (int64_t i = 0; i < n; i++) {                                                        \
        bool nan = (from[i] & ((UINT)~(UINT)0 >> 1)) > (INFINITE);                             \
        into[nan ? last++ : sorted++] = from[i];                                               \
      }                                                                                        \
      from = into;                                                                             \
    }                                                                                          \
    SORT(from, n - nans, descending ? (UINT)~(UINT)0 : 0, into);                               \
  }

void ds_sorted_floats(const void *xs, int32_t bits, int64_t n, bool descending, void *out) {
  if (bits == 32) SORTED_FLOATS(sorted_f32, uint32_t, UINT32_C(0x7f800000))
  else SORTED_FLOATS(sorted_f64, uint64_t, UINT64_C(0x7ff0000000000000))
}

// The most pairs a merge sort is as quick for.
enum { FEW_PAIRS = 96 };

// The positions of the `n` pairs at `ps`, with room for as many after them, in the order of
// their keys, put at `out`.
static void positions(Number *ps, int64_t n, double *out) {
  int64_t same = 1;
  while (same < n && ps[same - 1].key <= ps[same].key) same++;
  Number *done = ps;
  if (same < n && n <= FEW_PAIRS) {
    done = merge_numbers(ps, n);
  } else if (same < n) {
    done = ps + n;
    radix_pairs(ps, n, 0, done, ps);
  }
  for (int64_t i = 0; i < n; i++) out[i] = (double)done[i].at;
}

// The positions of the `n` numbers at `xs` in order, put at `out`, NaN's last.
void ds_sort_numbers(const double *xs, int64_t n, bool descending, double *out) {
  if (n == 0) return;
  Number *ps = room(n, 2 * sizeof(Number));
  uint64_t flip = descending ? ~UINT64_C(0) : 0;
  int64_t sorted = 0, last = n;
  for (int64_t i = 0; i < n; i++) {
    uint64_t bits;
    memcpy(&bits, &xs[i], sizeof bits);
    if (xs[i] == xs[i]) ps[sorted++] = (Number){FLOAT_KEY(bits), i};
  }
  for (int64_t i = n - 1; i >= 0; i--) {
    if (xs[i] != xs[i]) out[--last] = (double)i;
  }
  positions(ps, sorted, out);
  free(ps);
}

// The same for integers of `bits` bits each, signed or not, compared as they are: an f64
// would make some beyond 2^53 equal.
void ds_sort_integers(const void *xs, int32_t bits, int32_t is_signed, int64_t n,
                      bool descending, double *out) {
  if (n == 0) return;
  Number *ps = room(n, 2 * sizeof(Number));
  // A key is as wide as the integer, so that a radix sort needs no more passes than it has
  // bytes.
  uint64_t flip = (is_signed ? UINT64_C(1) << (bits - 1) : 0) ^ (descending ? ~UINT64_C(0) : 0);
#define KEYS(UINT)                                                                             \
  for (int64_t i = 0; i < n; i++) {                                                            \
    ps[i] = (Number){(UINT)(((const UINT *)xs)[i] ^ (UINT)flip), i};                           \
  }                                                                                            \
  break
  switch (bits) {
    case 8: KEYS(uint8_t);
    case 16: KEYS(uint16_t);
    case 32: KEYS(uint32_t);
    default: KEYS(uint64_t);
  }
#undef KEYS
  positions(ps, n, out);
  free(ps);
}

// The same for strings, in the order of their bytes, which for UTF-8 is their characters'.
void ds_sort_texts(const char *const *xs, int64_t n, bool descending, double *out) {
  if (n == 0) return;
  Text *ps = room(n, 2 * sizeof(Text));
  for (int64_t i = 0; i < n; i++) ps[i] = (Text){xs[i], i};
  Text *done = descending ? texts_down(ps, n) : texts_up(ps, n);
  for (int64_t i = 0; i < n; i++) out[i] = (double)done[i].at;
  free(ps);
}
