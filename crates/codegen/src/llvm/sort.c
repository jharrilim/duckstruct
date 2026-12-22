// Sorting an array's elements (docs/design/array-methods.md), linked into a program that
// does: `sort.rs` is the program's side. The elements stay where they are; what's given is
// their positions in order, equal ones in the order they're in.
//
// A merge sort of pairs, an element and its position, so that the elements are read in turn
// rather than from all over the array.

#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
  double key;
  int64_t at;
} Number;

typedef struct {
  int64_t key;
  int64_t at;
} Integer;

typedef struct {
  const char *key;
  int64_t at;
} Text;

static void *pairs(int64_t n, size_t size) {
  void *p = malloc((size_t)n * 2 * size);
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
#define MORE(a, b) ((a) > (b))
// Strings in order as `<` puts them: byte by byte, unsigned, by the length in each one's
// header (the word before the characters), so a NUL inside one is a byte like any other.
static int text_order(const char *a, const char *b) {
  int64_t la = ((const int64_t *)a)[-2], lb = ((const int64_t *)b)[-2];
  int64_t common = la < lb ? la : lb;
  int c = common > 0 ? memcmp(a, b, (size_t)common) : 0;
  return c != 0 ? c : (la > lb) - (la < lb);
}

#define TEXT_LESS(a, b) (text_order(a, b) < 0)
#define TEXT_MORE(a, b) (text_order(a, b) > 0)

MERGE_SORT(numbers_up, Number, LESS)
MERGE_SORT(numbers_down, Number, MORE)
MERGE_SORT(integers_up, Integer, LESS)
MERGE_SORT(texts_up, Text, TEXT_LESS)
MERGE_SORT(texts_down, Text, TEXT_MORE)

// The positions of the `n` numbers at `xs` in order, put at `out`. NaN, which has no place
// among the others, goes last either way.
void ds_sort_numbers(const double *xs, int64_t n, bool descending, double *out) {
  if (n == 0) return;
  Number *ps = pairs(n, sizeof(Number));
  int64_t sorted = 0, last = n;
  for (int64_t i = 0; i < n; i++) {
    if (xs[i] == xs[i]) ps[sorted++] = (Number){xs[i], i};
  }
  for (int64_t i = n - 1; i >= 0; i--) {
    if (xs[i] != xs[i]) out[--last] = (double)i;
  }
  Number *done = descending ? numbers_down(ps, sorted) : numbers_up(ps, sorted);
  for (int64_t i = 0; i < sorted; i++) out[i] = (double)done[i].at;
  free(ps);
}

// The same for integers of `bits` bits each, signed or not, compared as they are: an f64
// would make some beyond 2^53 equal. Each is made an `int64_t` that goes with the others' as
// it does with theirs, so that one sort does for every type, either way.
void ds_sort_integers(const void *xs, int32_t bits, int32_t is_signed, int64_t n,
                      bool descending, double *out) {
  if (n == 0) return;
  Integer *ps = pairs(n, sizeof(Integer));
// `~x` is less the more `x` is.
#define KEYS(TYPE, KEY)                                                                        \
  for (int64_t i = 0; i < n; i++) {                                                            \
    TYPE x = ((const TYPE *)xs)[i];                                                            \
    int64_t key = (KEY);                                                                       \
    ps[i] = (Integer){descending ? ~key : key, i};                                             \
  }                                                                                            \
  break
  switch (is_signed ? -bits : bits) {
    case -8: KEYS(int8_t, x);
    case -16: KEYS(int16_t, x);
    case -32: KEYS(int32_t, x);
    case -64: KEYS(int64_t, x);
    case 8: KEYS(uint8_t, x);
    case 16: KEYS(uint16_t, x);
    case 32: KEYS(uint32_t, x);
    // 0 as the least `int64_t`, and the greatest as the greatest.
    case 64: KEYS(uint64_t, (int64_t)(x ^ (UINT64_C(1) << 63)));
  }
#undef KEYS
  Integer *done = integers_up(ps, n);
  for (int64_t i = 0; i < n; i++) out[i] = (double)done[i].at;
  free(ps);
}

// The same for strings, in the order of their bytes, which for UTF-8 is their characters'.
void ds_sort_texts(const char *const *xs, int64_t n, bool descending, double *out) {
  if (n == 0) return;
  Text *ps = pairs(n, sizeof(Text));
  for (int64_t i = 0; i < n; i++) ps[i] = (Text){xs[i], i};
  Text *done = descending ? texts_down(ps, n) : texts_up(ps, n);
  for (int64_t i = 0; i < n; i++) out[i] = (double)done[i].at;
  free(ps);
}
