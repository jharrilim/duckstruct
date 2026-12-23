// A test of `sort.c`, run by `llvm_sorts_match_qsort` in `tests.rs`: numbers of every width, few
// and many, against the C library's `qsort`. It's built with `GATHER_FROM` 0 too, so that the way
// for many elements is taken for a few.

#include "sort.c"

#define CHECK(is)                                                                       \
  do {                                                                                  \
    if (!(is)) {                                                                        \
      fprintf(stderr, "sort_test.c:%d: not so: %s (%d bits, n %d, spread %d, off %d)\n", \
              __LINE__, #is, bits, (int)n, spread, off);                                \
      exit(1);                                                                          \
    }                                                                                   \
  } while (0)

static uint64_t seed = 42;
static uint64_t random_bits(void) {
  seed = seed * 6364136223846793005u + 1442695040888963407u;
  return seed ^ seed >> 29;
}

#define ORDER(TYPE)                                                                     \
  static int order_##TYPE(const void *a, const void *b) {                               \
    TYPE x = *(const TYPE *)a, y = *(const TYPE *)b;                                    \
    return (x > y) - (x < y);                                                           \
  }
ORDER(int8_t)
ORDER(int16_t)
ORDER(int32_t)
ORDER(int64_t)

// Random numbers: any at all, only ones below 0x300 (two places in a pass), or all alike but one.
static void test(int bits, int (*order)(const void *, const void *), int64_t n, int spread, int off) {
  size_t size = (size_t)bits / 8, bytes = (size_t)n * size;
  // (`off` elements in, so that what's sorted into starts at each place in a whole piece.)
  char *xs = room(n + 1, size), *right = room(n + 1, size);
  char *all = room(n + off + 1, size), *out = all + (size_t)off * size;
  double *at = room(n + 1, sizeof(double));
  for (int64_t i = 0; i < n; i++) {
    uint64_t x = random_bits();
    if (spread == 1) x %= 0x300;
    if (spread == 2) x = i == n / 2;
    memcpy(xs + (size_t)i * size, &x, size);
  }
  memcpy(right, xs, bytes);
  qsort(right, (size_t)n, size, order);
  ds_sorted_integers(xs, bits, 1, n, false, out);
  CHECK(memcmp(out, right, bytes) == 0);
  // In place, and the other way.
  memcpy(out, xs, bytes);
  ds_sorted_integers(out, bits, 1, n, true, out);
  for (int64_t i = 0; i < n; i++) {
    CHECK(memcmp(out + (size_t)i * size, right + (size_t)(n - 1 - i) * size, size) == 0);
  }
  // Positions: each element's, with equal ones in the order they were in.
  ds_sort_integers(xs, bits, 1, n, false, at);
  for (int64_t i = 0; i < n; i++) {
    const char *x = xs + (size_t)at[i] * size;
    CHECK(memcmp(x, right + (size_t)i * size, size) == 0);
    CHECK(i == 0 || at[i - 1] < at[i] || memcmp(x, xs + (size_t)at[i - 1] * size, size) != 0);
  }
  free(xs);
  free(right);
  free(all);
  free(at);
}

int main(void) {
  const int64_t sizes[] = {0, 1, 2, 65, 97, 127, 128, 129, 255, 1000, 4096, 5001, 150000};
  for (size_t s = 0; s < sizeof sizes / sizeof sizes[0]; s++) {
    for (int spread = 0; spread < 3; spread++) {
      for (int off = 0; off < (sizes[s] > 200 ? 3 : 17); off++) {
        test(8, order_int8_t, sizes[s], spread, off);
        test(16, order_int16_t, sizes[s], spread, off);
        test(32, order_int32_t, sizes[s], spread, off);
        test(64, order_int64_t, sizes[s], spread, off);
      }
    }
  }
}
