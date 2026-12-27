// `tensor.c` against plain loops.

#include "tensor.c"
#include <math.h>
#ifdef __x86_64__
#include "cpu.c"
#else
static int ds_ask_wide(void) { return 1; }
#endif

static int below(int n) { return rand() % n; }

// (Each in memory of just its size, so that one read or written past an end is found.)
#define PRODUCTS(NAME, MATMUL, NUMBER)                                                       \
  static int NAME(int wide, int count, int rows, int mid, int cols, int same) {              \
    int64_t step = same ? 0 : (int64_t)mid * cols, more = same ? 1 : count;                  \
    int64_t na = (int64_t)count * rows * mid, nb = more * mid * cols;                        \
    int64_t nc = (int64_t)count * rows * cols;                                               \
    NUMBER *a = malloc(na * sizeof *a + 1), *b = malloc(nb * sizeof *b + 1);                 \
    NUMBER *c = malloc(nc * sizeof *c + 1);                                                  \
    for (int64_t i = 0; i < na; i++) a[i] = below(19) - 9;                                   \
    for (int64_t i = 0; i < nb; i++) b[i] = below(19) - 9;                                   \
    for (int64_t i = 0; i < nc; i++) c[i] = NAN;                                             \
    MATMUL(wide, a, b, c, count, step, rows, mid, cols);                                     \
    int wrong = 0;                                                                           \
    for (int z = 0; z < count; z++)                                                          \
      for (int i = 0; i < rows; i++)                                                         \
        for (int j = 0; j < cols; j++) {                                                     \
          NUMBER sum = 0;                                                                    \
          for (int k = 0; k < mid; k++)                                                      \
            sum += a[((int64_t)z * rows + i) * mid + k] * b[z * step + (int64_t)k * cols + j]; \
          wrong += !(c[((int64_t)z * rows + i) * cols + j] == sum);                          \
        }                                                                                    \
    free(a), free(b), free(c);                                                               \
    return wrong;                                                                            \
  }
PRODUCTS(singles, ds_matmul_f32, float)
PRODUCTS(doubles, ds_matmul_f64, double)

// `count` numbers of `size` bytes, each with what it was before in its bytes.
static int laid(int size) {
  int32_t sizes[20], steps[20];
  int dims = below(20) == 0 ? 17 + below(4) : below(5);
  int64_t count = 1, last = 0;
  for (int d = 0; d < dims; d++) {
    sizes[d] = dims > 5 ? 1 + (below(4) == 0) : 1 + below(below(3) ? 5 : 20);
    count *= sizes[d];
  }
  if (count > 20000) return 0;
  // Either any steps, or those of a tensor with two dimensions swapped.
  int64_t step = 1;
  for (int d = dims - 1; d >= 0; d--) {
    steps[d] = step;
    step *= sizes[d];
  }
  if (below(2) && dims > 1) {
    int a = below(dims), b = below(dims);
    int32_t n = sizes[a], s = steps[a];
    sizes[a] = sizes[b], steps[a] = steps[b];
    sizes[b] = n, steps[b] = s;
  } else {
    for (int d = 0; d < dims; d++) steps[d] = below(4) ? below(30) : below(2);
  }
  for (int d = 0; d < dims; d++) last += (int64_t)(sizes[d] - 1) * steps[d];
  unsigned char *from = malloc((last + 1) * size), *to = malloc(count * size);
  for (int64_t i = 0; i < (last + 1) * size; i++) from[i] = rand();
  ds_laid(size, from, to, sizes, steps, dims);
  int places[20] = {0}, wrong = 0;
  for (int64_t i = 0; i < count; i++) {
    int64_t at = 0;
    for (int d = 0; d < dims; d++) at += (int64_t)places[d] * steps[d];
    wrong += memcmp(to + i * size, from + at * size, size) != 0;
    for (int d = dims - 1; d >= 0 && ++places[d] == sizes[d]; d--) places[d] = 0;
  }
  free(from), free(to);
  return wrong;
}

int main(void) {
  // (AVX-VNNI is nothing to these.)
  int wrong = 0, kinds = ds_ask_wide();
  kinds -= kinds > 2;
  for (int wide = 0; wide < kinds; wide++) {
    for (int n = 0; n <= 70; n++) {
      wrong += singles(wide, 1, n, n, n, 1) + doubles(wide, 1, n, n, n, 1);
    }
    for (int i = 0; i < 2000; i++) {
      int rows = 1 + below(20), mid = below(40), cols = 1 + below(70), count = 1 + below(3);
      wrong += singles(wide, count, rows, mid, cols, i % 2);
      wrong += doubles(wide, count, rows, mid, cols, i % 2);
    }
    // Deeper than a tile goes, and wider than the strips are of at a time.
    wrong += singles(wide, 1, 9, 600, 50, 1) + doubles(wide, 1, 9, 600, 50, 1);
    wrong += singles(wide, 1, 3, 300, 2100, 1) + singles(wide, 1, 11, 300, 4099, 1);
    wrong += doubles(wide, 1, 11, 300, 2047, 1);
  }
  for (int i = 0; i < 20000; i++) wrong += laid(1 << below(4));
  if (wrong) printf("%d wrong\n", wrong);
  return wrong != 0;
}
