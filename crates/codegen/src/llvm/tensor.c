// Multiplying matrices for the `tensor` module (docs/design/tensors.md), linked into a program that
// does: `tensor.rs` is the program's side.
//
// The answer is worked out in tiles, of a few rows by two registers of numbers. A tile's sums stay in
// registers while it goes down up to `DEEP` of what's added up. The numbers of the right-hand matrix that
// one goes through are copied next to each other first (a strip), unless there are too few to gain by it.
//
// It's all written for a register of any width, and made once for each kind of processor. A compiler
// makes one instruction of `s += x * y` where the processor has that.

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

// How far down a tile goes before the next: a strip of that stays in the nearest cache.
#define DEEP 256
// How many numbers across the strips are of at a time, which stay in the one after it.
#define ACROSS 2048
// The most numbers of a right-hand matrix that's read where it is.
#define FEW 4096

static inline int64_t least(int64_t a, int64_t b) { return a < b ? a : b; }

static void *room(int64_t bytes) {
  // (From where a register's worth never goes over the end of a cache line.)
  void *p = aligned_alloc(64, ((size_t)bytes + 63) / 64 * 64);
  if (!p) {
    fputs("out of memory\n", stderr);
    exit(1);
  }
  return p;
}

// `X` of each row of a tile of that many.
#define ROWS_1(X) X(0)
#define ROWS_2(X) ROWS_1(X) X(1)
#define ROWS_3(X) ROWS_2(X) X(2)
#define ROWS_4(X) ROWS_3(X) X(3)
#define ROWS_5(X) ROWS_4(X) X(4)
#define ROWS_6(X) ROWS_5(X) X(5)
#define ROWS_7(X) ROWS_6(X) X(6)
#define ROWS_8(X) ROWS_7(X) X(7)

// A row's two registers of sums. The first time down they start from 0.
#define START(i)                                                                                    \
  Wide u##i = more ? *(Wide *)(c + (i) * cols) : (Wide){0};                                         \
  Wide v##i = more ? *(Wide *)(c + (i) * cols + LANES) : (Wide){0};
#define STEP(i)                                                                                     \
  u##i += a[(i) * mid + k] * x;                                                                     \
  v##i += a[(i) * mid + k] * y;
#define FINISH(i)                                                                                   \
  *(Wide *)(c + (i) * cols) = u##i;                                                                 \
  *(Wide *)(c + (i) * cols + LANES) = v##i;

// `N` rows of the answer at `c`, from as many at `a` and the strip at `b`, whose rows are `apart`.
#define TILE(NAME, N, HAS)                                                                          \
  HAS static void NAME##_tile_##N(const NAME##_number *a, int64_t mid, const NAME##_number *b,      \
                                  int64_t apart, NAME##_number *c, int64_t cols, int64_t deep,      \
                                  int more) {                                                       \
    typedef NAME##_wide Wide;                                                                       \
    enum { LANES = sizeof(Wide) / sizeof(NAME##_number) };                                          \
    ROWS_##N(START) for (int64_t k = 0; k < deep; k++) {                                            \
      Wide x = *(Wide *)(b + k * apart), y = *(Wide *)(b + k * apart + LANES);                      \
      ROWS_##N(STEP)                                                                                \
    }                                                                                               \
    ROWS_##N(FINISH)                                                                                \
  }

#define TILES_4(NAME, HAS) TILE(NAME, 1, HAS) TILE(NAME, 2, HAS) TILE(NAME, 3, HAS) TILE(NAME, 4, HAS)
#define TILES_6(NAME, HAS) TILES_4(NAME, HAS) TILE(NAME, 5, HAS) TILE(NAME, 6, HAS)
#define TILES_8(NAME, HAS) TILES_6(NAME, HAS) TILE(NAME, 7, HAS) TILE(NAME, 8, HAS)
#define NAMES_4(NAME) NAME##_tile_1, NAME##_tile_2, NAME##_tile_3, NAME##_tile_4
#define NAMES_6(NAME) NAMES_4(NAME), NAME##_tile_5, NAME##_tile_6
#define NAMES_8(NAME) NAMES_6(NAME), NAME##_tile_7, NAME##_tile_8

// `NAME(a, b, c, rows, mid, cols)`: at `c`, whose numbers aren't set yet, the product of `rows` by `mid`
// numbers at `a` with `mid` by `cols` at `b`. Its tiles are of up to `TALL` rows, and its registers of
// `BYTES` bytes, on processors that have what `HAS` says.
#define MATMUL(NAME, NUMBER, BYTES, TALL, HAS)                                                      \
  typedef NUMBER NAME##_number;                                                                     \
  typedef NUMBER NAME##_wide __attribute__((vector_size(BYTES), aligned(sizeof(NUMBER)), may_alias)); \
  TILES_##TALL(NAME, HAS)                                                                           \
  HAS static void NAME(const NUMBER *a, const NUMBER *b, NUMBER *c, int64_t rows, int64_t mid,      \
                       int64_t cols) {                                                              \
    typedef void Tile(const NUMBER *, int64_t, const NUMBER *, int64_t, NUMBER *, int64_t, int64_t, \
                      int);                                                                         \
    static Tile *const tiles[] = {0, NAMES_##TALL(NAME)};                                           \
    enum { WIDTH = 2 * BYTES / sizeof(NUMBER) };                                                    \
    int copies = rows > TALL && mid * cols > FEW;                                                   \
    /* The last strip, which may be narrower than a tile, is always copied, with 0s after it. */    \
    int64_t across = copies ? (least(cols, ACROSS) + WIDTH - 1) / WIDTH * WIDTH : WIDTH;            \
    NUMBER *strips = copies || cols % WIDTH ? room(least(mid, DEEP) * across * sizeof(NUMBER)) : 0; \
    for (int64_t j0 = 0; j0 < cols; j0 += ACROSS) {                                                 \
      int64_t j1 = least(j0 + ACROSS, cols);                                                        \
      for (int64_t k0 = 0; k0 < mid; k0 += DEEP) {                                                  \
        int64_t deep = least(DEEP, mid - k0);                                                       \
        for (int64_t j = copies ? j0 : j1 - (j1 - j0) % WIDTH; j < j1; j += WIDTH) {                \
          NUMBER *to = strips + (copies ? (j - j0) * deep : 0);                                     \
          int64_t width = least(WIDTH, j1 - j);                                                     \
          for (int64_t k = 0; k < deep; k++, to += WIDTH) {                                         \
            const NUMBER *from = b + (k0 + k) * cols + j;                                           \
            if (width == WIDTH) {                                                                   \
              memcpy(to, from, WIDTH * sizeof(NUMBER));                                             \
            } else {                                                                                \
              for (int64_t l = 0; l < WIDTH; l++) to[l] = l < width ? from[l] : 0;                  \
            }                                                                                       \
          }                                                                                         \
        }                                                                                           \
        for (int64_t i = 0; i < rows; i += TALL) {                                                  \
          int64_t tall = least(TALL, rows - i);                                                     \
          Tile *tile = tiles[tall];                                                                 \
          for (int64_t j = j0; j < j1; j += WIDTH) {                                                \
            const NUMBER *from = a + i * mid + k0;                                                  \
            NUMBER *to = c + i * cols + j;                                                          \
            int64_t width = least(WIDTH, j1 - j);                                                   \
            int copied = copies || width < WIDTH;                                                   \
            const NUMBER *strip =                                                                   \
                !copied ? b + k0 * cols + j : strips + (copies ? (j - j0) * deep : 0);              \
            if (width == WIDTH) {                                                                   \
              tile(from, mid, strip, copied ? WIDTH : cols, to, cols, deep, k0 > 0);                \
              continue;                                                                             \
            }                                                                                       \
            NUMBER part[TALL * WIDTH];                                                              \
            if (k0 > 0)                                                                             \
              for (int64_t r = 0; r < tall; r++)                                                    \
                for (int64_t l = 0; l < WIDTH; l++)                                                 \
                  part[r * WIDTH + l] = l < width ? to[r * cols + l] : 0;                           \
            tile(from, mid, strip, WIDTH, part, WIDTH, deep, k0 > 0);                               \
            for (int64_t r = 0; r < tall; r++)                                                      \
              for (int64_t l = 0; l < width; l++) to[r * cols + l] = part[r * WIDTH + l];           \
          }                                                                                         \
        }                                                                                           \
      }                                                                                             \
    }                                                                                               \
    free(strips);                                                                                   \
  }

#ifdef __x86_64__
MATMUL(f32_128, float, 16, 6, )
MATMUL(f64_128, double, 16, 6, )
#define AVX2 __attribute__((target("avx2,fma")))
MATMUL(f32_256, float, 32, 6, AVX2)
MATMUL(f64_256, double, 32, 6, AVX2)
#define AVX512 __attribute__((target("avx512f,avx512dq,avx512bw,avx512vl,avx2,fma")))
MATMUL(f32_512, float, 64, 8, AVX512)
MATMUL(f64_512, double, 64, 8, AVX512)
#else
// (ARM's have 32 registers, of 128 bits.)
MATMUL(f32_128, float, 16, 8, )
MATMUL(f64_128, double, 16, 8, )
#define f32_256 f32_128
#define f64_256 f64_128
#define f32_512 f32_128
#define f64_512 f64_128
#endif

// `count` products, one after another at `c`, whose numbers aren't set yet: each of `rows` by `mid`
// numbers from `a` with `mid` by `cols` from `b`, where the next is `step` further. `wide` is 0 for a
// processor with no more than all have, 1 with AVX2 and FMA, and 2 with AVX-512 too.
#define FOR_EACH_KIND(NAME, T, NUMBER)                                                              \
  void NAME(int wide, const NUMBER *a, const NUMBER *b, NUMBER *c, int64_t count, int64_t step,     \
            int64_t rows, int64_t mid, int64_t cols) {                                              \
    if (rows == 0 || cols == 0) return;                                                             \
    if (mid == 0) {                                                                                 \
      for (int64_t i = 0; i < count * rows * cols; i++) c[i] = 0;                                   \
      return;                                                                                       \
    }                                                                                               \
    /* (The widest with a whole tile across: one that's mostly not used is slower.) */              \
    int64_t across = cols * (int64_t)sizeof(NUMBER);                                                \
    for (; count > 0; count--, a += rows * mid, b += step, c += rows * cols)                        \
      (wide == 2 && across >= 128  ? T##_512                                                        \
       : wide >= 1 && across >= 64 ? T##_256                                                        \
                                   : T##_128)(a, b, c, rows, mid, cols);                            \
  }
FOR_EACH_KIND(ds_matmul_f32, f32, float)
FOR_EACH_KIND(ds_matmul_f64, f64, double)

// Copying to another shape: a transpose, some of a tensor, or one that's repeated.

// `m` rows by `n` columns at `to`, of the columns at `from`, which start `apart` from each other: a few
// rows of a few at a time, so that what's read of a cache line is still there when the rest of it is.
#define TURN(NAME, NUMBER)                                                                          \
  static void NAME(const NUMBER *restrict from, int64_t apart, NUMBER *restrict to, int64_t m,      \
                   int64_t n) {                                                                     \
    enum { SIDE = 8 };                                                                              \
    int64_t i0 = 0;                                                                                 \
    for (; i0 + SIDE <= m; i0 += SIDE) {                                                            \
      int64_t j0 = 0;                                                                               \
      for (; j0 + SIDE <= n; j0 += SIDE)                                                            \
        for (int64_t j = j0; j < j0 + SIDE; j++)                                                    \
          for (int64_t i = i0; i < i0 + SIDE; i++) to[i * n + j] = from[j * apart + i];             \
      for (; j0 < n; j0++)                                                                          \
        for (int64_t i = i0; i < i0 + SIDE; i++) to[i * n + j0] = from[j0 * apart + i];             \
    }                                                                                               \
    for (; i0 < m; i0++)                                                                            \
      for (int64_t j = 0; j < n; j++) to[i0 * n + j] = from[j * apart + i0];                        \
  }

// Of numbers of 4 bytes, in registers of 4 of them. (gcc has this since 12.)
#if defined(__clang__) || __GNUC__ >= 12
typedef uint32_t four __attribute__((vector_size(16)));
static inline four four_at(const uint32_t *from) {
  four x;
  memcpy(&x, from, sizeof x);
  return x;
}
static void turn_4(const uint32_t *restrict from, int64_t apart, uint32_t *restrict to, int64_t m,
                   int64_t n) {
  int64_t whole_m = m - m % 4, whole_n = n - n % 4;
  // (8 rows at a time, so that a cache line at `from` is mostly used up while it's there.)
  for (int64_t i0 = 0; i0 < whole_m; i0 += 8)
    for (int64_t j = 0; j < whole_n; j += 4)
      for (int64_t i = i0; i < least(i0 + 8, whole_m); i += 4) {
        const uint32_t *at = from + j * apart + i;
        four a = four_at(at), b = four_at(at + apart);
        four c = four_at(at + 2 * apart), d = four_at(at + 3 * apart);
        four ab = __builtin_shufflevector(a, b, 0, 4, 1, 5);
        four cd = __builtin_shufflevector(c, d, 0, 4, 1, 5);
        four ab2 = __builtin_shufflevector(a, b, 2, 6, 3, 7);
        four cd2 = __builtin_shufflevector(c, d, 2, 6, 3, 7);
        four rows[4] = {__builtin_shufflevector(ab, cd, 0, 1, 4, 5),
                        __builtin_shufflevector(ab, cd, 2, 3, 6, 7),
                        __builtin_shufflevector(ab2, cd2, 0, 1, 4, 5),
                        __builtin_shufflevector(ab2, cd2, 2, 3, 6, 7)};
        for (int r = 0; r < 4; r++) memcpy(to + (i + r) * n + j, &rows[r], sizeof rows[r]);
      }
  for (int64_t i = 0; i < whole_m; i++)
    for (int64_t j = whole_n; j < n; j++) to[i * n + j] = from[j * apart + i];
  for (int64_t i = whole_m; i < m; i++)
    for (int64_t j = 0; j < n; j++) to[i * n + j] = from[j * apart + i];
}
#else
TURN(turn_4, uint32_t)
#endif

// `NAME(from, to, sizes, steps, dims)`: at `to`, one after another, what's in a tensor of `sizes` whose
// numbers are `steps` from each other in `from` in each dimension.
#define LAY(NAME, NUMBER, TURN)                                                                     \
  static NUMBER *NAME(const NUMBER *from, NUMBER *restrict to, const int64_t *sizes,                \
                      const int64_t *steps, int dims) {                                             \
    int64_t n = dims > 0 ? sizes[0] : 1, step = dims > 0 ? steps[0] : 1;                            \
    /* Rows that lie together, as those of a stack with two dimensions swapped. */                  \
    if (dims == 2 && steps[1] == 1) {                                                               \
      int64_t each = sizes[1];                                                                      \
      for (int64_t i = 0; i < n; i++, from += step, to += each) {                                   \
        int64_t j = 0;                                                                              \
        for (; j + 8 <= each; j += 8) memcpy(to + j, from + j, 8 * sizeof(NUMBER));                 \
        for (; j < each; j++) to[j] = from[j];                                                      \
      }                                                                                             \
      return to;                                                                                    \
    }                                                                                               \
    if (dims > 2 || (dims == 2 && step != 1)) {                                                     \
      for (int64_t i = 0; i < n; i++) to = NAME(from + i * step, to, sizes + 1, steps + 1, dims - 1); \
      return to;                                                                                    \
    }                                                                                               \
    if (dims == 2) {                                                                                \
      TURN(from, steps[1], to, n, sizes[1]);                                                        \
      return to + n * sizes[1];                                                                     \
    }                                                                                               \
    if (step == 1) {                                                                                \
      for (int64_t i = 0; i < n; i++) to[i] = from[i];                                              \
    } else if (step == 0) {                                                                         \
      NUMBER x = *from;                                                                             \
      for (int64_t i = 0; i < n; i++) to[i] = x;                                                    \
    } else {                                                                                        \
      for (int64_t i = 0; i < n; i++) to[i] = from[i * step];                                       \
    }                                                                                               \
    return to + n;                                                                                  \
  }
TURN(turn_1, uint8_t)
TURN(turn_2, uint16_t)
TURN(turn_8, uint64_t)
LAY(lay_1, uint8_t, turn_1)
LAY(lay_2, uint16_t, turn_2)
LAY(lay_4, uint32_t, turn_4)
LAY(lay_8, uint64_t, turn_8)

// The same for numbers of `size` bytes, some of which there have to be.
void ds_laid(int size, const void *from, void *to, const int32_t *sizes, const int32_t *steps,
             int64_t dims) {
  int64_t few_sizes[16], few_steps[16];
  int64_t *n = dims > 16 ? room(dims * 16) : few_sizes, *step = dims > 16 ? n + dims : few_steps;
  int left = 0;
  // Dimensions that lie together are one, and one of 1 is none.
  for (int64_t d = 0; d < dims; d++) {
    if (sizes[d] == 1) continue;
    if (left > 0 && step[left - 1] == (int64_t)sizes[d] * steps[d]) {
      n[left - 1] *= sizes[d];
      step[left - 1] = steps[d];
    } else {
      n[left] = sizes[d];
      step[left++] = steps[d];
    }
  }
  if (size == 8)
    lay_8(from, to, n, step, left);
  else if (size == 4)
    lay_4(from, to, n, step, left);
  else if (size == 2)
    lay_2(from, to, n, step, left);
  else
    lay_1(from, to, n, step, left);
  if (dims > 16) free(n);
}
