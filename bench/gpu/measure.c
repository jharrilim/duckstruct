// Times what a GPU would do for `Tensor` (docs/design/gpu.md, step 0): see README.md.
//
// It loads the NVIDIA driver, and cuBLAS if there is one, as a Duckstruct program would, and compares with
// what the `tensor` module does now on one core. Every answer is checked against the processor's too.

#define _GNU_SOURCE
#include <dlfcn.h>
#include <glob.h>
#include <math.h>
#include <stdarg.h>
#include <time.h>

#include "../../crates/codegen/src/llvm/tensor.c"
#include "exp.h"

static const char KERNELS[] =
#include "kernels.h"
    ;

// ---- The driver ----

typedef uint64_t Ptr;  // on the card
typedef struct Stream *Stream;
typedef struct Function *Function;

// (Its names and numbers are those of NVIDIA's `cuda.h`.)
#define DRIVER(X)                                                                                   \
  X(cuInit, (unsigned))                                                                             \
  X(cuDriverGetVersion, (int *))                                                                    \
  X(cuDeviceGet, (int *, int))                                                                      \
  X(cuDeviceGetName, (char *, int, int))                                                            \
  X(cuDeviceGetAttribute, (int *, int, int))                                                        \
  X(cuDevicePrimaryCtxRetain, (void **, int))                                                       \
  X(cuCtxSetCurrent, (void *))                                                                      \
  X(cuModuleLoadDataEx, (void **, const void *, unsigned, int *, void **))                          \
  X(cuModuleGetFunction, (Function *, void *, const char *))                                        \
  X(cuLaunchKernel, (Function, unsigned, unsigned, unsigned, unsigned, unsigned, unsigned, unsigned, \
                     Stream, void **, void **))                                                     \
  X(cuStreamCreate, (Stream *, unsigned))                                                           \
  X(cuStreamSynchronize, (Stream))                                                                  \
  X(cuMemGetInfo_v2, (size_t *, size_t *))                                                          \
  X(cuMemAlloc_v2, (Ptr *, size_t))                                                                 \
  X(cuMemFree_v2, (Ptr))                                                                            \
  X(cuMemAllocHost_v2, (void **, size_t))                                                           \
  X(cuMemcpyHtoDAsync_v2, (Ptr, const void *, size_t, Stream))                                      \
  X(cuMemcpyDtoHAsync_v2, (void *, Ptr, size_t, Stream))
// What older drivers, and some systems, don't have.
#define POOL(X)                                                                                     \
  X(cuMemAllocAsync, (Ptr *, size_t, Stream))                                                       \
  X(cuMemFreeAsync, (Ptr, Stream))                                                                  \
  X(cuDeviceGetDefaultMemPool, (void **, int))                                                      \
  X(cuMemPoolSetAttribute, (void *, int, void *))
#define DECLARE(NAME, ARGS) static int(*NAME) ARGS;
DRIVER(DECLARE)
POOL(DECLARE)
static int (*cuGetErrorName)(int, const char **);

enum { MULTIPROCESSORS = 16, OWN_DRIVER = 35, MAJOR = 75, MINOR = 76, HAS_POOLS = 119 };
enum { ERROR_LOG = 5, ERROR_LOG_BYTES = 6, RELEASE_THRESHOLD = 4 };

static void stop(const char *what, const char *why) {
  printf("\n%s: %s\n", what, why);
  exit(1);
}

static void check(int code, const char *what) {
  if (code == 0) return;
  const char *name = "?";
  char text[64];
  if (cuGetErrorName) cuGetErrorName(code, &name);
  snprintf(text, sizeof text, "error %d (%s)", code, name);
  stop(what, text);
}
#define CHECK(CALL) check(CALL, #CALL)

static void load_driver(void) {
  void *lib = dlopen("libcuda.so.1", RTLD_NOW);
  if (!lib) lib = dlopen("/usr/lib/wsl/lib/libcuda.so.1", RTLD_NOW);
  if (!lib) stop("There's no NVIDIA driver", "libcuda.so.1 isn't there");
#define LOAD(NAME, ARGS)                                                                            \
  if (!(NAME = (int(*) ARGS)dlsym(lib, #NAME))) stop("The driver is too old, it has no", #NAME);
#define LOAD_IF(NAME, ARGS) NAME = (int(*) ARGS)dlsym(lib, #NAME);
  DRIVER(LOAD)
  POOL(LOAD_IF)
  cuGetErrorName = (int (*)(int, const char **))dlsym(lib, "cuGetErrorName");
}

// ---- cuBLAS ----

static void *blas;
static int (*sgemm)(void *, int, int, int, int, int, const float *, Ptr, int, Ptr, int, const float *, Ptr,
                    int);
static int (*sgemm_many)(void *, int, int, int, int, int, const float *, Ptr, int, long long, Ptr, int,
                         long long, const float *, Ptr, int, long long, int);

static void *open_matching(const char *pattern, char *found, size_t size) {
  glob_t files;
  void *lib = NULL;
  if (glob(pattern, GLOB_TILDE, NULL, &files) == 0) {
    for (size_t i = files.gl_pathc; i-- > 0 && !lib;) {
      lib = dlopen(files.gl_pathv[i], RTLD_NOW);
      if (lib) snprintf(found, size, "%s", strrchr(files.gl_pathv[i], '/') + 1);
    }
  }
  globfree(&files);
  return lib;
}

static void load_blas(Stream stream) {
  static const char *const names[] = {"libcublas.so.13", "libcublas.so.12", "libcublas.so.11", "libcublas.so"};
  static const char *const places[] = {
      "~/cublas/nvidia/*/lib/libcublas.so.*",
      "/usr/local/cuda*/lib64/libcublas.so.*",
      "/opt/cuda/lib64/libcublas.so.*",
      "~/.local/lib/python3*/site-packages/nvidia/*/lib/libcublas.so.*",
      "/usr/lib/python3*/site-packages/nvidia/*/lib/libcublas.so.*",
      "/usr/local/lib/python3*/*-packages/nvidia/*/lib/libcublas.so.*",
  };
  char found[256] = "";
  const char *asked = getenv("CUBLAS");
  void *lib = asked ? open_matching(asked, found, sizeof found) : NULL;
  if (asked && !lib) stop("CUBLAS is set, but it can't be loaded", asked);
  for (size_t i = 0; i < sizeof names / sizeof *names && !lib; i++)
    if ((lib = dlopen(names[i], RTLD_NOW))) snprintf(found, sizeof found, "%s", names[i]);
  for (size_t i = 0; i < sizeof places / sizeof *places && !lib; i++)
    lib = open_matching(places[i], found, sizeof found);
  if (!lib) {
    printf("cuBLAS     not found (see README.md)\n");
    return;
  }
  int (*create)(void **) = (int (*)(void **))dlsym(lib, "cublasCreate_v2");
  int (*set_stream)(void *, Stream) = (int (*)(void *, Stream))dlsym(lib, "cublasSetStream_v2");
  *(void **)&sgemm = dlsym(lib, "cublasSgemm_v2");
  *(void **)&sgemm_many = dlsym(lib, "cublasSgemmStridedBatched");
  int code = -1;
  if (create && set_stream && sgemm && sgemm_many) code = create(&blas);
  if (code == 0) code = set_stream(blas, stream);
  if (code != 0) blas = NULL;
  printf("cuBLAS     %s%s\n", found, blas ? "" : ", which wouldn't start");
}

// ---- Running and timing ----

static Stream stream;
static Function f_nothing, f_map, f_add, f_scale, f_merged, f_matmul;
static int pool, wide, wrong;

static double now(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return t.tv_sec + t.tv_nsec * 1e-9;
}

static void done(void) { CHECK(cuStreamSynchronize(stream)); }

#define ARGS(...) (void *[]){__VA_ARGS__}
static void each(Function f, unsigned n, void **args) {
  check(cuLaunchKernel(f, (n + 255) / 256, 1, 1, 256, 1, 1, 0, stream, args, NULL), "starting a kernel");
}

typedef struct {
  unsigned stacks, rows, mid, cols;
} Shape;
static size_t size_a(Shape s) { return (size_t)s.stacks * s.rows * s.mid; }
static size_t size_b(Shape s) { return (size_t)s.stacks * s.mid * s.cols; }
static size_t size_c(Shape s) { return (size_t)s.stacks * s.rows * s.cols; }

static void product_ours(Ptr a, Ptr b, Ptr c, Shape s) {
  unsigned step = s.mid * s.cols;
  check(cuLaunchKernel(f_matmul, (s.cols + 63) / 64, (s.rows + 63) / 64, s.stacks, 256, 1, 1, 0, stream,
                       ARGS(&a, &b, &c, &step, &s.rows, &s.mid, &s.cols), NULL),
        "starting matmul");
}

// (cuBLAS has columns where we have rows. So it's given the transposes: C' = B' A'.)
static void product_blas(Ptr a, Ptr b, Ptr c, Shape s) {
  static const float one = 1, none = 0;
  int m = s.cols, n = s.rows, k = s.mid;
  int code = s.stacks == 1 ? sgemm(blas, 0, 0, m, n, k, &one, b, m, a, k, &none, c, m)
                           : sgemm_many(blas, 0, 0, m, n, k, &one, b, m, (long long)k * m, a, k,
                                        (long long)n * k, &none, c, m, (long long)n * m, s.stacks);
  if (code) stop("cuBLAS", "a product failed");
}

// The quickest of 5 times what `RUN` takes, in seconds. Each does it often enough to take 5 ms, and waits
// for the card once at the end (`AFTER`).
#define BEST(OUT, RUN, AFTER)                                                                       \
  do {                                                                                              \
    double best = 1e9;                                                                              \
    int64_t times = 1;                                                                              \
    RUN;                                                                                            \
    AFTER;                                                                                          \
    for (int round = 0; round < 5;) {                                                               \
      double start = now();                                                                         \
      for (int64_t r = 0; r < times; r++) RUN;                                                      \
      AFTER;                                                                                        \
      double took = now() - start;                                                                  \
      if (took < 0.005 && times < 20000) {                                                          \
        times *= took < 0.0005 ? 8 : 2;                                                             \
        continue;                                                                                   \
      }                                                                                             \
      if (took / times < best) best = took / times;                                                 \
      round++;                                                                                      \
      if (took > 0.5) break;                                                                        \
    }                                                                                               \
    OUT = best;                                                                                     \
  } while (0)

static const char *time_of(double s) {
  static char texts[16][24];
  static int next;
  char *text = texts[next++ % 16];
  if (s < 0)
    snprintf(text, 24, "-");
  else if (s < 1e-3)
    snprintf(text, 24, "%.1f us", s * 1e6);
  else
    snprintf(text, 24, s < 1 ? "%.2f ms" : "%.0f ms", s * 1e3);
  return text;
}

static const char *bytes_of(size_t n) {
  static char texts[4][24];
  static int next;
  char *text = texts[next++ % 4];
  if (n < 1 << 20)
    snprintf(text, 24, "%zu KB", n >> 10);
  else
    snprintf(text, 24, "%zu MB", n >> 20);
  return text;
}

// Whether what's at `there` on the card is what the processor made of the same.
static void compare(const char *what, Ptr there, const float *here, size_t n) {
  float *got = malloc(n * sizeof(float));
  CHECK(cuMemcpyDtoHAsync_v2(got, there, n * sizeof(float), stream));
  done();
  double most = 0;
  size_t off = 0, first = 0;
  for (size_t i = 0; i < n; i++)
    if (fabs(here[i]) > most) most = fabs(here[i]);
  for (size_t i = 0; i < n; i++)
    if (!(fabs((double)got[i] - here[i]) <= most * 1e-4) && off++ == 0) first = i;
  if (off) {
    printf("  WRONG: %zu of %zu of %s, as number %zu: %g for %g\n", off, n, what, first, got[first],
           here[first]);
    wrong++;
  }
  free(got);
}

// Puts something else where an answer goes, so that a kernel that writes nothing is found out.
static void spoil(Ptr x, Ptr z, unsigned n) {
  float by = 1e9f;
  each(f_scale, n, ARGS(&x, &z, &by, &n));
}

static Ptr take(size_t numbers) {
  Ptr p;
  CHECK(cuMemAlloc_v2(&p, numbers * sizeof(float)));
  return p;
}

// ---- What's measured ----

static void starts(Ptr x, Ptr y) {
  double queued, waited, small;
  void **args = ARGS(&x);
  BEST(queued, each(f_nothing, 1, args), done());
  BEST(waited, (each(f_nothing, 1, args), done()), );
  unsigned n = 1000;
  BEST(small, (each(f_map, n, ARGS(&x, &y, &n)), done()), );
  printf("\nStarting a kernel\n");
  printf("  one that does nothing, many in a row    %10s\n", time_of(queued));
  printf("  the same, waiting for each              %10s\n", time_of(waited));
  printf("  `map` of 1,000 numbers, waiting         %10s\n", time_of(small));
}

static void memory(Ptr x) {
  printf("\nTaking memory and letting go of it, with a kernel between\n");
  printf("  %-10s %12s %12s\n", "", "from system", "from pool");
  for (size_t size = 4 << 10; size <= 64 << 20; size <<= 7) {
    double system, pooled = -1;
    Ptr p;
    void **args = ARGS(&x);
    BEST(system, (check(cuMemAlloc_v2(&p, size), "cuMemAlloc"), each(f_nothing, 1, args),
                  check(cuMemFree_v2(p), "cuMemFree")), done());
    if (pool)
      BEST(pooled, (check(cuMemAllocAsync(&p, size, stream), "cuMemAllocAsync"), each(f_nothing, 1, args),
                    check(cuMemFreeAsync(p, stream), "cuMemFreeAsync")), done());
    printf("  %-10s %12s %12s\n", bytes_of(size), time_of(system), time_of(pooled));
  }
}

static void copies(Ptr x, float *here, size_t most) {
  float *pinned = NULL;
  CHECK(cuMemAllocHost_v2((void **)&pinned, most));
  memset(pinned, 0, most);
  printf("\nCopying, waiting for each\n");
  printf("  %-10s %12s %12s %14s %14s\n", "", "to the card", "back", "to, pinned", "back, pinned");
  for (size_t size = 4 << 10; size <= most; size <<= 4) {
    double t[4];
    BEST(t[0], (check(cuMemcpyHtoDAsync_v2(x, here, size, stream), "copying"), done()), );
    BEST(t[1], (check(cuMemcpyDtoHAsync_v2(here, x, size, stream), "copying"), done()), );
    BEST(t[2], (check(cuMemcpyHtoDAsync_v2(x, pinned, size, stream), "copying"), done()), );
    BEST(t[3], (check(cuMemcpyDtoHAsync_v2(pinned, x, size, stream), "copying"), done()), );
    printf("  %-10s %12s %12s %14s %14s\n", bytes_of(size), time_of(t[0]), time_of(t[1]), time_of(t[2]),
           time_of(t[3]));
  }
}

static void core_map(const float *restrict x, float *restrict y, size_t n) {
  for (size_t i = 0; i < n; i++) y[i] = exp_f32(x[i]) * 2.0f + 1.0f;
}
static void core_add(const float *restrict x, const float *restrict y, float *restrict z, size_t n) {
  for (size_t i = 0; i < n; i++) z[i] = x[i] + y[i];
}
static void core_merged(const float *restrict x, const float *restrict y, float *restrict z, float by,
                        size_t n) {
  for (size_t i = 0; i < n; i++) z[i] = exp_f32(x[i] * by + y[i]) * 2.0f + 1.0f;
}

static void by_number(Ptr x, Ptr y, Ptr z, const float *hx, const float *hy, float *hz, unsigned most) {
  printf("\nNumber by number, many in a row (one core | the card)\n");
  printf("  %-11s %10s | %-10s %10s | %-10s %10s %10s\n", "", "map core", "map card", "add core",
         "add card", "3 steps", "merged");
  for (unsigned n = 1000; n <= most; n *= 10) {
    float by = 0.5f;
    double cm, gm, ca, ga, three, one;
    BEST(cm, core_map(hx, hz, n), );
    spoil(x, z, n);
    BEST(gm, each(f_map, n, ARGS(&x, &z, &n)), done());
    compare("map", z, hz, n);
    BEST(ca, core_add(hx, hy, hz, n), );
    spoil(x, z, n);
    BEST(ga, each(f_add, n, ARGS(&x, &y, &z, &n)), done());
    compare("add", z, hz, n);
    spoil(x, z, n);
    BEST(three, (each(f_scale, n, ARGS(&x, &z, &by, &n)), each(f_add, n, ARGS(&z, &y, &z, &n)),
                 each(f_map, n, ARGS(&z, &z, &n))), done());
    core_merged(hx, hy, hz, by, n);
    compare("three steps", z, hz, n);
    spoil(x, z, n);
    BEST(one, each(f_merged, n, ARGS(&x, &y, &z, &by, &n)), done());
    compare("merged", z, hz, n);
    printf("  %-11u %10s | %-10s %10s | %-10s %10s %10s\n", n, time_of(cm), time_of(gm), time_of(ca),
           time_of(ga), time_of(three), time_of(one));
  }
}

static void core_product(const float *a, const float *b, float *c, Shape s) {
  ds_matmul_f32(wide, a, b, c, s.stacks, (int64_t)s.mid * s.cols, s.rows, s.mid, s.cols);
}

static void products(Ptr x, Ptr y, Ptr z, const float *hx, const float *hy, float *hz, size_t most) {
  static const Shape shapes[] = {
      {1, 16, 16, 16},       {1, 64, 64, 64},       {1, 256, 256, 256},   {1, 1024, 1024, 1024},
      {1, 4096, 4096, 4096}, {1, 1000, 1001, 1003},
      // The example's, and those of one 4 times as wide with 8 times as many names in a step.
      {128, 12, 12, 16},     {1, 384, 64, 64},      {1, 384, 64, 256},
      {1024, 12, 12, 64},    {1, 3072, 256, 256},   {1, 3072, 256, 1024},
  };
  printf("\nmatmul, many in a row\n");
  printf("  %-24s %10s %10s %10s %18s\n", "", "one core", "cuBLAS", "ours", "GFLOPS (blas, ours)");
  for (size_t i = 0; i < sizeof shapes / sizeof *shapes; i++) {
    Shape s = shapes[i];
    if (size_a(s) > most || size_b(s) > most || size_c(s) > most) continue;
    double core, theirs = -1, ours;
    BEST(core, core_product(hx, hy, hz, s), );
    if (blas) {
      spoil(x, z, size_c(s));
      BEST(theirs, product_blas(x, y, z, s), done());
      compare("matmul by cuBLAS", z, hz, size_c(s));
    }
    spoil(x, z, size_c(s));
    BEST(ours, product_ours(x, y, z, s), done());
    compare("matmul by ours", z, hz, size_c(s));
    char name[40];
    int at = s.stacks > 1 ? snprintf(name, sizeof name, "%u of ", s.stacks) : 0;
    snprintf(name + at, sizeof name - at, "%u x %u x %u", s.rows, s.mid, s.cols);
    double work = 2.0 * size_a(s) * s.cols / 1e9;
    printf("  %-24s %10s %10s %10s %9.0f %8.0f\n", name, time_of(core), time_of(theirs), time_of(ours),
           blas ? work / theirs : 0, work / ours);
  }
}

// ---- A step of examples/language-model ----

// How many operations of what kind one does, for `B` letters in all, a width of `W`, and 4 heads. (As
// counted in a run, but for which of the operations number by number takes one tensor and which two.)
typedef struct {
  int times;
  Shape shape;
} Products;
typedef struct {
  int times;
  unsigned numbers;
} Numbers;

typedef struct {
  Products products[10];
  Numbers numbers[9], moved[7];
} Step;

static Step step_of(unsigned names, unsigned W) {
  unsigned B = names * 12, P = W / 4, stacks = names * 4;
  return (Step){
      {{16, {1, B, W, W}},     {8, {stacks, 12, 12, P}}, {8, {1, W, B, W}},     {4, {stacks, 12, P, 12}},
       {4, {1, B, W, 4 * W}},  {4, {1, B, 4 * W, W}},    {4, {1, W, B, 4 * W}}, {2, {1, B, 27, W}},
       {2, {1, W, B, 27}},     {1, {1, B, W, 27}}},
      {{10, B}, {11, 12 * W}, {22, 27 * W}, {88, W * W}, {8, B * 27}, {44, 4 * W * W}, {18, stacks * 144},
       {43, B * W}, {6, 4 * B * W}},
      {{1, 27 * W}, {8, W * W}, {7, B * 27}, {4, 4 * W * W}, {18, stacks * 144}, {58, B * W}, {2, 4 * B * W}},
  };
}

// Memory for an answer, as `Tensor`'s methods would take it.
static Ptr room_for(size_t numbers, Ptr other) {
  if (!pool) return other;
  Ptr p;
  check(cuMemAllocAsync(&p, numbers * sizeof(float), stream), "cuMemAllocAsync");
  return p;
}
static void let_go(Ptr p) {
  if (pool) check(cuMemFreeAsync(p, stream), "cuMemFreeAsync");
}

// The whole step. With `merge`, operations number by number go 3 at a time.
static void step_card(const Step *s, Ptr x, Ptr y, Ptr z, int by_blas, int merge) {
  float by = 0.5f;
  for (int i = 0; i < 10; i++) {
    Shape shape = s->products[i].shape;
    for (int t = 0; t < s->products[i].times; t++) {
      Ptr to = room_for(size_c(shape), z);
      (by_blas ? product_blas : product_ours)(x, y, to, shape);
      let_go(to);
    }
  }
  for (int i = 0; i < 9; i++) {
    unsigned n = s->numbers[i].numbers;
    int times = merge ? (s->numbers[i].times + 2) / 3 : s->numbers[i].times;
    for (int t = 0; t < times; t++) {
      Ptr to = room_for(n, z);
      if (merge)
        each(f_merged, n, ARGS(&x, &y, &to, &by, &n));
      else
        each(f_add, n, ARGS(&x, &y, &to, &n));
      let_go(to);
    }
  }
  // Transposes, sums and the like, which take about what `x.mul(2)` does.
  for (int i = 0; i < 7; i++) {
    unsigned n = s->moved[i].numbers;
    for (int t = 0; t < s->moved[i].times; t++) {
      Ptr to = room_for(n, z);
      each(f_scale, n, ARGS(&x, &to, &by, &n));
      let_go(to);
    }
  }
}

static void step_core(const Step *s, const float *x, const float *y, float *z) {
  for (int i = 0; i < 10; i++)
    for (int t = 0; t < s->products[i].times; t++) core_product(x, y, z, s->products[i].shape);
  for (int i = 0; i < 9; i++)
    for (int t = 0; t < s->numbers[i].times; t++) core_add(x, y, z, s->numbers[i].numbers);
  for (int i = 0; i < 7; i++)
    for (int t = 0; t < s->moved[i].times; t++) core_add(x, x, z, s->moved[i].numbers);
}

static void steps(Ptr x, Ptr y, Ptr z, const float *hx, const float *hy, float *hz) {
  printf("\nA step of a language model: the operations of one, not a real one\n");
  printf("  %-24s %10s %10s %10s %10s %10s\n", "", "one core", "cuBLAS", "+ merged", "ours", "+ merged");
  static const unsigned sizes[][2] = {{32, 64}, {256, 64}, {32, 256}, {256, 256}};
  for (int i = 0; i < 4; i++) {
    Step s = step_of(sizes[i][0], sizes[i][1]);
    double core, t[4] = {-1, -1, -1, -1};
    BEST(core, step_core(&s, hx, hy, hz), );
    for (int way = blas ? 0 : 2; way < 4; way++) BEST(t[way], step_card(&s, x, y, z, way < 2, way % 2), done());
    char name[40];
    snprintf(name, sizeof name, "%u names, %u wide%s", sizes[i][0], sizes[i][1], i == 0 ? " *" : "");
    printf("  %-24s %10s %10s %10s %10s %10s\n", name, time_of(core), time_of(t[0]), time_of(t[1]),
           time_of(t[2]), time_of(t[3]));
  }
  printf("  (* the example as it is)\n");
}

static void processor(void) {
  char line[512], *name = NULL;
  FILE *f = fopen("/proc/cpuinfo", "r");
  while (f && fgets(line, sizeof line, f))
    if (!strncmp(line, "model name", 10) && (name = strchr(line, ':'))) break;
  if (f) fclose(f);
  printf("Processor  %s", name ? name + 2 : "?\n");
#ifdef __x86_64__
  if (__builtin_cpu_supports("avx2") && __builtin_cpu_supports("fma")) wide = 1;
  if (wide && __builtin_cpu_supports("avx512f") && __builtin_cpu_supports("avx512dq") &&
      __builtin_cpu_supports("avx512bw") && __builtin_cpu_supports("avx512vl"))
    wide = 2;
#endif
}

int main(void) {
  // So that the time to compile the kernels is that of the first run.
  setenv("CUDA_CACHE_DISABLE", "1", 1);
  setvbuf(stdout, NULL, _IOLBF, 0);
  processor();
  double start = now();
  load_driver();
  CHECK(cuInit(0));
  int device, version, major, minor, units, own = 0;
  char name[128];
  CHECK(cuDeviceGet(&device, 0));
  CHECK(cuDeviceGetName(name, sizeof name, device));
  CHECK(cuDriverGetVersion(&version));
  CHECK(cuDeviceGetAttribute(&major, MAJOR, device));
  CHECK(cuDeviceGetAttribute(&minor, MINOR, device));
  CHECK(cuDeviceGetAttribute(&units, MULTIPROCESSORS, device));
  if (major < 7) stop(name, "is older than what these kernels are for (2017)");
  void *context, *module;
  CHECK(cuDevicePrimaryCtxRetain(&context, device));
  CHECK(cuCtxSetCurrent(context));
  CHECK(cuStreamCreate(&stream, 0));
  double started = now() - start;
  size_t left, all;
  CHECK(cuMemGetInfo_v2(&left, &all));
  FILE *wsl = fopen("/usr/lib/wsl/lib/libcuda.so.1", "r");
  if (wsl) fclose(wsl);
  printf("Card       %s: compute %d.%d, %d units, %s, of which %s are free\n", name, major, minor, units,
         bytes_of(all), bytes_of(left));
  if (cuMemAllocAsync && cuMemFreeAsync && cuDeviceGetDefaultMemPool && cuMemPoolSetAttribute &&
      cuDeviceGetAttribute(&own, HAS_POOLS, device) == 0 && own) {
    void *of_device;
    uint64_t keep = UINT64_MAX;
    pool = cuDeviceGetDefaultMemPool(&of_device, device) == 0 &&
           cuMemPoolSetAttribute(of_device, RELEASE_THRESHOLD, &keep) == 0;
  }
  printf("Driver     CUDA %d.%d%s%s\n", version / 1000, version % 1000 / 10, wsl ? ", in WSL" : "",
         pool ? "" : ", without memory pools");

  char errors[4096] = "";
  int options[] = {ERROR_LOG, ERROR_LOG_BYTES};
  void *values[] = {errors, (void *)sizeof errors};
  start = now();
  int code = cuModuleLoadDataEx(&module, KERNELS, 2, options, values);
  if (code) printf("%s\n", errors);
  check(code, "compiling the kernels");
  double compiled = now() - start;
  CHECK(cuModuleGetFunction(&f_nothing, module, "nothing"));
  CHECK(cuModuleGetFunction(&f_map, module, "map"));
  CHECK(cuModuleGetFunction(&f_add, module, "add"));
  CHECK(cuModuleGetFunction(&f_scale, module, "scale"));
  CHECK(cuModuleGetFunction(&f_merged, module, "merged"));
  CHECK(cuModuleGetFunction(&f_matmul, module, "matmul"));
  load_blas(stream);
  printf("\nBefore the first kernel: %s to start the driver, %s to compile the 6 kernels\n",
         time_of(started), time_of(compiled));

  // Three tensors of up to 100 million numbers, and less where there isn't the memory.
  unsigned most = 100000000;
  while (most > 1000000 && (size_t)most * 4 * 4 > left) most /= 10;
  size_t room_each = most > 1u << 24 ? most : 1u << 24;
  float *hx = room(room_each * 4), *hy = room(room_each * 4), *hz = room(room_each * 4);
  uint32_t seed = 1;
  for (size_t i = 0; i < room_each; i++) {
    seed = seed * 1664525 + 1013904223;
    hx[i] = (seed >> 8) / 8388608.0f - 1.0f;
    seed = seed * 1664525 + 1013904223;
    hy[i] = (seed >> 8) / 8388608.0f - 1.0f;
  }
  memset(hz, 0, room_each * 4);
  Ptr x = take(room_each), y = take(room_each), z = take(room_each);

  starts(x, z);
  memory(x);
  copies(z, hz, least(room_each * 4, 256 << 20));
  CHECK(cuMemcpyHtoDAsync_v2(x, hx, room_each * 4, stream));
  CHECK(cuMemcpyHtoDAsync_v2(y, hy, room_each * 4, stream));
  done();
  by_number(x, y, z, hx, hy, hz, most);
  products(x, y, z, hx, hy, hz, room_each);
  steps(x, y, z, hx, hy, hz);
  if (wrong) printf("\n%d answers were WRONG\n", wrong);
  else printf("\nAll answers were the same as the processor's.\n");
  return wrong > 0;
}
