// What `measure.c` runs on the card. It's in `kernels.h` as PTX, the driver's own assembly, so that
// nothing but the driver is needed to run it. After a change here, make that again (LLVM 20 or later):
//
//   clang --target=nvptx64-nvidia-cuda -march=sm_70 -Xclang -target-feature -Xclang +ptx63 -O3 \
//     -ffp-contract=fast -ffreestanding -nogpulib -S kernels.c -o - |
//     sed -e '/^[[:space:]]*\/\//d' -e '/^$/d' -e 's/\\/\\\\/g; s/"/\\"/g; s/\t/ /g; s/.*/"&\\n"/' > kernels.h

#ifdef __NVPTX__
#define KERNEL __attribute__((nvptx_kernel)) void
#define GLOBAL __attribute__((address_space(1)))
#define SHARED static __attribute__((address_space(3), loader_uninitialized, aligned(16)))
#define THREAD __nvvm_read_ptx_sreg_tid_x()
#define THREADS __nvvm_read_ptx_sreg_ntid_x()
#define GROUP_X __nvvm_read_ptx_sreg_ctaid_x()
#define GROUP_Y __nvvm_read_ptx_sreg_ctaid_y()
#define GROUP_Z __nvvm_read_ptx_sreg_ctaid_z()
#define WAIT_FOR_GROUP __syncthreads()
#endif

#include "exp.h"

typedef const float GLOBAL *restrict In;
typedef float GLOBAL *restrict Out;

KERNEL nothing(In x) {}

// `x.map(f(n) = n.exp() * 2f32 + 1f32)`
KERNEL map(In x, Out y, unsigned n) {
  unsigned i = GROUP_X * THREADS + THREAD;
  if (i < n) y[i] = exp_f32(x[i]) * 2.0f + 1.0f;
}

// `x.add(y)`
KERNEL add(In x, In y, Out z, unsigned n) {
  unsigned i = GROUP_X * THREADS + THREAD;
  if (i < n) z[i] = x[i] + y[i];
}

// `x.mul(by)`
KERNEL scale(In x, Out y, float by, unsigned n) {
  unsigned i = GROUP_X * THREADS + THREAD;
  if (i < n) y[i] = x[i] * by;
}

// `x.mul(by).add(y).map(...)` in one.
KERNEL merged(In x, In y, Out z, float by, unsigned n) {
  unsigned i = GROUP_X * THREADS + THREAD;
  if (i < n) z[i] = exp_f32(x[i] * by + y[i]) * 2.0f + 1.0f;
}

// Products of `rows` by `mid` with `mid` by `cols`, one for each group in z. A group's 256 threads work out
// a tile of 64 by 64, each 4 by 4 of it, which stay in its registers. They read `DEEP` of what's added up
// at a time into the group's shared memory.
#define DEEP 16
#define TILE 64
SHARED float some_a[DEEP * TILE];
SHARED float some_b[DEEP * TILE];
KERNEL matmul(In a, In b, Out c, unsigned step, unsigned rows, unsigned mid, unsigned cols) {
  unsigned t = THREAD, row0 = GROUP_Y * TILE, col0 = GROUP_X * TILE;
  a += (unsigned long)GROUP_Z * rows * mid;
  b += (unsigned long)GROUP_Z * step;
  c += (unsigned long)GROUP_Z * rows * cols;
  unsigned row = t / 16 * 4, col = t % 16 * 4;
  float sum[4][4] = {{0}};
  for (unsigned k0 = 0; k0 < mid; k0 += DEEP) {
#pragma clang loop unroll(full)
    for (unsigned i = 0; i < 4; i++) {
      unsigned r = row0 + t / 4, k = t % 4 * 4 + i;
      some_a[k * TILE + t / 4] = r < rows && k0 + k < mid ? a[(unsigned long)r * mid + k0 + k] : 0.0f;
      unsigned l = t / 16, j = col + i;
      some_b[l * TILE + j] =
          k0 + l < mid && col0 + j < cols ? b[(unsigned long)(k0 + l) * cols + col0 + j] : 0.0f;
    }
    WAIT_FOR_GROUP;
#pragma clang loop unroll(full)
    for (unsigned k = 0; k < DEEP; k++)
#pragma clang loop unroll(full)
      for (unsigned i = 0; i < 4; i++)
#pragma clang loop unroll(full)
        for (unsigned j = 0; j < 4; j++) sum[i][j] += some_a[k * TILE + row + i] * some_b[k * TILE + col + j];
    WAIT_FOR_GROUP;
  }
#pragma clang loop unroll(full)
  for (unsigned i = 0; i < 4; i++)
#pragma clang loop unroll(full)
    for (unsigned j = 0; j < 4; j++)
      if (row0 + row + i < rows && col0 + col + j < cols)
        c[(unsigned long)(row0 + row + i) * cols + col0 + col + j] = sum[i][j];
}
