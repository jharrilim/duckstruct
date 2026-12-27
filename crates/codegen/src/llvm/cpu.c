/* What this processor has that not all of its architecture do, for the loops that are made for several
 * (`mir/wide.rs`): asked once, by the first of them that's long enough.
 *
 * On x86-64, each question is of the processor itself, which in a virtual machine the host answers, in some
 * microseconds. So nothing's asked by a program that has no use for it. */

#if defined(__aarch64__) || defined(__arm64__)

/* `ds_wide`'s values there: 1 for no more than all have, 2 for products of bytes that are both signed or both not
 * (`dotprod`), and 3 for those of one of each as well (`i8mm`). The system says, as a program can't ask an ARM
 * processor by itself. */
#if defined(__APPLE__)
#include <stddef.h>
#include <sys/sysctl.h>

static int has(const char *name) {
  int is = 0;
  size_t size = sizeof is;
  /* (One that the system hasn't heard of is one that it doesn't have.) */
  return sysctlbyname(name, &is, &size, NULL, 0) == 0 && is;
}

int ds_ask_wide(void) {
  if (!has("hw.optional.arm.FEAT_DotProd"))
    return 1;
  return has("hw.optional.arm.FEAT_I8MM") ? 3 : 2;
}
#elif defined(__linux__)
#include <sys/auxv.h>

int ds_ask_wide(void) {
  /* `HWCAP_ASIMDDP` and `HWCAP2_I8MM`, which older headers don't have. */
  if (!(getauxval(AT_HWCAP) & 1ul << 20))
    return 1;
  return getauxval(AT_HWCAP2) & 1ul << 13 ? 3 : 2;
}
#else
int ds_ask_wide(void) { return 1; }
#endif

#else
#include <cpuid.h>

/* `ds_wide`'s values: 1 for no more than all have, 2 for AVX2, FMA and POPCNT, 3 for AVX-VNNI as well as those, and 4
 * for AVX-512 as well as AVX2.
 *
 * The first processors with that (Skylake's servers, up to Cooper Lake) slow down for a while after
 * using all 512 bits, so they're 2. (What VNNI they have is AVX-512's.) Those since (Ice Lake, Zen 4)
 * have VBMI2 too, which tells them apart: nothing uses that itself. They all have VBMI and VNNI as well,
 * which are used, so those are asked for too. */
int ds_ask_wide(void) {
  unsigned a, b, c, d;
  /* That there are 256-bit registers (AVX), that the system uses `xsave`, and that there are fused
   * multiplications (FMA), which all but a few with AVX2 have, and that it counts bits (POPCNT). */
  unsigned needed = 1u << 28 | 1u << 27 | 1u << 12 | 1u << 23;
  if (!__get_cpuid(1, &a, &b, &c, &d) || (c & needed) != needed)
    return 1;
  /* That the system keeps those registers when it goes from one thread to another. */
  unsigned low, high;
  __asm__ volatile("xgetbv" : "=a"(low), "=d"(high) : "c"(0));
  if ((low & 6) != 6)
    return 1;
  unsigned more;
  if (!__get_cpuid_count(7, 0, &more, &b, &c, &d) || !(b & 1u << 5))
    return 1;
  /* F, DQ, BW and VL, and that the system keeps the 512-bit registers and the masks too. */
  unsigned wider = 1u << 16 | 1u << 17 | 1u << 30 | 1u << 31;
  unsigned newer = 1u << 1 | 1u << 6 | 1u << 11;
  if ((b & wider) == wider && (c & newer) == newer && (low & 0xe6) == 0xe6)
    return 4;
  /* AVX-VNNI is in the next page, for those that have one. */
  return more >= 1 && __get_cpuid_count(7, 1, &a, &b, &c, &d) && (a & 1u << 4) ? 3 : 2;
}
#endif
