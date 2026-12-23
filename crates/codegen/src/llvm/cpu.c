/* What this processor has that not all of its architecture do, for the loops that are made twice
 * (`mir/wide.rs`): asked once, by the first of them that's long enough.
 *
 * Each question is of the processor itself, which in a virtual machine the host answers, in some
 * microseconds. So nothing's asked by a program that has no use for it. */

#include <cpuid.h>

/* `ds_wide`'s values: 1 for no more than all have, 2 for AVX2. */
int ds_ask_wide(void) {
  unsigned a, b, c, d;
  /* That there are 256-bit registers (AVX), and that the system uses `xsave`. */
  unsigned needed = 1u << 28 | 1u << 27;
  if (!__get_cpuid(1, &a, &b, &c, &d) || (c & needed) != needed)
    return 1;
  /* That the system keeps those registers when it goes from one thread to another. */
  unsigned low, high;
  __asm__ volatile("xgetbv" : "=a"(low), "=d"(high) : "c"(0));
  if ((low & 6) != 6)
    return 1;
  return __get_cpuid_count(7, 0, &a, &b, &c, &d) && (b & 1u << 5) ? 2 : 1;
}
