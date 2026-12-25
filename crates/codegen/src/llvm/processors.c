/* How many processors there are, for the `thread` module: linked into a program that asks, and with
 * `thread.c`, whose pool has as many places. */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include <sched.h>
#include <stdint.h>
#include <unistd.h>

int64_t ds_thread_processors(void) {
  long cpus = sysconf(_SC_NPROCESSORS_ONLN);
#ifdef __linux__
  /* (It may be kept to some of them.) */
  cpu_set_t allowed;
  if (sched_getaffinity(0, sizeof allowed, &allowed) == 0) cpus = CPU_COUNT(&allowed);
#endif
  return cpus > 1 ? cpus : 1;
}
