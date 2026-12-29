/* What `hid.c` and `usb.c` share: it goes before each, as each runtime is one C file. `RUNTIME` is the module's name.
 *
 * Strings and bytes from the program are counted blocks, as in `net.c`: they're copied. */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include <errno.h>
#include <fcntl.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/types.h>
#include <unistd.h>

/* `net.c`'s: a task of ours is waiting, and it's done. */
void ds_net_hold(void);
void ds_net_end_with_data(void *task, int ok, double n, const char *data, int64_t len,
                          const char *text);

/* `net.c`'s: what goes to a loop's inbox, and is given to a helper thread. */
typedef struct letter {
  struct letter *next;
  void (*run)(struct letter *), (*open)(struct letter *);
  void *to;
  int64_t awaited;
} letter;
void ds_loop_help(int64_t which, void *given, void (*run)(letter *), void (*open)(letter *));
void ds_loop_expect(void *sent, void (*open)(letter *));
void ds_loop_post(void *sent);
enum { DEVICES = 4 };

#ifdef DS_THREADS
#define PER_LOOP _Thread_local
#else
#define PER_LOOP
#endif

/* Why something couldn't be done, in the modules' words for it. Anything else is said as it is. */
static const char GONE[] = "GONE", DENIED[] = "DENIED", BUSY[] = "BUSY", CLOSED[] = "CLOSED";

static void *must(void *p) {
  if (!p) {
    fputs("duckstruct: out of memory in the " RUNTIME " runtime\n", stderr);
    abort();
  }
  return p;
}

static int64_t block_length(const void *block) { return ((const int64_t *)block)[-2]; }

/* ---- What there is, as text: each device's parts, between separators ---- */

#define BETWEEN '\x1f'
#define AFTER '\x1e'
typedef struct { char *at; int64_t len, room; } text;

static void append(text *t, const char *from, int64_t len) {
  if (t->len + len + 1 > t->room) {
    t->room = (t->len + len + 1) * 2;
    t->at = must(realloc(t->at, (size_t)t->room));
  }
  memcpy(t->at + t->len, from, (size_t)len);
  t->len += len;
}

/* A part, and what ends it. A name with a separator in it has a space there. */
static void part(text *t, const char *from) {
  int64_t start = t->len;
  append(t, from, (int64_t)strlen(from));
  for (int64_t i = start; i < t->len; i++)
    if ((unsigned char)t->at[i] < ' ') t->at[i] = ' ';
  append(t, &(char){BETWEEN}, 1);
}

static void number_part(text *t, unsigned n) {
  char digits[16];
  snprintf(digits, sizeof digits, "%u", n);
  part(t, digits);
}

static void last_part(text *t, const unsigned char *data, int64_t len) {
  for (int64_t i = 0; i < len; i++) append(t, (char[]){"0123456789abcdef"[data[i] >> 4], "0123456789abcdef"[data[i] & 15]}, 2);
  append(t, &(char){AFTER}, 1);
}

#ifndef __APPLE__

/* Reads a small file whole, with a NUL after it: how long it is, or -1. */
static int64_t slurp(const char *path, char *to, int64_t room) {
  int fd = open(path, O_RDONLY | O_CLOEXEC);
  if (fd < 0) return -1;
  int64_t len = 0;
  for (ssize_t n; len < room - 1 && (n = read(fd, to + len, (size_t)(room - 1 - len))) != 0;) {
    if (n > 0) len += n;
    else if (errno != EINTR) break;
  }
  close(fd);
  to[len] = 0;
  return len;
}

#endif

