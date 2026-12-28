/* Finds the library that `native` builds when the program runs, as `window` does SDL, so that a program is built
 * without it, and runs without it too: then it tells screen readers nothing.
 *
 * It's the file that DS_SCREEN_READER says, or else one beside the program. */

#include <dlfcn.h>
#include <limits.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

typedef struct Reader Reader;

/* What it has: the result, the name, the parameters, and how to call it with them. */
#define FUNCTIONS(X) \
  X(Reader *, sr_open, (const char *title), (title)) \
  X(void, sr_close, (Reader *r), (r)) \
  X(int32_t, sr_wanted, (Reader *r), (r)) \
  X(void, sr_focused, (Reader *r, bool on), (r, on)) \
  X(void, sr_begin, (Reader *r, double scale), (r, scale)) \
  X(void, sr_node, \
    (Reader *r, int32_t role, const char *id, const char *inside, const char *name, double x, double y, double width, \
     double height, bool on, const char *text, const char *hint, double a, double b, double c, double d), \
    (r, role, id, inside, name, x, y, width, height, on, text, hint, a, b, c, d)) \
  X(void, sr_end, (Reader *r, const char *focus), (r, focus)) \
  X(int32_t, sr_next, (Reader *r), (r)) \
  X(const char *, sr_asked_id, (Reader *r), (r)) \
  X(const char *, sr_asked_text, (Reader *r), (r)) \
  X(double, sr_asked_number, (Reader *r, int32_t i), (r, i))

static struct {
#define FIELD(gives, name, takes, with) gives(*name) takes;
  FUNCTIONS(FIELD)
#undef FIELD
} library;

static void *open_library(void) {
  const char *said = getenv("DS_SCREEN_READER");
  if (said && *said) {
    void *found = dlopen(said, RTLD_NOW | RTLD_LOCAL);
    if (!found) fprintf(stderr, "DS_SCREEN_READER: %s\n", dlerror());
    return found;
  }
#ifdef __linux__
  char path[PATH_MAX + 32];
  ssize_t length = readlink("/proc/self/exe", path, PATH_MAX);
  if (length <= 0 || length >= PATH_MAX) return NULL;
  path[length] = 0;
  strcpy(strrchr(path, '/') + 1, "libds_screen_reader.so");
  return dlopen(path, RTLD_NOW | RTLD_LOCAL);
#else
  return NULL;
#endif
}

/* NULL without the library. The others are only called with what this gave. */
Reader *load_open(const char *title) {
  if (!library.sr_open) {
    void *found = open_library();
    if (!found) return NULL;
#define LOAD(gives, name, takes, with) \
  if (!(*(void **)&library.name = dlsym(found, #name))) { \
    fprintf(stderr, "the screen reader library has no %s\n", #name); \
    memset(&library, 0, sizeof library); \
    return NULL; \
  }
    FUNCTIONS(LOAD)
#undef LOAD
  }
  return library.sr_open(title);
}

#define CALL(gives, name, takes, with) \
  gives name takes { return library.name with; }
FUNCTIONS(CALL)
