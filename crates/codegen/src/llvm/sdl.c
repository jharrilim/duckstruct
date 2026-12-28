/* What the runtimes over SDL 3 share (window.c and audio.c, which each have a copy of this before them, by
 * window.rs and audio.rs): finding SDL and loading it, and why that couldn't be done. RUNTIME is the
 * runtime's name, and NEEDS what needs SDL.
 *
 * SDL is loaded with `dlopen` when it's first needed, so a program builds, and runs until then, without it.
 * The one beside the program comes before one that's installed. What's used of it is declared by
 * each, as its headers have it: those of 3.2 on, whose ABI SDL keeps. */

#include <dlfcn.h>
#include <langinfo.h>
#include <limits.h>
#include <locale.h>
#include <pthread.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>
#ifdef __APPLE__
#include <mach-o/dyld.h>
#endif

static void *must(void *p) {
  if (!p) {
    fputs("duckstruct: out of memory in the " RUNTIME " runtime\n", stderr);
    abort();
  }
  return p;
}

static int64_t length_of(const char *block) { return *(const int64_t *)(block - 16); }

/* Where an SDL that comes with the program is, from the program's own folder. */
static const char *const BESIDE[] = {
#ifdef __APPLE__
  "libSDL3.0.dylib",
  "../Frameworks/libSDL3.0.dylib", /* In an app's bundle. */
  "../Frameworks/SDL3.framework/Versions/A/SDL3",
#else
  "libSDL3.so.0",
#endif
};

/* Where one that's installed is: found as any library is, or where Homebrew and SDL's own
 * download put it. */
static const char *const INSTALLED[] = {
#ifdef __APPLE__
  "libSDL3.0.dylib",
  "/opt/homebrew/lib/libSDL3.0.dylib",
  "/usr/local/lib/libSDL3.0.dylib",
  "/Library/Frameworks/SDL3.framework/Versions/A/SDL3",
#else
  "libSDL3.so.0",
#endif
};

/* What's open is its thread's alone, in a program that starts threads. */
#ifdef DS_THREADS
#define PER_LOOP _Thread_local
#else
#define PER_LOOP
#endif
/* Why something couldn't be opened, as the module's `__failure` reads it. */
enum why { FINE, NO_SDL, FAILED };
static PER_LOOP enum why why;
static PER_LOOP char *message; /* malloc'd, or NULL */

/* SDL is for the program's first thread only, which macOS insists on for windows. */
#ifdef DS_THREADS
static pthread_t first_thread;
__attribute__((constructor)) static void note_first_thread(void) { first_thread = pthread_self(); }
static int on_first_thread(void) { return pthread_equal(first_thread, pthread_self()); }
#else
static int on_first_thread(void) { return 1; }
#endif

static double fail(enum why reason, const char *text) {
  char *copy = must(malloc(strlen(text) + 1));
  strcpy(copy, text);
  free(message);
  message = copy;
  why = reason;
  return 0;
}

/* The folder the program's file is in, through any links to it; or 0. */
static int own_folder(char folder[PATH_MAX]) {
#ifdef __APPLE__
  char path[PATH_MAX];
  uint32_t size = sizeof path;
  if (_NSGetExecutablePath(path, &size) || !realpath(path, folder)) return 0;
#else
  ssize_t n = readlink("/proc/self/exe", folder, PATH_MAX);
  if (n <= 0 || n >= PATH_MAX) return 0;
  folder[n] = 0;
#endif
  char *name = strrchr(folder, '/');
  if (!name) return 0;
  *name = 0;
  return 1;
}

/* SDL: the one that comes with the program, or else one that's installed. NULL when there's
 * neither, which `fail` has the reason for. */
static void *load(void) {
  char folder[PATH_MAX], path[PATH_MAX + 64], unusable[2 * PATH_MAX] = "";
  if (own_folder(folder)) {
    for (size_t i = 0; i < sizeof BESIDE / sizeof *BESIDE; i++) {
      snprintf(path, sizeof path, "%s/%s", folder, BESIDE[i]);
      if (access(path, F_OK)) continue;
      void *library = dlopen(path, RTLD_NOW | RTLD_LOCAL);
      if (library) return library;
      /* For another kind of machine, say. One that's installed may still do. */
      const char *reason = dlerror();
      snprintf(unusable, sizeof unusable, "the SDL 3 beside the program can't be loaded: %s",
               reason ? reason : path);
    }
  }
  for (size_t i = 0; i < sizeof INSTALLED / sizeof *INSTALLED; i++) {
    void *library = dlopen(INSTALLED[i], RTLD_NOW | RTLD_LOCAL);
    if (library) return library;
  }
  if (*unusable) {
    fail(NO_SDL, unusable);
    return NULL;
  }
#ifdef __APPLE__
  fail(NO_SDL, "SDL 3 isn't installed, which " NEEDS " need: `brew install sdl3`");
#else
  fail(NO_SDL, "SDL 3 isn't installed, which " NEEDS " need: there's no libSDL3.so.0");
#endif
  return NULL;
}
