/*
 * The `os` module's questions about the system and the user (docs/design/paths-and-platform.md):
 * what the program calls with only the C library, linked into a program that asks one.
 *
 * `ds_system_info(what)` gives a NUL-terminated text the program copies, "" when there's no
 * answer, in a buffer of its own that the next call writes over:
 *
 * - 0: the home folder in the system's user records (`getpwuid`), for when `$HOME` isn't set;
 * - 1: the name the program runs as (`geteuid`'s user);
 * - 2: the machine's name (`gethostname`);
 * - 3: the platform it was built for, "linux" or "macos";
 * - 4: the processor it was built for, "x86_64" or "aarch64".
 *
 * `ds_system_can_run(path)` is 1 when `path` is a file (not a folder) the program may execute,
 * else 0.
 *
 * `ds_system_write(fd, data)` writes `data`, a counted block (its length 16 bytes before it), to
 * stdout or stderr. It's 0 once it's all written, or `errno`.
 */

#include <errno.h>
#include <limits.h>
#include <poll.h>
#include <pwd.h>
#include <stdint.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

static _Thread_local char answer[4096];

/* `text`, or "" for none, copied into `answer`. */
static const char *answered(const char *text) {
  if (!text) return "";
  size_t n = strlen(text);
  if (n >= sizeof answer) return "";
  memcpy(answer, text, n + 1);
  return answer;
}

const char *ds_system_info(double what) {
  switch ((int)what) {
  case 0:
  case 1: {
    struct passwd *user = getpwuid(geteuid());
    if (!user) return "";
    return answered(what == 0 ? user->pw_dir : user->pw_name);
  }
  case 2:
    if (gethostname(answer, sizeof answer) != 0) return "";
    answer[sizeof answer - 1] = 0;
    return answer;
  case 3:
#if defined(__APPLE__)
    return "macos";
#elif defined(__linux__)
    return "linux";
#else
    return "";
#endif
  case 4:
#if defined(__x86_64__)
    return "x86_64";
#elif defined(__aarch64__) || defined(__arm64__)
    return "aarch64";
#else
    return "";
#endif
  default:
    return "";
  }
}

double ds_system_can_run(const char *path) {
  struct stat info;
  if (stat(path, &info) != 0 || S_ISDIR(info.st_mode)) return 0;
  return access(path, X_OK) == 0 ? 1 : 0;
}

double ds_system_write(double fd, const char *data) {
  int64_t length = ((const int64_t *)data)[-2], at = 0;
  while (at < length) {
    ssize_t n = write((int)fd, data + at, (size_t)(length - at));
    if (n >= 0) {
      at += n;
    } else if (errno == EAGAIN || errno == EWOULDBLOCK) {
      /* Another program with the same terminal or pipe had it not wait. */
      struct pollfd ready = {(int)fd, POLLOUT, 0};
      poll(&ready, 1, -1);
    } else if (errno != EINTR) {
      return errno;
    }
  }
  return 0;
}
