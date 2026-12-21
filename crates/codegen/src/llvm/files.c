/* The `file` module's folders and paths: listing, `info`, making and removing folders and
 * files, renaming, permissions, and a write with a mode (see docs/design/files.md). Linked,
 * with `net.c`, into a program that uses one, and compiled with it with `DS_FILES`.
 *
 * - Each call is a job for a helper thread of its own, as the system's calls on files block
 *   and can't be waited for with `poll()`. A job is given its task, which `net.c` was told
 *   of (`ds_net_hold`), and the thread does the work, puts the job on the done list, and
 *   writes a byte to a pipe that `ds_net_wait` watches. Then `ds_files_done` hands each
 *   result to `net.c` (`ds_net_end_with_data`), on the main thread.
 * - A job's task can be given up on (`ds_files_drop`, for `within`): it fails then, and the
 *   job, which can't be stopped, is forgotten when it's done.
 * - What a job gives is `net.c`'s: whether it worked, a number, bytes, and, if it didn't, the
 *   system's name for why (`ENOENT`), which the module's code turns into a `FileError`.
 *
 * - An open file (`open`, docs/design/open-files.md) is a handle: a number the program holds,
 *   for a `handle` that only the helper thread uses, so what's done with one happens in the
 *   order the program asked for it. Only the main thread knows the numbers (`handles`): it
 *   gives one when an `OPEN` is done, and forgets it when the program closes it, so a closed
 *   one fails at once (`ECLOSED`), and the helper thread closes it after what came before.
 *
 * Strings and bytes from the program are counted blocks, as in `net.c`: they're copied. */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <ftw.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/file.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <unistd.h>

/* `net.c`'s: a task of ours is waiting, and it's done, with a number, bytes and a copy of
 * `text`. */
void ds_net_hold(void);
void ds_net_end_with_data(void *task, int ok, double n, const char *data, int64_t len,
                          const char *text);

/* What a job does: `__fs`'s first argument in the module's code. */
enum {
  LIST = 0,
  INFO = 1,
  MAKE = 2,
  MAKE_ALL = 3,
  REMOVE = 4,
  REMOVE_ALL = 5,
  RENAME = 6,
  MODE = 7,
  WRITE = 8,
  OPEN = 9,
  /* A new file or folder of its own in the folder the path names, its last six characters
   * (`XXXXXX`) made unique: `mkostemp` and `mkdtemp`. A file is open, as `OPEN`'s is. The
   * path made is the data given back. */
  TEMP_FILE = 10,
  TEMP_FOLDER = 11,
  /* `INFO`, of a link itself rather than what it links to (`lstat`): a link is "other". */
  LINK_INFO = 12,
  /* An open file of the file descriptor the path is the number of, which it takes over, as
   * `OPEN` opens one: `File::from_fd`. */
  ADOPT = 13,
  /* What's done with an open file: `__fh`'s first argument, from 100 here. */
  H_READ = 100,
  H_READ_LINE = 101,
  H_READ_TO_END = 102,
  H_WRITE = 103,
  H_READ_AT = 104,
  H_WRITE_AT = 105,
  H_SEEK = 106,
  H_SIZE = 107,
  H_TRUNCATE = 108,
  H_SYNC = 109,
  H_TRY_LOCK = 110,
  H_UNLOCK = 111,
  H_CLOSE = 112,
  /* `n` a copy of the file's descriptor, at its cursor: `File.fd`. */
  H_DUP = 113,
};

/* An open file, the helper thread's alone: its descriptor, whether it was opened to append,
 * and what's been read past the cursor for `read_line`, which the cursor is put back over
 * before anything else is done at it. */
typedef struct handle {
  int fd, append;
  char *buf;
  int64_t buf_start, buf_len, buf_room;
} handle;

typedef struct job {
  struct job *next;
  void *task; /* NULL once it's been given up on */
  int what;
  char *path, *arg, *data;
  int64_t data_len;
  handle *h; /* an open file's, or the one an `OPEN` made */
  double a, b;
  /* What it gave. */
  int ok;
  double n;
  char *out; /* malloc'd, or NULL */
  int64_t out_len;
  const char *code;
} job;

static pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t work = PTHREAD_COND_INITIALIZER;
static job *work_head, *work_tail, *done_head;
/* Jobs handed over and not yet done, which the main thread alone counts; and the one the
 * helper is doing, under `mutex`. */
static int64_t outstanding;
static job *running;
static int started;
static int done_pipe[2] = {-1, -1};

static void *must(void *p) {
  if (!p) {
    fputs("duckstruct: out of memory in the file runtime\n", stderr);
    abort();
  }
  return p;
}

static int64_t block_length(const void *block) { return ((const int64_t *)block)[-2]; }

static char *copy_block(const void *block, int64_t *len) {
  int64_t n = block_length(block);
  char *c = must(malloc((size_t)n + 1));
  memcpy(c, block, (size_t)n);
  c[n] = 0;
  if (len) *len = n;
  return c;
}

static const char *errno_name(int err) {
  switch (err) {
  case ENOENT: return "ENOENT";
  case EACCES: return "EACCES";
  case EPERM: return "EPERM";
  case EEXIST: return "EEXIST";
  case ENOTEMPTY: return "ENOTEMPTY";
  case ENOTDIR: return "ENOTDIR";
  case EISDIR: return "EISDIR";
  case EINVAL: return "EINVAL";
  case EXDEV: return "EXDEV";
  case ELOOP: return "ELOOP";
  case ENAMETOOLONG: return "ENAMETOOLONG";
  case ENOSPC: return "ENOSPC";
  case EROFS: return "EROFS";
  case EBUSY: return "EBUSY";
  case EMFILE: return "EMFILE";
  case ENFILE: return "ENFILE";
  case ENOMEM: return "ENOMEM";
  case EBADF: return "EBADF";
  case ESPIPE: return "ESPIPE";
  case EMLINK: return "EMLINK";
  case EFBIG: return "EFBIG";
  case EDQUOT: return "EDQUOT";
  default: return "EIO";
  }
}

static void failed(job *j, int err) {
  j->ok = 0;
  j->code = errno_name(err);
}

/* A mode written as octal digits (`"600"`, `"0755"`): 0 to 07777, or -1 for anything else. */
static int mode_of(const char *text) {
  size_t len = strlen(text);
  if (len < 1 || len > 4) return -1;
  int mode = 0;
  for (size_t i = 0; i < len; i++) {
    if (text[i] < '0' || text[i] > '7') return -1;
    mode = mode * 8 + (text[i] - '0');
  }
  return mode;
}

static int by_name(const void *a, const void *b) {
  return strcmp(*(char *const *)a, *(char *const *)b);
}

/* The names in a folder but `.` and `..`, in byte order, with a `/` between each two: the
 * one byte no name can have (a NUL would end the program's string there). */
static void list(job *j) {
  DIR *dir = opendir(j->path);
  if (!dir) {
    failed(j, errno);
    return;
  }
  char **names = NULL;
  int64_t count = 0, room = 0, total = 0;
  struct dirent *entry;
  errno = 0;
  while ((entry = readdir(dir))) {
    const char *name = entry->d_name;
    if (strcmp(name, ".") == 0 || strcmp(name, "..") == 0) continue;
    if (count == room) {
      room = room ? room * 2 : 16;
      names = must(realloc(names, (size_t)room * sizeof *names));
    }
    names[count++] = must(strdup(name));
    total += (int64_t)strlen(name) + 1;
  }
  int err = errno;
  closedir(dir);
  if (err) {
    for (int64_t i = 0; i < count; i++) free(names[i]);
    free(names);
    failed(j, err);
    return;
  }
  qsort(names, (size_t)count, sizeof *names, by_name);
  char *out = must(malloc(total ? (size_t)total : 1));
  int64_t at = 0;
  for (int64_t i = 0; i < count; i++) {
    if (i > 0) out[at++] = '/';
    size_t n = strlen(names[i]);
    memcpy(out + at, names[i], n);
    at += (int64_t)n;
    free(names[i]);
  }
  free(names);
  j->ok = 1;
  j->n = (double)count;
  j->out = out;
  j->out_len = at;
}

/* What's at the path, following links: `<kind> <size> <modified> <mode>`, where the kind is
 * `file`, `folder` or `other`, the time is whole milliseconds since 1970 began, and the mode
 * its permission bits as octal digits. */
static void info(job *j) {
  struct stat st;
  if ((j->what == LINK_INFO ? lstat(j->path, &st) : stat(j->path, &st)) < 0) {
    failed(j, errno);
    return;
  }
  const char *kind = S_ISREG(st.st_mode) ? "file" : S_ISDIR(st.st_mode) ? "folder" : "other";
#ifdef __APPLE__
  struct timespec modified = st.st_mtimespec;
#else
  struct timespec modified = st.st_mtim;
#endif
  long long ms = (long long)modified.tv_sec * 1000 + modified.tv_nsec / 1000000;
  char text[128];
  int len = snprintf(text, sizeof text, "%s %lld %lld %o", kind, (long long)st.st_size, ms,
                     (unsigned)(st.st_mode & 07777));
  j->ok = 1;
  j->out = must(malloc((size_t)len));
  memcpy(j->out, text, (size_t)len);
  j->out_len = len;
}

/* Whether `path` is a folder (following links). */
static int is_folder(const char *path) {
  struct stat st;
  return stat(path, &st) == 0 && S_ISDIR(st.st_mode);
}

/* A folder. With `all`, its parents too, and one that's there already is fine: `n` is 1 if it
 * was made, and 0 if it was there. */
static void make(job *j, int all) {
  if (mkdir(j->path, 0777) == 0) {
    j->ok = 1;
    j->n = 1;
    return;
  }
  int err = errno;
  if (!all) {
    failed(j, err);
    return;
  }
  if (err == EEXIST) {
    if (is_folder(j->path)) {
      j->ok = 1;
      j->n = 0;
    } else {
      failed(j, EEXIST);
    }
    return;
  }
  if (err != ENOENT) {
    failed(j, err);
    return;
  }
  /* Each folder on the way, from the first that's missing. */
  char *path = j->path;
  size_t len = strlen(path);
  for (size_t i = 1; i <= len; i++) {
    if (i < len && path[i] != '/') continue;
    char kept = path[i];
    path[i] = 0;
    int r = mkdir(path, 0777);
    int e = errno;
    int there = r < 0 && e == EEXIST && is_folder(path);
    path[i] = kept;
    if (r < 0 && !there) {
      failed(j, e == EEXIST ? ENOTDIR : e);
      return;
    }
  }
  j->ok = 1;
  j->n = 1;
}

static int remove_one(const char *path, const struct stat *st, int flag, struct FTW *at) {
  (void)st;
  (void)flag;
  (void)at;
  return remove(path) < 0 ? errno : 0;
}

/* A file, a link, or a folder and all that's in it, without following links. */
static void remove_all(job *j) {
  struct stat st;
  if (lstat(j->path, &st) < 0) {
    failed(j, errno);
    return;
  }
  int err = S_ISDIR(st.st_mode) ? nftw(j->path, remove_one, 16, FTW_DEPTH | FTW_PHYS)
                                : (remove(j->path) < 0 ? errno : 0);
  if (err) failed(j, err < 0 ? errno : err);
  else j->ok = 1;
}

/* The data, to the file at the path, made with the mode if it isn't there, and given it if
 * it is, before anything is written. `n` is how many bytes were written. */
static void write_with_mode(job *j) {
  int mode = mode_of(j->arg);
  if (mode < 0) {
    failed(j, EINVAL);
    return;
  }
  int fd = open(j->path, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC, (mode_t)mode);
  if (fd < 0) {
    failed(j, errno);
    return;
  }
  if (fchmod(fd, (mode_t)mode) < 0) {
    int err = errno;
    close(fd);
    failed(j, err);
    return;
  }
  int64_t at = 0;
  while (at < j->data_len) {
    ssize_t n = write(fd, j->data + at, (size_t)(j->data_len - at));
    if (n < 0 && errno == EINTR) continue;
    if (n < 0) {
      int err = errno;
      close(fd);
      failed(j, err);
      return;
    }
    at += n;
  }
  if (close(fd) < 0) {
    failed(j, errno);
    return;
  }
  j->ok = 1;
  j->n = (double)at;
}

/* Opens the path: the mode is a letter, `r`ead, `w`rite (made or emptied), `a`ppend (made),
 * `u`pdate (read and write, made) or `n`ew (read and write, made, and not there before); and
 * with permissions (`data`, octal digits), a file it can make has them, as `write` gives
 * them. A folder can't be opened. */
static void open_file(job *j) {
  int flags = O_CLOEXEC;
  switch (j->arg[0]) {
  case 'r': flags |= O_RDONLY; break;
  case 'w': flags |= O_WRONLY | O_CREAT | O_TRUNC; break;
  case 'a': flags |= O_WRONLY | O_CREAT | O_APPEND; break;
  case 'u': flags |= O_RDWR | O_CREAT; break;
  case 'n': flags |= O_RDWR | O_CREAT | O_EXCL; break;
  default: failed(j, EINVAL); return;
  }
  int mode = -1;
  if (j->data_len > 0 && (mode = mode_of(j->data)) < 0) {
    failed(j, EINVAL);
    return;
  }
  int fd = open(j->path, flags, mode >= 0 ? (mode_t)mode : (mode_t)0666);
  if (fd < 0) {
    failed(j, errno);
    return;
  }
  struct stat st;
  int err = fstat(fd, &st) < 0 ? errno : S_ISDIR(st.st_mode) ? EISDIR : 0;
  if (!err && mode >= 0 && (flags & O_CREAT) && fchmod(fd, (mode_t)mode) < 0) err = errno;
  if (err) {
    close(fd);
    failed(j, err);
    return;
  }
  j->h = must(calloc(1, sizeof *j->h));
  j->h->fd = fd;
  j->h->append = (flags & O_APPEND) != 0;
  j->ok = 1;
}

/* The path the job made, given back as its data. */
static void give_path(job *j) {
  size_t n = strlen(j->path);
  j->out = must(malloc(n > 0 ? n : 1));
  memcpy(j->out, j->path, n);
  j->out_len = (int64_t)n;
}

/* `ADOPT`: the descriptor whose number is the path, if it's open and not a folder. */
static void adopt(job *j) {
  char *end;
  long fd = strtol(j->path, &end, 10);
  struct stat st;
  if (*j->path == 0 || *end != 0 || fd < 0 || fstat((int)fd, &st) < 0) {
    failed(j, EBADF);
    return;
  }
  if (S_ISDIR(st.st_mode)) {
    failed(j, EISDIR);
    return;
  }
  fcntl((int)fd, F_SETFD, FD_CLOEXEC);
  int flags = fcntl((int)fd, F_GETFL);
  j->h = must(calloc(1, sizeof *j->h));
  j->h->fd = (int)fd;
  j->h->append = flags >= 0 && (flags & O_APPEND) != 0;
  j->ok = 1;
}

static void temp_file(job *j) {
  int fd = mkostemp(j->path, O_CLOEXEC);
  if (fd < 0) {
    failed(j, errno);
    return;
  }
  j->h = must(calloc(1, sizeof *j->h));
  j->h->fd = fd;
  give_path(j);
  j->ok = 1;
}

static void temp_folder(job *j) {
  if (!mkdtemp(j->path)) {
    failed(j, errno);
    return;
  }
  give_path(j);
  j->ok = 1;
}

/* What's been read ahead, given back: the cursor where the program thinks it is. */
static int unbuffer(handle *h) {
  if (h->buf_len > 0 && lseek(h->fd, -h->buf_len, SEEK_CUR) < 0) return errno;
  h->buf_start = h->buf_len = 0;
  return 0;
}

/* Reads up to `n` more bytes into the buffer: how many, 0 at the end, or -1 (`errno`). */
static int64_t fill(handle *h, int64_t n) {
  if (h->buf_start > 0) {
    memmove(h->buf, h->buf + h->buf_start, (size_t)h->buf_len);
    h->buf_start = 0;
  }
  if (h->buf_len + n > h->buf_room) {
    h->buf_room = (h->buf_len + n) * 2;
    h->buf = must(realloc(h->buf, (size_t)h->buf_room));
  }
  for (;;) {
    ssize_t got = read(h->fd, h->buf + h->buf_len, (size_t)n);
    if (got < 0 && errno == EINTR) continue;
    if (got > 0) h->buf_len += got;
    return got;
  }
}

/* The first `n` bytes of the buffer, taken. */
static void take(job *j, handle *h, int64_t n, int64_t skip) {
  j->out = must(malloc(n > 0 ? (size_t)n : 1));
  memcpy(j->out, h->buf + h->buf_start, (size_t)n);
  j->out_len = n;
  h->buf_start += n + skip;
  h->buf_len -= n + skip;
  if (h->buf_len == 0) h->buf_start = 0;
}

static void handle_job(job *j) {
  handle *h = j->h;
  int64_t a = (int64_t)j->a, b = (int64_t)j->b;
  int err = 0;
  j->ok = 1;
  /* Offsets, lengths and counts are whole numbers. */
  if (j->a != (double)a || j->b != (double)b) {
    failed(j, EINVAL);
    return;
  }
  switch (j->what) {
  case H_READ: {
    /* What's buffered, or one `read` of up to `a` bytes: `n` 1 for some, 0 at the end. */
    if (a < 1) a = 65536;
    if (h->buf_len == 0 && fill(h, a) < 0) {
      err = errno;
      break;
    }
    j->n = h->buf_len > 0;
    take(j, h, h->buf_len < a ? h->buf_len : a, 0);
    break;
  }
  case H_READ_LINE: {
    /* A line, without its `\n` (or `\r\n`); the last may have none. `n` 0 at the end. */
    int64_t searched = 0;
    for (;;) {
      char *at = h->buf + h->buf_start;
      char *nl = h->buf_len > searched ? memchr(at + searched, '\n', (size_t)(h->buf_len - searched)) : NULL;
      if (nl) {
        int64_t end = nl - at;
        int64_t kept = end > 0 && at[end - 1] == '\r' ? end - 1 : end;
        j->n = 1;
        take(j, h, kept, end - kept + 1);
        break;
      }
      searched = h->buf_len;
      int64_t got = fill(h, 65536);
      if (got < 0) {
        err = errno;
        break;
      }
      if (got == 0) {
        j->n = h->buf_len > 0;
        take(j, h, h->buf_len, 0);
        break;
      }
    }
    break;
  }
  case H_READ_TO_END: {
    int64_t got;
    while ((got = fill(h, 65536)) > 0) {
    }
    if (got < 0) err = errno;
    else take(j, h, h->buf_len, 0);
    break;
  }
  case H_WRITE:
  case H_WRITE_AT: {
    if (j->what == H_WRITE_AT && h->append) {
      err = EBADF;
      break;
    }
    if ((err = unbuffer(h))) break;
    int64_t at = 0;
    while (at < j->data_len) {
      ssize_t n = j->what == H_WRITE
                      ? write(h->fd, j->data + at, (size_t)(j->data_len - at))
                      : pwrite(h->fd, j->data + at, (size_t)(j->data_len - at), (off_t)(a + at));
      if (n < 0 && errno == EINTR) continue;
      if (n < 0) {
        err = errno;
        break;
      }
      at += n;
    }
    j->n = (double)at;
    break;
  }
  case H_READ_AT: {
    /* Up to `b` bytes from `a`: fewer only at the end. */
    if (a < 0 || b < 0) {
      err = EINVAL;
      break;
    }
    j->out = must(malloc(b > 0 ? (size_t)b : 1));
    int64_t at = 0;
    while (at < b) {
      ssize_t n = pread(h->fd, j->out + at, (size_t)(b - at), (off_t)(a + at));
      if (n < 0 && errno == EINTR) continue;
      if (n < 0) {
        err = errno;
        break;
      }
      if (n == 0) break;
      at += n;
    }
    j->out_len = at;
    break;
  }
  case H_SEEK: {
    /* To `a` from the start (`b` 0), the cursor (1) or the end (2): `n` is where it is. */
    if ((err = unbuffer(h))) break;
    off_t to = lseek(h->fd, (off_t)a, b == 1 ? SEEK_CUR : b == 2 ? SEEK_END : SEEK_SET);
    if (to < 0) err = errno;
    else j->n = (double)to;
    break;
  }
  case H_SIZE: {
    struct stat st;
    if (fstat(h->fd, &st) < 0) err = errno;
    else j->n = (double)st.st_size;
    break;
  }
  case H_TRUNCATE:
    /* What was read ahead may be gone. */
    if (a < 0) err = EINVAL;
    else if (!(err = unbuffer(h)) && ftruncate(h->fd, (off_t)a) < 0) err = errno;
    break;
  case H_SYNC:
#ifdef __APPLE__
    /* `fsync` on macOS leaves it in the drive's cache. */
    if (fcntl(h->fd, F_FULLFSYNC) < 0 && fsync(h->fd) < 0) err = errno;
#else
    if (fsync(h->fd) < 0) err = errno;
#endif
    break;
  case H_TRY_LOCK:
    /* `n` 1 if it's ours now, 0 if another has it. */
    if (flock(h->fd, (b ? LOCK_SH : LOCK_EX) | LOCK_NB) == 0) j->n = 1;
    else if (errno == EWOULDBLOCK) j->n = 0;
    else err = errno;
    break;
  case H_UNLOCK:
    if (flock(h->fd, LOCK_UN) < 0) err = errno;
    break;
  case H_DUP: {
    int fd = -1;
    if (!(err = unbuffer(h)) && (fd = fcntl(h->fd, F_DUPFD_CLOEXEC, 0)) < 0) err = errno;
    j->n = fd;
    break;
  }
  case H_CLOSE:
    close(h->fd);
    free(h->buf);
    free(h);
    break;
  }
  if (err) {
    free(j->out);
    j->out = NULL;
    j->out_len = 0;
    failed(j, err);
  }
}

static void run(job *j) {
  j->ok = 0;
  j->code = "";
  switch (j->what) {
  case LIST: list(j); break;
  case INFO:
  case LINK_INFO: info(j); break;
  case MAKE: make(j, 0); break;
  case MAKE_ALL: make(j, 1); break;
  case REMOVE:
    if (remove(j->path) < 0) failed(j, errno);
    else j->ok = 1;
    break;
  case REMOVE_ALL: remove_all(j); break;
  case RENAME:
    if (rename(j->path, j->arg) < 0) failed(j, errno);
    else j->ok = 1;
    break;
  case MODE: {
    int mode = mode_of(j->arg);
    if (mode < 0) failed(j, EINVAL);
    else if (chmod(j->path, (mode_t)mode) < 0) failed(j, errno);
    else j->ok = 1;
    break;
  }
  case WRITE: write_with_mode(j); break;
  case OPEN: open_file(j); break;
  case ADOPT: adopt(j); break;
  case TEMP_FILE: temp_file(j); break;
  case TEMP_FOLDER: temp_folder(j); break;
  default:
    if (j->what >= H_READ && j->h) handle_job(j);
    else failed(j, EINVAL);
  }
}

static void *worker(void *unused) {
  (void)unused;
  for (;;) {
    pthread_mutex_lock(&mutex);
    while (!work_head) pthread_cond_wait(&work, &mutex);
    job *j = work_head;
    work_head = j->next;
    if (!work_head) work_tail = NULL;
    running = j;
    pthread_mutex_unlock(&mutex);
    run(j);
    pthread_mutex_lock(&mutex);
    running = NULL;
    j->next = done_head;
    done_head = j;
    pthread_mutex_unlock(&mutex);
    char byte = 0;
    while (write(done_pipe[1], &byte, 1) < 0 && errno == EINTR) {
    }
  }
  return NULL;
}

static void start(void) {
  if (started) return;
  if (pipe(done_pipe) < 0) {
    perror("duckstruct: the file runtime couldn't make a pipe");
    abort();
  }
  for (int i = 0; i < 2; i++) fcntl(done_pipe[i], F_SETFD, FD_CLOEXEC);
  fcntl(done_pipe[0], F_SETFL, fcntl(done_pipe[0], F_GETFL, 0) | O_NONBLOCK);
  pthread_t thread;
  if (pthread_create(&thread, NULL, worker, NULL) != 0) {
    fputs("duckstruct: the file runtime couldn't start its thread\n", stderr);
    abort();
  }
  pthread_detach(thread);
  started = 1;
}

static void enqueue(job *j) {
  start();
  outstanding++;
  pthread_mutex_lock(&mutex);
  if (work_tail) work_tail->next = j;
  else work_head = j;
  work_tail = j;
  pthread_cond_signal(&work);
  pthread_mutex_unlock(&mutex);
}

/* `__fs(what, path, arg, data)`: hands the job to the helper thread. */
void ds_net_fs(void *task, double what, const void *path, const void *arg, const void *data) {
  ds_net_hold();
  job *j = must(calloc(1, sizeof *j));
  j->task = task;
  j->what = (int)what;
  j->path = copy_block(path, NULL);
  j->arg = copy_block(arg, NULL);
  j->data = copy_block(data, &j->data_len);
  enqueue(j);
}

/* The open files, by the numbers the program holds (from 1), the main thread's alone: NULL
 * once closed. Numbers aren't given twice, so one kept after `close` stays closed. */
static handle **handles;
static int64_t handle_count, handle_room;

static handle *handle_of(double id) {
  int64_t i = (int64_t)id;
  return i >= 1 && i <= handle_count && (double)i == id ? handles[i - 1] : NULL;
}

/* `__fh(what, file, a, b, data)`: something done with an open file, after what was asked
 * before. One that's closed fails at once. */
void ds_net_fh(void *task, double what, double id, double a, double b, const void *data) {
  ds_net_hold();
  handle *h = handle_of(id);
  if (!h) {
    ds_net_end_with_data(task, 0, 0, NULL, 0, "ECLOSED");
    return;
  }
  job *j = must(calloc(1, sizeof *j));
  j->task = task;
  j->what = (int)what;
  j->h = h;
  j->a = a;
  j->b = b;
  j->data = copy_block(data, &j->data_len);
  enqueue(j);
}

/* `__fh_close(file)`: 1, and it's closed once what was asked before is done; or 0 if it was
 * closed already. Nobody waits for it: the program can end first, and the system closes it. */
double ds_net_fh_close(double id) {
  handle *h = handle_of(id);
  if (!h) return 0;
  handles[(int64_t)id - 1] = NULL;
  job *j = must(calloc(1, sizeof *j));
  j->what = H_CLOSE;
  j->h = h;
  enqueue(j);
  return 1;
}

/* An `OPEN` is done: its file gets a number. */
static void opened(job *j) {
  if (handle_count == handle_room) {
    handle_room = handle_room ? handle_room * 2 : 16;
    handles = must(realloc(handles, (size_t)handle_room * sizeof *handles));
  }
  handles[handle_count++] = j->h;
  j->n = (double)handle_count;
}

/* For `ds_net_wait`: what to watch to hear of a job's end, or -1 for nothing; and what to do
 * when it can be read. */
int ds_files_fd(void) { return outstanding > 0 ? done_pipe[0] : -1; }

static void free_job(job *j) {
  free(j->path);
  free(j->arg);
  free(j->data);
  free(j->out);
  free(j);
}

void ds_files_done(void) {
  char drained[64];
  while (read(done_pipe[0], drained, sizeof drained) > 0) {
  }
  pthread_mutex_lock(&mutex);
  job *j = done_head;
  done_head = NULL;
  pthread_mutex_unlock(&mutex);
  while (j) {
    job *next = j->next;
    outstanding--;
    if ((j->what == OPEN || j->what == TEMP_FILE || j->what == ADOPT) && j->ok) {
      /* Given up on: nobody has its number to close it, or the temporary file's to remove it. */
      if (j->task) opened(j);
      else {
        close(j->h->fd);
        free(j->h);
        if (j->what == TEMP_FILE) unlink(j->path);
      }
    }
    if (j->what == TEMP_FOLDER && j->ok && !j->task) rmdir(j->path);
    if (j->task) {
      const char *text = j->ok ? "" : j->code;
      ds_net_end_with_data(j->task, j->ok, j->n, j->out, j->out_len, text);
    }
    free_job(j);
    j = next;
  }
}

#ifdef DS_CANCEL
/* Gives up on `task`, if a job has it. It fails, which nobody sees. */
void ds_files_drop(void *task) {
  pthread_mutex_lock(&mutex);
  job *found = NULL;
  for (job *j = work_head; j && !found; j = j->next)
    if (j->task == task) found = j;
  if (!found && running && running->task == task) found = running;
  for (job *j = done_head; j && !found; j = j->next)
    if (j->task == task) found = j;
  if (found) found->task = NULL;
  pthread_mutex_unlock(&mutex);
  if (found) ds_net_end_with_data(task, 0, 0, NULL, 0, "");
}
#endif
