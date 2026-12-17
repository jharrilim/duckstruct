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
  APPEND = 9,
};

typedef struct job {
  struct job *next;
  void *task; /* NULL once it's been given up on */
  int what;
  char *path, *arg, *data;
  int64_t data_len;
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
  if (stat(j->path, &st) < 0) {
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
 * it is, before anything is written. `n` is how many bytes were written. With `append`, the
 * data goes after what the file has, and one that isn't there is made as `open` would (0666,
 * less the umask), with no mode of its own. */
static void write_with_mode(job *j, int append) {
  int mode = append ? 0666 : mode_of(j->arg);
  if (mode < 0) {
    failed(j, EINVAL);
    return;
  }
  int how = append ? O_APPEND : O_TRUNC;
  int fd = open(j->path, O_WRONLY | O_CREAT | how | O_CLOEXEC, (mode_t)mode);
  if (fd < 0) {
    failed(j, errno);
    return;
  }
  if (!append && fchmod(fd, (mode_t)mode) < 0) {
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

static void run(job *j) {
  j->ok = 0;
  j->code = "";
  switch (j->what) {
  case LIST: list(j); break;
  case INFO: info(j); break;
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
  case WRITE: write_with_mode(j, 0); break;
  case APPEND: write_with_mode(j, 1); break;
  default: failed(j, EINVAL);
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

/* `__fs(what, path, arg, data)`: hands the job to the helper thread. */
void ds_net_fs(void *task, double what, const void *path, const void *arg, const void *data) {
  ds_net_hold();
  start();
  job *j = must(calloc(1, sizeof *j));
  j->task = task;
  j->what = (int)what;
  j->path = copy_block(path, NULL);
  j->arg = copy_block(arg, NULL);
  j->data = copy_block(data, &j->data_len);
  outstanding++;
  pthread_mutex_lock(&mutex);
  if (work_tail) work_tail->next = j;
  else work_head = j;
  work_tail = j;
  pthread_cond_signal(&work);
  pthread_mutex_unlock(&mutex);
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
