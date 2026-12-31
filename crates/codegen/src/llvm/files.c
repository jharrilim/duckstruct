/* The `file` module's folders and paths: listing, `info`, making and removing folders and
 * files, renaming, permissions, and a write with a mode (see docs/design/files.md). Linked,
 * with `net.c`, into a program that uses one, and compiled with it with `DS_FILES`.
 *
 * - Each call is a job for a helper thread of its own, as the system's calls on files block
 *   and can't be waited for with `poll()`. A job is given its task, which `net.c` was told
 *   of (`ds_net_hold`), and the thread does the work (`ds_loop_help`). Then `finish` hands
 *   the result to `net.c` (`ds_net_end_with_data`), on the thread that asked.
 * - A job's task can be given up on (`ds_files_drop`, for `within`): it fails then, and the
 *   job, which can't be stopped, is forgotten when it's done.
 * - What a job gives is `net.c`'s: whether it worked, a number, bytes, and, if it didn't, the
 *   system's name for why (`ENOENT`), which the module's code turns into a `FileError`.
 *
 * - When nothing else is waiting, there's nobody to keep going, and a call that takes no longer than
 *   handing it over and back is done at once, on the thread that asks (`quick`). What can block for
 *   good never is, as a task that hasn't started yet may be what ends it.
 * - What can block for good, as reading a named pipe does until something's written to it, has a
 *   helper thread of its own (`ds_loop_helper`): everything else would wait for it on the one that's
 *   shared, and that can be what's to write.
 * - An open file (`open`, docs/design/open-files.md) is a handle: a number the program holds,
 *   for a `handle` that only its helper thread uses, so what's done with one happens in the
 *   order the program asked for it. The helper thread knows no numbers (`handles`): a file is
 *   given one when its `OPEN` is done, which is forgotten when the program closes it, so a closed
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
#include <stdatomic.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/file.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <unistd.h>

/* `net.c`'s: a task of ours is waiting, and it's done, with a number, bytes and a copy of
 * `text`. */
void ds_net_hold(void);
void ds_net_end_with_data(void *task, int ok, double n, const char *data, int64_t len,
                          const char *text);
/* The same, but the bytes are malloc'd, and `net.c`'s from here on. */
void ds_net_end_giving(void *task, int ok, double n, char *data, int64_t len, const char *text);

/* The same, with a block of the program's (`mapped`). */
void ds_net_end_with_block(void *task, void *block);

/* `net.c`'s: what goes to a loop's inbox, and is given to a helper thread. */
typedef struct letter {
  struct letter *next;
  void (*run)(struct letter *), (*open)(struct letter *);
  void *to;
  int64_t awaited;
} letter;
void ds_loop_help(int64_t which, void *given, void (*run)(letter *), void (*open)(letter *));
void *ds_loop_helper(void);
void ds_loop_helper_end(void *helper);
void ds_loop_help_on(void *helper, void *given, void (*run)(letter *), void (*open)(letter *));
void ds_loop_move(void *helper, void *given);
int ds_path_blocks(const char *path);
int ds_loop_alone(void);
int ds_loop_claim(int64_t which);
void ds_loop_unclaim(int64_t which);
enum { FILES = 1 };

#ifdef DS_THREADS
#define PER_LOOP _Thread_local
#else
#define PER_LOOP
#endif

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
  /* `INFO`, of a link itself rather than what it links to (`lstat`). */
  LINK_INFO = 12,
  /* An open file of the file descriptor the path is the number of, which it takes over, as
   * `OPEN` opens one: `File::from_fd`. */
  ADOPT = 13,
  /* All of a file. */
  READ = 14,
  /* A symbolic link at the path, to `arg`; and where the one there points. */
  LINK = 15,
  READ_LINK = 16,
  /* `arg`, a mode, less the umask. */
  DEFAULT_MODE = 17,
  /* All of a file of up to `SMALL` bytes. `n` is 1, and nothing's read, for what isn't one. */
  READ_SMALL = 18,
  /* `LIST` of as many folders as `arg` says, with a NUL between each two of their paths, and what each
   * name is of (`listed`). */
  LISTS = 19,
  /* A file, or the part of it that `arg` says ("from,length"), as bytes that the system reads when they're
   * looked at. */
  MAP = 20,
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

/* How many bytes are read or written in about as long as handing that over takes. */
enum { SMALL = 65536 };

/* An open file, its helper thread's alone: its descriptor, whether it was opened to append,
 * the helper if it's one of its own (as a pipe or a device can block for good), and what's been read past the cursor for `read_line`, which the cursor is put back over
 * before anything else is done at it. */
typedef struct handle {
  int fd, append;
  void *own;
  char *buf;
  int64_t buf_start, buf_len, buf_room;
} handle;

typedef struct job {
  letter letter;
  struct job *next, *previous; /* in `jobs` */
  void *task; /* NULL once it's been given up on */
  int what;
  char *path, *arg, *data;
  int64_t path_len, arg_len, data_len;
  int alone; /* on a helper of its own */
  handle *h; /* an open file's, or the one an `OPEN` made */
  double a, b;
  /* What it gave. */
  int ok;
  double n;
  char *out; /* malloc'd, or NULL */
  int64_t out_len;
  const char *code;
  void *block; /* a mapped file, or NULL */
} job;

/* Those this loop has asked for that aren't done. */
static PER_LOOP job *jobs;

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
  case ENODEV: return "ENODEV";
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

/* Large jobs, of many paths, are done by several threads: the helper's, and others that start for it and
 * end with it. Each takes some at a time until there are none left. */
enum { MOST_THREADS = 8 };

typedef struct {
  void (*one)(void *of, int64_t i);
  void *of;
  int64_t count, at_a_time;
  _Atomic int64_t next;
} shared;

static void *take_shares(void *p) {
  shared *s = p;
  for (;;) {
    int64_t from = atomic_fetch_add_explicit(&s->next, s->at_a_time, memory_order_relaxed);
    if (from >= s->count) return NULL;
    int64_t to = s->count - from < s->at_a_time ? s->count : from + s->at_a_time;
    for (int64_t i = from; i < to; i++) s->one(s->of, i);
  }
}

/* Does `one(of, i)` for each `i` to `count`: on more threads than this one if there are more than
 * `worth_it`, which is what takes longer than starting one. */
static void for_each(int64_t count, int64_t worth_it, void (*one)(void *, int64_t), void *of) {
  shared s = {.one = one, .of = of, .count = count, .at_a_time = 1 + worth_it / 16};
  pthread_t threads[MOST_THREADS];
  int64_t wanted = count / worth_it, processors = sysconf(_SC_NPROCESSORS_ONLN);
  if (wanted > processors) wanted = processors;
  if (wanted > MOST_THREADS) wanted = MOST_THREADS;
  int started = 0;
  /* (With none to be had, there's always this one.) */
  while (started < wanted - 1 && pthread_create(&threads[started], NULL, take_shares, &s) == 0) started++;
  take_shares(&s);
  for (int i = 0; i < started; i++) pthread_join(threads[i], NULL);
}

/* Where each of the paths in the job's, with a NUL between each two, starts: as many as `arg` says, or one
 * without. NULL, with the job failed, if there aren't so many, as one has a NUL in it. */
static const char **paths_of(job *j, int64_t *count) {
  int64_t n = j->arg_len > 0 ? strtoll(j->arg, NULL, 10) : 1, found = 0;
  const char **paths = must(malloc((size_t)(n + 1) * sizeof *paths));
  const char *at = j->path, *end = j->path + j->path_len;
  while (n > 0 && found <= n) {
    if (found < n) paths[found] = at;
    found++;
    const char *nul = memchr(at, 0, (size_t)(end - at));
    if (!nul) break;
    at = nul + 1;
  }
  if (found != n) {
    free(paths);
    failed(j, EINVAL);
    return NULL;
  }
  *count = n;
  return paths;
}

/* The folder that all of a job's paths are in, open, so that the system needn't find it again for each. */
typedef struct {
  int fd;     /* or `AT_FDCWD`, with a length of 0, if there's none */
  size_t len; /* how much of each path it is, with the `/` after it */
} base;

#ifdef O_PATH
enum { TO_LOOK_FROM = O_PATH };
#else
enum { TO_LOOK_FROM = O_RDONLY };
#endif

static base base_of(const char **paths, int64_t count) {
  base none = {AT_FDCWD, 0};
  /* (For a few, finding it takes as long.) */
  if (count < 16) return none;
  size_t len = strlen(paths[0]);
  for (int64_t i = 1; i < count && len > 0; i++) {
    size_t same = 0;
    while (same < len && paths[i][same] == paths[0][same]) same++;
    len = same;
  }
  while (len > 0 && paths[0][len - 1] != '/') len--;
  if (len == 0) return none;
  char *path = must(strndup(paths[0], len));
  base b = {open(path, TO_LOOK_FROM | O_DIRECTORY | O_CLOEXEC), len};
  free(path);
  return b.fd < 0 ? none : b;
}

/* What `path` is from there, and in `fd`, what to look from. */
static const char *from_base(base b, const char *path, int *fd) {
  const char *rest = path + b.len;
  /* (Nothing would be no path, and one that starts with a `/` would be another.) */
  int is_whole = *rest == 0 || *rest == '/';
  *fd = is_whole ? AT_FDCWD : b.fd;
  return is_whole ? path : rest;
}

static void close_base(base b) {
  if (b.len > 0) close(b.fd);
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

/* What `INFO` says about a path, `__info_at` in the module's code: the name of what went wrong, or
 * zeros and then its permission bits as octal digits, and numbers, lowest byte first. */
typedef struct {
  char code[16], mode[8];
  unsigned char kind[8], size[8], modified[8], changed[8], inode[8], device[8], user[8], group[8];
} about;

static void put(unsigned char out[8], uint64_t n) {
  for (int i = 0; i < 8; i++) out[i] = (unsigned char)(n >> (8 * i));
}

static uint64_t nanoseconds(struct timespec t) {
  return (uint64_t)((int64_t)t.tv_sec * 1000000000 + (int64_t)t.tv_nsec);
}

/* As `%o` writes it. */
static void put_octal(char out[8], unsigned mode) {
  int digits = 1;
  while (mode >> (3 * digits)) digits++;
  for (int i = 0; i < digits; i++) out[i] = (char)('0' + (mode >> (3 * (digits - 1 - i)) & 7));
}

static void info_of(base b, const char *path, int follow, about *a) {
  struct stat st;
  memset(a, 0, sizeof *a);
  int fd;
  const char *rest = from_base(b, path, &fd);
  if (fstatat(fd, rest, &st, follow ? 0 : AT_SYMLINK_NOFOLLOW) < 0) {
    snprintf(a->code, sizeof a->code, "%s", errno_name(errno));
    return;
  }
  put_octal(a->mode, (unsigned)(st.st_mode & 07777));
  put(a->kind, S_ISREG(st.st_mode) ? 1 : S_ISDIR(st.st_mode) ? 2 : S_ISLNK(st.st_mode) ? 3 : 4);
  put(a->size, (uint64_t)st.st_size);
#ifdef __APPLE__
  put(a->modified, nanoseconds(st.st_mtimespec));
  put(a->changed, nanoseconds(st.st_ctimespec));
#else
  put(a->modified, nanoseconds(st.st_mtim));
  put(a->changed, nanoseconds(st.st_ctim));
#endif
  put(a->inode, (uint64_t)st.st_ino);
  put(a->device, (uint64_t)st.st_dev);
  put(a->user, (uint64_t)st.st_uid);
  put(a->group, (uint64_t)st.st_gid);
}

typedef struct {
  const char **paths;
  about *all;
  int follow;
  base base;
} infos;

static void one_info(void *of, int64_t i) {
  infos *w = of;
  info_of(w->base, w->paths[i], w->follow, &w->all[i]);
}

/* An `about` of the path; or, with `arg`, of as many as it says, with a NUL between each two.
 * One that's gone wrong says so in its own. */
static void info(job *j) {
  int64_t count;
  const char **paths = paths_of(j, &count);
  if (!paths) return;
  about *all = must(malloc(count > 0 ? (size_t)count * sizeof *all : 1));
  infos w = {paths, all, j->what == INFO, base_of(paths, count)};
  for_each(count, 512, one_info, &w);
  close_base(w.base);
  free(paths);
  j->ok = 1;
  j->out = (char *)all;
  j->out_len = count * (int64_t)sizeof *all;
}

/* What `LISTS` says of a folder, `__listed_at` in the module's code: the name of what went wrong, or zeros;
 * how many names there are, and how many bytes they take. After it come a byte for what each is of, as in an
 * `about`, and the names, in order, with a `/` between each two. */
typedef struct {
  char code[16];
  unsigned char count[8], length[8];
} listed;

typedef struct {
  char kind, name[];
} entry;

static int by_entry_name(const void *a, const void *b) {
  return strcmp((*(entry *const *)a)->name, (*(entry *const *)b)->name);
}

/* What the entry is of, itself rather than what it links to. Not every file system says when it lists. */
static char kind_of(DIR *dir, const struct dirent *e) {
  switch (e->d_type) {
  case DT_REG: return 1;
  case DT_DIR: return 2;
  case DT_LNK: return 3;
  case DT_UNKNOWN: break;
  default: return 4;
  }
  struct stat st;
  if (fstatat(dirfd(dir), e->d_name, &st, AT_SYMLINK_NOFOLLOW) < 0) return 4;
  return S_ISREG(st.st_mode) ? 1 : S_ISDIR(st.st_mode) ? 2 : S_ISLNK(st.st_mode) ? 3 : 4;
}

typedef struct {
  char *data;
  int64_t len;
} piece;

/* The folder at `path`, as a `listed` and what comes after it. */
static piece list_one(base b, const char *path) {
  listed head;
  memset(&head, 0, sizeof head);
  entry **entries = NULL;
  int64_t count = 0, room = 0, length = 0;
  int from;
  const char *rest = from_base(b, path, &from);
  int fd = openat(from, rest, O_RDONLY | O_NONBLOCK | O_DIRECTORY | O_CLOEXEC);
  DIR *dir = fd < 0 ? NULL : fdopendir(fd);
  int err = dir ? 0 : errno;
  if (!dir && fd >= 0) close(fd);
  while (dir) {
    errno = 0;
    struct dirent *e = readdir(dir);
    if (!e) {
      err = errno;
      break;
    }
    const char *name = e->d_name;
    if (strcmp(name, ".") == 0 || strcmp(name, "..") == 0) continue;
    if (count == room) {
      room = room ? room * 2 : 16;
      entries = must(realloc(entries, (size_t)room * sizeof *entries));
    }
    size_t n = strlen(name);
    entry *made = must(malloc(sizeof *made + n + 1));
    made->kind = kind_of(dir, e);
    memcpy(made->name, name, n + 1);
    entries[count++] = made;
    length += (int64_t)n + (count > 1);
  }
  if (dir) closedir(dir);
  int64_t shown = err ? 0 : count;
  if (err) {
    snprintf(head.code, sizeof head.code, "%s", errno_name(err));
    length = 0;
  }
  put(head.count, (uint64_t)shown);
  put(head.length, (uint64_t)length);
  if (shown > 1) qsort(entries, (size_t)shown, sizeof *entries, by_entry_name);
  piece out = {NULL, (int64_t)sizeof head + shown + length};
  out.data = must(malloc((size_t)out.len));
  memcpy(out.data, &head, sizeof head);
  char *kinds = out.data + sizeof head, *names = kinds + shown;
  for (int64_t i = 0; i < shown; i++) {
    kinds[i] = entries[i]->kind;
    if (i > 0) *names++ = '/';
    size_t n = strlen(entries[i]->name);
    memcpy(names, entries[i]->name, n);
    names += n;
  }
  for (int64_t i = 0; i < count; i++) free(entries[i]);
  free(entries);
  return out;
}

typedef struct {
  const char **paths;
  piece *pieces;
  base base;
} lists;

static void one_list(void *of, int64_t i) {
  lists *w = of;
  w->pieces[i] = list_one(w->base, w->paths[i]);
}

static void list_all(job *j) {
  int64_t count;
  const char **paths = paths_of(j, &count);
  if (!paths) return;
  piece *pieces = must(malloc((size_t)(count + 1) * sizeof *pieces));
  lists w = {paths, pieces, base_of(paths, count)};
  for_each(count, 32, one_list, &w);
  close_base(w.base);
  int64_t total = 0;
  for (int64_t i = 0; i < count; i++) total += pieces[i].len;
  char *out = must(malloc(total ? (size_t)total : 1));
  int64_t at = 0;
  for (int64_t i = 0; i < count; i++) {
    memcpy(out + at, pieces[i].data, (size_t)pieces[i].len);
    at += pieces[i].len;
    free(pieces[i].data);
  }
  free(pieces);
  free(paths);
  j->ok = 1;
  j->out = out;
  j->out_len = total;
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
 * it is, before anything is written; or with no mode (""), as any new file is made. `n` is how
 * many bytes were written. */
static void write_with_mode(job *j) {
  int given = j->arg_len > 0;
  int mode = given ? mode_of(j->arg) : 0666;
  if (mode < 0) {
    failed(j, EINVAL);
    return;
  }
  int fd = open(j->path, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC, (mode_t)mode);
  if (fd < 0) {
    failed(j, errno);
    return;
  }
  if (given && fchmod(fd, (mode_t)mode) < 0) {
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

/* All of the file at the path. */
static void read_all(job *j) {
  int fd = open(j->path, O_RDONLY | O_CLOEXEC);
  if (fd < 0) {
    failed(j, errno);
    return;
  }
  struct stat st;
  /* (One more than there is, so that the read after the last finds the end.) */
  size_t room = fstat(fd, &st) == 0 && st.st_size > 0 ? (size_t)st.st_size + 1 : 65536, at = 0;
  char *out = must(malloc(room));
  for (;;) {
    if (at == room) out = must(realloc(out, room *= 2));
    ssize_t n = read(fd, out + at, room - at);
    if (n < 0 && errno == EINTR) continue;
    if (n < 0) {
      int err = errno;
      free(out);
      close(fd);
      failed(j, err);
      return;
    }
    if (n == 0) break;
    at += (size_t)n;
  }
  close(fd);
  j->ok = 1;
  j->out = out;
  j->out_len = (int64_t)at;
}

/* The file at the path, if it's small. That there's none is known from asking what's there, and the
 * file says how long it is, so one call each opens, reads and closes it. */
static void read_small(job *j) {
  struct stat st;
  if (stat(j->path, &st) < 0) {
    failed(j, errno);
    return;
  }
  j->ok = 1;
  j->n = 1;
  if (!S_ISREG(st.st_mode) || st.st_size > SMALL) return;
  /* One that says it's empty may be of the system's, which has something in it anyway, and could even
   * wait for more (`/proc/kmsg`). */
  int empty = st.st_size == 0;
  size_t room = empty ? 4096 : (size_t)st.st_size + 1, at = 0;
  int fd = open(j->path, O_RDONLY | O_CLOEXEC | (empty ? O_NONBLOCK : 0));
  if (fd < 0) {
    failed(j, errno);
    return;
  }
  char *out = must(malloc(room));
  for (;;) {
    ssize_t n = read(fd, out + at, room - at);
    if (n < 0 && errno == EINTR) continue;
    if (n < 0 && errno != EAGAIN) {
      failed(j, errno);
      break;
    }
    if (n > 0) at += (size_t)n;
    /* Less than there's room for is the end, but not of the system's. */
    if (n == 0 || (n > 0 && !empty && at < room)) {
      j->n = 0;
      break;
    }
    /* It's to be waited for, or has become longer than small. */
    if (n < 0 || at > SMALL) break;
    if (at == room) out = must(realloc(out, room *= 2));
  }
  close(fd);
  if (j->ok && j->n == 0) {
    j->out = out;
    j->out_len = (int64_t)at;
  } else {
    free(out);
  }
}

/* Whether blocks have a tag before them that says how to free one: not under AddressSanitizer, where they're
 * all `malloc`'s own (`runtime.rs`). */
#if defined(__SANITIZE_ADDRESS__)
#define HAS_TAGS 0
#elif defined(__has_feature)
#if __has_feature(address_sanitizer)
#define HAS_TAGS 0
#endif
#endif
#ifndef HAS_TAGS
#define HAS_TAGS 1
#endif

/* What's before a mapped file's bytes: where its mapping starts and how long it is, then the tag that says
 * it's one (`runtime.rs`'s `MAPPED`), and a counted block's header. */
typedef struct {
  void *base;
  int64_t bytes, tag;
  int64_t count, length, capacity;
} before_mapped;

/* `n` bytes of the file from `from` on, as a counted block, or NULL if it can't be done. The mapping is
 * private, so that what's written to it, the header and what a program does to bytes that only it has among
 * that, takes a page of memory and never reaches the file. */
static void *mapped(int fd, int64_t from, int64_t n) {
  int64_t page = sysconf(_SC_PAGESIZE), into = from % page;
  /* A count has to be at a multiple of 8. */
  if (!HAS_TAGS || from % 8 != 0) return NULL;
  /* With a page before it, if there isn't room in the first for what's before the bytes; and after the last
   * byte a NUL, as every block has. */
  int64_t head = into >= (int64_t)sizeof(before_mapped) ? 0 : page;
  int64_t total = head + (into + n + 1 + page - 1) / page * page;
  char *base = mmap(NULL, (size_t)total, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
  if (base == MAP_FAILED) return NULL;
  if (mmap(base + head, (size_t)(into + n), PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_FIXED, fd,
           (off_t)(from - into)) == MAP_FAILED) {
    munmap(base, (size_t)total);
    return NULL;
  }
  char *data = base + head + into;
  data[n] = 0;
  before_mapped *b = (before_mapped *)data - 1;
  *b = (before_mapped){base, total, INT64_MIN, 1, n, n};
  return data;
}

static void unmap(void *data) {
  before_mapped *b = (before_mapped *)data - 1;
  munmap(b->base, (size_t)b->bytes);
}

/* The part of the file at the path that `arg` says: mapped if it's large, and can be, or else read. */
static void map_file(job *j) {
  char *comma, *end;
  double from_n = strtod(j->arg, &comma), length_n = strtod(*comma ? comma + 1 : comma, &end);
  int64_t from = (int64_t)from_n, length = (int64_t)length_n;
  if (from_n != (double)from || length_n != (double)length || from < 0) {
    failed(j, EINVAL);
    return;
  }
  if (ds_path_blocks(j->path)) {
    failed(j, ENODEV);
    return;
  }
  int fd = open(j->path, O_RDONLY | O_CLOEXEC);
  struct stat st;
  if (fd < 0 || fstat(fd, &st) < 0) {
    failed(j, errno);
    if (fd >= 0) close(fd);
    return;
  }
  if (st.st_size == 0 && from == 0 && length < 0) {
    /* It may be one of the system's, which says so whatever's in it. */
    close(fd);
    read_small(j);
    j->n = 0;
    return;
  }
  int64_t left = st.st_size > from ? st.st_size - from : 0;
  int64_t n = length < 0 || length > left ? left : length;
  j->ok = 1;
  if (n > SMALL && (j->block = mapped(fd, from, n))) {
    close(fd);
    return;
  }
  char *out = must(malloc(n > 0 ? (size_t)n : 1));
  int64_t at = 0;
  while (at < n) {
    ssize_t got = pread(fd, out + at, (size_t)(n - at), (off_t)(from + at));
    if (got < 0 && errno == EINTR) continue;
    if (got < 0) {
      failed(j, errno);
      break;
    }
    if (got == 0) break;
    at += got;
  }
  /* (A folder's size says nothing, but reading one does.) */
  if (n == 0 && S_ISDIR(st.st_mode)) failed(j, EISDIR);
  close(fd);
  if (!j->ok) {
    free(out);
    return;
  }
  j->out = out;
  j->out_len = at;
}

/* Where the link at the path points. */
static void read_link(job *j) {
  for (size_t room = 256;; room *= 2) {
    char *out = must(malloc(room));
    ssize_t n = readlink(j->path, out, room);
    if (n >= 0 && (size_t)n < room) {
      j->ok = 1;
      j->out = out;
      j->out_len = n;
      return;
    }
    int err = errno;
    free(out);
    if (n < 0) {
      failed(j, err);
      return;
    }
  }
}

/* The process's umask. Linux says what it is; elsewhere the only way to ask is to set another,
 * which is for a moment one that keeps others out rather than letting them in. */
static int current_umask(void) {
  int mask = -1;
  FILE *status = fopen("/proc/self/status", "re");
  if (status) {
    char line[256];
    unsigned found;
    while (mask < 0 && fgets(line, sizeof line, status))
      if (sscanf(line, "Umask: %o", &found) == 1) mask = (int)found;
    fclose(status);
  }
  if (mask < 0) {
    mode_t was = umask(077);
    umask(was);
    mask = (int)was;
  }
  return mask;
}

static void default_mode(job *j) {
  int mode = mode_of(j->arg);
  if (mode < 0) {
    failed(j, EINVAL);
    return;
  }
  char text[8];
  int n = snprintf(text, sizeof text, "%o", (unsigned)(mode & ~current_umask()));
  j->ok = 1;
  j->out = must(malloc((size_t)n));
  memcpy(j->out, text, (size_t)n);
  j->out_len = n;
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
  if (!S_ISREG(st.st_mode)) j->h->own = ds_loop_helper();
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
  if (!S_ISREG(st.st_mode)) j->h->own = ds_loop_helper();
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

/* On the helper thread. */
static void run(letter *l) {
  job *j = (job *)l;
  j->ok = 0;
  j->code = "";
  /* The system's paths end at a NUL, so one with a NUL in it would be another's. (`INFO` and `LISTS` have them
   * between their paths, and says so itself.) */
  int has_nul = j->path && j->what != INFO && j->what != LINK_INFO && j->what != LISTS &&
                memchr(j->path, 0, (size_t)j->path_len);
  if (has_nul || (j->arg && memchr(j->arg, 0, (size_t)j->arg_len))) {
    failed(j, EINVAL);
    return;
  }
  if (!j->alone && (j->what == READ || j->what == WRITE || j->what == OPEN) && ds_path_blocks(j->path)) {
    j->alone = 1;
    void *own = ds_loop_helper();
    ds_loop_move(own, l);
    ds_loop_helper_end(own);
    return;
  }
  switch (j->what) {
  case LIST: list(j); break;
  case INFO:
  case LINK_INFO: info(j); break;
  case LISTS: list_all(j); break;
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
  case READ: read_all(j); break;
  case READ_SMALL: read_small(j); break;
  case MAP: map_file(j); break;
  case LINK:
    if (symlink(j->arg, j->path) < 0) failed(j, errno);
    else j->ok = 1;
    break;
  case READ_LINK: read_link(j); break;
  case DEFAULT_MODE: default_mode(j); break;
  case TEMP_FILE: temp_file(j); break;
  case TEMP_FOLDER: temp_folder(j); break;
  default:
    if (j->what >= H_READ && j->h) handle_job(j);
    else failed(j, EINVAL);
  }
}

static void finish(letter *l);
static void over(job *j);

/* Whether the job takes about as long as handing it over, and can't block for good. */
static int quick(job *j) {
  switch (j->what) {
  case LIST:
  case MAKE:
  case MAKE_ALL:
  case REMOVE:
  case RENAME:
  case MODE:
  case TEMP_FILE:
  case TEMP_FOLDER:
  case ADOPT:
  case LINK:
  case READ_LINK:
  case DEFAULT_MODE:
  case READ_SMALL: return 1;
  /* (Any other part is read, and that can be large.) */
  case MAP: return strtoll(j->arg, NULL, 10) % 8 == 0;
  case INFO:
  case LINK_INFO: return j->path_len <= SMALL;
  /* (One folder can have any number of names in it, but nobody waits while there's nothing else.) */
  case LISTS: return j->path_len <= SMALL / 16;
  case OPEN: return !ds_path_blocks(j->path);
  case WRITE: return j->data_len <= SMALL && !ds_path_blocks(j->path);
  case H_READ_LINE:
  case H_SEEK:
  case H_SIZE:
  case H_TRUNCATE:
  case H_TRY_LOCK:
  case H_UNLOCK:
  case H_CLOSE:
  case H_DUP: return 1;
  case H_READ: return j->a <= SMALL;
  case H_READ_AT: return j->b <= SMALL;
  case H_WRITE:
  case H_WRITE_AT: return j->data_len <= SMALL;
  default: return 0;
  }
}

static void enqueue(job *j) {
  j->next = jobs;
  if (jobs) jobs->previous = j;
  jobs = j;
  if (j->h && j->h->own) ds_loop_help_on(j->h->own, j, run, finish);
  else ds_loop_help(FILES, j, run, finish);
}

/* `__fs(what, path, arg, data)`: hands the job to the helper thread. */
void ds_net_fs(void *task, double what, const void *path, const void *arg, const void *data) {
  ds_net_hold();
  job *j = must(calloc(1, sizeof *j));
  j->task = task;
  j->what = (int)what;
  j->path = copy_block(path, &j->path_len);
  j->arg = copy_block(arg, &j->arg_len);
  j->data = copy_block(data, &j->data_len);
  if (ds_loop_alone() && quick(j)) {
    run(&j->letter);
    over(j);
  } else {
    enqueue(j);
  }
}

/* The open files, by the numbers the program holds (from 1): NULL once closed. Numbers aren't
 * given twice, so one kept after `close` stays closed. */
static pthread_mutex_t handles_mutex = PTHREAD_MUTEX_INITIALIZER;
static handle **handles;
static int64_t handle_count, handle_room;

/* The file with number `id`, or NULL. With the lock, until a job that uses it is handed over: a job
 * that closes it is then after that one. */
static handle *handle_of(double id) {
  int64_t i = (int64_t)id;
  return i >= 1 && i <= handle_count && (double)i == id ? handles[i - 1] : NULL;
}

/* `__fh(what, file, a, b, data)`: something done with an open file, after what was asked
 * before. One that's closed fails at once. */
void ds_net_fh(void *task, double what, double id, double a, double b, const void *data) {
  ds_net_hold();
  pthread_mutex_lock(&handles_mutex);
  handle *h = handle_of(id);
  if (!h) {
    pthread_mutex_unlock(&handles_mutex);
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
  /* (With its helper, which only a file of its own kind has another of, nobody else has it.) */
  int here = !h->own && ds_loop_alone() && quick(j) && ds_loop_claim(FILES);
  if (!here) enqueue(j);
  pthread_mutex_unlock(&handles_mutex);
  if (here) {
    run(&j->letter);
    ds_loop_unclaim(FILES);
    over(j);
  }
}

/* `__fh_close(file)`: 1, and it's closed once what was asked before is done; or 0 if it was
 * closed already. Nobody waits for it: the program can end first, and the system closes it. */
double ds_net_fh_close(double id) {
  pthread_mutex_lock(&handles_mutex);
  handle *h = handle_of(id);
  if (h) handles[(int64_t)id - 1] = NULL;
  pthread_mutex_unlock(&handles_mutex);
  if (!h) return 0;
  job *j = must(calloc(1, sizeof *j));
  j->what = H_CLOSE;
  j->h = h;
  void *own = h->own;
  if (!own && ds_loop_claim(FILES)) {
    run(&j->letter);
    ds_loop_unclaim(FILES);
    over(j);
    return 1;
  }
  enqueue(j);
  if (own) ds_loop_helper_end(own);
  return 1;
}

/* An `OPEN` is done: its file gets a number. */
static void opened(job *j) {
  pthread_mutex_lock(&handles_mutex);
  if (handle_count == handle_room) {
    handle_room = handle_room ? handle_room * 2 : 16;
    handles = must(realloc(handles, (size_t)handle_room * sizeof *handles));
  }
  handles[handle_count++] = j->h;
  j->n = (double)handle_count;
  pthread_mutex_unlock(&handles_mutex);
}

static void free_job(job *j) {
  free(j->path);
  free(j->arg);
  free(j->data);
  free(j->out);
  free(j);
}

/* The job is done, back on the loop that asked for it. */
static void finish(letter *l) {
  job *j = (job *)l;
  if (j->previous) j->previous->next = j->next;
  else jobs = j->next;
  if (j->next) j->next->previous = j->previous;
  over(j);
}

/* Its result, for its task. */
static void over(job *j) {
  if ((j->what == OPEN || j->what == TEMP_FILE || j->what == ADOPT) && j->ok) {
    /* Given up on: nobody has its number to close it, or the temporary file's to remove it. */
    if (j->task) opened(j);
    else {
      close(j->h->fd);
      if (j->h->own) ds_loop_helper_end(j->h->own);
      free(j->h);
      if (j->what == TEMP_FILE) unlink(j->path);
    }
  }
  if (j->what == TEMP_FOLDER && j->ok && !j->task) rmdir(j->path);
  if (j->block) {
    if (j->task) ds_net_end_with_block(j->task, j->block);
    else unmap(j->block);
  } else if (j->task) {
    const char *text = j->ok ? "" : j->code;
    ds_net_end_giving(j->task, j->ok, j->n, j->out, j->out_len, text);
    j->out = NULL;
  }
  free_job(j);
}

#ifdef DS_CANCEL
/* Gives up on `task`, if a job has it. It fails, which nobody sees. */
void ds_files_drop(void *task) {
  job *j = jobs;
  while (j && j->task != task) j = j->next;
  if (!j) return;
  j->task = NULL;
  ds_net_end_with_data(task, 0, 0, NULL, 0, "");
}
#endif
