/* Running other programs, for the `os` module (see docs/design/process.md). Linked, with
 * `net.c`, into a program that can start one, and compiled with it with `DS_PROCESS`.
 * Everything here runs on the program's main thread, except the signal's handler.
 *
 * - Children are a table, and a handle is made as `net.c`'s are: 0 is never one, and a closed
 *   handle never names another child.
 * - A child's pipes are slots in `net.c`'s table, so it's that which reads and writes them.
 * - A child that ends sends SIGCHLD, whose handler writes a byte to a pipe `ds_net_wait`
 *   watches. `ds_process_ended` then asks about each child of ours, and no other.
 * - One that's closed while it runs is killed, and stays in the table until it has been asked
 *   about, so that the system can forget it. It doesn't keep the program running.
 *
 * Strings and bytes from the program are counted blocks, as in `net.c`. */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <spawn.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/resource.h>
#include <sys/stat.h>
#include <sys/wait.h>
#include <unistd.h>

extern char **environ;

/* `net.c`'s: a slot for a pipe's end, which it takes over (0 if there's no room); closing
 * one; a task of ours is waiting, and it's done, with a copy of `text`; and an errno's name. */
double ds_net_pipe(int fd);
double ds_net_close(double handle);
void ds_net_hold(void);
void ds_net_end_with(void *task, int ok, double n, const char *text);
const char *ds_net_errno_name(int err);
void *ds_net_block(const char *text, int64_t length);
#ifdef DS_SIGNALS
/* `signals.c`'s: the system's number for a signal's code, and those the program ignores. */
int ds_signal_number(int code);
void ds_signals_ignored(sigset_t *set);
#endif

#define MAX_CHILDREN 65536

/* What a child's stdin, stdout or stderr is: `os`'s `Stdio`. */
enum { PIPE = 0, INHERIT = 1, NONE = 2 };

typedef struct waiter {
  struct waiter *next;
  void *task;
} waiter;

typedef struct {
  int used;
  int64_t gen;
  pid_t pid;
  /* Whether it has ended, and how, as `waitpid` says; and whether its handle is closed. */
  int ended, status, closed;
  /* Its pipes' slots, or 0. */
  double streams[3];
  waiter *waiting;
} child;

static child *children;
static int64_t child_count;
/* How many are still running, as far as we know. */
static int64_t running;
static int ended_pipe[2];
static int set_up;
/* Why the last spawn failed. */
static const char *problem = "";

static void *must(void *p) {
  if (!p) {
    fputs("duckstruct: out of memory in the process runtime\n", stderr);
    abort();
  }
  return p;
}

static int64_t block_length(const void *block) { return ((const int64_t *)block)[-2]; }

static void on_child(int signal) {
  (void)signal;
  int before = errno;
  /* A full pipe says it already. */
  ssize_t sent = write(ended_pipe[1], "", 1);
  (void)sent;
  errno = before;
}

/* `fd`, or a copy of it in its place, that no child inherits and that isn't 0, 1 or 2, which a
 * child's own go in. -1 if there's no room for one. */
static int out_of_the_way(int fd) {
  int kept = fcntl(fd, F_DUPFD_CLOEXEC, 3);
  int err = errno;
  close(fd);
  errno = err;
  return kept;
}

/* A pipe, both of whose ends are `out_of_the_way`. */
static int new_pipe(int ends[2]) {
  if (pipe(ends) < 0) return -1;
  ends[0] = out_of_the_way(ends[0]);
  ends[1] = out_of_the_way(ends[1]);
  if (ends[0] >= 0 && ends[1] >= 0) return 0;
  int err = errno;
  if (ends[0] >= 0) close(ends[0]);
  if (ends[1] >= 0) close(ends[1]);
  errno = err;
  return -1;
}

static int setup(void) {
  if (set_up) return 0;
  if (new_pipe(ended_pipe) < 0) return -1;
  for (int i = 0; i < 2; i++) fcntl(ended_pipe[i], F_SETFL, O_NONBLOCK);
  struct sigaction action;
  memset(&action, 0, sizeof action);
  action.sa_handler = on_child;
  sigemptyset(&action.sa_mask);
  /* So that what a file's helper thread is reading isn't cut short. */
  action.sa_flags = SA_RESTART | SA_NOCLDSTOP;
  sigaction(SIGCHLD, &action, NULL);
  set_up = 1;
  return 0;
}

static double handle_of(int64_t i) { return (double)(children[i].gen * MAX_CHILDREN + i + 1); }

static child *lookup(double handle) {
  if (!(handle >= 1)) return NULL;
  int64_t h = (int64_t)handle - 1;
  int64_t i = h % MAX_CHILDREN, gen = h / MAX_CHILDREN;
  if (i >= child_count) return NULL;
  child *c = &children[i];
  return c->used && !c->closed && c->gen == gen ? c : NULL;
}

/* A free place in the table, or -1 if it's full. */
static int64_t new_child(void) {
  int64_t i;
  for (i = 0; i < child_count; i++)
    if (!children[i].used) return i;
  if (i == MAX_CHILDREN) return -1;
  int64_t count = child_count ? child_count * 2 : 8;
  children = must(realloc(children, (size_t)count * sizeof *children));
  memset(children + child_count, 0, (size_t)(count - child_count) * sizeof *children);
  child_count = count;
  return i;
}

static void forget(child *c) {
  int64_t gen = c->gen;
  memset(c, 0, sizeof *c);
  c->gen = gen + 1;
}

/* `SIGKILL` for 9, in `name`. */
static void signal_name(int number, char name[16]) {
  static const struct {
    int number;
    const char *name;
  } known[] = {
      {SIGHUP, "SIGHUP"},   {SIGINT, "SIGINT"},   {SIGQUIT, "SIGQUIT"}, {SIGILL, "SIGILL"},
      {SIGTRAP, "SIGTRAP"}, {SIGABRT, "SIGABRT"}, {SIGBUS, "SIGBUS"},   {SIGFPE, "SIGFPE"},
      {SIGKILL, "SIGKILL"}, {SIGUSR1, "SIGUSR1"}, {SIGSEGV, "SIGSEGV"}, {SIGUSR2, "SIGUSR2"},
      {SIGPIPE, "SIGPIPE"}, {SIGALRM, "SIGALRM"}, {SIGTERM, "SIGTERM"}, {SIGXCPU, "SIGXCPU"},
      {SIGXFSZ, "SIGXFSZ"}, {SIGSYS, "SIGSYS"},
  };
  snprintf(name, 16, "SIG%d", number);
  for (size_t i = 0; i < sizeof known / sizeof *known; i++)
    if (known[i].number == number) snprintf(name, 16, "%s", known[i].name);
}

/* Finishes `task` with how `c` ended: its status, or the name of the signal that ended it. */
static void say_how(child *c, void *task) {
  char name[16] = "";
  if (WIFSIGNALED(c->status)) signal_name(WTERMSIG(c->status), name);
  ds_net_end_with(task, 1, WIFEXITED(c->status) ? WEXITSTATUS(c->status) : 0, name);
}

/* Asks the system which children have ended, and tells what waits for them. */
static void ask(void) {
  for (int64_t i = 0; i < child_count; i++) {
    child *c = &children[i];
    if (!c->used || c->ended) continue;
    pid_t got;
    do got = waitpid(c->pid, &c->status, WNOHANG);
    while (got < 0 && errno == EINTR);
    if (got == 0) continue;
    /* One the system can't tell us about (-1) has ended all the same. */
    if (got < 0) c->status = 0;
    c->ended = 1;
    running--;
    waiter *w = c->waiting;
    c->waiting = NULL;
    while (w) {
      waiter *next = w->next;
      say_how(c, w->task);
      free(w);
      w = next;
    }
    if (c->closed) forget(c);
  }
}

/* For `ds_net_wait`: what to watch to hear of a child's end, or -1 for nothing; and what to do
 * when it can be read. */
int ds_process_fd(void) { return running > 0 ? ended_pipe[0] : -1; }

void ds_process_ended(void) {
  char drained[64];
  while (read(ended_pipe[0], drained, sizeof drained) > 0) {
  }
  ask();
}

/* The entries of `block`, each followed by a NUL, after those of `before`: an array that ends
 * with NULL, whose strings are theirs. NULL if there aren't `count`: one had a NUL in it. */
static char **entries(char **before, int64_t kept, const void *block, double count) {
  const char *text = block;
  int64_t length = block_length(block), found = 0;
  for (int64_t i = 0; i < length; i++) found += text[i] == 0;
  if ((double)found != count) return NULL;
  char **all = must(malloc((size_t)(kept + found + 1) * sizeof *all));
  if (kept) memcpy(all, before, (size_t)kept * sizeof *all);
  for (int64_t i = 0; i < found; i++) {
    all[kept + i] = (char *)text;
    text += strlen(text) + 1;
  }
  all[kept + found] = NULL;
  return all;
}

/* Our own environment with `block`'s entries (`name=value`) in place of any of their names. */
static char **environment(const void *block, double count) {
  char **added = entries(NULL, 0, block, count);
  if (!added) return NULL;
  int64_t own = 0, kept = 0;
  while (environ && environ[own]) own++;
  char **before = must(malloc((size_t)(own + 1) * sizeof *before));
  for (int64_t i = 0; i < own; i++) {
    int replaced = 0;
    for (char **a = added; *a && !replaced; a++) {
      size_t name = strcspn(*a, "=") + 1;
      replaced = strncmp(environ[i], *a, name) == 0;
    }
    if (!replaced) before[kept++] = environ[i];
  }
  free(added);
  char **all = entries(before, kept, block, count);
  free(before);
  return all;
}

/* Where `program` is, if it's a path from our own folder and the child's is another: a new
 * string, or NULL for any other, or if our folder can't be told. */
static char *from_here(const char *program, const char *cwd) {
  if (!*cwd || *program == '/' || !strchr(program, '/')) return NULL;
  char *here = getcwd(NULL, 0);
  if (!here) return NULL;
  size_t size = strlen(here) + strlen(program) + 2;
  char *path = must(malloc(size));
  snprintf(path, size, "%s/%s", here, program);
  free(here);
  return path;
}

extern char **environ;

/* Sets the child's limit on `what` to `n` (`hard` above it), unless `n` is below 0. */
static int limit(int what, double n, double hard) {
  if (n < 0) return 0;
  /* A part of a second is a whole one. */
  rlim_t soft = (rlim_t)n, most = (rlim_t)hard;
  if ((double)soft < n) soft++, most++;
  struct rlimit l = {soft, most};
  return setrlimit(what, &l);
}

/* Starts it as `start` does, by hand, so that before it runs its CPU time (in seconds: past
 * it, it's sent SIGXCPU, and SIGKILL a second later) and the memory it can map (in bytes) can
 * be limited, which `posix_spawn` can't do; those below 0 aren't. Only what's safe between
 * `fork` and `exec` is done in the child, which says why it couldn't run through a pipe that
 * `exec` closes. */
static int start_limited(pid_t *pid, const char *program, char **argv, char **env,
                         const char *cwd, const int how[3], const int theirs[3], double cpu,
                         double memory, const sigset_t *reset) {
  int told[2];
  if (new_pipe(told) < 0) return errno;
  pid_t child = fork();
  if (child < 0) {
    int err = errno;
    close(told[0]);
    close(told[1]);
    return err;
  }
  if (child == 0) {
    int err = 0;
    for (int i = 0; i < 3 && !err; i++) {
      if (how[i] == PIPE && dup2(theirs[i], i) < 0) err = errno;
      if (how[i] == NONE) {
        int fd = open("/dev/null", i ? O_WRONLY : O_RDONLY);
        if (fd < 0 || dup2(fd, i) < 0) err = errno;
        if (fd > 2) close(fd);
      }
    }
    if (!err && *cwd && chdir(cwd) < 0) err = errno;
    for (int signal = 1; signal < NSIG && !err; signal++)
      if (sigismember(reset, signal) == 1) {
        struct sigaction as_default;
        memset(&as_default, 0, sizeof as_default);
        as_default.sa_handler = SIG_DFL;
        sigaction(signal, &as_default, NULL);
      }
    if (!err && limit(RLIMIT_CPU, cpu, cpu + 1) < 0) err = errno;
    if (!err && limit(RLIMIT_AS, memory, memory) < 0) err = errno;
    if (!err) {
      environ = env;
      execvp(program, argv);
      err = errno;
    }
    ssize_t sent = write(told[1], &err, sizeof err);
    (void)sent;
    _exit(127);
  }
  close(told[1]);
  int err = 0;
  ssize_t got;
  do got = read(told[0], &err, sizeof err);
  while (got < 0 && errno == EINTR);
  close(told[0]);
  if (got == (ssize_t)sizeof err && err) {
    while (waitpid(child, NULL, 0) < 0 && errno == EINTR) {
    }
    return err;
  }
  *pid = child;
  return 0;
}

/* Starts it: 0, or an errno. `theirs` are its ends of the pipes, or -1. */
static int start(pid_t *pid, const char *program, char **argv, char **env, const char *cwd,
                 const int how[3], const int theirs[3], double cpu, double memory) {
  posix_spawn_file_actions_t files;
  posix_spawnattr_t attributes;
  int err = posix_spawn_file_actions_init(&files);
  if (err) return err;
  err = posix_spawnattr_init(&attributes);
  if (err) {
    posix_spawn_file_actions_destroy(&files);
    return err;
  }
  for (int i = 0; i < 3 && !err; i++) {
    if (how[i] == PIPE) err = posix_spawn_file_actions_adddup2(&files, theirs[i], i);
    if (how[i] == NONE)
      err = posix_spawn_file_actions_addopen(&files, i, "/dev/null", i ? O_WRONLY : O_RDONLY, 0);
  }
  /* Newer versions of macOS have it without `_np` too, and warn about this one. */
#ifdef __clang__
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wdeprecated-declarations"
#endif
  if (!err && *cwd) err = posix_spawn_file_actions_addchdir_np(&files, cwd);
#ifdef __clang__
#pragma clang diagnostic pop
#endif
  /* We ignore SIGPIPE, which it would start with too, and those the program ignores. */
  sigset_t reset;
  sigemptyset(&reset);
  sigaddset(&reset, SIGPIPE);
#ifdef DS_SIGNALS
  ds_signals_ignored(&reset);
#endif
  if (!err && (cpu >= 0 || memory >= 0)) {
    posix_spawnattr_destroy(&attributes);
    posix_spawn_file_actions_destroy(&files);
    return start_limited(pid, program, argv, env, cwd, how, theirs, cpu, memory, &reset);
  }
  if (!err) err = posix_spawnattr_setsigdefault(&attributes, &reset);
  if (!err) err = posix_spawnattr_setflags(&attributes, POSIX_SPAWN_SETSIGDEF);
  if (!err) err = posix_spawnp(pid, program, &files, &attributes, argv, env);
  posix_spawnattr_destroy(&attributes);
  posix_spawn_file_actions_destroy(&files);
  return err;
}

/* Starts `program`. `args` are its arguments after its name, and `env` what's set in its
 * environment, each entry followed by a NUL, with how many there are; `cwd` the folder it runs
 * in, or "" for ours; and `in`, `out` and `err` one of `PIPE`, `INHERIT` or `NONE`. Gives the
 * child's handle, or 0, and then `ds_net_problem` says why: an errno's name, or `FOLDER` for a
 * `cwd` that isn't one. `cpu` and `memory` limit it as `start_limited` says, unless below 0. */
double ds_net_spawn(const void *program, const void *args, double arg_count, const void *env,
                    double env_count, const void *cwd, double in, double out, double err,
                    double cpu, double memory) {
  const int how[3] = {(int)in, (int)out, (int)err};
  int theirs[3] = {-1, -1, -1};
  double ours[3] = {0, 0, 0};
  char **argv = NULL, **all_env = NULL;
  char *path = NULL;
  pid_t pid = 0;
  int failed = 0;
  int64_t at = -1;
  problem = "";
  if (strlen(program) != (size_t)block_length(program) ||
      strlen(cwd) != (size_t)block_length(cwd)) {
    problem = "EINVAL";
    return 0;
  }
  if (*(const char *)cwd) {
    struct stat folder;
    if (stat(cwd, &folder) < 0 || !S_ISDIR(folder.st_mode)) {
      problem = "FOLDER";
      return 0;
    }
  }
  char *name = (char *)program;
  argv = entries(&name, 1, args, arg_count);
  all_env = environment(env, env_count);
  if (!argv || !all_env) {
    failed = EINVAL;
  } else if (setup() < 0) {
    failed = errno;
  } else {
    /* Those that have ended and nobody waited for. */
    ask();
    at = new_child();
    if (at < 0) failed = EAGAIN;
  }
  for (int i = 0; i < 3 && !failed; i++) {
    if (how[i] != PIPE) continue;
    int ends[2];
    if (new_pipe(ends) < 0) {
      failed = errno;
      break;
    }
    /* It reads stdin, and we read the others. */
    theirs[i] = ends[i ? 1 : 0];
    ours[i] = ds_net_pipe(ends[i ? 0 : 1]);
    if (ours[i] == 0) failed = EMFILE;
  }
  if (!failed) {
    path = from_here(program, cwd);
    failed = start(&pid, path ? path : program, argv, all_env, cwd, how, theirs, cpu, memory);
  }
  for (int i = 0; i < 3; i++)
    if (theirs[i] >= 0) close(theirs[i]);
  free(path);
  free(argv);
  free(all_env);
  if (failed) {
    for (int i = 0; i < 3; i++)
      if (ours[i] > 0) ds_net_close(ours[i]);
    problem = ds_net_errno_name(failed);
    return 0;
  }
  child *c = &children[at];
  c->used = 1;
  c->pid = pid;
  memcpy(c->streams, ours, sizeof ours);
  running++;
  return handle_of(at);
}

/* Why the last spawn failed, or "". */
void *ds_net_problem(void) { return ds_net_block(problem, (int64_t)strlen(problem)); }

/* The slot of a child's stdin (0), stdout (1) or stderr (2), or 0 if it isn't a pipe. */
double ds_net_stream(double handle, double which) {
  child *c = lookup(handle);
  return c ? c->streams[(int)which] : 0;
}

/* Waits for a child to end: `n` is its status, or `text` the signal that ended it. */
void ds_net_ended(void *task, double handle) {
  ds_net_hold();
  child *c = lookup(handle);
  if (!c) {
    ds_net_end_with(task, 0, 0, "CLOSED");
  } else if (c->ended) {
    say_how(c, task);
  } else {
    waiter *w = must(malloc(sizeof *w));
    w->task = task;
    w->next = NULL;
    waiter **last = &c->waiting;
    while (*last) last = &(*last)->next;
    *last = w;
  }
}

#ifdef DS_SIGNALS
/* Sends a child the signal with the `os` module's `code`. Gives 1, or 0 if it has ended, or
 * is closed. */
double ds_net_signal_child(double handle, double code) {
  child *c = lookup(handle);
  int number = ds_signal_number((int)code);
  if (!c || c->ended || !number) return 0;
  return kill(c->pid, number) == 0;
}
#endif

/* Asks a child to end. Gives 1, or 0 if it has already, or is closed. */
double ds_net_stop(double handle) {
  child *c = lookup(handle);
  if (!c || c->ended) return 0;
  return kill(c->pid, SIGTERM) == 0;
}

/* Kills a child that's still running, and closes its pipes and its handle. Gives 1, or 0 if
 * it was closed already. */
double ds_net_end(double handle) {
  child *c = lookup(handle);
  if (!c) return 0;
  for (int i = 0; i < 3; i++)
    if (c->streams[i] > 0) ds_net_close(c->streams[i]);
  waiter *w = c->waiting;
  c->waiting = NULL;
  while (w) {
    waiter *next = w->next;
    ds_net_end_with(w->task, 0, 0, "CLOSED");
    free(w);
    w = next;
  }
  c->closed = 1;
  if (c->ended) forget(c);
  else kill(c->pid, SIGKILL);
  return 1;
}

#ifdef DS_CANCEL
/* Forgets that `task` waits for a child, if it does. It fails, which nobody sees. */
void ds_process_drop(void *task) {
  for (int64_t i = 0; i < child_count; i++) {
    for (waiter **at = &children[i].waiting; *at; at = &(*at)->next) {
      waiter *w = *at;
      if (w->task != task) continue;
      *at = w->next;
      free(w);
      ds_net_end_with(task, 0, 0, "");
      return;
    }
  }
}
#endif
