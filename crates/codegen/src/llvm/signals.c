/* Signals, for the `os` module (see docs/design/signals.md). Linked, with `net.c`, into a
 * program that catches, ignores or sends one, and compiled with it, `cancel.c` and
 * `process.c` with `DS_SIGNALS`. Everything here runs on the program's main thread, except
 * the signal's handler, which only writes the signal's code to a pipe `ds_net_wait` watches.
 *
 * - The module names signals by its own codes (1 for `Hup` to 10 for `Winch`), which this
 *   turns into the system's numbers, as `SIGUSR1` differs between Linux and macOS.
 * - Each signal has what the program said to do with it: the default, ignore it, or run its
 *   handler. A handler is the module's code waiting for the signal (`ds_net_signal_next`): a
 *   task nobody holds, so it doesn't keep the program running. When nothing else would, it's
 *   ended with 0 (`ds_signals_quiet`), and its code stops waiting.
 * - A signal that arrives while its handler runs, or before it has started, is the program's
 *   user insisting: its default happens, which for most is the end of the program.
 * - An `until_signal` is a `within` (`cancel.c`) with no time: while one waits for a signal,
 *   it's caught whatever the program said, and goes to the latest such `until_signal` first.
 *   That gives up on its task as a `within` whose time is up does.
 * - A signal caught with nobody to give it to (its handler has stopped waiting, or the last
 *   `until_signal` for it has just ended) has its default. */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

/* `net.c`'s. A program that only ignores, resets or ends by a signal has no `net.c`, and no
 * task waiting for one to end. */
void ds_net_hold(void) __attribute__((weak));
void ds_net_end_with(void *task, int ok, double n, const char *text) __attribute__((weak));
/* `cancel.c`'s: an `until_signal`'s signal has come, `n`. Only a program that can cancel has
 * one, and only it has an `until_signal` to give one to. */
void ds_task_give_up(void *watch, double n) __attribute__((weak));

enum { CODES = 10 };
/* What the program said, as the module passes them: what it was started with (nothing said
 * yet, or `reset_signal`), the default, ignore it, or a handler. */
enum { AS_STARTED = 0, DEFAULT = 1, IGNORE = 2, HANDLER = 3 };

/* The system's number for each code, from 1. */
static const int numbers[CODES + 1] = {0,       SIGHUP,  SIGINT,  SIGQUIT, SIGKILL, SIGUSR1,
                                       SIGUSR2, SIGTERM, SIGSTOP, SIGCONT, SIGWINCH};

static int modes[CODES + 1];
/* What each catch is for: its handler's task, waiting; and whether it runs. */
static void *waiting[CODES + 1];
static int busy[CODES + 1];
/* What the system has been told for each code (as `modes`, or -1 for nothing yet), and what
 * the program was started with, from the first time it was told. */
static int installed[CODES + 1] = {-1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1};
static struct sigaction started_with[CODES + 1];

/* `until_signal`s, the latest first: the `within`'s watch, and a bit for each code. */
typedef struct until {
  void *watch;
  int64_t mask;
  struct until *next;
} until;
static until *untils;

static int arrived[2] = {-1, -1};

static int can_catch(int code) { return code != 4 && code != 8; }

int ds_signal_number(int code) { return code >= 1 && code <= CODES ? numbers[code] : 0; }

static void on_signal(int number) {
  int saved = errno;
  for (int code = 1; code <= CODES; code++) {
    if (numbers[code] != number) continue;
    char c = (char)code;
    if (write(arrived[1], &c, 1) < 0) {
      /* The pipe is full: a signal is waiting to be read already. */
    }
    break;
  }
  errno = saved;
}

static void set_up(void) {
  if (arrived[0] >= 0) return;
  if (pipe(arrived) < 0) {
    perror("duckstruct: signals");
    abort();
  }
  for (int i = 0; i < 2; i++) {
    fcntl(arrived[i], F_SETFL, O_NONBLOCK);
    fcntl(arrived[i], F_SETFD, FD_CLOEXEC);
  }
}

static int wanted_by_until(int code) {
  for (until *u = untils; u; u = u->next)
    if (u->mask & ((int64_t)1 << code)) return 1;
  return 0;
}

/* Tells the system what to do with `code`'s signal now: catch it while a handler or an
 * `until_signal` wants it, and otherwise what the program said. */
static void install(int code) {
  int how = modes[code] == HANDLER || wanted_by_until(code) ? HANDLER : modes[code];
  if (installed[code] == how) return;
  int number = numbers[code];
  if (installed[code] < 0) {
    if (how == AS_STARTED) return;
    sigaction(number, NULL, &started_with[code]);
  }
  struct sigaction action;
  memset(&action, 0, sizeof action);
  sigemptyset(&action.sa_mask);
  if (how == HANDLER) {
    set_up();
    action.sa_handler = on_signal;
    /* So that what a helper thread is reading isn't cut short. */
    action.sa_flags = SA_RESTART;
  } else if (how == AS_STARTED) {
    action = started_with[code];
  } else {
    action.sa_handler = how == IGNORE ? SIG_IGN : SIG_DFL;
  }
  sigaction(number, &action, NULL);
  installed[code] = how;
}

/* Whether `code`'s signal is to be let pass when nothing wants it. */
static int ignored(int code) {
  return modes[code] == IGNORE ||
         (modes[code] == AS_STARTED && installed[code] >= 0 &&
          started_with[code].sa_handler == SIG_IGN);
}

/* A handler's task, ended: with `n`, the code it's for, or 0 to stop waiting. */
static void end_waiting(int code, double n) {
  void *task = waiting[code];
  if (!task) return;
  waiting[code] = NULL;
  ds_net_hold();
  ds_net_end_with(task, 1, n, "");
}

/* Sets what to do with `code`'s signal, one of the modes. Gives 0 for one that can't be
 * caught or ignored (`Kill`, `Stop`), and a handler or ignoring it. */
double ds_net_signal_set(double code_, double mode_) {
  int code = (int)code_, mode = (int)mode_;
  if (code < 1 || code > CODES || mode < AS_STARTED || mode > HANDLER) return 0;
  if ((mode == IGNORE || mode == HANDLER) && !can_catch(code)) return 0;
  modes[code] = mode;
  /* A handler set again replaces the one waiting; any other stops it. */
  end_waiting(code, 0);
  busy[code] = 0;
  install(code);
  return 1;
}

/* A handler's code waits for `code`'s next signal: `task` ends with its code. */
void ds_net_signal_next(void *task, double code_) {
  int code = (int)code_;
  if (code < 1 || code > CODES || modes[code] != HANDLER) {
    ds_net_hold();
    ds_net_end_with(task, 1, 0, "");
    return;
  }
  end_waiting(code, 0);
  waiting[code] = task;
}

/* `code`'s handler has run. */
double ds_net_signal_done(double code_) {
  int code = (int)code_;
  if (code >= 1 && code <= CODES) busy[code] = 0;
  return 1;
}

/* Ends the program by `code`'s signal, its default put back, after what's written is out.
 * If it isn't one that ends a program, or it doesn't, the status is 128 and its number, as a
 * shell would say. */
double ds_net_exit_by(double code_) {
  int code = (int)code_;
  int number = ds_signal_number(code);
  fflush(NULL);
  if (number) {
    signal(number, SIG_DFL);
    sigset_t only;
    sigemptyset(&only);
    sigaddset(&only, number);
    sigprocmask(SIG_UNBLOCK, &only, NULL);
    raise(number);
  }
  _exit(128 + number);
}

/* The signal `code` has come, with nobody to give it to: its default, as if it had never
 * been caught. For one whose default ends the program, that's the end. */
static void as_if_not_caught(int code) {
  int number = numbers[code];
  struct sigaction action;
  memset(&action, 0, sizeof action);
  sigemptyset(&action.sa_mask);
  action.sa_handler = SIG_DFL;
  sigaction(number, &action, NULL);
  installed[code] = DEFAULT;
  fflush(NULL);
  raise(number);
  /* It didn't end the program (`Winch`, `Cont`): back as it was. */
  install(code);
}

/* `net.c` asks what to watch: the pipe, once anything has been caught, or -1. */
int ds_signals_fd(void) { return arrived[0]; }

/* The pipe can be read: each signal that has come goes where it's wanted. */
void ds_signals_arrived(void) {
  char codes[64];
  for (;;) {
    ssize_t got = read(arrived[0], codes, sizeof codes);
    if (got <= 0) return;
    for (ssize_t i = 0; i < got; i++) {
      int code = codes[i];
      if (code < 1 || code > CODES) continue;
      until *u = untils;
      while (u && !(u->mask & ((int64_t)1 << code))) u = u->next;
      if (u && ds_task_give_up) {
        void *watch = u->watch;
        ds_task_give_up(watch, code);
      } else if (modes[code] == HANDLER && waiting[code] && !busy[code]) {
        busy[code] = 1;
        end_waiting(code, code);
      } else if (!ignored(code)) {
        as_if_not_caught(code);
      }
    }
  }
}

/* An `until_signal` waits for the signals in `mask`. */
void ds_signals_until(void *watch, double mask) {
  until *u = malloc(sizeof *u);
  if (!u) abort();
  u->watch = watch;
  u->mask = (int64_t)mask;
  u->next = untils;
  untils = u;
  for (int code = 1; code <= CODES; code++)
    if (u->mask & ((int64_t)1 << code)) install(code);
}

/* A watch is over: if it was an `until_signal`'s, its signals go back to what they were. */
void ds_signals_unwatch(void *watch) {
  for (until **at = &untils; *at; at = &(*at)->next) {
    if ((*at)->watch != watch) continue;
    until *u = *at;
    *at = u->next;
    for (int code = 1; code <= CODES; code++)
      if (u->mask & ((int64_t)1 << code)) install(code);
    free(u);
    return;
  }
}

/* Nothing else is left for the program to wait for: the handlers stop waiting, so their
 * code ends, and with it the program. Gives how many there were. */
int ds_signals_quiet(void) {
  int ended = 0;
  for (int code = 1; code <= CODES; code++) {
    if (!waiting[code]) continue;
    end_waiting(code, 0);
    ended++;
  }
  return ended;
}

/* What `process.c` starts a child with: the signals the program ignores, back to their
 * defaults, so it doesn't pass on ignoring them. (What the program catches goes back on its
 * own, and what it was started ignoring stays ignored, as `nohup` means it to.) */
void ds_signals_ignored(sigset_t *set) {
  for (int code = 1; code <= CODES; code++)
    if (modes[code] == IGNORE) sigaddset(set, numbers[code]);
}
