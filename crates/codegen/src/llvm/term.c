/*
 * The `term` module's terminal control (docs/design/terminal.md): what the program asks of the
 * terminal its stdin is, with only the C library. Linked into a program that asks it.
 *
 * `ds_term(what)` gives a number:
 *
 * - 0: puts the terminal in raw mode: no echo, no line editing, and Ctrl-C, Ctrl-Z and Ctrl-S
 *   arrive as keys rather than stopping the program. Output is left as it was, so a `print`'s
 *   newline still starts the next line at its left. 1, or 0 if stdin isn't a terminal. Once
 *   it's raw, it's put back as it was when the program ends, by `exit`, by returning from
 *   `main`, or by a signal that would end it, unless the program handles that signal itself;
 *   and then the mouse and marked pastes (`term`'s `enable_mouse` and `enable_paste`) are
 *   turned off too, on stdout if it's a terminal, so the shell isn't sent the mouse's reports.
 * - 1: puts it back as it was before raw mode: 1, or 0 if it wasn't raw.
 * - 2 and 3: how many rows and columns the terminal has (stdout's, or else stdin's), or 0 if
 *   neither is a terminal.
 */

#include <signal.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <termios.h>
#include <unistd.h>

/* The terminal as it was before raw mode, and whether it's raw now. */
static struct termios saved;
static volatile sig_atomic_t raw_on;
static int hooked;

static void restore(void) {
  if (!raw_on) return;
  tcsetattr(0, TCSANOW, &saved);
  raw_on = 0;
}

/* The program is ending in raw mode: the mouse and marked pastes are turned off, and the
 * terminal put back. Only what's safe in a signal handler. */
static void restore_at_end(void) {
  if (!raw_on) return;
  static const char off[] = "\x1b[?1006l\x1b[?1002l\x1b[?1000l\x1b[?2004l";
  if (isatty(1)) {
    ssize_t written = write(1, off, sizeof off - 1);
    (void)written;
  }
  restore();
}

/* A signal that would end the program: the terminal is put back first, and then the signal
 * does what it would have. */
static void on_signal(int sig) {
  restore_at_end();
  signal(sig, SIG_DFL);
  raise(sig);
}

/* The terminal is put back at exit, and on the signals that end a program, unless the program
 * has already said what to do with one (`os`'s signals). */
static void hook(void) {
  if (hooked) return;
  hooked = 1;
  atexit(restore_at_end);
  int signals[] = {SIGHUP, SIGINT, SIGQUIT, SIGTERM, SIGABRT, SIGSEGV, SIGBUS, SIGFPE};
  for (size_t i = 0; i < sizeof signals / sizeof *signals; i++) {
    struct sigaction old;
    if (sigaction(signals[i], NULL, &old) < 0 || old.sa_handler != SIG_DFL) continue;
    struct sigaction now;
    memset(&now, 0, sizeof now);
    now.sa_handler = on_signal;
    sigemptyset(&now.sa_mask);
    sigaction(signals[i], &now, NULL);
  }
}

static double raw(void) {
  if (raw_on) return 1;
  if (!isatty(0) || tcgetattr(0, &saved) < 0) return 0;
  struct termios t = saved;
  t.c_iflag &= ~(tcflag_t)(BRKINT | ICRNL | INPCK | ISTRIP | IXON);
  t.c_lflag &= ~(tcflag_t)(ECHO | ICANON | IEXTEN | ISIG);
  t.c_cflag |= CS8;
  t.c_cc[VMIN] = 1;
  t.c_cc[VTIME] = 0;
  if (tcsetattr(0, TCSAFLUSH, &t) < 0) return 0;
  raw_on = 1;
  hook();
  return 1;
}

static double size(int rows) {
  struct winsize w;
  if (ioctl(1, TIOCGWINSZ, &w) < 0 && ioctl(0, TIOCGWINSZ, &w) < 0) return 0;
  return rows ? w.ws_row : w.ws_col;
}

double ds_term(double what) {
  switch ((int)what) {
  case 0:
    return raw();
  case 1:
    if (!raw_on) return 0;
    restore();
    return 1;
  case 2:
    return size(1);
  case 3:
    return size(0);
  default:
    return 0;
  }
}
