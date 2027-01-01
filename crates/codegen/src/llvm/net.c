/* The `net` module's sockets (TCP and UDP) for programs compiled through LLVM (see docs/design/net.md
 * and crates/codegen/src/llvm/net.rs, the program's side). Linked into a program that uses
 * `net`; everything here runs on the thread whose tasks it's for, except what helpers do.
 *
 * - Open sockets are a table of slots. A handle is a slot's index plus 1, plus 65536 times
 *   the slot's generation, which goes up each time the slot is freed: so 0 is never one,
 *   and a closed handle never names the socket that takes its slot next.
 * - Each leaf that waits (`ds_net_connect`, `ds_net_read`, ...) gets a task, and the
 *   reference to it the program took for us. Its work is queued on its socket, and the
 *   socket watched with `poll()` for as long as there is some. Every task's result goes on
 *   the ready list first, even one known at once, and only `ds_net_wait` hands results
 *   over (`ds_net_finish`), so the program never sees a task finish inside a leaf's call.
 * - A connection keeps the bytes that have arrived and no read has taken yet, and its
 *   waiting reads in order. It reads from the socket only while a read waits, so a slow
 *   reader leaves data with the system. Writes, and `close_write`, go out in order.
 * - A name that isn't an address (`"localhost"`) is looked up on a helper thread, as
 *   `getaddrinfo` blocks.
 * - What other threads have for this one's tasks, as that a lookup is done, comes as a `letter` to
 *   its inbox (`ds_loop_post`), which `ds_net_wait` opens. It watches a pipe for them while it waits.
 * - All of this is one *loop*, which runs one thread's tasks. In a program compiled with
 *   `DS_THREADS`, each thread has its own of everything that's `PER_LOOP`, so none of it needs a
 *   lock. A letter goes to the loop that asked for what's in it.
 * - Strings and bytes from the program are counted blocks: a pointer to the payload, with
 *   the length 16 bytes before it. They're copied; nothing here keeps them.
 *
 * - A connection can have limits on how long it waits (`ds_net_limit`): a time its reads
 *   fail after, and how long its writes may go without the other side taking anything.
 *   `poll()` waits no longer than the nearest one. Connecting can have one too, from the
 *   name's lookup on, which the connection's reads and writes then start with.
 * - A connection can be over TLS (`ds_net_connect_tls`, with `tls.c`, in a program compiled
 *   with `DS_TLS`): once connected it's a `HANDSHAKE` until the two sides agree. From then
 *   on only `receive`, `send_writes` and closing differ: what's in the buffer is decrypted.
 *   A listener given a certificate (`ds_net_secure`) has TLS on each connection it accepts,
 *   at once: the handshake is done by the connection's first reads and writes, which Mbed
 *   TLS goes on with as it reads and writes, so a slow client holds up no one else.
 * - Timers (`ds_net_sleep`, for the `time` module) are tasks in a heap, the first due on
 *   top. `poll()` waits no longer than for that one.
 * - A `within` (`cancel.c`) gives up only between two waits, with nothing on the ready list:
 *   never on a task that a result is on its way to, as that would be lost, with the bytes
 *   already taken from the connection, or the connection left open.
 *
 * - A connection its user is done with, but whose other side would take more, can be kept
 *   (`ds_net_keep`) for whoever next wants one to the same place (`ds_net_take`), which
 *   saves connecting, and TLS's handshake. Those kept wait for nothing, so they don't keep
 *   the program running, and they're closed after `IDLE_MS`, or when there are too many.
 *
 * - A child's stdin, stdout or stderr (`process.c`, in a program compiled with `DS_PROCESS`) is
 *   a connection that's a `pipe`, which goes one way. Only the system calls differ: it's
 *   `read()` and `write()`, and closing it is the end of its writes. `ds_net_wait` watches for
 *   children's ends too.
 * - The program's own stdin (`ds_net_stdin`) is such a `pipe` too.
 *
 * - The `file` module's folders and paths (`files.c`, in a program compiled with `DS_FILES`)
 *   are jobs for a helper thread of their own (`ds_loop_help`), and so is the `crypto` module's
 *   password hashing (`crypto.c`, with `DS_CRYPTO`). The `thread` module's pool (`thread.c`, with
 *   `DS_THREADS`) sends letters too, and ends its tasks itself, through the program.
 *
 * - A connection can become a WebSocket (`ds_net_ws_open`, with `websocket.c`, in a program
 *   compiled with `DS_WEBSOCKET`). A `MESSAGE` read then gives a whole message, or a ping, a
 *   pong or a close, with its kind as the number. One that arrives in several frames is put
 *   together in the socket's slot, so a read that's given up on loses none of it.
 *
 * Failures are given by their errno names (`ECONNREFUSED`), as Node names them, so the
 * module's code turns both backends' into the same `NetError`. A closed handle's is
 * `CLOSED`. */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#ifdef __APPLE__
/* For `select()` on descriptors past `FD_SETSIZE`, in sets made to fit them (`wait_on`). */
#define _DARWIN_UNLIMITED_SELECT
#endif
#include <arpa/inet.h>
#include <errno.h>
#include <fcntl.h>
#include <netdb.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <poll.h>
#include <pthread.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef __APPLE__
#include <sys/select.h>
#endif
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/un.h>
#include <stddef.h>
#include <time.h>
#include <unistd.h>

#ifndef MSG_NOSIGNAL
#define MSG_NOSIGNAL 0
#endif

/* What each thread that runs tasks has its own of. */
#ifdef DS_THREADS
#define PER_LOOP _Thread_local
#else
#define PER_LOOP
#endif

/* The program's side (net.rs). */
extern void ds_net_finish(void *task, int64_t ok, double n, void *data, void *text);
extern void *ds_net_block(const char *text, int64_t length);
extern void ds_net_mapped(void *block);

/* TLS (`tls.c`): each gives how far it got, or one of these. */
enum { TLS_WANT_READ = -1, TLS_WANT_WRITE = -2, TLS_END = -3, TLS_FAILED = -4 };
#ifdef DS_TLS
void *ds_tls_new(int fd, const char *name, const char **code);
int ds_tls_handshake(void *tls, const char **code);
int ds_tls_read(void *tls, char *to, int len, const char **code);
int ds_tls_pending(void *tls);
int ds_tls_write(void *tls, const char *from, int64_t len, const char **code);
int ds_tls_goodbye(void *tls, const char **code);
void ds_tls_free(void *tls);
void *ds_tls_server(const char *cert, size_t cert_len, const char *key, size_t key_len,
                    const char **code);
void *ds_tls_accept(int fd, void *server, const char **code);
void *ds_tls_server_share(void *server);
void ds_tls_server_free(void *server);
#else
/* Without it no connection has any, and none of these is called. */
#define ds_tls_new(fd, name, code) (*(code) = "EIO", (void *)0)
#define ds_tls_handshake(tls, code) (*(code) = "EIO", TLS_FAILED)
#define ds_tls_read(tls, to, len, code) (*(code) = "EIO", TLS_FAILED)
#define ds_tls_pending(tls) 0
#define ds_tls_write(tls, from, len, code) (*(code) = "EIO", TLS_FAILED)
#define ds_tls_goodbye(tls, code) (*(code) = "EIO", TLS_FAILED)
#define ds_tls_free(tls) ((void)(tls))
#define ds_tls_accept(fd, server, code) (*(code) = "EIO", (void *)0)
#define ds_tls_server_share(server) (server)
#define ds_tls_server_free(server) ((void)(server))
#endif

#ifdef DS_WEBSOCKET
/* WebSocket frames (`websocket.c`). */
void ds_ws_mask(char *data, int64_t len, const char mask[4]);
char *ds_ws_frame(int kind, const char *data, int64_t len, int mask, int64_t *size);
int ds_ws_header(const char *at, int64_t have, int masked, int64_t *len, const char **problem);
/* Which side of one a connection is, and the kinds of frame. */
enum ws_side { WS_NONE, WS_CLIENT, WS_SERVER };
enum ws_kind { WS_MORE = 0, WS_CLOSE = 8, WS_PONG = 10 };
#endif

/* The most one `read()` gives, and how much is read from a socket at a time. */
#define CHUNK 65536
#define MAX_SLOTS 65536
/* How many connections are kept for another use, in all, and how long each. */
#define MAX_IDLE 32
#define IDLE_MS 30000
/* Room for `"[v6 address]:port"`, or a Unix socket's path (or `@` and its abstract name), and
 * its NUL. */
#define ADDRESS_TEXT 128

enum kind { CONNECTING, HANDSHAKE, CONNECTION, IDLE, LISTENER, DATAGRAMS };
/* FILL: up to `n` bytes, waiting for all `n` unless the connection ends first, so how many
 * reads a body takes doesn't depend on how it arrives. */
enum mode { SOME, EXACT, LINE, TO_END, MESSAGE, FILL };
enum write_kind { WRITE, CLOSE_WRITE, PONG };

/* A queued read, write or accept; for UDP, a receive (a read) or a send (a write). */
typedef struct op {
  struct op *next;
  void *task;
  int what;    /* a read's mode, or a write's kind */
  int64_t n;   /* an exact read's count, or the longest line or message taken (0: any) */
  char *data;  /* a write's bytes */
  int64_t len, off;
  /* File descriptors a write sends with its bytes, over a Unix socket (`SCM_RIGHTS`): the
   * system gives the other side copies of them. The program's own stay its own. */
  int *fds;
  int nfds;
  struct sockaddr_storage to; /* where a send goes */
  socklen_t to_len;
} op;

typedef struct {
  op *head, *tail;
} queue;

typedef struct {
  int used;
  int64_t gen;
  int kind;
  int fd;
  /* Bytes that have arrived and no read has taken: buf[start..len]. */
  char *buf;
  int64_t start, len, cap;
  int eof;
  const char *error;
  queue reads, writes, accepts;
  /* When waiting reads and writes fail, by `now_ms()`, or 0 for never; and how long a
   * write may go without progress, which sets `write_by` again each time there is some. */
  int64_t read_by, write_by, write_within;
  /* A listener that waits for file handles when there are none (`ds_net_limit`), and while
   * it does, when to try again by `now_ms()`, or 0. */
  int patient;
  int64_t retry_at;
  /* While connecting: the task, the addresses left to try, and by `now_ms()`, when to give
   * up and when to go on to the next address, or 0 for never. */
  void *task;
  struct addrinfo *addrs, *next_addr;
  int64_t connect_by, try_by;
  /* For TLS: the server's name, until the handshake starts, and TLS's own state from then
   * on. And what `poll()` should watch for, for the handshake or the waiting reads, and for
   * the waiting writes, as its last calls said. */
  char *name;
  void *tls;
  /* For a listener given a certificate: what its connections' TLS is set up with. */
  void *tls_server;
  /* For a listener in a program with threads: what it's called on all of them (`open_listener`). */
  int64_t shared;
  /* For a listener on a Unix socket's path: the path, removed when it's closed if the file
   * there is still the one it made (`made`). */
  char *path;
  struct stat made;
  /* Whether it's a Unix socket, which can carry file descriptors; and those that have
   * arrived and the program hasn't taken (closed with it, if they're never taken). */
  int is_unix;
  int *fds;
  int nfds, fds_room;
  short read_wants, write_wants;
  /* Whether it's one end of a child's pipe. Its `fd` is -1 once its writes have ended. */
  int pipe;
  /* Whether anything has arrived since it was made, or taken. */
  int answered;
  /* For `http`, while reads take a response's body (`ds_net_limit`): how it's framed
   * (`BODY_LENGTH` or `BODY_CHUNKS`, or 0 when reads take all there is), and its bytes that
   * reads can have, buf[start..framed]. After that, in buf[framed..len], is what's still to
   * be unframed. For a length, `left` is how much more of it there is; for chunks, how much
   * more of the chunk, and `chunk` is where it is in them. */
  int framing, chunk, body_done;
  int64_t framed, left;
  /* For the read end of a pipe made for `http` (`ds_net_limit`): its write end's handle. */
  double other_end;
  /* While it's kept: where it goes, as who kept it says, and when to close it, by
   * `now_ms()`. */
  char *place;
  int64_t idle_until;
  /* And whether it goes to a port that this program has listened on (`let_threads_end`). */
  int to_us;
#ifdef DS_WEBSOCKET
  /* For a WebSocket: which side it is, whether it has sent a close, and what has arrived of a
   * message that's in several frames, with its kind (0: there's none). */
  int ws, ws_closing, ws_kind;
  char *ws_part;
  int64_t ws_len;
#endif
} sock;

/* A result to hand over. */
typedef struct done {
  struct done *next;
  void *task;
  int ok;
  double n;
  char *data; /* malloc'd, or NULL */
  int64_t len;
  void *block; /* or a block already, that isn't counted yet (`files.c`'s mapped file) */
  const char *code; /* a failure's code, or "" */
  char *from;       /* a datagram's sender: malloc'd, or NULL */
} done;

/* Something for a loop's inbox. It's the start of whatever it's about, and `thread.c`, `channel.c`,
 * `files.c`, `crypto.c`, `hid.c`, `usb.c` and `io.rs` know what's in it. */
typedef struct letter {
  struct letter *next;
  void (*run)(struct letter *);  /* a helper's: does the work, on the helper's thread */
  void (*open)(struct letter *); /* what to do with it, on the loop it's for */
  struct loop *to;
  int64_t awaited; /* whether it's one of those `awaited` counts */
} letter;

/* Where a loop's letters come. It's never freed, as whoever sends one may still be poking. */
typedef struct loop {
  pthread_mutex_t mutex;
  letter *head, *tail;
  /* Whether it's waiting, or about to, and so has to be woken; and whether it has been. */
  int asleep, poked;
  int pipe[2];
} loop;

/* A thread that does what blocks, one letter at a time in the order they were given. */
typedef struct {
  pthread_mutex_t mutex;
  pthread_cond_t work;
  letter *head, *tail;
  int started;
  int busy; /* it's doing something, or a loop has it (`ds_loop_claim`) */
  int ending; /* `ds_loop_helper`'s: it's over once it has done what it was given */
} helper;
enum { LOOKUPS, FILES, HASHES, READS, DEVICES, HELPERS };

/* A name lookup for the helper thread. */
enum lookup_for { FOR_CONNECT, FOR_CONNECT_TLS, FOR_LISTEN, FOR_LOOKUP, FOR_BIND };
typedef struct job {
  letter letter;
  struct job *next_waiting; /* in `waiting`, which only the loop that asked uses */
  int for_what;
  char *host, *port;
  void *task; /* NULL once it has failed for taking too long */
  int64_t by; /* when it does, by `now_ms()`, or 0 */
  struct addrinfo *found;
  int err;
} job;

#ifdef DS_PROCESS
/* Children (`process.c`): what to watch to hear of one's end, or -1; what to do then; and
 * forgetting that a task waits for one. */
int ds_process_fd(void);
void ds_process_ended(void);
void ds_process_drop(void *task);
#endif

#ifdef DS_FILES
/* Folders and paths (`files.c`): giving up on a task a job has. */
void ds_files_drop(void *task);
#endif

#ifdef DS_HID
/* Input devices (`hid.c`): the same, for its jobs and its reads. */
void ds_hid_drop(void *task);
#endif

#ifdef DS_USB
/* USB devices (`usb.c`): the same. */
void ds_usb_drop(void *task);
#endif

#ifdef DS_CRYPTO
/* Password hashing (`crypto.c`): the same, for its jobs. */
void ds_crypto_drop(void *task);
#endif

#ifdef DS_THREADS
/* Threads (`thread.c`): whether this is one of its own, and giving the blocks this one has freed
 * to the others. */
int ds_thread_on_worker(void);
void ds_pool_give(void);
/* That this one, one of its own, waits from here on, or no longer does. */
void ds_thread_waits(int waits);
/* Children, signals and stdin are the main thread's. */
#define ON_MAIN !ds_thread_on_worker()
#else
#define ON_MAIN 1
#endif

#ifdef DS_CHANNELS
/* Channels (`channel.c`): whether a task was waiting for one, which it no longer is. */
int ds_chan_drop(void *task);
#endif

#ifdef DS_CANCEL
/* Cancelling (`cancel.c`): a `within`'s time is up. */
void ds_out_of_time(void *watch);
#endif

#ifdef DS_SIGNALS
/* Signals (`signals.c`): what to watch to hear of one, or -1; what to do then; and ending
 * the handlers' waits when there's nothing else to wait for. */
int ds_signals_fd(void);
void ds_signals_arrived(void);
int ds_signals_quiet(void);
#endif

/* A task that finishes at a time, by `now_ms()`, or else a `within` to tell; and how many timers were set before it, as
 * those due together go off in the order they were set. */
typedef struct {
  void *task, *watch;
  int64_t at, nth;
} timer;

/* A heap: `timers[i]` is due before `timers[2 * i + 1]` and `timers[2 * i + 2]`. */
static PER_LOOP timer *timers;
static PER_LOOP int64_t timer_count, timer_room, timers_set;
static PER_LOOP sock *slots;
static PER_LOOP int64_t slot_count;
static PER_LOOP done *ready_head, *ready_tail;
/* Tasks held: queued work, lookups, connects, and results not yet handed over, which are how many
 * of them. */
static PER_LOOP int64_t pending, settled;

static PER_LOOP int set_up;
/* This loop's inbox, once it has been asked for, and how many letters are sure to come to it. */
static PER_LOOP loop *inbox;
static PER_LOOP int64_t awaited;
/* The lookups the helper has. */
static PER_LOOP job *waiting;

#define HELPER {.mutex = PTHREAD_MUTEX_INITIALIZER, .work = PTHREAD_COND_INITIALIZER}
static helper helpers[HELPERS] = {HELPER, HELPER, HELPER, HELPER};

static void *must(void *p) {
  if (!p) {
    fputs("duckstruct: out of memory in the net runtime\n", stderr);
    abort();
  }
  return p;
}

static void setup(void) {
  if (set_up) return;
  set_up = 1;
  /* A write to a connection the other side closed fails with EPIPE instead. */
  signal(SIGPIPE, SIG_IGN);
}

/* Milliseconds on a clock that only goes forward. Never 0. */
static int64_t now_ms(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (int64_t)t.tv_sec * 1000 + t.tv_nsec / 1000000 + 1;
}

/* `ms` from a program as a whole number of milliseconds: 0 for no limit, else at least 1,
 * and at most a year, so that no sum overflows. */
static int64_t wait_of(double ms) {
  const double year = 365.0 * 24 * 3600 * 1000;
  return !(ms > 0) ? 0 : ms < 1 ? 1 : ms > year ? (int64_t)year : (int64_t)ms;
}

/* `wait` from now, by `now_ms()`, or 0 for no limit. */
static int64_t deadline(int64_t wait) { return wait ? now_ms() + wait : 0; }

static int64_t block_length(const void *block) { return ((const int64_t *)block)[-2]; }

static char *copy_block(const void *block) {
  int64_t len = block_length(block);
  char *s = must(malloc((size_t)len + 1));
  memcpy(s, block, (size_t)len);
  s[len] = 0;
  return s;
}

static const char *errno_name(int err) {
  switch (err) {
  case ECONNREFUSED: return "ECONNREFUSED";
  case ECONNRESET: return "ECONNRESET";
  case ECONNABORTED: return "ECONNABORTED";
  case EPIPE: return "EPIPE";
  case ETIMEDOUT: return "ETIMEDOUT";
  case ENETUNREACH: return "ENETUNREACH";
  case EHOSTUNREACH: return "EHOSTUNREACH";
  case EADDRINUSE: return "EADDRINUSE";
  case EADDRNOTAVAIL: return "EADDRNOTAVAIL";
  case EACCES: return "EACCES";
  case EPERM: return "EPERM";
  case EAFNOSUPPORT: return "EAFNOSUPPORT";
  case EMFILE: return "EMFILE";
  case ENFILE: return "ENFILE";
  case ENOBUFS: return "ENOBUFS";
  case ENOMEM: return "ENOMEM";
  case EINVAL: return "EINVAL";
  case ENETDOWN: return "ENETDOWN";
  case ENOENT: return "ENOENT";
  case ENOTDIR: return "ENOTDIR";
  case ENOEXEC: return "ENOEXEC";
  case E2BIG: return "E2BIG";
  case EAGAIN: return "EAGAIN";
  case ELOOP: return "ELOOP";
  case ENAMETOOLONG: return "ENAMETOOLONG";
  case EMSGSIZE: return "EMSGSIZE";
  case EBADF: return "EBADF";
  default: return "EIO";
  }
}

#if defined(DS_TLS) || defined(DS_PROCESS)
const char *ds_net_errno_name(int err) { return errno_name(err); }
#endif

static const char *lookup_error_name(int err) {
  switch (err) {
  case EAI_AGAIN: return "EAI_AGAIN";
  case EAI_FAIL: return "EAI_FAIL";
  case EAI_MEMORY: return "ENOMEM";
  case EAI_SYSTEM: return errno_name(errno);
  default: return "ENOTFOUND"; /* EAI_NONAME, EAI_NODATA, ... */
  }
}

/* Puts a result on the ready list, taking `data` over. */
static void ready(void *task, int ok, double n, char *data, int64_t len, const char *code) {
  done *d = must(malloc(sizeof *d));
  d->next = NULL;
  d->task = task;
  d->ok = ok;
  d->n = n;
  d->data = data;
  d->len = len;
  d->code = code;
  d->from = NULL;
  d->block = NULL;
  if (ready_tail) ready_tail->next = d;
  else ready_head = d;
  ready_tail = d;
  settled++;
}

static void succeed(void *task, double n) { ready(task, 1, n, NULL, 0, ""); }
static void fail(void *task, const char *code) { ready(task, 0, 0, NULL, 0, code); }

static void push(queue *q, op *o) {
  o->next = NULL;
  if (q->tail) q->tail->next = o;
  else q->head = o;
  q->tail = o;
}

static op *pop(queue *q) {
  op *o = q->head;
  if (o) {
    q->head = o->next;
    if (!q->head) q->tail = NULL;
  }
  return o;
}

static op *new_op(void *task, int what) {
  op *o = must(calloc(1, sizeof *o));
  o->task = task;
  o->what = what;
  return o;
}

static void free_op(op *o) {
  free(o->data);
  free(o->fds);
  free(o);
}

/* Fails every op in `q` with `code`. */
static void fail_all(queue *q, const char *code) {
  op *o;
  while ((o = pop(q))) {
    fail(o->task, code);
    free_op(o);
  }
}

/* The port of `at`. */
static int port_of(const struct sockaddr_storage *at) {
  return ntohs(at->ss_family == AF_INET6 ? ((const struct sockaddr_in6 *)at)->sin6_port
                                         : ((const struct sockaddr_in *)at)->sin_port);
}

static double handle_of(int64_t i) { return (double)(slots[i].gen * MAX_SLOTS + i + 1); }

#ifdef DS_THREADS
/* Listeners that other threads can use too: the only sockets that can. Each has a number of its own,
 * from `SHARED` on, that's its handle on every thread. The first time another thread uses one, it opens the
 * same socket for itself, so each loop waits for it as for any other, and whichever asks first gets a
 * connection. It's closed for all of them when any closes it, or when the thread that made it is done.
 * A thread can't be left with one whose maker is done, as `threads.rs` lets it only be captured. */
#define SHARED ((int64_t)1 << 52)
typedef struct listener {
  struct listener *next;
  int64_t id;
  int fd, is_unix;
  void *tls_server;
  loop **users; /* the loops that have it open, the maker's first */
  int64_t user_count;
} listener;
static pthread_mutex_t listening = PTHREAD_MUTEX_INITIALIZER;
static listener *listeners;
static int64_t listeners_made;
/* The ports this program has listened on: a bit for each. */
static uint8_t our_ports[65536 / 8];
/* Why the last listener this thread asked for isn't open here. */
static PER_LOOP const char *not_here = "CLOSED";
void *ds_loop_here(void);

/* With the lock. */
static void add_user(listener *l) {
  l->users = must(realloc(l->users, (size_t)(l->user_count + 1) * sizeof *l->users));
  l->users[l->user_count++] = inbox;
}

static int64_t new_slot(int kind, int fd);

static sock *listener_here(int64_t id) {
  for (int64_t i = 0; i < slot_count; i++)
    if (slots[i].used && slots[i].shared == id) return &slots[i];
  sock *s = NULL;
  not_here = "CLOSED";
  pthread_mutex_lock(&listening);
  listener *l = listeners;
  while (l && l->id != id) l = l->next;
  if (l) {
    int fd = ds_loop_here() ? fcntl(l->fd, F_DUPFD_CLOEXEC, 0) : -1;
    int64_t i = fd < 0 ? -1 : new_slot(LISTENER, fd);
    if (i < 0) {
      not_here = "EMFILE";
    } else {
      s = &slots[i];
      s->shared = id;
      s->is_unix = l->is_unix;
      s->tls_server = ds_tls_server_share(l->tls_server);
      add_user(l);
    }
  }
  pthread_mutex_unlock(&listening);
  return s;
}
#endif

/* The open socket `handle` names (not one still connecting or kept, which has none), or
 * NULL. */
static sock *lookup_handle(double handle) {
  if (!(handle >= 1)) return NULL;
#ifdef DS_THREADS
  if (handle >= (double)SHARED) return listener_here((int64_t)handle);
#endif
  int64_t h = (int64_t)handle - 1;
  int64_t i = h % MAX_SLOTS, gen = h / MAX_SLOTS;
  if (i >= slot_count) return NULL;
  sock *s = &slots[i];
  if (!s->used || s->gen != gen || s->kind == CONNECTING || s->kind == HANDSHAKE ||
      s->kind == IDLE)
    return NULL;
  return s;
}

/* A free slot for `fd`, or -1 if the table is full (the fd is then closed). */
static int64_t new_slot(int kind, int fd) {
  int64_t i;
  for (i = 0; i < slot_count; i++)
    if (!slots[i].used) break;
  if (i == slot_count) {
    if (slot_count == MAX_SLOTS) {
      close(fd);
      return -1;
    }
    int64_t count = slot_count ? slot_count * 2 : 16;
    if (count > MAX_SLOTS) count = MAX_SLOTS;
    slots = must(realloc(slots, (size_t)count * sizeof *slots));
    memset(slots + slot_count, 0, (size_t)(count - slot_count) * sizeof *slots);
    slot_count = count;
  }
  int64_t gen = slots[i].gen;
  memset(&slots[i], 0, sizeof slots[i]);
  slots[i].used = 1;
  slots[i].gen = gen;
  slots[i].kind = kind;
  slots[i].fd = fd;
  return i;
}

#ifdef DS_THREADS
/* Tells a loop that listener `id` is closed. */
typedef struct {
  letter letter;
  int64_t id;
} closing;

static void fail_all(queue *q, const char *code);
static void free_slot(sock *s);
void ds_loop_post(void *sent);

static void closed_elsewhere(letter *sent) {
  int64_t id = ((closing *)sent)->id;
  free(sent);
  for (int64_t i = 0; i < slot_count; i++) {
    if (!slots[i].used || slots[i].shared != id) continue;
    fail_all(&slots[i].accepts, "CLOSED");
    free_slot(&slots[i]);
    return;
  }
}

/* This loop no longer has listener `id` open. If it's closed, or this loop's thread made it, neither do
 * the others. */
static void leave_listener(int64_t id, int close_it) {
  pthread_mutex_lock(&listening);
  listener **at = &listeners;
  while (*at && (*at)->id != id) at = &(*at)->next;
  listener *l = *at;
  if (l && (close_it || l->users[0] == inbox)) {
    *at = l->next;
  } else if (l) {
    int64_t kept = 0;
    for (int64_t i = 0; i < l->user_count; i++)
      if (l->users[i] != inbox) l->users[kept++] = l->users[i];
    l->user_count = kept;
    l = NULL;
  }
  pthread_mutex_unlock(&listening);
  if (!l) return;
  for (int64_t i = 0; i < l->user_count; i++) {
    if (l->users[i] == inbox) continue;
    closing *c = must(calloc(1, sizeof *c));
    c->letter.to = l->users[i];
    c->letter.open = closed_elsewhere;
    c->id = id;
    ds_loop_post(c);
  }
  ds_tls_server_free(l->tls_server);
  free(l->users);
  free(l);
}
#endif

static void free_slot(sock *s) {
#ifdef DS_THREADS
  if (s->shared) leave_listener(s->shared, 0);
#endif
  if (s->tls) ds_tls_free(s->tls);
  if (s->tls_server) ds_tls_server_free(s->tls_server);
  for (int f = 0; f < s->nfds; f++) close(s->fds[f]);
  free(s->fds);
  if (s->path) {
    struct stat now;
    if (lstat(s->path, &now) == 0 && now.st_dev == s->made.st_dev && now.st_ino == s->made.st_ino)
      unlink(s->path);
    free(s->path);
  }
  free(s->name);
  free(s->place);
  if (s->fd >= 0) close(s->fd);
  free(s->buf);
#ifdef DS_WEBSOCKET
  free(s->ws_part);
#endif
  if (s->addrs) freeaddrinfo(s->addrs);
  int64_t gen = s->gen;
  memset(s, 0, sizeof *s);
  s->gen = gen + 1;
}

/* The handle of the new listener in slot `i`, or 0 if it couldn't have one, and is closed. */
static double open_listener(int64_t i) {
#ifdef DS_THREADS
  if (!ds_loop_here()) {
    free_slot(&slots[i]);
    return 0;
  }
  listener *l = must(calloc(1, sizeof *l));
  l->fd = slots[i].fd;
  l->is_unix = slots[i].is_unix;
  add_user(l);
  struct sockaddr_storage own;
  socklen_t size = sizeof own;
  int port = l->is_unix || getsockname(l->fd, (struct sockaddr *)&own, &size) < 0 ? 0 : port_of(&own);
  pthread_mutex_lock(&listening);
  our_ports[port / 8] |= (uint8_t)(1 << port % 8);
  slots[i].shared = l->id = SHARED + ++listeners_made;
  l->next = listeners;
  listeners = l;
  pthread_mutex_unlock(&listening);
  return (double)slots[i].shared;
#else
  return handle_of(i);
#endif
}

/* Closes a connection, saying so over TLS if that can be done at once. */
static void close_connection(sock *s) {
  if (s->tls) {
    const char *code;
    ds_tls_goodbye(s->tls, &code);
  }
  free_slot(s);
}

/* The kept connection that has waited longest, or NULL; and how many there are. */
static sock *oldest_idle(int *count) {
  sock *oldest = NULL;
  *count = 0;
  for (int64_t i = 0; i < slot_count; i++) {
    sock *s = &slots[i];
    if (!s->used || s->kind != IDLE) continue;
    ++*count;
    if (!oldest || s->idle_until < oldest->idle_until) oldest = s;
  }
  return oldest;
}

/* Whether `err` is for having no file handles left, and closing a kept connection has just
 * freed one. */
static int freed_a_handle(int err) {
  int count;
  sock *s = err == EMFILE || err == ENFILE ? oldest_idle(&count) : NULL;
  if (s) close_connection(s);
  return s != NULL;
}

/* Keeps `fd` to this program: one it starts (`process.c`) would otherwise hold it open too, and
 * so a server's port, after this one has ended. */
static void to_ourselves(int fd) { fcntl(fd, F_SETFD, FD_CLOEXEC); }

static void nonblocking(int fd) {
  to_ourselves(fd);
  int flags = fcntl(fd, F_GETFL, 0);
  fcntl(fd, F_SETFL, flags | O_NONBLOCK);
}

/* Copies `len` bytes at `at` into a new allocation. */
static char *copy(const char *at, int64_t len) {
  char *d = must(malloc(len ? (size_t)len : 1));
  memcpy(d, at, (size_t)len);
  return d;
}

#ifdef DS_WEBSOCKET
/* Gives `r` the next message, ping, pong or close, if it has all arrived: 1 if that's done
 * with the read, or 0 if it has to wait for more. */
static int serve_message(sock *s, op *r) {
  for (;;) {
    char *at = s->buf + s->start;
    int64_t have = s->len - s->start, len = 0;
    const char *problem = NULL;
    int masked = s->ws == WS_SERVER;
    int head = ds_ws_header(at, have, masked, &len, &problem);
    if (head > 0) {
      int kind = at[0] & 15;
      if (kind < WS_CLOSE && (kind == WS_MORE) != (s->ws_kind != 0))
        problem = kind == WS_MORE ? "WS 1002 a frame goes on with a message that hasn't started"
                                  : "WS 1002 a message starts before the last one ends";
      /* Known from the header, so none of it is waited for. */
      else if (kind < WS_CLOSE && r->n > 0 && len > r->n - s->ws_len)
        problem = "WS 1009 a message is too large";
    }
    /* What's wrong stays in the buffer, so later reads fail too. */
    if (problem) {
      fail(r->task, problem);
      return 1;
    }
    if (head == 0 || have - head < len) {
      if (s->error) fail(r->task, s->error);
      else if (s->eof) fail(r->task, "WS END");
      else return 0;
      return 1;
    }
    int kind = at[0] & 15, whole = at[0] & 0x80;
    char *data = at + head;
    if (masked) ds_ws_mask(data, len, data - 4);
    s->start += head + len;
    if (kind >= WS_CLOSE || (whole && kind != WS_MORE)) {
      ready(r->task, 1, kind, copy(data, len), len, "");
      return 1;
    }
    if (kind != WS_MORE) s->ws_kind = kind;
    s->ws_part = must(realloc(s->ws_part, (size_t)(s->ws_len + len + 1)));
    memcpy(s->ws_part + s->ws_len, data, (size_t)len);
    s->ws_len += len;
    if (whole) {
      ready(r->task, 1, s->ws_kind, s->ws_part, s->ws_len, "");
      s->ws_part = NULL;
      s->ws_len = s->ws_kind = 0;
      return 1;
    }
  }
}
#endif

enum { BODY_LENGTH = 1, BODY_CHUNKS = 2 };
enum { CHUNK_SIZE, CHUNK_DATA, CHUNK_END, CHUNK_TRAILER };

/* The longest line of a chunked body that isn't data: a chunk's size, or a trailer. */
#define CHUNK_LINE 4096

/* Takes `n` bytes out of the buffer at `framed`, which aren't the body's. */
static void unbuffer(sock *s, int64_t n) {
  memmove(s->buf + s->framed, s->buf + s->framed + n, (size_t)(s->len - s->framed - n));
  s->len -= n;
}

/* A chunked body's line that isn't data, if it has all arrived: its length without the line
 * break, or -1. Too long a one is an error. */
static int64_t chunk_line(sock *s) {
  int64_t have = s->len - s->framed;
  char *at = s->buf + s->framed;
  char *nl = have > 0 ? memchr(at, '\n', (size_t)have) : NULL;
  if (!nl) {
    if (have > CHUNK_LINE) s->error = "EBADMSG";
    return -1;
  }
  return nl - at;
}

/* Makes what has arrived of a response's body readable, as far as it can: for chunks, takes
 * out their sizes and line breaks. A body the connection ends in the middle of is an error. */
static void unframe(sock *s) {
  if (!s->framing || s->body_done || s->error) return;
  if (s->framing == BODY_LENGTH) {
    int64_t take = s->len - s->framed < s->left ? s->len - s->framed : s->left;
    s->framed += take;
    s->left -= take;
    if (s->left == 0) s->body_done = 1;
  } else {
    while (!s->body_done && !s->error) {
      if (s->chunk == CHUNK_DATA) {
        int64_t take = s->len - s->framed < s->left ? s->len - s->framed : s->left;
        s->framed += take;
        s->left -= take;
        if (s->left > 0) break;
        s->chunk = CHUNK_END;
        continue;
      }
      int64_t line = chunk_line(s);
      if (line < 0) break;
      char *at = s->buf + s->framed;
      int64_t text = line > 0 && at[line - 1] == '\r' ? line - 1 : line;
      if (s->chunk == CHUNK_END) {
        if (text != 0) s->error = "EBADMSG";
        else s->chunk = CHUNK_SIZE;
      } else if (s->chunk == CHUNK_TRAILER) {
        if (text == 0) s->body_done = 1;
      } else {
        int64_t size = 0, digits = 0;
        for (; digits < text && digits < 15; digits++) {
          char c = at[digits];
          int v = c >= '0' && c <= '9' ? c - '0'
                  : c >= 'a' && c <= 'f' ? c - 'a' + 10
                  : c >= 'A' && c <= 'F' ? c - 'A' + 10
                                         : -1;
          if (v < 0) break;
          size = size * 16 + v;
        }
        char after = digits < text ? at[digits] : ';';
        if (digits == 0 || (after != ';' && after != ' ' && after != '\t')) s->error = "EBADMSG";
        else if (size == 0) s->chunk = CHUNK_TRAILER;
        else {
          s->chunk = CHUNK_DATA;
          s->left = size;
        }
      }
      unbuffer(s, line + 1);
    }
  }
  if (!s->body_done && !s->error && s->eof) s->error = "CLOSED";
}

/* Gives each waiting read, in order, what it can have: what has arrived, even if the
 * connection has ended or failed since. */
static void serve_reads(sock *s) {
  unframe(s);
  /* A body's end is the end of what reads can have. */
  int eof = s->eof || s->body_done;
  while (s->reads.head) {
    op *r = s->reads.head;
    char *at = s->buf + s->start;
    int64_t have = (s->framing ? s->framed : s->len) - s->start;
    if (r->what == SOME) {
      if (have > 0) {
        int64_t n = have < CHUNK ? have : CHUNK;
        ready(r->task, 1, 0, copy(at, n), n, "");
        s->start += n;
      } else if (s->error) {
        fail(r->task, s->error);
      } else if (eof) {
        succeed(r->task, 1);
      } else {
        return;
      }
    } else if (r->what == FILL) {
      if (have >= r->n || (have > 0 && (eof || s->error))) {
        int64_t n = have < r->n ? have : r->n;
        ready(r->task, 1, 0, copy(at, n), n, "");
        s->start += n;
      } else if (s->error) {
        fail(r->task, s->error);
      } else if (eof) {
        succeed(r->task, 1);
      } else {
        return;
      }
    } else if (r->what == EXACT) {
      if (have >= r->n) {
        ready(r->task, 1, 0, copy(at, r->n), r->n, "");
        s->start += r->n;
      } else if (s->error) {
        fail(r->task, s->error);
      } else if (eof) {
        fail(r->task, "CLOSED");
      } else {
        return;
      }
    } else if (r->what == LINE) {
      char *nl = have > 0 ? memchr(at, '\n', (size_t)have) : NULL;
      if (r->n > 0 && (nl ? nl - at : have) > r->n) {
        fail(r->task, "EMSGSIZE");
      } else if (nl) {
        int64_t end = nl - at;
        int64_t kept = end > 0 && at[end - 1] == '\r' ? end - 1 : end;
        ready(r->task, 1, 0, copy(at, kept), kept, "");
        s->start += end + 1;
      } else if (s->error) {
        fail(r->task, s->error);
      } else if (!eof) {
        return;
      } else if (have == 0) {
        succeed(r->task, 1);
      } else {
        ready(r->task, 1, 0, copy(at, have), have, "");
        s->start += have;
      }
#ifdef DS_WEBSOCKET
    } else if (r->what == MESSAGE) {
      if (!serve_message(s, r)) return;
#endif
    } else if (s->error) {
      fail(r->task, s->error);
    } else {
      if (!eof) return;
      ready(r->task, 1, 0, copy(at, have), have, "");
      s->start += have;
    }
    free_op(pop(&s->reads));
  }
  if (s->start == s->len) s->start = s->len = s->framed = 0;
}

/* Room for a `CHUNK` at the end of the buffer. */
static void make_room(sock *s) {
  if (s->start > 0) {
    memmove(s->buf, s->buf + s->start, (size_t)(s->len - s->start));
    s->len -= s->start;
    s->framed = s->framed > s->start ? s->framed - s->start : 0;
    s->start = 0;
  }
  if (s->cap - s->len < CHUNK) {
    s->cap = s->len + CHUNK;
    s->buf = must(realloc(s->buf, (size_t)s->cap));
  }
}

/* `receive` over TLS: about a `CHUNK` at most, but never leaving some that TLS has taken
 * from the socket already, which `poll()` wouldn't tell us about. */
static void receive_tls(sock *s) {
  int64_t taken = 0;
  do {
    make_room(s);
    int got = ds_tls_read(s->tls, s->buf + s->len, CHUNK, &s->error);
    if (got > 0) {
      s->answered = 1;
      s->len += got;
      taken += got;
      continue;
    }
    s->read_wants = got == TLS_WANT_WRITE ? POLLOUT : POLLIN;
    if (got == TLS_END) s->eof = 1;
    return;
  } while (taken < CHUNK || ds_tls_pending(s->tls));
}

/* The most file descriptors one read of a Unix socket takes. More, sent with one write, are
 * closed by the system, and the read fails. */
#define MAX_FDS 64

/* `recv` on a Unix socket, keeping the file descriptors that came with the bytes. */
static ssize_t receive_with_fds(sock *s) {
  union {
    char room[CMSG_SPACE(MAX_FDS * sizeof(int))];
    struct cmsghdr align;
  } control;
  struct iovec iov = {s->buf + s->len, CHUNK};
  struct msghdr msg;
  memset(&msg, 0, sizeof msg);
  msg.msg_iov = &iov;
  msg.msg_iovlen = 1;
  msg.msg_control = control.room;
  msg.msg_controllen = sizeof control.room;
  int flags = 0;
#ifdef MSG_CMSG_CLOEXEC
  flags |= MSG_CMSG_CLOEXEC;
#endif
  ssize_t got = recvmsg(s->fd, &msg, flags);
  if (got < 0) return got;
  for (struct cmsghdr *c = CMSG_FIRSTHDR(&msg); c; c = CMSG_NXTHDR(&msg, c)) {
    if (c->cmsg_level != SOL_SOCKET || c->cmsg_type != SCM_RIGHTS) continue;
    int n = (int)((c->cmsg_len - CMSG_LEN(0)) / sizeof(int));
    if (s->nfds + n > s->fds_room) {
      s->fds_room = (s->nfds + n) * 2;
      s->fds = must(realloc(s->fds, (size_t)s->fds_room * sizeof(int)));
    }
    memcpy(s->fds + s->nfds, CMSG_DATA(c), (size_t)n * sizeof(int));
    for (int f = 0; f < n; f++) to_ourselves(s->fds[s->nfds + f]);
    s->nfds += n;
  }
  if (msg.msg_flags & MSG_CTRUNC) {
    errno = EMSGSIZE;
    return -1;
  }
  return got;
}

/* Reads what has arrived into the buffer. */
static void receive(sock *s) {
  if (s->tls) {
    receive_tls(s);
    return;
  }
  make_room(s);
  ssize_t got = s->pipe      ? read(s->fd, s->buf + s->len, CHUNK)
                : s->is_unix ? receive_with_fds(s)
                             : recv(s->fd, s->buf + s->len, CHUNK, 0);
  if (got > 0) {
    s->answered = 1;
    s->len += got;
  } else if (got == 0) s->eof = 1;
  else if (errno != EAGAIN && errno != EWOULDBLOCK && errno != EINTR) s->error = errno_name(errno);
}

/* `send` of what's left of `w` with its file descriptors, which go with the first of its
 * bytes that's sent: then they're sent, and the rest goes as any write. */
static ssize_t send_with_fds(sock *s, op *w) {
  union {
    char room[CMSG_SPACE(MAX_FDS * sizeof(int))];
    struct cmsghdr align;
  } control;
  memset(&control, 0, sizeof control);
  struct iovec iov = {w->data + w->off, (size_t)(w->len - w->off)};
  struct msghdr msg;
  memset(&msg, 0, sizeof msg);
  msg.msg_iov = &iov;
  msg.msg_iovlen = 1;
  msg.msg_control = control.room;
  msg.msg_controllen = CMSG_SPACE((size_t)w->nfds * sizeof(int));
  struct cmsghdr *c = CMSG_FIRSTHDR(&msg);
  c->cmsg_level = SOL_SOCKET;
  c->cmsg_type = SCM_RIGHTS;
  c->cmsg_len = CMSG_LEN((size_t)w->nfds * sizeof(int));
  memcpy(CMSG_DATA(c), w->fds, (size_t)w->nfds * sizeof(int));
  ssize_t sent = sendmsg(s->fd, &msg, MSG_NOSIGNAL);
  if (sent > 0) {
    free(w->fds);
    w->fds = NULL;
    w->nfds = 0;
  }
  return sent;
}

/* Writes what it can of the queued writes, in order. */
static void send_writes(sock *s) {
  op *w;
  while ((w = s->writes.head)) {
    if (w->what == CLOSE_WRITE && s->tls) {
      const char *code;
      int r = ds_tls_goodbye(s->tls, &code);
      s->write_wants = r == TLS_WANT_READ ? POLLIN : POLLOUT;
      if (r == TLS_WANT_READ || r == TLS_WANT_WRITE) return;
      if (r == 0) succeed(w->task, 0);
      else fail(w->task, code);
      free_op(pop(&s->writes));
      continue;
    }
    if (w->what == CLOSE_WRITE && s->pipe) {
      close(s->fd);
      s->fd = -1;
      succeed(w->task, 0);
      free_op(pop(&s->writes));
      fail_all(&s->writes, "CLOSED");
      return;
    }
    if (w->what == CLOSE_WRITE) {
      if (shutdown(s->fd, SHUT_WR) == 0 || errno == ENOTCONN) succeed(w->task, 0);
      else fail(w->task, errno_name(errno));
      free_op(pop(&s->writes));
      continue;
    }
    if (s->tls && w->off < w->len) {
      const char *code;
      int sent = ds_tls_write(s->tls, w->data + w->off, w->len - w->off, &code);
      s->write_wants = sent == TLS_WANT_READ ? POLLIN : POLLOUT;
      if (sent == TLS_WANT_READ || sent == TLS_WANT_WRITE) return;
      if (sent == TLS_FAILED) {
        fail_all(&s->writes, code);
        return;
      }
      w->off += sent;
      if (s->write_within) s->write_by = now_ms() + s->write_within;
      if (w->off < w->len) continue;
    } else if (w->off < w->len) {
      size_t left = (size_t)(w->len - w->off);
      ssize_t sent = s->pipe  ? write(s->fd, w->data + w->off, left)
                     : w->fds ? send_with_fds(s, w)
                              : send(s->fd, w->data + w->off, left, MSG_NOSIGNAL);
      if (sent < 0) {
        if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) return;
        fail_all(&s->writes, errno_name(errno));
        return;
      }
      w->off += sent;
      if (s->write_within) s->write_by = now_ms() + s->write_within;
      if (w->off < w->len) return;
    }
    succeed(w->task, (double)w->len);
    free_op(pop(&s->writes));
  }
}

/* Starts connecting to the next address left, or fails with `code` if none is. */
static void connect_next(sock *s, const char *code) {
  while (s->next_addr) {
    struct addrinfo *a = s->next_addr;
    s->next_addr = a->ai_next;
    int fd;
    do fd = socket(a->ai_family, a->ai_socktype, a->ai_protocol);
    while (fd < 0 && freed_a_handle(errno));
    if (fd < 0) {
      code = errno_name(errno);
      continue;
    }
    nonblocking(fd);
    if (connect(fd, a->ai_addr, a->ai_addrlen) == 0 || errno == EINPROGRESS) {
      s->fd = fd;
      /* An equal share of the time left, so one that never answers leaves some for the
       * others. */
      if (s->connect_by) {
        int64_t now = now_ms(), left = s->connect_by - now, count = 1;
        for (struct addrinfo *n = s->next_addr; n; n = n->ai_next) count++;
        s->try_by = now + (left > 0 ? left / count : 0);
      }
      return;
    }
    code = errno_name(errno);
    close(fd);
  }
  fail(s->task, code);
  s->fd = -1;
  free_slot(s);
}

/* Connects to one of `found`, then, if `name` isn't NULL, starts TLS with the server of
 * that name. */
static void start_connect(void *task, struct addrinfo *found, int64_t by, const char *name) {
  int64_t i = new_slot(CONNECTING, -1);
  if (i < 0) {
    freeaddrinfo(found);
    fail(task, "EMFILE");
    return;
  }
  sock *s = &slots[i];
  s->task = task;
  s->addrs = found;
  s->next_addr = found;
  s->connect_by = by;
  s->name = name ? must(strdup(name)) : NULL;
  connect_next(s, "ENOTFOUND");
}

/* Hands the connection in slot `i` over. */
static void opened(int64_t i) {
  sock *s = &slots[i];
  s->kind = CONNECTION;
  s->read_by = s->write_by = s->connect_by;
  s->read_wants = POLLIN;
  s->write_wants = POLLOUT;
  succeed(s->task, handle_of(i));
  s->task = NULL;
}

/* Fails the connect in slot `i`, which has its connection but not TLS. The host's other
 * addresses aren't tried: they'd be the same server's. */
static void refuse(int64_t i, const char *code) {
  fail(slots[i].task, code);
  free_slot(&slots[i]);
}

/* Goes on with the TLS handshake in slot `i`. */
static void handshake(int64_t i) {
  sock *s = &slots[i];
  const char *code;
  int r = ds_tls_handshake(s->tls, &code);
  if (r == 0) opened(i);
  else if (r == TLS_FAILED) refuse(i, code);
  else s->read_wants = r == TLS_WANT_WRITE ? POLLOUT : POLLIN;
}

/* Starts TLS in slot `i`, which is connected, with the server it names. */
static void start_tls(int64_t i) {
  sock *s = &slots[i];
  /* TLS sends small messages one after another, which the system would hold back, each
   * until the other side acknowledges the one before: some 40 ms a time. */
  int on = 1;
  setsockopt(s->fd, IPPROTO_TCP, TCP_NODELAY, &on, sizeof on);
  const char *code;
  s->kind = HANDSHAKE;
  s->tls = ds_tls_new(s->fd, s->name, &code);
  if (s->tls) handshake(i);
  else refuse(i, code);
}

/* Whether a connect has finished, and if it has, its result. */
static void connected(int64_t i) {
  sock *s = &slots[i];
  int err = 0;
  socklen_t size = sizeof err;
  if (getsockopt(s->fd, SOL_SOCKET, SO_ERROR, &err, &size) < 0) err = errno;
  if (err == 0) {
    freeaddrinfo(s->addrs);
    s->addrs = s->next_addr = NULL;
    if (s->name) start_tls(i);
    else opened(i);
    return;
  }
  close(s->fd);
  s->fd = -1;
  connect_next(s, errno_name(err));
}

static void start_listen(void *task, struct addrinfo *found) {
  const char *code = "ENOTFOUND";
  for (struct addrinfo *a = found; a; a = a->ai_next) {
    int fd = socket(a->ai_family, a->ai_socktype, a->ai_protocol);
    if (fd < 0) {
      code = errno_name(errno);
      continue;
    }
    int on = 1;
    setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &on, sizeof on);
    if (bind(fd, a->ai_addr, a->ai_addrlen) == 0 && listen(fd, 128) == 0) {
      nonblocking(fd);
      int64_t i = new_slot(LISTENER, fd);
      double handle = i < 0 ? 0 : open_listener(i);
      if (handle == 0) fail(task, "EMFILE");
      else succeed(task, handle);
      freeaddrinfo(found);
      return;
    }
    code = errno_name(errno);
    close(fd);
  }
  freeaddrinfo(found);
  fail(task, code);
}

/* A UDP socket on the first of `found` it can be bound to. */
static void start_bind(void *task, struct addrinfo *found) {
  const char *code = "ENOTFOUND";
  for (struct addrinfo *a = found; a; a = a->ai_next) {
    int fd = socket(a->ai_family, SOCK_DGRAM, IPPROTO_UDP);
    if (fd < 0) {
      code = errno_name(errno);
      continue;
    }
    if (bind(fd, a->ai_addr, a->ai_addrlen) == 0) {
      nonblocking(fd);
      int64_t i = new_slot(DATAGRAMS, fd);
      if (i < 0) fail(task, "EMFILE");
      else succeed(task, handle_of(i));
      freeaddrinfo(found);
      return;
    }
    code = errno_name(errno);
    close(fd);
  }
  freeaddrinfo(found);
  fail(task, code);
}

/* `"a.b.c.d:port"` or `"[v6]:port"` into `text` (`ADDRESS_TEXT` long): its length. */
static int show_address(const struct sockaddr_storage *at, char *text) {
  char host[INET6_ADDRSTRLEN];
  if (at->ss_family == AF_UNIX) {
    /* A path, `@` and an abstract name (Linux), or "" for a socket with neither: a client
     * that connected without binding. (`at` was zeroed first, so the name ends in a NUL.) */
    const struct sockaddr_un *a = (const struct sockaddr_un *)at;
    if (a->sun_path[0]) return snprintf(text, ADDRESS_TEXT, "%.*s", (int)sizeof a->sun_path, a->sun_path);
    if (a->sun_path[1]) return snprintf(text, ADDRESS_TEXT, "@%.*s", (int)sizeof a->sun_path - 1, a->sun_path + 1);
    text[0] = 0;
    return 0;
  }
  if (at->ss_family == AF_INET6) {
    const struct sockaddr_in6 *a = (const struct sockaddr_in6 *)at;
    inet_ntop(AF_INET6, &a->sin6_addr, host, sizeof host);
    return snprintf(text, ADDRESS_TEXT, "[%s]:%d", host, ntohs(a->sin6_port));
  }
  const struct sockaddr_in *a = (const struct sockaddr_in *)at;
  inet_ntop(AF_INET, &a->sin_addr, host, sizeof host);
  return snprintf(text, ADDRESS_TEXT, "%s:%d", host, ntohs(a->sin_port));
}

/* Receives the next datagram for the first waiting receive. */
static void receive_datagram(sock *s) {
  struct sockaddr_storage from;
  socklen_t size = sizeof from;
  char *data = must(malloc(CHUNK));
  ssize_t got = recvfrom(s->fd, data, CHUNK, 0, (struct sockaddr *)&from, &size);
  if (got < 0) {
    free(data);
    if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) return;
    op *r = pop(&s->reads);
    fail(r->task, errno_name(errno));
    free_op(r);
    return;
  }
  op *r = pop(&s->reads);
  data = must(realloc(data, got > 0 ? (size_t)got : 1));
  ready(r->task, 1, 0, data, got, "");
  char text[ADDRESS_TEXT];
  int len = show_address(&from, text);
  ready_tail->from = copy(text, len + 1);
  free_op(r);
}

/* Sends the queued datagrams, in order, while the system takes them. */
static void send_datagrams(sock *s) {
  op *w;
  while ((w = s->writes.head)) {
    ssize_t sent = sendto(s->fd, w->data, (size_t)w->len, 0, (struct sockaddr *)&w->to, w->to_len);
    if (sent < 0) {
      if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) return;
      fail(w->task, errno_name(errno));
    } else {
      succeed(w->task, (double)w->len);
    }
    free_op(pop(&s->writes));
  }
}

/* Whether looking up for `for_what` is for a socket of our own (`listen`, `bind`). */
static int passive(int for_what) { return for_what == FOR_LISTEN || for_what == FOR_BIND; }

/* A lookup's addresses, one a line. */
static void finish_lookup(void *task, struct addrinfo *found) {
  int64_t len = 0, cap = 64;
  char *text = must(malloc((size_t)cap));
  for (struct addrinfo *a = found; a; a = a->ai_next) {
    char address[INET6_ADDRSTRLEN];
    const void *raw = a->ai_family == AF_INET6
                          ? (const void *)&((struct sockaddr_in6 *)a->ai_addr)->sin6_addr
                          : (const void *)&((struct sockaddr_in *)a->ai_addr)->sin_addr;
    if (!inet_ntop(a->ai_family, raw, address, sizeof address)) continue;
    int64_t n = (int64_t)strlen(address);
    /* Once each. */
    int seen = 0;
    for (int64_t at = 0; at < len && !seen;) {
      char *end = memchr(text + at, '\n', (size_t)(len - at));
      int64_t line = (end ? end - text : len) - at;
      seen = line == n && memcmp(text + at, address, (size_t)n) == 0;
      at += line + 1;
    }
    if (seen) continue;
    if (len + n + 2 > cap) {
      cap = (len + n + 2) * 2;
      text = must(realloc(text, (size_t)cap));
    }
    if (len > 0) text[len++] = '\n';
    memcpy(text + len, address, (size_t)n);
    len += n;
  }
  freeaddrinfo(found);
  ready(task, 1, 0, text, len, "");
}

static void resolved(int for_what, void *task, const char *host, struct addrinfo *found, int err,
                     int64_t by) {
  if (err != 0) {
    fail(task, lookup_error_name(err));
  } else if (for_what == FOR_CONNECT || for_what == FOR_CONNECT_TLS) {
    start_connect(task, found, by, for_what == FOR_CONNECT_TLS ? host : NULL);
  } else if (for_what == FOR_LISTEN) {
    start_listen(task, found);
  } else if (for_what == FOR_BIND) {
    start_bind(task, found);
  } else {
    finish_lookup(task, found);
  }
}

static int resolve(const char *host, const char *port, int flags, struct addrinfo **found) {
  struct addrinfo hints;
  memset(&hints, 0, sizeof hints);
  hints.ai_family = AF_UNSPEC;
  hints.ai_socktype = SOCK_STREAM;
  hints.ai_flags = flags | AI_NUMERICSERV;
  return getaddrinfo(host, port, &hints, found);
}

/* This thread's loop, for others to send letters to, or NULL if it can't have a pipe (`errno` says
 * why). */
void *ds_loop_here(void) {
  if (inbox) return inbox;
  loop *l = must(calloc(1, sizeof *l));
  if (pipe(l->pipe) < 0) {
    int err = errno;
    free(l);
    errno = err;
    return NULL;
  }
  pthread_mutex_init(&l->mutex, NULL);
  nonblocking(l->pipe[0]);
  to_ourselves(l->pipe[1]);
  return inbox = l;
}

/* `sent`, which the loop that's running is sure to get: `ds_net_wait` waits for it. */
void ds_loop_expect(void *sent, void (*open)(letter *)) {
  letter *l = sent;
  if (!(l->to = ds_loop_here())) {
    perror("duckstruct: the runtime couldn't make a pipe");
    abort();
  }
  l->open = open;
  l->awaited = 1;
  awaited++;
}

/* Puts `sent` in the inbox of the loop it's for, from any thread. It's that loop's from then on. */
void ds_loop_post(void *sent) {
  letter *l = sent;
  loop *to = l->to;
  l->next = NULL;
  pthread_mutex_lock(&to->mutex);
  if (to->tail) to->tail->next = l;
  else to->head = l;
  to->tail = l;
  int poke = to->asleep && !to->poked;
  if (poke) to->poked = 1;
  pthread_mutex_unlock(&to->mutex);
  char byte = 0;
  while (poke && write(to->pipe[1], &byte, 1) < 0 && errno == EINTR) {
  }
}

/* Before the loop waits for its pipe: whether there are letters already. If not, one that comes
 * from now on writes to the pipe. */
static int letters_came(void) {
  pthread_mutex_lock(&inbox->mutex);
  int came = inbox->head != NULL;
  inbox->asleep = !came;
  pthread_mutex_unlock(&inbox->mutex);
  return came;
}

/* Opens the letters that have come, in order: whether there were any. */
static int open_letters(int readable) {
  char drained[64];
  if (readable)
    while (read(inbox->pipe[0], drained, sizeof drained) > 0) {
    }
  pthread_mutex_lock(&inbox->mutex);
  inbox->asleep = inbox->poked = 0;
  letter *l = inbox->head;
  inbox->head = inbox->tail = NULL;
  pthread_mutex_unlock(&inbox->mutex);
  int any = l != NULL;
  while (l) {
    letter *next = l->next;
    awaited -= l->awaited;
    l->open(l);
    l = next;
  }
#ifdef DS_THREADS
  if (any) ds_pool_give();
#endif
  return any;
}

static void free_helper(helper *h) {
  pthread_mutex_destroy(&h->mutex);
  pthread_cond_destroy(&h->work);
  free(h);
}

/* Whether what this helper is doing has been given to another (`ds_loop_move`). */
static _Thread_local int moved;

static void *help(void *of) {
  helper *h = of;
  for (;;) {
    pthread_mutex_lock(&h->mutex);
    while (h->busy || (!h->head && !h->ending)) pthread_cond_wait(&h->work, &h->mutex);
    letter *l = h->head;
    if (!l) {
      pthread_mutex_unlock(&h->mutex);
      free_helper(h);
      return NULL;
    }
    h->head = l->next;
    if (!h->head) h->tail = NULL;
    h->busy = 1;
    pthread_mutex_unlock(&h->mutex);
    moved = 0;
    l->run(l);
    pthread_mutex_lock(&h->mutex);
    h->busy = 0;
    pthread_mutex_unlock(&h->mutex);
    if (!moved) ds_loop_post(l);
  }
}

static void give(helper *h, letter *l) {
  l->next = NULL;
  pthread_mutex_lock(&h->mutex);
  if (!h->started) {
    pthread_t thread;
    if (pthread_create(&thread, NULL, help, h) != 0) {
      fputs("duckstruct: the runtime couldn't start a helper thread\n", stderr);
      abort();
    }
    pthread_detach(thread);
    h->started = 1;
  }
  if (h->tail) h->tail->next = l;
  else h->head = l;
  h->tail = l;
  pthread_cond_signal(&h->work);
  pthread_mutex_unlock(&h->mutex);
}

/* A helper for what can block for good, as a read of a named pipe does until something's written to
 * it: on one of those that everything shares, all the rest would wait for it, and that can be what's
 * to write. */
void *ds_loop_helper(void) {
  helper *h = must(calloc(1, sizeof *h));
  pthread_mutex_init(&h->mutex, NULL);
  pthread_cond_init(&h->work, NULL);
  return h;
}

/* It's given nothing more: it's over once it has done what it was given. */
void ds_loop_helper_end(void *of) {
  helper *h = of;
  pthread_mutex_lock(&h->mutex);
  h->ending = 1;
  int started = h->started;
  pthread_cond_signal(&h->work);
  pthread_mutex_unlock(&h->mutex);
  if (!started) free_helper(h);
}

/* From what a helper is doing: has helper `to` do `given` (its `run`) instead. */
void ds_loop_move(void *to, void *given) {
  give(to, given);
  moved = 1;
}

/* Has helper `h`, of `ds_loop_helper`, do `run(given)`, and then this loop `open(given)`. */
void ds_loop_help_on(void *h, void *given, void (*run)(letter *), void (*open)(letter *)) {
  letter *l = given;
  l->run = run;
  ds_loop_expect(l, open);
  give(h, l);
}

/* Whether reading or writing what's at `path` can block for good: a pipe or a device. */
int ds_path_blocks(const char *path) {
  struct stat st;
  return stat(path, &st) == 0 && !S_ISREG(st.st_mode) && !S_ISDIR(st.st_mode);
}

/* `io.rs`'s job, of `READS`: as far as we need it. */
typedef struct {
  letter letter;
  int64_t kind;
  const char *path;
} io_job;
static void (*read_or_write)(letter *);

static void one_of_reads(letter *l) {
  if (!ds_path_blocks(((io_job *)l)->path)) {
    read_or_write(l);
    return;
  }
  l->run = read_or_write;
  void *own = ds_loop_helper();
  ds_loop_move(own, l);
  ds_loop_helper_end(own);
}

/* Has helper `which` do `run(given)`, and then this loop `open(given)`. */
void ds_loop_help(int64_t which, void *given, void (*run)(letter *), void (*open)(letter *)) {
  letter *l = given;
  l->run = run;
  if (which == READS) {
    read_or_write = run;
    l->run = one_of_reads;
  }
  ds_loop_expect(l, open);
#ifdef DS_THREADS
  /* A whole file that's read or written on a thread with nothing else to do is no trouble there, and
   * so files are read at once on several. */
  if (which == READS && pending == 1 && !ON_MAIN && !ds_path_blocks(((io_job *)l)->path)) {
    run(l);
    ds_loop_post(l);
    return;
  }
#endif
  give(&helpers[which], l);
}

#ifdef DS_FILES
/* Whether nothing else is waiting on this loop but the task just held: all others have their
 * results. What takes no time can then be done here, rather than on a helper and back. */
int ds_loop_alone(void) { return pending - settled == 1; }

/* Helper `which`, if it has nothing to do: it does nothing until it's given back, so that what's
 * done here comes after what it was given, and before what it will be. */
int ds_loop_claim(int64_t which) {
  helper *h = &helpers[which];
  pthread_mutex_lock(&h->mutex);
  int free = !h->busy && !h->head;
  if (free) h->busy = 1;
  pthread_mutex_unlock(&h->mutex);
  return free;
}

void ds_loop_unclaim(int64_t which) {
  helper *h = &helpers[which];
  pthread_mutex_lock(&h->mutex);
  h->busy = 0;
  if (h->head) pthread_cond_signal(&h->work);
  pthread_mutex_unlock(&h->mutex);
}
#endif

/* On the helper. */
static void do_lookup(letter *l) {
  job *j = (job *)l;
  j->err = resolve(j->host, j->port, passive(j->for_what) ? AI_PASSIVE : 0, &j->found);
}

static void take_lookup(letter *l) {
  job *j = (job *)l;
  job **at = &waiting;
  while (*at != j) at = &(*at)->next_waiting;
  *at = j->next_waiting;
  if (j->task) resolved(j->for_what, j->task, j->host, j->found, j->err, j->by);
  else if (j->err == 0) freeaddrinfo(j->found);
  free(j->host);
  free(j->port);
  free(j);
}

/* Looks `host` up, for `for_what`: at once if it's an address, else on the helper. `by` is
 * when to give up, by `now_ms()`, or 0 for never. */
static void look_up(int for_what, void *task, const char *host, const char *port, int64_t by) {
  struct addrinfo *found = NULL;
  int flags = AI_NUMERICHOST | (passive(for_what) ? AI_PASSIVE : 0);
  int err = resolve(host, port, flags, &found);
  if (err != EAI_NONAME) {
    resolved(for_what, task, host, found, err, by);
    return;
  }
  if (!ds_loop_here()) {
    fail(task, errno_name(errno));
    return;
  }
  job *j = must(calloc(1, sizeof *j));
  j->for_what = for_what;
  j->host = must(strdup(host));
  j->port = must(strdup(port));
  j->task = task;
  j->by = by;
  j->next_waiting = waiting;
  waiting = j;
  ds_loop_help(LOOKUPS, j, do_lookup, take_lookup);
}

/* The leaves. */

/* Connects, giving up `ms` milliseconds from now (0: never). The connection's reads and
 * writes then fail at that time too, until `ds_net_limit` says otherwise. */
void ds_net_connect(void *task, const void *host, const void *port, double ms) {
  setup();
  pending++;
  char *h = copy_block(host), *p = copy_block(port);
  look_up(FOR_CONNECT, task, h, p, deadline(wait_of(ms)));
  free(h);
  free(p);
}

#ifdef DS_TLS
/* `ds_net_connect`, then a TLS handshake with the server `host`, within the same time. */
void ds_net_connect_tls(void *task, const void *host, const void *port, double ms) {
  setup();
  pending++;
  char *h = copy_block(host), *p = copy_block(port);
  look_up(FOR_CONNECT_TLS, task, h, p, deadline(wait_of(ms)));
  free(h);
  free(p);
}

double ds_net_close(double handle);

/* TLS with the server `host` on a connection that's open already, to a proxy that sends on what
 * it's given: the connection's own handle once it's done, within the time its reads have. It
 * can't be used meanwhile, and it's closed if it fails. */
void ds_net_start_tls(void *task, double handle, const void *host) {
  pending++;
  sock *s = lookup_handle(handle);
  if (!s || s->kind != CONNECTION || s->tls || s->reads.head || s->writes.head) {
    fail(task, "CLOSED");
    return;
  }
  /* Nothing comes before TLS starts, as the client speaks first in it: whatever has would be taken for
   * part of what the server says over it, though anyone on the way could have written it. */
  if (s->len > s->start || s->eof || s->error) {
    ds_net_close(handle);
    fail(task, "TLS something came before it had started");
    return;
  }
  s->task = task;
  s->name = copy_block(host);
  s->connect_by = s->read_by;
  start_tls(s - slots);
}
#endif

#ifdef DS_TLS
/* Has the listener `handle` take TLS connections, with the certificate chain `cert` and its
 * private key `key`, both PEM. "", or why not: a closed handle is `CLOSED`. */
void *ds_net_secure(double handle, const void *cert, const void *key) {
  sock *s = lookup_handle(handle);
  if (!s || s->kind != LISTENER) return ds_net_block("CLOSED", 6);
  /* Mbed TLS reads PEM up to a NUL, which it counts. */
  char *c = copy_block(cert), *k = copy_block(key);
  const char *code;
  void *made = ds_tls_server(c, strlen(c) + 1, k, strlen(k) + 1, &code);
  free(c);
  free(k);
  if (!made) return ds_net_block(code, (int64_t)strlen(code));
  if (s->tls_server) ds_tls_server_free(s->tls_server);
  s->tls_server = made;
#ifdef DS_THREADS
  /* (No other thread has it yet: `listen_tls` hasn't given it to the program.) */
  pthread_mutex_lock(&listening);
  for (listener *l = listeners; l; l = l->next) {
    if (l->id != s->shared) continue;
    ds_tls_server_free(l->tls_server);
    l->tls_server = ds_tls_server_share(made);
  }
  pthread_mutex_unlock(&listening);
#endif
  return ds_net_block("", 0);
}
#endif

/* A Unix socket's address for `path`: a file's path, or on Linux `@` and an abstract name
 * (one with no file). 0, or the code for why not: "EADDRESS" for one that's empty or too long. */
static const char *unix_address(const char *path, struct sockaddr_un *a, socklen_t *len) {
  memset(a, 0, sizeof *a);
  a->sun_family = AF_UNIX;
  size_t n = strlen(path);
  if (n == 0 || n >= sizeof a->sun_path || (path[0] == '@' && n == 1)) return "EADDRESS";
  memcpy(a->sun_path, path, n);
  if (path[0] != '@') {
    *len = (socklen_t)(offsetof(struct sockaddr_un, sun_path) + n + 1);
    return 0;
  }
#ifdef __linux__
  a->sun_path[0] = 0;
  *len = (socklen_t)(offsetof(struct sockaddr_un, sun_path) + n);
  return 0;
#else
  return "EAFNOSUPPORT";
#endif
}

/* A new Unix stream socket, or -1 with `*code` saying why. */
static int unix_socket(const char **code) {
  int fd;
  do fd = socket(AF_UNIX, SOCK_STREAM, 0);
  while (fd < 0 && freed_a_handle(errno));
  if (fd < 0) *code = errno_name(errno);
  else nonblocking(fd);
  return fd;
}

/* Connects to the Unix socket at `path`. That's done at once or not at all: there's nothing
 * to wait for, but for a listener whose queue is full (`EAGAIN`). The connection's reads and
 * writes fail `ms` milliseconds from now (0: never), as `ds_net_connect`'s do. */
void ds_net_connect_unix(void *task, const void *path, double ms) {
  setup();
  pending++;
  char *p = copy_block(path);
  struct sockaddr_un a;
  socklen_t len;
  const char *code = unix_address(p, &a, &len);
  free(p);
  if (code) {
    fail(task, code);
    return;
  }
  int fd = unix_socket(&code);
  if (fd < 0) {
    fail(task, code);
    return;
  }
  if (connect(fd, (struct sockaddr *)&a, len) < 0) {
    code = errno_name(errno);
    close(fd);
    fail(task, code);
    return;
  }
  int64_t i = new_slot(CONNECTING, fd);
  if (i < 0) {
    fail(task, "EMFILE");
    return;
  }
  slots[i].task = task;
  slots[i].connect_by = deadline(wait_of(ms));
  slots[i].is_unix = 1;
  opened(i);
}

/* Whether the file at `path` is a Unix socket nothing listens on: one left by a program that
 * ended without removing it. */
static int stale(const char *path, const struct sockaddr_un *a, socklen_t len) {
  struct stat st;
  if (lstat(path, &st) < 0 || !S_ISSOCK(st.st_mode)) return 0;
  const char *code;
  int fd = unix_socket(&code);
  if (fd < 0) return 0;
  int refused = connect(fd, (const struct sockaddr *)a, len) < 0 && errno == ECONNREFUSED;
  close(fd);
  return refused;
}

/* Listens on the Unix socket at `path`, making the file there; one left by a program that's
 * gone is replaced. Closing the listener removes the file. */
void ds_net_listen_unix(void *task, const void *path) {
  setup();
  pending++;
  char *p = copy_block(path);
  struct sockaddr_un a;
  socklen_t len;
  const char *code = unix_address(p, &a, &len);
  int fd = code ? -1 : unix_socket(&code);
  if (fd >= 0) {
    int bound = bind(fd, (struct sockaddr *)&a, len);
    if (bound < 0 && errno == EADDRINUSE && p[0] != '@' && stale(p, &a, len)) {
      unlink(p);
      bound = bind(fd, (struct sockaddr *)&a, len);
    }
    if (bound < 0 || listen(fd, 128) < 0) {
      code = errno_name(errno);
      close(fd);
      fd = -1;
    }
  }
  if (fd < 0) {
    free(p);
    fail(task, code);
    return;
  }
  int64_t i = new_slot(LISTENER, fd);
  if (i < 0) {
    if (p[0] != '@') unlink(p);
    free(p);
    fail(task, "EMFILE");
    return;
  }
  slots[i].is_unix = 1;
  if (p[0] != '@' && lstat(p, &slots[i].made) == 0) slots[i].path = p;
  else free(p);
  double handle = open_listener(i);
  if (handle == 0) fail(task, "EMFILE");
  else succeed(task, handle);
}

void ds_net_listen(void *task, const void *host, const void *port) {
  setup();
  pending++;
  char *h = copy_block(host), *p = copy_block(port);
  look_up(FOR_LISTEN, task, h, p, 0);
  free(h);
  free(p);
}

static int due_before(timer a, timer b) { return a.at != b.at ? a.at < b.at : a.nth < b.nth; }

static void set_place(int64_t i, timer t) {
  timers[i] = t;
#ifdef DS_CANCEL
  if (t.watch) *(int64_t *)t.watch = i;
#endif
}

/* Puts `t` in place `i` of the heap, or where it belongs above or below that. */
static void place_timer(int64_t i, timer t) {
  while (i > 0 && due_before(t, timers[(i - 1) / 2])) {
    set_place(i, timers[(i - 1) / 2]);
    i = (i - 1) / 2;
  }
  for (;;) {
    int64_t next = 2 * i + 1;
    if (next + 1 < timer_count && due_before(timers[next + 1], timers[next])) next++;
    if (next >= timer_count || !due_before(timers[next], t)) break;
    set_place(i, timers[next]);
    i = next;
  }
  set_place(i, t);
}

static void set_timer(void *task, void *watch, int64_t at) {
  if (timer_count == timer_room) {
    timer_room = timer_room ? timer_room * 2 : 16;
    timers = must(realloc(timers, (size_t)timer_room * sizeof *timers));
  }
  timer t = {task, watch, at, timers_set++};
  timer_count++;
  place_timer(timer_count - 1, t);
}

static void remove_timer(int64_t i) {
  timer_count--;
  if (i < timer_count) place_timer(i, timers[timer_count]);
}

/* Finishes `task` once `ms` milliseconds have passed, or at once if that's none. */
void ds_net_sleep(void *task, double ms) {
  setup();
  pending++;
  if (!(ms > 0)) {
    succeed(task, 0);
    return;
  }
  /* (Part of this millisecond has gone already.) */
  set_timer(task, NULL, now_ms() + wait_of(ms) + 1);
}

void ds_net_lookup(void *task, const void *host) {
  setup();
  pending++;
  char *h = copy_block(host);
  look_up(FOR_LOOKUP, task, h, "0", 0);
  free(h);
}

#ifdef DS_CANCEL
/* Whether a `within`'s time is up, and it hasn't been told. */
static int giving_up(void) {
  return timer_count && timers[0].watch && now_ms() >= timers[0].at;
}
#endif

void ds_net_accept(void *task, double handle) {
  pending++;
  sock *s = lookup_handle(handle);
  if (!s || s->kind != LISTENER) {
#ifdef DS_THREADS
    fail(task, handle >= (double)SHARED ? not_here : "CLOSED");
#else
    fail(task, "CLOSED");
#endif
    return;
  }
  push(&s->accepts, new_op(task, 0));
}

void ds_net_read(void *task, double handle, double mode, double n) {
  pending++;
  sock *s = lookup_handle(handle);
  if (!s || s->kind != CONNECTION) {
    fail(task, "CLOSED");
    return;
  }
  op *r = new_op(task, (int)mode);
  r->n = n > 0 ? (int64_t)n : 0;
  push(&s->reads, r);
#ifdef DS_CANCEL
  /* A `within` that's about to give up might be on this read: it goes first. */
  if (giving_up()) return;
#endif
  serve_reads(s);
}

/* Queues a write, the wait for which starts with the first one queued. That's tried straight away: there's nearly
 * always room, so there's no need to ask first. */
static void queue_write(sock *s, op *w) {
  int only = !s->writes.head;
  if (s->write_within && only) s->write_by = now_ms() + s->write_within;
  push(&s->writes, w);
#ifdef DS_CANCEL
  if (giving_up()) return;
#endif
  if (only && !s->tls && !s->pipe) send_writes(s);
}

void ds_net_write(void *task, double handle, const void *data) {
  pending++;
  sock *s = lookup_handle(handle);
  if (!s || s->kind != CONNECTION || s->fd < 0) {
    fail(task, "CLOSED");
    return;
  }
  op *w = new_op(task, WRITE);
  w->len = block_length(data);
  w->data = copy(data, w->len);
  queue_write(s, w);
}

/* `ds_net_write`, with the file descriptors `fds` ("3,7": numbers, between commas) going with
 * the first of the bytes, on a Unix socket. There must be bytes for them to go with. */
void ds_net_write_fds(void *task, double handle, const void *data, const void *fds) {
  pending++;
  sock *s = lookup_handle(handle);
  if (!s || s->kind != CONNECTION || s->fd < 0) {
    fail(task, "CLOSED");
    return;
  }
  if (!s->is_unix) {
    fail(task, "ENOTUNIX");
    return;
  }
  char *list = copy_block(fds);
  int count = 0, room = 0;
  int *got = NULL;
  for (char *at = list; *at;) {
    char *end;
    long fd = strtol(at, &end, 10);
    if (end == at || fd < 0 || fcntl((int)fd, F_GETFD) < 0) {
      free(list);
      free(got);
      fail(task, "EBADF");
      return;
    }
    if (count == room) {
      room = room ? room * 2 : 4;
      got = must(realloc(got, (size_t)room * sizeof(int)));
    }
    got[count++] = (int)fd;
    at = *end == ',' ? end + 1 : end;
  }
  free(list);
  if (count > MAX_FDS || (count > 0 && block_length(data) == 0)) {
    free(got);
    fail(task, count > MAX_FDS ? "ETOOMANYREFS" : "EINVAL");
    return;
  }
  op *w = new_op(task, WRITE);
  w->len = block_length(data);
  w->data = copy(data, w->len);
  w->fds = got;
  w->nfds = count;
  if (s->write_within && !s->writes.head) s->write_by = now_ms() + s->write_within;
  push(&s->writes, w);
}

/* File descriptors, for `net`'s `Fd`: `what` 0 takes the next one that's arrived on the
 * connection `a` (-1: none); 1 counts them (-1: closed). 2 gives a copy of the connection's
 * own (-1: closed, -2: no file handles left). 3 makes a connection of the socket `a`, giving
 * its handle (-1: not a socket, -2: no room, -3: not a stream). 4 closes `a`: 1, or 0 if it
 * wasn't open. */
double ds_net_fd(double what, double a) {
  setup();
  if (what == 0 || what == 1 || what == 2) {
    sock *s = lookup_handle(a);
    if (!s || s->kind != CONNECTION || s->fd < 0) return -1;
    if (what == 1) return s->nfds;
    if (what == 2) {
      int fd = fcntl(s->fd, F_DUPFD_CLOEXEC, 0);
      return fd < 0 ? -2 : fd;
    }
    if (s->nfds == 0) return -1;
    int fd = s->fds[0];
    memmove(s->fds, s->fds + 1, (size_t)(s->nfds - 1) * sizeof(int));
    s->nfds--;
    return fd;
  }
  int fd = (int)a;
  if (what == 4) return a >= 0 && close(fd) == 0 ? 1 : 0;
  int type;
  socklen_t size = sizeof type;
  if (getsockopt(fd, SOL_SOCKET, SO_TYPE, &type, &size) < 0) return -1;
  if (type != SOCK_STREAM) return -3;
  struct sockaddr_storage at;
  socklen_t at_size = sizeof at;
  memset(&at, 0, sizeof at);
  int is_unix = getsockname(fd, (struct sockaddr *)&at, &at_size) == 0 && at.ss_family == AF_UNIX;
  nonblocking(fd);
  int64_t i = new_slot(CONNECTION, fd);
  if (i < 0) return -2;
  slots[i].is_unix = is_unix;
  slots[i].read_wants = POLLIN;
  slots[i].write_wants = POLLOUT;
  return handle_of(i);
}

void ds_net_close_write(void *task, double handle) {
  pending++;
  sock *s = lookup_handle(handle);
  if (!s || s->kind != CONNECTION || s->fd < 0) {
    fail(task, "CLOSED");
    return;
  }
  push(&s->writes, new_op(task, CLOSE_WRITE));
}

void ds_net_bind(void *task, const void *host, const void *port) {
  setup();
  pending++;
  char *h = copy_block(host), *p = copy_block(port);
  look_up(FOR_BIND, task, h, p, 0);
  free(h);
  free(p);
}

/* `data` to `host` (an address, not a name: the module looks names up) at `port`. */
void ds_net_send_to(void *task, double handle, const void *data, const void *host,
                    const void *port) {
  pending++;
  sock *s = lookup_handle(handle);
  if (!s || s->kind != DATAGRAMS) {
    fail(task, "CLOSED");
    return;
  }
  char *h = copy_block(host), *p = copy_block(port);
  struct addrinfo *found = NULL;
  int err = resolve(h, p, AI_NUMERICHOST, &found);
  free(h);
  free(p);
  if (err != 0) {
    fail(task, lookup_error_name(err));
    return;
  }
  op *w = new_op(task, WRITE);
  memcpy(&w->to, found->ai_addr, found->ai_addrlen);
  w->to_len = found->ai_addrlen;
  freeaddrinfo(found);
  w->len = block_length(data);
  w->data = copy(data, w->len);
  push(&s->writes, w);
}

void ds_net_receive(void *task, double handle) {
  pending++;
  sock *s = lookup_handle(handle);
  if (!s || s->kind != DATAGRAMS) {
    fail(task, "CLOSED");
    return;
  }
  push(&s->reads, new_op(task, 0));
}

double ds_net_close(double handle) {
  sock *s = lookup_handle(handle);
  if (!s) return 0;
  fail_all(&s->reads, "CLOSED");
  fail_all(&s->writes, "CLOSED");
  fail_all(&s->accepts, "CLOSED");
#ifdef DS_THREADS
  if (s->shared) leave_listener(s->shared, 1);
#endif
  close_connection(s);
  return 1;
}

#ifdef DS_THREADS
/* A connection on its way from one thread to another, which nobody uses meanwhile. */
typedef struct parcel {
  struct parcel *next;
  double id;
  loop *from;
  sock sock;
} parcel;
static pthread_mutex_t sending = PTHREAD_MUTEX_INITIALIZER;
static parcel *parcels;
static double parcels_made;

/* Lets go of a connection, for the thread that's given the number this gives: 0 if it's closed, or in
 * the middle of something. */
static double send_connection(double handle) {
  sock *s = lookup_handle(handle);
  if (!s || s->kind != CONNECTION || s->reads.head || s->writes.head || !ds_loop_here()) return 0;
  parcel *p = must(malloc(sizeof *p));
  p->sock = *s;
  p->from = inbox;
  int64_t gen = s->gen;
  memset(s, 0, sizeof *s);
  s->gen = gen + 1;
  pthread_mutex_lock(&sending);
  double id = p->id = ++parcels_made;
  p->next = parcels;
  parcels = p;
  pthread_mutex_unlock(&sending);
  return id;
}

/* The connection that number was given for, now this thread's: its handle, or 0 if it's gone. */
static double receive_connection(double id) {
  setup();
  pthread_mutex_lock(&sending);
  parcel **at = &parcels;
  while (*at && (*at)->id != id) at = &(*at)->next;
  parcel *p = *at;
  if (p) *at = p->next;
  pthread_mutex_unlock(&sending);
  if (!p) return 0;
  int64_t i = new_slot(CONNECTION, p->sock.fd);
  if (i < 0) {
    /* (Which closed it.) */
    p->sock.fd = -1;
    free_slot(&p->sock);
    free(p);
    return 0;
  }
  int64_t gen = slots[i].gen;
  slots[i] = p->sock;
  slots[i].gen = gen;
  free(p);
  return handle_of(i);
}

/* Closes those this thread sent that nobody took. */
static void unsend(void) {
  pthread_mutex_lock(&sending);
  parcel **at = &parcels, *left = NULL;
  while (*at) {
    parcel *p = *at;
    if (p->from != inbox) {
      at = &p->next;
      continue;
    }
    *at = p->next;
    p->next = left;
    left = p;
  }
  pthread_mutex_unlock(&sending);
  while (left) {
    parcel *p = left;
    left = p->next;
    free_slot(&p->sock);
    free(p);
  }
}
#endif

#ifdef DS_WEBSOCKET
/* Makes a connection a WebSocket, of which it's `side`: its new handle, or 0 if it's closed.
 * The old one no longer names it, so closing that does nothing, and the limits it was
 * connected with are over. */
double ds_net_ws_open(double handle, double side) {
  sock *s = lookup_handle(handle);
  if (!s || s->kind != CONNECTION) return 0;
  s->gen++;
  s->ws = (int)side;
  s->read_by = s->write_by = s->write_within = 0;
  return handle_of(s - slots);
}

/* Drops the pongs `s` hasn't begun to send. Only the last ping needs an answer, and one that
 * pings without reading what it's sent could otherwise have us keep any number of them. */
static void drop_pongs(sock *s) {
  op *before = NULL;
  for (op *o = s->writes.head, *next; o; o = next) {
    next = o->next;
    if (o->what != PONG || (!before && (o->off > 0 || s->tls))) {
      before = o;
      continue;
    }
    if (before) before->next = next;
    else s->writes.head = next;
    if (s->writes.tail == o) s->writes.tail = before;
    succeed(o->task, 0);
    free_op(o);
  }
}

/* Sends a frame of `kind`, whole: as one write, so none is left in pieces. */
void ds_net_ws_write(void *task, double handle, double kind, const void *data) {
  pending++;
  sock *s = lookup_handle(handle);
  if (!s || !s->ws || s->ws_closing) {
    fail(task, "CLOSED");
    return;
  }
  if (kind == WS_PONG) drop_pongs(s);
  op *w = new_op(task, kind == WS_PONG ? PONG : WRITE);
  w->data = must(ds_ws_frame((int)kind, data, block_length(data), s->ws == WS_CLIENT, &w->len));
  if (kind == WS_CLOSE) s->ws_closing = 1;
  queue_write(s, w);
}

/* Closes a WebSocket now. What's waiting to be sent goes first, and then a close with `data`
 * unless one has gone, but only as far as the system takes it at once. Gives 1, or 0 if it was
 * closed already. */
double ds_net_ws_end(double handle, const void *data) {
  sock *s = lookup_handle(handle);
  if (!s || !s->ws) return 0;
  if (s->writes.head) send_writes(s);
  if (!s->writes.head && !s->ws_closing && !s->error) {
    int64_t size;
    char *frame = must(ds_ws_frame(WS_CLOSE, data, block_length(data), s->ws == WS_CLIENT, &size));
    const char *code;
    if (s->tls) ds_tls_write(s->tls, frame, size, &code);
    else if (send(s->fd, frame, (size_t)size, MSG_NOSIGNAL) < 0) { /* It's going anyway. */ }
    free(frame);
  }
  return ds_net_close(handle);
}
#endif

/* Whether the other side of connection `s` is this program too. */
static int goes_to_itself(sock *s) {
  struct sockaddr_storage own, peer;
  socklen_t size = sizeof own, peer_size = sizeof peer;
  if (getsockname(s->fd, (struct sockaddr *)&own, &size) < 0) return 0;
  for (int64_t i = 0; i < slot_count; i++) {
    sock *other = &slots[i];
    if (!other->used || other->kind != CONNECTION || other == s) continue;
    peer_size = sizeof peer;
    if (getpeername(other->fd, (struct sockaddr *)&peer, &peer_size) == 0 &&
        port_of(&peer) == port_of(&own))
      return 1;
  }
  return 0;
}

#ifdef DS_THREADS
/* Whether `s` goes to a port this program has listened on, so that its other side may be one of its
 * threads'. (Or another machine's: it's then closed sooner than it need be.) */
static int goes_to_our_port(sock *s) {
  struct sockaddr_storage peer;
  socklen_t size = sizeof peer;
  int port = 0;
  if (!s->is_unix) {
    if (getpeername(s->fd, (struct sockaddr *)&peer, &size) < 0) return 0;
    port = port_of(&peer);
  }
  pthread_mutex_lock(&listening);
  int ours = our_ports[port / 8] >> port % 8 & 1;
  pthread_mutex_unlock(&listening);
  return ours;
}

/* With nothing to wait for but what threads are doing, one of them may only be waiting for this to be done
 * with a connection that's kept, as a server would before the program could end. */
static void let_threads_end(void) {
  if (pending > awaited) return;
  for (int64_t i = 0; i < slot_count; i++)
    if (slots[i].used && slots[i].kind == IDLE && slots[i].to_us) close_connection(&slots[i]);
}
#endif

/* Keeps a connection for `ds_net_take` with the same `place`, if it's fit to be used again:
 * 1, or 0 if it was closed instead. Either way the handle is done with. Not one to this
 * program itself, which would wait, and so run on, until its own other side gave up. */
double ds_net_keep(double handle, const void *place) {
  sock *s = lookup_handle(handle);
  if (!s || s->kind != CONNECTION) return 0;
  int busy = s->reads.head || s->writes.head;
  if (busy || s->eof || s->error || s->framing || s->len > s->start ||
      (s->tls && ds_tls_pending(s->tls)) || goes_to_itself(s)) {
    ds_net_close(handle);
    return 0;
  }
  int count;
  sock *oldest = oldest_idle(&count);
  if (count >= MAX_IDLE) close_connection(oldest);
  s->kind = IDLE;
#ifdef DS_THREADS
  s->to_us = goes_to_our_port(s);
#endif
  s->gen++;
  s->place = copy_block(place);
  s->idle_until = now_ms() + IDLE_MS;
  s->read_by = s->write_by = s->write_within = 0;
  return 1;
}

/* Whether a kept connection is as it was left: open, and with nothing said since. */
static int still_good(sock *s) {
  char byte;
  if (now_ms() >= s->idle_until) return 0;
  return recv(s->fd, &byte, 1, MSG_PEEK) < 0 && (errno == EAGAIN || errno == EWOULDBLOCK);
}

/* The connection kept last for `place`, over TLS if `secure`: its handle, or 0 if there's
 * none. Its reads and writes fail `ms` milliseconds from now, as a new one's would. */
double ds_net_take(const void *place, double secure, double ms) {
  int64_t len = block_length(place);
  for (;;) {
    sock *best = NULL;
    for (int64_t i = 0; i < slot_count; i++) {
      sock *s = &slots[i];
      if (!s->used || s->kind != IDLE || (s->tls != NULL) != (secure != 0)) continue;
      if ((int64_t)strlen(s->place) != len || memcmp(s->place, place, (size_t)len) != 0) continue;
      if (!best || s->idle_until > best->idle_until) best = s;
    }
    if (!best) return 0;
    if (!still_good(best)) {
      close_connection(best);
      continue;
    }
    free(best->place);
    best->place = NULL;
    best->kind = CONNECTION;
    best->answered = 0;
    best->read_by = best->write_by = deadline(wait_of(ms));
    return handle_of(best - slots);
  }
}

/* A pipe whose ends are slots, as a child's are: its read end's handle, which knows its write
 * end's, or 0. */
static double new_pipe(void) {
  setup();
  int ends[2];
  if (pipe(ends) < 0) return 0;
  nonblocking(ends[0]);
  nonblocking(ends[1]);
  int64_t r = new_slot(CONNECTION, ends[0]);
  if (r < 0) {
    close(ends[1]);
    return 0;
  }
  slots[r].pipe = 1;
  int64_t w = new_slot(CONNECTION, ends[1]);
  if (w < 0) {
    close_connection(&slots[r]);
    return 0;
  }
  slots[w].pipe = 1;
  slots[r].other_end = handle_of(w);
  return handle_of(r);
}

/* Limits how long a connection waits. Its reads (`what` 0): those still waiting `ms`
 * milliseconds from now fail with ETIMEDOUT. Its writes (1): they fail once the other side
 * has taken nothing for `ms`. 0 is no limit. And for a listener (2), whether its accepts
 * wait for file handles rather than fail. Gives 1, or 0 if the handle is closed.
 *
 * And two questions: how many milliseconds a connection's reads have left (3), or 0 for no
 * limit; and whether anything has arrived since it was made or taken (4).
 *
 * For `http`, from where reads have got to, reads take only a response's body: `ms` more
 * bytes (5), or chunks (6), with their sizes taken out. They then end where it does.
 *
 * And for `http`'s streamed bodies, a pipe (7, whatever `handle` is): its read end's handle,
 * or 0 if it can't be made; then the write end's (8, given the read end's).
 *
 * And for its servers on threads, a connection given up for another thread (9): a number, for that thread to
 * have it with (10, given the number): its handle there. Either is 0 if it's closed. */
double ds_net_limit(double handle, double what, double ms) {
  if (what == 7) return new_pipe();
#ifdef DS_THREADS
  if (what == 9) return send_connection(handle);
  if (what == 10) return receive_connection(handle);
#endif
  sock *s = lookup_handle(handle);
  if (what == 2) {
    if (!s || s->kind != LISTENER) return 0;
    s->patient = ms != 0;
    return 1;
  }
  if (!s || s->kind != CONNECTION) return 0;
  if (what == 3) {
    int64_t left = s->read_by - now_ms();
    return !s->read_by ? 0 : left < 1 ? 1 : (double)left;
  }
  if (what == 4) return s->answered;
  if (what == 8) return s->other_end;
  if (what == 5 || what == 6) {
    s->framing = what == 5 ? BODY_LENGTH : BODY_CHUNKS;
    s->framed = s->start;
    s->left = what == 5 ? (int64_t)ms : 0;
    s->chunk = CHUNK_SIZE;
    s->body_done = 0;
    serve_reads(s);
    return 1;
  }
  int64_t wait = wait_of(ms), by = deadline(wait);
  if (what != 0) {
    s->write_within = wait;
    s->write_by = by;
  } else {
    s->read_by = by;
  }
  return 1;
}

/* Writes `text` and a newline to stderr, for modules built on `net` to report what went
 * wrong (`http`, a handler's error). Gives 1. */
double ds_net_log(const void *text) {
  fwrite(text, 1, (size_t)block_length(text), stderr);
  fputc('\n', stderr);
  fflush(stderr);
  return 1;
}

/* `"a.b.c.d:port"` or `"[v6]:port"`: the socket's own address (`peer` 0) or the other
 * side's, or "" if the handle is closed or it has none. */
void *ds_net_address(double handle, double peer) {
  sock *s = lookup_handle(handle);
  struct sockaddr_storage at;
  memset(&at, 0, sizeof at);
  socklen_t size = sizeof at;
  char text[ADDRESS_TEXT];
  int got = !s ? -1
            : peer != 0 ? getpeername(s->fd, (struct sockaddr *)&at, &size)
                        : getsockname(s->fd, (struct sockaddr *)&at, &size);
  if (got < 0) return ds_net_block("", 0);
  return ds_net_block(text, show_address(&at, text));
}

int64_t ds_net_pending(void) {
#ifdef DS_SIGNALS
  /* Signals' handlers don't keep the program running: with nothing else, they stop. */
  if (pending == 0 && !ready_head) ds_signals_quiet();
#endif
  return pending;
}

/* Has a listener with no file handles left for a connection try again shortly, and says so
 * on stderr, at most once a minute. The connections waiting stay with the system. */
static void wait_for_handles(sock *s, const char *code) {
  static PER_LOOP int64_t said;
  int64_t now = now_ms();
  s->retry_at = now + 50;
  if (said && now - said < 60000) return;
  said = now;
  fprintf(stderr, "net: no file handles left (%s): new connections wait for others to close\n", code);
  fflush(stderr);
}

/* Accepts a waiting connection for the first waiting accept. */
static void accept_one(sock *s) {
  int fd;
  do fd = accept(s->fd, NULL, NULL);
  while (fd < 0 && freed_a_handle(errno));
  if (fd < 0) {
    if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR || errno == ECONNABORTED) return;
    if (s->patient && (errno == EMFILE || errno == ENFILE || errno == ENOBUFS || errno == ENOMEM)) {
      wait_for_handles(s, errno_name(errno));
      return;
    }
    op *a = pop(&s->accepts);
    fail(a->task, errno_name(errno));
    free_op(a);
    return;
  }
  nonblocking(fd);
  /* `new_slot` may move the table. */
  int64_t self = s - slots;
  int64_t i = new_slot(CONNECTION, fd);
  s = &slots[self];
  if (i < 0 && s->patient) {
    wait_for_handles(s, "EMFILE");
    return;
  }
  op *a = pop(&s->accepts);
  if (i >= 0) slots[i].is_unix = s->is_unix;
  if (i >= 0 && s->tls_server) {
    const char *code;
    sock *c = &slots[i];
    int on = 1;
    setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, &on, sizeof on);
    c->tls = ds_tls_accept(fd, s->tls_server, &code);
    c->read_wants = POLLIN;
    c->write_wants = POLLOUT;
    if (!c->tls) {
      free_slot(c);
      fail(a->task, code);
      free_op(a);
      return;
    }
  }
  if (i < 0) fail(a->task, "EMFILE");
  else succeed(a->task, handle_of(i));
  free_op(a);
}

/* What `poll()` should watch the socket in slot `i` for: 0 for nothing. */
static short interest(int64_t i) {
  sock *s = &slots[i];
  if (!s->used || s->fd < 0) return 0;
  if (s->kind == CONNECTING) return POLLOUT;
  if (s->kind == HANDSHAKE) return s->read_wants;
  if (s->kind == IDLE) return 0;
  if (s->kind == LISTENER) return s->accepts.head && !s->retry_at ? POLLIN : 0;
  if (s->kind == DATAGRAMS) return (s->reads.head ? POLLIN : 0) | (s->writes.head ? POLLOUT : 0);
  short events = 0;
  if (s->reads.head && !s->eof && !s->error) events |= s->tls ? s->read_wants : POLLIN;
  if (s->writes.head) events |= s->tls ? s->write_wants : POLLOUT;
  return events;
}

/* How long `poll()` may wait before a limit passes, in milliseconds: -1 for ever. */
static int until_limit(void) {
  int64_t by = timer_count ? timers[0].at : 0;
  for (int64_t i = 0; i < slot_count; i++) {
    sock *s = &slots[i];
    if (!s->used) continue;
    if (s->reads.head && s->read_by && (!by || s->read_by < by)) by = s->read_by;
    if (s->writes.head && s->write_by && (!by || s->write_by < by)) by = s->write_by;
    if (s->accepts.head && s->retry_at && (!by || s->retry_at < by)) by = s->retry_at;
    if (s->kind == CONNECTING && s->try_by && (!by || s->try_by < by)) by = s->try_by;
    if (s->kind == HANDSHAKE && s->connect_by && (!by || s->connect_by < by)) by = s->connect_by;
    if (s->kind == IDLE && (!by || s->idle_until < by)) by = s->idle_until;
  }
  for (job *j = waiting; j; j = j->next_waiting)
    if (j->task && j->by && (!by || j->by < by)) by = j->by;
  if (!by) return -1;
  int64_t left = by - now_ms();
  return left <= 0 ? 0 : left > 1000000 ? 1000000 : (int)left;
}

/* Fails the reads, writes, connects and lookups whose limit has passed, closes the
 * connections kept long enough, and finishes the timers that are due. */
static void expire(void) {
  int64_t now = 0;
  while (timer_count && now_ms() >= timers[0].at) {
    timer t = timers[0];
#ifdef DS_CANCEL
    /* What came before it goes first, a timer finished here too: with both late, as when the program was
     * busy, the one due first still is. */
    if (t.watch && ready_head) break;
#endif
    remove_timer(0);
#ifdef DS_CANCEL
    if (t.watch) {
      ds_out_of_time(t.watch);
      continue;
    }
#endif
    succeed(t.task, 0);
  }
  for (int64_t i = 0; i < slot_count; i++) {
    sock *s = &slots[i];
    if (s->used && s->kind == CONNECTING && s->try_by && now_ms() >= s->try_by) {
      close(s->fd);
      s->fd = -1;
      connect_next(s, "ETIMEDOUT");
      continue;
    }
    if (s->used && s->kind == IDLE && now_ms() >= s->idle_until) {
      close_connection(s);
      continue;
    }
    if (s->used && s->kind == HANDSHAKE && s->connect_by && now_ms() >= s->connect_by) {
      refuse(i, "ETIMEDOUT");
      continue;
    }
    int reads = s->used && s->reads.head && s->read_by;
    int writes = s->used && s->writes.head && s->write_by;
    if (!reads && !writes) continue;
    if (!now) now = now_ms();
    if (reads && now >= s->read_by) fail_all(&s->reads, "ETIMEDOUT");
    if (writes && now >= s->write_by) fail_all(&s->writes, "ETIMEDOUT");
  }
  for (job *j = waiting; j; j = j->next_waiting) {
    if (!j->task || !j->by || now_ms() < j->by) continue;
    fail(j->task, "ETIMEDOUT");
    j->task = NULL;
  }
}

/* For `cancel.c`, `testing.c`, `process.c`, `files.c`, `signals.c`, `crypto.c`, `channel.c`,
 * `thread.c` and `io.rs`, about tasks of their own: one they will end, and its end. */
void ds_net_hold(void) {
  setup();
  pending++;
}

void ds_net_done(void *task, int ok) { ready(task, ok, 0, NULL, 0, ""); }

/* For `thread.c` and `io.rs`, which end a task themselves, through the program: one they held is
 * over. */
void ds_net_release(void) { pending--; }

#if defined(DS_FILES) || defined(DS_CRYPTO) || defined(DS_HID) || defined(DS_USB)
/* For `files.c`, `crypto.c`, `hid.c` and `usb.c`: the same, with a number, a copy of `len` bytes at `data` (which may be
 * NULL when there are none), and a copy of `text`. */
void ds_net_end_with_data(void *task, int ok, double n, const char *data, int64_t len,
                          const char *text) {
  ready(task, ok, n, data ? copy(data, len) : NULL, data ? len : 0, "");
  if (*text) ready_tail->from = copy(text, (int64_t)strlen(text) + 1);
}

/* The same, but `data` is malloc'd, and ours from here on. */
void ds_net_end_giving(void *task, int ok, double n, char *data, int64_t len, const char *text) {
  ready(task, ok, n, data, data ? len : 0, "");
  if (*text) ready_tail->from = copy(text, (int64_t)strlen(text) + 1);
}

/* The same, with a block of the program's own. */
void ds_net_end_with_block(void *task, void *block) {
  ready(task, 1, 0, NULL, 0, "");
  ready_tail->block = block;
}
#endif

#if defined(DS_PROCESS) || defined(DS_SIGNALS) || defined(DS_CANCEL)
/* For `process.c`, `signals.c` and `cancel.c`: the same, with a number and a copy of `text`. */
void ds_net_end_with(void *task, int ok, double n, const char *text) {
  ready(task, ok, n, NULL, 0, "");
  if (*text) ready_tail->from = copy(text, (int64_t)strlen(text) + 1);
}
#endif

#ifdef DS_PROCESS

/* A slot for `fd`, one end of a child's pipe, or 0 if the table is full (it's then closed). */
double ds_net_pipe(int fd) {
  setup();
  nonblocking(fd);
  int64_t i = new_slot(CONNECTION, fd);
  if (i < 0) return 0;
  slots[i].pipe = 1;
  return handle_of(i);
}
#endif

/* The program's own stdin (`os::stdin`): a slot read as a child's stdout is, the same one each
 * time, so what one read has taken in and not given is there for the next. 0 if there's no room.
 *
 * It's a copy of fd 0, so that closing it leaves fd 0 to the children that inherit it. It isn't
 * made non-blocking, as that would be for whatever else shares it too (the shell, after this
 * program has ended): it's read only once `wait_on` says there's something, which a read of a
 * pipe, a terminal or a file then never waits for. A program started without a stdin reads it
 * as empty. */
double ds_net_stdin(void) {
  static double handle;
  setup();
  if (lookup_handle(handle)) return handle;
  int fd = fcntl(0, F_DUPFD_CLOEXEC, 3);
  if (fd < 0) fd = open("/dev/null", O_RDONLY | O_CLOEXEC);
  if (fd < 0) return 0;
  int64_t i = new_slot(CONNECTION, fd);
  if (i < 0) return 0;
  slots[i].pipe = 1;
  handle = handle_of(i);
  return handle;
}

#ifdef DS_CANCEL
/* For `cancel.c`: telling a `within` when its time is up, or not to. Where its timer is in
 * the heap is kept in the first word of `watch`. */

void ds_net_time(void *watch, double ms) {
  set_timer(NULL, watch, ms > 0 ? now_ms() + wait_of(ms) + 1 : now_ms());
}

void ds_net_untime(void *watch) {
  int64_t i = *(int64_t *)watch;
  if (i < timer_count && timers[i].watch == watch) remove_timer(i);
}

/* Takes `task`'s op out of `q`: it, or NULL if it has none there. */
static op *take_op(queue *q, void *task) {
  op *before = NULL;
  for (op *o = q->head; o; before = o, o = o->next) {
    if (o->task != task) continue;
    if (before) before->next = o->next;
    else q->head = o->next;
    if (q->tail == o) q->tail = before;
    return o;
  }
  return NULL;
}

/* Ends what `task` is for, if it's still going, without doing it. It fails, which nobody
 * sees. */
static int drop_in_slot(int64_t i, void *task) {
  sock *s = &slots[i];
  if (!s->used) return 0;
  if (s->task == task) {
    /* Still connecting. */
    free_slot(s);
    return 1;
  }
  op *o = take_op(&s->reads, task);
  if (!o) o = take_op(&s->accepts, task);
  if (o) {
    free_op(o);
    return 1;
  }
  int first = s->writes.head && s->writes.head->task == task;
  o = take_op(&s->writes, task);
  if (!o) return 0;
  /* With part of it sent, or perhaps in TLS's hands, nothing can follow it. */
  int partly = first && (o->off > 0 || s->tls);
  free_op(o);
  if (partly) {
    fail_all(&s->reads, "CLOSED");
    fail_all(&s->writes, "CLOSED");
    free_slot(s);
  }
  return 1;
}

void ds_net_drop(void *task) {
  for (int64_t i = 0; i < timer_count; i++) {
    if (timers[i].task != task) continue;
    remove_timer(i);
    fail(task, "");
    return;
  }
  for (job *j = waiting; j; j = j->next_waiting) {
    if (j->task != task) continue;
    j->task = NULL;
    fail(task, "");
    return;
  }
  for (int64_t i = 0; i < slot_count; i++) {
    if (!drop_in_slot(i, task)) continue;
    fail(task, "");
    return;
  }
#ifdef DS_PROCESS
  ds_process_drop(task);
#endif
#ifdef DS_FILES
  ds_files_drop(task);
#endif
#ifdef DS_CRYPTO
  ds_crypto_drop(task);
#endif
#ifdef DS_HID
  ds_hid_drop(task);
#endif
#ifdef DS_USB
  ds_usb_drop(task);
#endif
#ifdef DS_CHANNELS
  if (ds_chan_drop(task)) fail(task, "");
#endif
}
#endif

/* The results that are being handed over, each in a turn of its own (`ds_net_wait`). */
static PER_LOOP done *giving;

/* Hands over the first of them. */
static int give_one(void) {
  done *d = giving;
  if (!d) return 0;
  /* (Taken off first: a task's finishing may run code that calls the leaves.) */
  giving = d->next;
  void *data = d->block ? d->block : ds_net_block(d->data ? d->data : "", d->len);
  if (d->block) ds_net_mapped(d->block);
  const char *said = d->from ? d->from : d->code;
  void *text = ds_net_block(said, (int64_t)strlen(said));
  pending--;
  settled--;
  ds_net_finish(d->task, d->ok, d->n, data, text);
  free(d->data);
  free(d->from);
  free(d);
  return 1;
}

/* Hands over the first result there is. The others that are there by now come next, before anything else is looked for, but
 * what goes on with this one runs first: of two timers that are due, all that the first one's code starts at once comes
 * before the second's, as in JavaScript. */
static int deliver(void) {
  giving = ready_head;
  ready_head = ready_tail = NULL;
  return give_one();
}

#ifdef DS_THREADS
/* `thread.c`'s: a thread's function has returned, and nothing it started is still going. What it
 * opened and didn't close is closed, as the program's is when that ends. */
void ds_loop_over(void) {
  for (int64_t i = 0; i < slot_count; i++)
    if (slots[i].used) close_connection(&slots[i]);
  unsend();
}
#endif

#ifdef __APPLE__
/* `poll()`, but for devices too. macOS's refuses those that stdin can be (`/dev/null`,
 * `/dev/tty`) with `POLLNVAL`, at once and each time, whether or not there's something to read.
 * Its `select()` takes them, so it does the wait instead when there's one. */
static int wait_on(struct pollfd *fds, nfds_t n, int ms) {
  int got = poll(fds, n, ms);
  int refused = 0, top = 0;
  for (nfds_t i = 0; got > 0 && i < n; i++) {
    if (fds[i].revents & POLLNVAL) refused = 1;
    if (fds[i].fd > top) top = fds[i].fd;
  }
  if (!refused) return got;
  size_t words = (size_t)top / NFDBITS + 1;
  fd_mask *sets = must(calloc(2 * words, sizeof *sets));
  fd_set *in = (fd_set *)sets, *out = (fd_set *)(sets + words);
  for (nfds_t i = 0; i < n; i++) {
    if (fds[i].events & POLLIN) FD_SET(fds[i].fd, in);
    if (fds[i].events & POLLOUT) FD_SET(fds[i].fd, out);
  }
  struct timeval limit = {.tv_sec = ms / 1000, .tv_usec = ms % 1000 * 1000};
  got = select(top + 1, in, out, NULL, ms < 0 ? NULL : &limit);
  for (nfds_t i = 0; got > 0 && i < n; i++)
    fds[i].revents = (short)((FD_ISSET(fds[i].fd, in) ? POLLIN : 0) |
                             (FD_ISSET(fds[i].fd, out) ? POLLOUT : 0));
  free(sets);
  return got;
}
#else
#define wait_on poll
#endif

/* Waits until something happens that a task may be waiting for, and hands over what it gave:
 * whether any task may have gone on. */
int ds_net_wait(void) {
  setup();
  if (give_one()) return 1;
#ifdef DS_CANCEL
  /* A `within` whose time is up, but that a result may have been on its way to. Results go
   * first, for as many waits as it may take to reach it through others inside it; but not
   * for ever, as a program can keep making them. Then it gives up, before anything else is
   * taken from a connection, and the reads left waiting for that get what's there. */
  static PER_LOOP int put_off;
  if (giving_up()) {
    if (ready_head && put_off++ < 100) return deliver();
    done *late = ready_head, *last = ready_tail;
    ready_head = ready_tail = NULL;
    expire();
    if (late) {
      last->next = ready_head;
      if (!ready_head) ready_tail = last;
      ready_head = late;
    }
    for (int64_t i = 0; i < slot_count; i++)
      if (slots[i].used && slots[i].kind == CONNECTION && slots[i].reads.head) serve_reads(&slots[i]);
  }
  put_off = 0;
#endif
  /* With results to give already, as from a channel, the sockets needn't be asked about first: a
   * request can take many such steps. But they are every so often, as a program can keep making
   * them, and when a limit has passed, so that what's due comes in its order. */
  static PER_LOOP int unasked;
  if (ready_head && unasked < 16 && until_limit() != 0) {
    unasked++;
    return deliver();
  }
  unasked = 0;
  /* Listeners that have waited long enough for file handles are watched again. */
  for (int64_t i = 0; i < slot_count; i++)
    if (slots[i].retry_at && now_ms() >= slots[i].retry_at) slots[i].retry_at = 0;
  int64_t watched = 0;
  for (int64_t i = 0; i < slot_count; i++)
    if (interest(i)) watched++;
  int ended = -1, signalled = -1, opened = 0;
#ifdef DS_PROCESS
  if (ON_MAIN) ended = ds_process_fd();
#endif
#ifdef DS_SIGNALS
  if (ON_MAIN) signalled = ds_signals_fd();
#endif
  /* The main thread's loop needs its inbox only while a letter is sure to come: with none, a task that
   * waits for a channel waits for ever. Another's can always be sent one, by the main thread. */
  int lettered = inbox && (awaited > 0 || !ON_MAIN);
  int extra = lettered + (ended >= 0) + (signalled >= 0);
  struct pollfd *fds = must(malloc((size_t)(watched + extra + 1) * sizeof *fds));
  int64_t *which = must(malloc((size_t)(watched + 1) * sizeof *which));
  nfds_t n = 0;
  if (lettered) fds[n++] = (struct pollfd){.fd = inbox->pipe[0], .events = POLLIN};
  if (ended >= 0) fds[n++] = (struct pollfd){.fd = ended, .events = POLLIN};
  if (signalled >= 0) fds[n++] = (struct pollfd){.fd = signalled, .events = POLLIN};
  nfds_t first_socket = n;
  for (int64_t i = 0; i < slot_count; i++) {
    short events = interest(i);
    if (!events) continue;
    which[n - first_socket] = i;
    fds[n++] = (struct pollfd){.fd = slots[i].fd, .events = events};
  }
  if (n == 0 && !ready_head && until_limit() < 0) {
    fputs("duckstruct: the net runtime was asked to wait with nothing to wait for\n", stderr);
    abort();
  }
#ifdef DS_THREADS
  if (!ready_head) let_threads_end();
#endif
  int came = lettered && letters_came();
  int limit = ready_head || came ? 0 : until_limit();
#ifdef DS_THREADS
  /* A thread that goes on for good, as a server's does, may free much of what others make. */
  static PER_LOOP int64_t gave;
  int64_t now = now_ms();
  if (now - gave >= 1000) {
    gave = now;
    ds_pool_give();
  }
  int waits = limit != 0 && !ON_MAIN;
  if (waits) ds_thread_waits(1);
#endif
  int got = wait_on(fds, n, limit);
#ifdef DS_THREADS
  if (waits) ds_thread_waits(0);
#endif
  if (lettered) opened = open_letters(got > 0 && fds[0].revents);
  if (got > 0) {
    nfds_t k = lettered;
    int children_ended = ended >= 0 && fds[k++].revents;
    int signals_came = signalled >= 0 && fds[k++].revents;
#ifdef DS_PROCESS
    if (children_ended) ds_process_ended();
#endif
#ifdef DS_SIGNALS
    if (signals_came) ds_signals_arrived();
#endif
    (void)children_ended;
    (void)signals_came;
    for (nfds_t at = first_socket; at < n; at++) {
      short revents = fds[at].revents;
      if (!revents) continue;
      int64_t i = which[at - first_socket];
      sock *s = &slots[i];
      if (!s->used || s->fd != fds[at].fd) continue;
      if (s->kind == CONNECTING) {
        connected(i);
      } else if (s->kind == HANDSHAKE) {
        handshake(i);
      } else if (s->kind == LISTENER) {
        accept_one(s);
      } else if (s->kind == DATAGRAMS) {
        if (s->writes.head && (revents & (POLLOUT | POLLERR))) send_datagrams(s);
        if (s->reads.head && (revents & (POLLIN | POLLERR))) receive_datagram(s);
      } else if (s->tls) {
        /* Either can be what the other waited for. One that can't go on yet says so. */
        if (s->writes.head) send_writes(s);
        if (s->reads.head) {
          receive(s);
          serve_reads(s);
        }
      } else {
        if (s->writes.head && (revents & (POLLOUT | POLLERR | POLLHUP))) send_writes(s);
        if (s->reads.head && (revents & (POLLIN | POLLERR | POLLHUP))) {
          receive(s);
          serve_reads(s);
        }
      }
    }
  }
  expire();
  free(fds);
  free(which);
  return deliver() | opened;
}
