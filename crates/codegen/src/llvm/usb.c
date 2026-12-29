/* The `usb` module's devices: listing them, and transfers to and from one (see docs/design/usb.md).
 * Linked, with `net.c`, into a program that uses it, and compiled with it with `DS_USB`. `devices.c` goes before it.
 *
 * - What only the system can do is at the end, for each: `system_list`, `system_open` and what's after them. On Linux a
 *   device is a file, `/dev/bus/usb/001/002` say, and on macOS it's IOKit's.
 * - A transfer is started by the loop and goes on by itself. Each open device has a thread of its own, which hears that
 *   one is over and posts it to the loop (`ds_loop_post`): a `transfer` is a letter. The system never waits for the program.
 * - What may take the system a while (listing, opening, claiming) is a job for `net.c`'s helper thread, as `hid.c`'s are.
 * - A `device` is the loop's alone, and a `system_device` is the loop's, the jobs' and the thread's. The thread ends it, once
 *   it's told to stop and nothing goes on.
 * - What's read from an endpoint goes through its `pipe`: tasks that wait are given what has come, in order. There's a
 *   transfer for each that waits. So when one gives up, what its transfer had already is for the next.
 * - A hidden device has no system: what a test says it sent goes into its pipes, and what it was sent is kept. */

#include <time.h>

/* What to do: `__usb`'s first argument in the module's code, and `__usb_now`'s. */
enum { LIST = 0, OPEN = 1, CLAIM = 2, RELEASE = 3, ALTERNATE = 4, CLEAR = 5, READ = 6, WRITE = 7, CONTROL = 8, SENT = 9 };
enum { CLOSE = 0, HIDDEN = 1, ARRIVE = 2, UNPLUG = 3, ANSWER = 4 };

/* A control transfer's first bytes, and the most a device's descriptors can be here. */
#define SETUP 8
#define MOST 65536

static const char STALLED[] = "STALLED", UNCLAIMED[] = "UNCLAIMED", UNREACHED[] = "the device couldn't be reached";
/* It was stopped, by us or by the system: not something the program sees. */
static const char ABORTED[] = "ABORTED";

/* What came, or why it couldn't. */
typedef struct chunk {
  struct chunk *next;
  const char *code; /* or NULL */
  int64_t at, len;  /* what's left of it */
  char data[];
} chunk;
typedef struct { chunk *first, *last; } chunks;

typedef struct reader { struct reader *next; void *task; int64_t room; } reader;

typedef struct system_device system_device;
typedef struct device device;

/* An endpoint that's read from. */
typedef struct pipe_end {
  struct pipe_end *next;
  int endpoint, interface;
  reader *readers;
  chunks came;
  int64_t flying; /* the transfers for `readers`, without those that are given up on */
} pipe_end;

typedef struct transfer {
  letter news; /* to the loop: it's over */
  struct transfer *next, *previous; /* in its device's */
  device *of;
  void *task;     /* that waits for it, for one that isn't a read */
  pipe_end *pipe; /* for a read's */
  int given_up;
  int unwanted;   /* so is what it brings */
  int control, endpoint, interface;
  char *data; /* with the `SETUP` first for a control transfer, which `len` counts */
  int64_t len;
  /* Once it's over. */
  const char *code; /* NULL when it worked */
  int64_t moved;    /* how many bytes, without a `SETUP` */
  /* The system's own. */
  system_device *system;
  void *own;
} transfer;

struct device {
  device *next;
  int64_t number; /* what the program knows it by, or 0 once it's closed */
  int users;
  int hidden, gone;
  char claimed[256];
  pipe_end *pipes;
  transfer *transfers;
  chunks sent;          /* to a hidden one */
  chunk *answers[256];  /* and what it answers to each request */
  system_device *system;
};

static PER_LOOP device *devices;
static PER_LOOP int64_t last_number;

/* How many devices are closed but not yet let go of: opening one waits for them, as it can be the same. */
static pthread_mutex_t closing_mutex = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t closed_one = PTHREAD_COND_INITIALIZER;
static int closing;

/* ---- What the system does, for each below ---- */

/* The devices there are, as the module's code reads them: a text to free. */
static char *system_list(int64_t *len);
/* Opens the device at `path`, or says why not. Its descriptors go to `about`, `len` long: at most `MOST`. */
static system_device *system_open(const char *path, char *about, int64_t *len, const char **code);
/* On the device's thread: calls `ds_loop_post` for each transfer that's over, until it's to stop and nothing goes on. */
static void system_listen(system_device *s);
static void system_close(system_device *s);
/* Makes the thread look whether it's to stop. */
static void system_wake(system_device *s);
/* Each gives why it couldn't, or NULL. */
static const char *system_claim(system_device *s, int interface, int force);
static const char *system_release(system_device *s, int interface);
static const char *system_alternate(system_device *s, int interface, int alternate);
static const char *system_clear(system_device *s, int endpoint, int interface);
static const char *system_submit(system_device *s, transfer *t);
/* Has it be over soon, whether or not it's done. */
static void system_cancel(system_device *s, transfer *t);

/* What each system's `system_device` starts with. */
typedef struct {
  pthread_mutex_t mutex;
  int busy; /* the transfers and jobs that go on */
  int stopping;
} usage;
static usage *usage_of(system_device *s);

static void start_using(system_device *s) {
  usage *u = usage_of(s);
  pthread_mutex_lock(&u->mutex);
  u->busy++;
  pthread_mutex_unlock(&u->mutex);
}

/* (The thread can end `s` as soon as the last is done, but not before it's been woken: that's under the mutex.) */
static void stop_using(system_device *s) {
  usage *u = usage_of(s);
  pthread_mutex_lock(&u->mutex);
  if (--u->busy == 0 && u->stopping) system_wake(s);
  pthread_mutex_unlock(&u->mutex);
}

static void stop(system_device *s) {
  usage *u = usage_of(s);
  pthread_mutex_lock(&u->mutex);
  u->stopping = 1;
  system_wake(s);
  pthread_mutex_unlock(&u->mutex);
}

/* Whether the thread is to end; and whether something goes on. */
static int is_over(system_device *s, int *busy) {
  usage *u = usage_of(s);
  pthread_mutex_lock(&u->mutex);
  *busy = u->busy > 0;
  int over = u->stopping && !*busy;
  pthread_mutex_unlock(&u->mutex);
  return over;
}

static void *listen_to(void *of) {
  system_listen(of);
  pthread_mutex_destroy(&usage_of(of)->mutex);
  system_close(of);
  pthread_mutex_lock(&closing_mutex);
  closing--;
  pthread_cond_broadcast(&closed_one);
  pthread_mutex_unlock(&closing_mutex);
  return NULL;
}

/* ---- What has come ---- */

static chunk *new_chunk(const char *code, const char *data, int64_t len) {
  chunk *c = must(malloc(sizeof *c + (size_t)len + 1));
  *c = (chunk){NULL, code, 0, len};
  if (len) memcpy(c->data, data, (size_t)len);
  return c;
}

static void add(chunks *to, chunk *c) {
  if (to->last) to->last->next = c;
  else to->first = c;
  to->last = c;
}

static chunk *take(chunks *from) {
  chunk *c = from->first;
  if (!c) return NULL;
  from->first = c->next;
  if (!c->next) from->last = NULL;
  return c;
}

static void free_all(chunks *of) {
  for (chunk *c; (c = take(of));) free(c);
}

static void fail(void *task, const char *code) { ds_net_end_with_data(task, 0, 0, NULL, 0, code); }

/* ---- A device ---- */

static device *new_device(void) {
  device *d = must(calloc(1, sizeof *d));
  d->users = 1;
  return d;
}

static void done_with(device *d) {
  if (--d->users) return;
  for (pipe_end *p; (p = d->pipes);) {
    d->pipes = p->next;
    free_all(&p->came);
    free(p);
  }
  free_all(&d->sent);
  for (int i = 0; i < 256; i++) free(d->answers[i]);
  free(d);
}

static device *find(double number) {
  device *d = devices;
  while (d && d->number != (int64_t)number) d = d->next;
  return d;
}

static double keep(device *d) {
  d->number = ++last_number;
  d->next = devices;
  devices = d;
  return (double)d->number;
}

static pipe_end *pipe_of(device *d, int endpoint, int interface) {
  pipe_end *p = d->pipes;
  while (p && p->endpoint != endpoint) p = p->next;
  if (!p) {
    p = must(calloc(1, sizeof *p));
    p->endpoint = endpoint;
    p->next = d->pipes;
    d->pipes = p;
  }
  p->interface = interface;
  return p;
}

/* ---- Transfers ---- */

static void ended(letter *l);

static void begin(transfer *t, device *d) {
  t->of = d;
  t->system = d->system;
  t->next = d->transfers;
  if (t->next) t->next->previous = t;
  d->transfers = t;
  d->users++;
  start_using(d->system);
  ds_loop_expect(&t->news, ended);
  const char *code = system_submit(d->system, t);
  if (!code) return;
  t->code = code;
  stop_using(d->system);
  ds_loop_post(&t->news);
}

/* From the device's thread: it's over. It's the loop's from then on. */
static void over(transfer *t, const char *code, int64_t moved) {
  system_device *s = t->system;
  t->code = code;
  t->moved = moved;
  ds_loop_post(&t->news);
  stop_using(s);
}

static void give_up(transfer *t) {
  if (t->given_up) return;
  t->given_up = 1;
  if (t->pipe) t->pipe->flying--;
  system_cancel(t->system, t);
}

/* Gives up on the transfer for the reader that's `n`th in line, or was. Those of a pipe are in its readers' order, newest first. */
static void give_up_for(device *d, pipe_end *p, int64_t n) {
  int64_t after = p->flying - 1 - n;
  for (transfer *t = d->transfers; t && after >= 0; t = t->next) {
    if (t->pipe != p || t->given_up || after--) continue;
    give_up(t);
    return;
  }
}

/* Gives those who wait what there is, and has as many transfers as there are who still wait. */
static void serve(device *d, pipe_end *p) {
  while (p->readers && p->came.first) {
    reader *r = p->readers;
    p->readers = r->next;
    chunk *c = p->came.first;
    int64_t n = c->len - c->at < r->room ? c->len - c->at : r->room;
    if (d->hidden) ds_net_hold();
    if (c->code) fail(r->task, c->code);
    else ds_net_end_with_data(r->task, 1, 0, c->data + c->at, n, "");
    c->at += n;
    if (c->at == c->len) free(take(&p->came));
    free(r);
  }
  if (d->hidden || !d->number) return;
  int64_t waiting = 0;
  for (reader *r = p->readers; r; r = r->next) {
    if (++waiting <= p->flying) continue;
    transfer *t = must(calloc(1, sizeof *t));
    t->pipe = p;
    t->endpoint = p->endpoint;
    t->interface = p->interface;
    t->len = r->room;
    t->data = must(malloc((size_t)r->room));
    p->flying++;
    begin(t, d);
  }
  /* (Someone was given what a transfer before theirs had left.) */
  while (p->flying > waiting) give_up_for(d, p, 0);
}

static void ended(letter *l) {
  transfer *t = (transfer *)l;
  device *d = t->of;
  if (t->previous) t->previous->next = t->next;
  else d->transfers = t->next;
  if (t->next) t->next->previous = t->previous;
  pipe_end *p = t->pipe;
  if (p) {
    if (!t->given_up) p->flying--;
    if (d->number && !t->unwanted) {
      /* What it had when it failed, or was given up on, is as good as any. */
      if (t->moved || (!t->code && !t->given_up)) add(&p->came, new_chunk(NULL, t->data, t->moved));
      if (t->code && t->code != ABORTED && !t->given_up) add(&p->came, new_chunk(t->code, NULL, 0));
      serve(d, p);
    }
  } else if (t->task) {
    if (t->code) fail(t->task, t->code == ABORTED ? "the system stopped it" : t->code);
    else ds_net_end_with_data(t->task, 1, (double)t->moved, t->control ? t->data + SETUP : NULL, t->control ? t->moved : 0, "");
  }
  free(t->data);
  free(t->own);
  free(t);
  done_with(d);
}

/* ---- Jobs ---- */

typedef struct job {
  letter letter;
  struct job *next, *previous; /* in `jobs` */
  void *task; /* NULL once it's been given up on */
  int what, a, b;
  device *of;
  system_device *system; /* the one it's for, or that an `OPEN` made */
  char *path;
  /* What it gave. */
  const char *code; /* NULL when it worked */
  char *out;
  int64_t out_len;
} job;

static PER_LOOP job *jobs;

/* Lets those that are closed be done with, for a while. */
static void let_close(void) {
  struct timespec until;
  clock_gettime(CLOCK_REALTIME, &until);
  until.tv_sec += 2;
  pthread_mutex_lock(&closing_mutex);
  while (closing > 0 && pthread_cond_timedwait(&closed_one, &closing_mutex, &until) == 0) {
  }
  pthread_mutex_unlock(&closing_mutex);
}

static void open_device(job *j) {
  let_close();
  j->out = must(malloc(MOST));
  system_device *s = system_open(j->path, j->out, &j->out_len, &j->code);
  if (!s) return;
  pthread_mutex_init(&usage_of(s)->mutex, NULL);
  pthread_t thread;
  if (pthread_create(&thread, NULL, listen_to, s) != 0) {
    system_close(s);
    j->code = "a thread for it couldn't be started";
    return;
  }
  pthread_detach(thread);
  j->system = s;
}

static void run(letter *l) {
  job *j = (job *)l;
  switch (j->what) {
  case LIST: j->out = system_list(&j->out_len); return;
  case OPEN: open_device(j); return;
  case CLAIM: j->code = system_claim(j->system, j->a, j->b); break;
  case RELEASE: j->code = system_release(j->system, j->a); break;
  case ALTERNATE: j->code = system_alternate(j->system, j->a, j->b); break;
  default: j->code = system_clear(j->system, j->a, j->b);
  }
  stop_using(j->system);
}

static void count_closing(void) {
  pthread_mutex_lock(&closing_mutex);
  closing++;
  pthread_mutex_unlock(&closing_mutex);
}

static void finish(letter *l) {
  job *j = (job *)l;
  if (j->previous) j->previous->next = j->next;
  else jobs = j->next;
  if (j->next) j->next->previous = j->previous;
  double n = 0;
  if (j->what == OPEN && j->system) {
    if (j->task) {
      device *d = new_device();
      d->system = j->system;
      n = keep(d);
    } else {
      /* Nobody wants it any more. */
      count_closing();
      stop(j->system);
    }
  }
  if (j->of) {
    if (j->what == CLAIM && !j->code) j->of->claimed[j->a] = 1;
    done_with(j->of);
  }
  if (j->task) {
    int ok = j->code == NULL;
    ds_net_end_with_data(j->task, ok, n, ok ? j->out : NULL, ok ? j->out_len : 0, ok ? "" : j->code);
  }
  free(j->path);
  free(j->out);
  free(j);
}

static void start(void *task, int what, device *of, int a, int b, const char *path) {
  job *j = must(calloc(1, sizeof *j));
  j->task = task;
  j->what = what;
  j->a = a;
  j->b = b;
  j->of = of;
  if (path) {
    int64_t len = block_length(path);
    j->path = must(malloc((size_t)len + 1));
    memcpy(j->path, path, (size_t)len);
    j->path[len] = 0;
  }
  if (of) {
    of->users++;
    j->system = of->system;
    start_using(of->system);
  }
  j->next = jobs;
  if (jobs) jobs->previous = j;
  jobs = j;
  ds_loop_help(DEVICES, j, run, finish);
}

/* ---- The module's calls ---- */

/* Ends what waits to read from `d`'s `interface`, or from all with -1. What has come but wasn't read is gone. */
static void end_readers(device *d, int interface, const char *code) {
  for (pipe_end *p = d->pipes; p; p = p->next) {
    if (interface >= 0 && p->interface != interface) continue;
    free_all(&p->came);
    for (reader *r; (r = p->readers);) {
      p->readers = r->next;
      if (d->hidden) ds_net_hold();
      fail(r->task, code);
      free(r);
    }
    for (transfer *t = d->transfers; t; t = t->next) {
      if (t->pipe != p) continue;
      t->unwanted = 1;
      give_up(t);
    }
  }
}

static void keep_sent(device *d, int endpoint, const char *setup, const char *data, int64_t len) {
  chunk *c = must(malloc(sizeof *c + (size_t)len + 1 + SETUP));
  *c = (chunk){NULL, NULL, 0, len + 1 + SETUP};
  c->data[0] = (char)endpoint;
  if (setup) memcpy(c->data + 1, setup, SETUP);
  else memset(c->data + 1, 0, SETUP);
  memcpy(c->data + 1 + SETUP, data, (size_t)len);
  add(&d->sent, c);
}

/* What a hidden device does, but for reads. */
static void pretend(void *task, device *d, int what, int a, const char *data) {
  if (d->gone) {
    fail(task, GONE);
    return;
  }
  int64_t len = block_length(data);
  double n = 0;
  if (what == CLAIM) {
    d->claimed[a] = 1;
  } else if (what == WRITE) {
    keep_sent(d, a, NULL, data, len);
    n = (double)len;
  } else if (what == CONTROL && data[0] & 0x80) {
    chunk *c = d->answers[(uint8_t)data[1]];
    int64_t room = (uint8_t)data[6] | (uint8_t)data[7] << 8;
    if (c) ds_net_end_with_data(task, 1, 0, c->data, c->len < room ? c->len : room, "");
    else fail(task, STALLED);
    return;
  } else if (what == CONTROL) {
    keep_sent(d, 0, data, data + SETUP, len - SETUP);
    n = (double)(len - SETUP);
  }
  ds_net_end_with_data(task, 1, n, NULL, 0, "");
}

static void send(void *task, device *d, int control, int a, int b, const char *data) {
  transfer *t = must(calloc(1, sizeof *t));
  t->task = task;
  t->control = control;
  t->endpoint = a;
  t->interface = b;
  int64_t given = block_length(data);
  t->len = given;
  /* (What's asked for goes after what asks for it.) */
  if (control && data[0] & 0x80) t->len = SETUP + ((uint8_t)data[6] | (uint8_t)data[7] << 8);
  t->data = must(calloc(1, (size_t)t->len + 1));
  memcpy(t->data, data, (size_t)given);
  begin(t, d);
}

/* `__usb(what, device, a, b, n, data)`. `data` is a path for `OPEN`, and starts with the `SETUP` for `CONTROL`. For what's about
 * an endpoint, `a` is that and `b` its interface; for the rest `a` is an interface. */
void ds_net_usb(void *task, double what, double number, double a_, double b_, double n, const char *data) {
  int w = (int)what, a = (int)a_, b = (int)b_;
  if (w == LIST || w == OPEN) {
    ds_net_hold();
    start(task, w, NULL, 0, 0, w == OPEN ? data : NULL);
    return;
  }
  device *d = find(number);
  if (w == READ && d && d->claimed[b]) {
    pipe_end *p = pipe_of(d, a, b);
    if (d->gone && !p->came.first) {
      ds_net_hold();
      fail(task, GONE);
      return;
    }
    reader *last = must(malloc(sizeof *last));
    *last = (reader){NULL, task, (int64_t)n};
    reader **at = &p->readers;
    while (*at) at = &(*at)->next;
    *at = last;
    /* One that waits for a hidden device waits for the program itself, as for a channel. */
    if (!d->hidden) ds_net_hold();
    serve(d, p);
    return;
  }
  ds_net_hold();
  if (!d) {
    fail(task, CLOSED);
  } else if (w == SENT) {
    chunk *c = take(&d->sent);
    ds_net_end_with_data(task, 1, c != NULL, c ? c->data : NULL, c ? c->len : 0, "");
    free(c);
  } else if (((w == READ || w == WRITE || w == CLEAR) && !d->claimed[b]) || ((w == RELEASE || w == ALTERNATE) && !d->claimed[a])) {
    fail(task, UNCLAIMED);
  } else {
    if (w == RELEASE) {
      d->claimed[a] = 0;
      end_readers(d, a, UNCLAIMED);
    }
    if (d->hidden) pretend(task, d, w, a, data);
    else if (w == WRITE || w == CONTROL) send(task, d, w == CONTROL, a, b, data);
    else start(task, w, d, a, b, NULL);
  }
}

static double close_device(device *d) {
  device **at = &devices;
  while (*at != d) at = &(*at)->next;
  *at = d->next;
  d->number = 0;
  end_readers(d, -1, CLOSED);
  for (transfer *t = d->transfers; t; t = t->next) {
    if (t->task) fail(t->task, CLOSED);
    t->task = NULL;
    give_up(t);
  }
  if (d->system) {
    count_closing();
    stop(d->system);
  }
  done_with(d);
  return 1;
}

/* `__usb_now(what, device, a, data)`: a hidden device's number, or whether it's done. */
double ds_net_usb_now(double what, double number, double a, const char *data) {
  if ((int)what == HIDDEN) {
    device *d = new_device();
    d->hidden = 1;
    return keep(d);
  }
  device *d = find(number);
  if (!d) return 0;
  if ((int)what == CLOSE) return close_device(d);
  if (!d->hidden || d->gone) return 0;
  int64_t len = block_length(data);
  if ((int)what == ANSWER) {
    free(d->answers[(uint8_t)a]);
    d->answers[(uint8_t)a] = new_chunk(NULL, data, len);
  } else if ((int)what == ARRIVE) {
    pipe_end *p = pipe_of(d, (int)a, 0);
    add(&p->came, new_chunk(NULL, data, len));
    serve(d, p);
  } else {
    d->gone = 1;
    for (pipe_end *p = d->pipes; p; p = p->next)
      while (p->readers) {
        add(&p->came, new_chunk(GONE, NULL, 0));
        serve(d, p);
      }
  }
  return 1;
}

/* Gives up on `task`, if a device or a job has it. It fails, which nobody sees. */
void ds_usb_drop(void *task) {
  for (device *d = devices; d; d = d->next) {
    for (pipe_end *p = d->pipes; p; p = p->next) {
      reader **at = &p->readers;
      int64_t before = 0;
      while (*at && (*at)->task != task) at = &(*at)->next, before++;
      if (!*at) continue;
      reader *r = *at;
      *at = r->next;
      free(r);
      if (d->hidden) ds_net_hold();
      fail(task, "");
      if (before < p->flying) give_up_for(d, p, before);
      serve(d, p);
      return;
    }
    for (transfer *t = d->transfers; t; t = t->next) {
      if (t->task != task) continue;
      t->task = NULL;
      fail(task, "");
      give_up(t);
      return;
    }
  }
  job *j = jobs;
  while (j && j->task != task) j = j->next;
  if (!j) return;
  j->task = NULL;
  fail(task, "");
}

#ifdef __APPLE__

#include <CoreFoundation/CoreFoundation.h>
#include <IOKit/IOCFPlugIn.h>
#include <IOKit/IOKitLib.h>
#include <IOKit/usb/IOUSBLib.h>

/* A device's path is `ioreg:` and its number in the system's registry, which is its own for as long as it's there. */
#define PREFIX "ioreg:"

typedef IOUSBDeviceInterface650 **usb_device;
typedef IOUSBInterfaceInterface800 **usb_interface;

/* An interface that's claimed. IOKit has a number of its own for each endpoint: its place in `endpoints`, from 1. */
typedef struct {
  usb_interface is;
  CFRunLoopSourceRef source;
  int count;
  uint8_t endpoints[32];
} claimed;

struct system_device {
  usage usage;
  usb_device device;
  int open;
  CFRunLoopSourceRef source;
  CFRunLoopRef loop; /* once the thread listens */
  pthread_mutex_t mutex; /* for `loop` and `interfaces` */
  pthread_cond_t listening;
  claimed interfaces[256];
};

static usage *usage_of(system_device *s) { return &s->usage; }

static const char *why_not(IOReturn r) {
  switch (r) {
  case kIOReturnNotPermitted:
  case kIOReturnNotPrivileged: return DENIED;
  case kIOReturnExclusiveAccess:
  case kIOReturnBusy: return BUSY;
  case kIOReturnNotOpen:
  case kIOReturnNoDevice:
  case kIOReturnNotAttached: return GONE;
  case kIOUSBPipeStalled: return STALLED;
  case kIOReturnAborted: return ABORTED;
  case kIOReturnOverrun: return "it sent more than was asked for";
  case kIOUSBUnknownPipeErr: return "it has no such endpoint";
  case kIOReturnNoMemory: return "the system is out of memory for it";
  default: return UNREACHED;
  }
}

/* What the registry says of one, or NULL. It's to be released. */
static CFTypeRef property(io_service_t service, CFStringRef key) {
  return IORegistryEntryCreateCFProperty(service, key, kCFAllocatorDefault, 0);
}

static unsigned number_of(io_service_t service, CFStringRef key) {
  CFTypeRef is = property(service, key);
  int32_t n = 0;
  if (is && CFGetTypeID(is) == CFNumberGetTypeID()) CFNumberGetValue((CFNumberRef)is, kCFNumberSInt32Type, &n);
  if (is) CFRelease(is);
  return (unsigned)n;
}

static void text_part(text *t, io_service_t service, CFStringRef key) {
  char name[1024] = "";
  CFTypeRef is = property(service, key);
  if (is && CFGetTypeID(is) == CFStringGetTypeID() &&
      !CFStringGetCString((CFStringRef)is, name, sizeof name, kCFStringEncodingUTF8))
    name[0] = 0;
  if (is) CFRelease(is);
  part(t, name);
}

/* What its functions are called through. */
static IOReturn plug_in(io_service_t service, CFUUIDRef type, CFUUIDRef wanted, void **to) {
  IOCFPlugInInterface **plugin = NULL;
  SInt32 score;
  IOReturn r = kIOReturnError;
  *to = NULL;
  /* (The first time can fail for no reason, as libusb found.) */
  for (int i = 0; i < 5 && !plugin; i++) {
    r = IOCreatePlugInInterfaceForService(service, type, kIOCFPlugInInterfaceID, &plugin, &score);
    if (!plugin) usleep(1000);
  }
  if (!plugin) return r != kIOReturnSuccess ? r : kIOReturnError;
  (*plugin)->QueryInterface(plugin, CFUUIDGetUUIDBytes(wanted), (LPVOID *)to);
  (*plugin)->Release(plugin);
  return *to ? kIOReturnSuccess : kIOReturnError;
}

/* The descriptors of a device: its own, made from what the registry has of it, and its configurations'. */
static int64_t descriptors_of(io_service_t service, usb_device d, uint8_t *to) {
  unsigned vendor = number_of(service, CFSTR("idVendor")), product = number_of(service, CFSTR("idProduct"));
  unsigned count = number_of(service, CFSTR("bNumConfigurations")), version = number_of(service, CFSTR("bcdDevice"));
  uint8_t device[18] = {18, 1, 0, 2, (uint8_t)number_of(service, CFSTR("bDeviceClass")),
                        (uint8_t)number_of(service, CFSTR("bDeviceSubClass")), (uint8_t)number_of(service, CFSTR("bDeviceProtocol")),
                        (uint8_t)number_of(service, CFSTR("bMaxPacketSize0")), (uint8_t)vendor, (uint8_t)(vendor >> 8),
                        (uint8_t)product, (uint8_t)(product >> 8), (uint8_t)version, (uint8_t)(version >> 8), 0, 0, 0, (uint8_t)count};
  int64_t len = sizeof device;
  memcpy(to, device, sizeof device);
  for (unsigned i = 0; d && i < count; i++) {
    IOUSBConfigurationDescriptorPtr is = NULL;
    if ((*d)->GetConfigurationDescriptorPtr(d, (UInt8)i, &is) != kIOReturnSuccess || !is) continue;
    int64_t size = CFSwapInt16LittleToHost(is->wTotalLength);
    if (len + size > MOST) break;
    memcpy(to + len, is, (size_t)size);
    len += size;
  }
  return len;
}

static char *system_list(int64_t *len) {
  text t = {0};
  append(&t, "", 0);
  uint8_t *about = must(malloc(MOST));
  io_iterator_t all = 0;
  if (IOServiceGetMatchingServices((mach_port_t)0, IOServiceMatching(kIOUSBDeviceClassName), &all) != KERN_SUCCESS) all = 0;
  for (io_service_t one; all && (one = IOIteratorNext(all)); IOObjectRelease(one)) {
    uint64_t id;
    if (IORegistryEntryGetRegistryEntryID(one, &id) != KERN_SUCCESS) continue;
    char path[40];
    snprintf(path, sizeof path, PREFIX "%llu", (unsigned long long)id);
    part(&t, path);
    number_part(&t, number_of(one, CFSTR("idVendor")));
    number_part(&t, number_of(one, CFSTR("idProduct")));
    text_part(&t, one, CFSTR("USB Product Name"));
    text_part(&t, one, CFSTR("USB Vendor Name"));
    text_part(&t, one, CFSTR("USB Serial Number"));
    number_part(&t, number_of(one, CFSTR("kUSBCurrentConfiguration")));
    usb_device d;
    plug_in(one, kIOUSBDeviceUserClientTypeID, kIOUSBDeviceInterfaceID650, (void **)&d);
    last_part(&t, about, descriptors_of(one, d, about));
    if (d) (*d)->Release(d);
  }
  if (all) IOObjectRelease(all);
  free(about);
  *len = t.len;
  return t.at;
}

static system_device *system_open(const char *path, char *about, int64_t *len, const char **code) {
  char *end;
  if (strncmp(path, PREFIX, strlen(PREFIX))) return *code = GONE, NULL;
  uint64_t id = strtoull(path + strlen(PREFIX), &end, 10);
  /* (The registry frees what's looked for.) */
  io_service_t service = *end ? 0 : IOServiceGetMatchingService((mach_port_t)0, IORegistryEntryIDMatching(id));
  if (!service) return *code = GONE, NULL;
  usb_device d;
  IOReturn r = plug_in(service, kIOUSBDeviceUserClientTypeID, kIOUSBDeviceInterfaceID650, (void **)&d);
  if (d) *len = descriptors_of(service, d, (uint8_t *)about);
  IOObjectRelease(service);
  if (!d) return *code = why_not(r), NULL;
  system_device *s = must(calloc(1, sizeof *s));
  s->device = d;
  /* One that a driver has can still be asked things, and its other interfaces claimed. */
  r = (*d)->USBDeviceOpenSeize(d);
  s->open = r == kIOReturnSuccess;
  if (s->open || r == kIOReturnExclusiveAccess) r = (*d)->CreateDeviceAsyncEventSource(d, &s->source);
  pthread_mutex_init(&s->mutex, NULL);
  pthread_cond_init(&s->listening, NULL);
  if (r != kIOReturnSuccess) {
    system_close(s);
    return *code = why_not(r), NULL;
  }
  return s;
}

/* Lets go of an interface, with `s->mutex` held. */
static void let_go(system_device *s, claimed *c) {
  if (c->source) {
    if (s->loop) CFRunLoopRemoveSource(s->loop, c->source, kCFRunLoopDefaultMode);
    CFRelease(c->source);
  }
  if (c->is) {
    (*c->is)->USBInterfaceClose(c->is);
    (*c->is)->Release(c->is);
  }
  *c = (claimed){0};
}

static void system_close(system_device *s) {
  pthread_mutex_lock(&s->mutex);
  for (int i = 0; i < 256; i++) let_go(s, &s->interfaces[i]);
  pthread_mutex_unlock(&s->mutex);
  if (s->source) CFRelease(s->source);
  if (s->open) (*s->device)->USBDeviceClose(s->device);
  (*s->device)->Release(s->device);
  pthread_cond_destroy(&s->listening);
  pthread_mutex_destroy(&s->mutex);
  free(s);
}

static void system_listen(system_device *s) {
  CFRunLoopRef loop = CFRunLoopGetCurrent();
  CFRunLoopAddSource(loop, s->source, kCFRunLoopDefaultMode);
  pthread_mutex_lock(&s->mutex);
  s->loop = loop;
  pthread_cond_broadcast(&s->listening);
  pthread_mutex_unlock(&s->mutex);
  /* (One stopped just before it runs would go on: so it looks up every second.) */
  int busy;
  while (!is_over(s, &busy)) CFRunLoopRunInMode(kCFRunLoopDefaultMode, 1, false);
  CFRunLoopRemoveSource(loop, s->source, kCFRunLoopDefaultMode);
}

static void system_wake(system_device *s) {
  pthread_mutex_lock(&s->mutex);
  if (s->loop) CFRunLoopStop(s->loop);
  pthread_mutex_unlock(&s->mutex);
}

/* Which number IOKit has for each endpoint, for the alternate that's chosen. */
static IOReturn learn_endpoints(claimed *c) {
  UInt8 count = 0;
  IOReturn r = (*c->is)->GetNumEndpoints(c->is, &count);
  if (count > 31) count = 31;
  for (UInt8 i = 1; i <= count && r == kIOReturnSuccess; i++) {
    UInt8 direction, number, type, interval;
    UInt16 size;
    r = (*c->is)->GetPipeProperties(c->is, i, &direction, &number, &type, &size, &interval);
    c->endpoints[i] = (uint8_t)(number | (direction == kUSBIn ? 0x80 : 0));
  }
  c->count = r == kIOReturnSuccess ? count : 0;
  return r;
}

static io_service_t find_interface(system_device *s, int interface) {
  IOUSBFindInterfaceRequest any = {kIOUSBFindInterfaceDontCare, kIOUSBFindInterfaceDontCare, kIOUSBFindInterfaceDontCare,
                                   kIOUSBFindInterfaceDontCare};
  io_iterator_t all = 0;
  if ((*s->device)->CreateInterfaceIterator(s->device, &any, &all) != kIOReturnSuccess) return 0;
  io_service_t one;
  while ((one = IOIteratorNext(all)) && number_of(one, CFSTR("bInterfaceNumber")) != (unsigned)interface) IOObjectRelease(one);
  IOObjectRelease(all);
  return one;
}

static const char *system_claim(system_device *s, int interface, int force) {
  claimed c = {0};
  if (s->interfaces[interface].is) return NULL;
  io_service_t service = find_interface(s, interface);
  if (!service && s->open) {
    /* A device that no driver wanted may have no configuration yet. */
    UInt8 now = 0;
    IOUSBConfigurationDescriptorPtr first = NULL;
    if ((*s->device)->GetConfiguration(s->device, &now) == kIOReturnSuccess && now == 0 &&
        (*s->device)->GetConfigurationDescriptorPtr(s->device, 0, &first) == kIOReturnSuccess && first &&
        (*s->device)->SetConfiguration(s->device, first->bConfigurationValue) == kIOReturnSuccess)
      service = find_interface(s, interface);
  }
  if (!service) return "it has no such interface";
  IOReturn r = plug_in(service, kIOUSBInterfaceUserClientTypeID, kIOUSBInterfaceInterfaceID800, (void **)&c.is);
  IOObjectRelease(service);
  if (!c.is) return why_not(r);
  r = force ? (*c.is)->USBInterfaceOpenSeize(c.is) : (*c.is)->USBInterfaceOpen(c.is);
  if (r != kIOReturnSuccess) {
    (*c.is)->Release(c.is);
    return why_not(r);
  }
  r = learn_endpoints(&c);
  if (r == kIOReturnSuccess) r = (*c.is)->CreateInterfaceAsyncEventSource(c.is, &c.source);
  pthread_mutex_lock(&s->mutex);
  if (r == kIOReturnSuccess) {
    while (!s->loop) pthread_cond_wait(&s->listening, &s->mutex);
    CFRunLoopAddSource(s->loop, c.source, kCFRunLoopDefaultMode);
    s->interfaces[interface] = c;
  } else {
    let_go(s, &c);
  }
  pthread_mutex_unlock(&s->mutex);
  return r == kIOReturnSuccess ? NULL : why_not(r);
}

static const char *system_release(system_device *s, int interface) {
  pthread_mutex_lock(&s->mutex);
  let_go(s, &s->interfaces[interface]);
  pthread_mutex_unlock(&s->mutex);
  return NULL;
}

static const char *system_alternate(system_device *s, int interface, int alternate) {
  pthread_mutex_lock(&s->mutex);
  claimed *c = &s->interfaces[interface];
  IOReturn r = c->is ? (*c->is)->SetAlternateInterface(c->is, (UInt8)alternate) : kIOReturnNotOpen;
  if (r == kIOReturnSuccess) r = learn_endpoints(c);
  pthread_mutex_unlock(&s->mutex);
  return r == kIOReturnSuccess ? NULL : why_not(r);
}

/* IOKit's number for an endpoint, or 0; with `s->mutex` held. */
static UInt8 pipe_number(claimed *c, int endpoint) {
  for (int i = 1; c->is && i <= c->count; i++)
    if (c->endpoints[i] == endpoint) return (UInt8)i;
  return 0;
}

static const char *system_clear(system_device *s, int endpoint, int interface) {
  pthread_mutex_lock(&s->mutex);
  claimed *c = &s->interfaces[interface];
  UInt8 pipe = pipe_number(c, endpoint);
  IOReturn r = pipe ? (*c->is)->ClearPipeStallBothEnds(c->is, pipe) : kIOUSBUnknownPipeErr;
  pthread_mutex_unlock(&s->mutex);
  return r == kIOReturnSuccess ? NULL : why_not(r);
}

static void is_done(void *of, IOReturn r, void *moved) {
  int worked = r == kIOReturnSuccess || r == kIOReturnUnderrun;
  over(of, worked ? NULL : why_not(r), worked ? (int64_t)(uintptr_t)moved : 0);
}

static const char *system_submit(system_device *s, transfer *t) {
  IOReturn r;
  if (t->control) {
    const uint8_t *in = (const uint8_t *)t->data;
    IOUSBDevRequest *ask = t->own = must(calloc(1, sizeof *ask));
    *ask = (IOUSBDevRequest){.bmRequestType = in[0], .bRequest = in[1], .wValue = (UInt16)(in[2] | in[3] << 8),
                             .wIndex = (UInt16)(in[4] | in[5] << 8), .wLength = (UInt16)(in[6] | in[7] << 8), .pData = t->data + SETUP};
    r = (*s->device)->DeviceRequestAsync(s->device, ask, is_done, t);
  } else {
    pthread_mutex_lock(&s->mutex);
    claimed *c = &s->interfaces[t->interface];
    UInt8 pipe = pipe_number(c, t->endpoint);
    if (!pipe) r = kIOUSBUnknownPipeErr;
    else if (t->pipe) r = (*c->is)->ReadPipeAsync(c->is, pipe, t->data, (UInt32)t->len, is_done, t);
    else r = (*c->is)->WritePipeAsync(c->is, pipe, t->data, (UInt32)t->len, is_done, t);
    pthread_mutex_unlock(&s->mutex);
  }
  return r == kIOReturnSuccess ? NULL : why_not(r);
}

/* It stops the endpoint's others too: IOKit has no way to stop one. Reads that are still wanted are started again. */
static void system_cancel(system_device *s, transfer *t) {
  if (t->control) {
    (*s->device)->USBDeviceAbortPipeZero(s->device);
    return;
  }
  pthread_mutex_lock(&s->mutex);
  claimed *c = &s->interfaces[t->interface];
  UInt8 pipe = pipe_number(c, t->endpoint);
  if (pipe) (*c->is)->AbortPipe(c->is, pipe);
  pthread_mutex_unlock(&s->mutex);
}

#else

#include <dirent.h>
#include <linux/usbdevice_fs.h>
#include <poll.h>
#include <sys/ioctl.h>

#define FOLDER "/sys/bus/usb/devices"

struct system_device {
  usage usage;
  int fd;
  int wake[2];
  /* The interfaces that are claimed: 2 for one that was taken from a driver. Only jobs, and the thread at the end, use it. */
  char claimed[256];
};

static usage *usage_of(system_device *s) { return &s->usage; }

static const char *why(int err) {
  switch (err) {
  case EACCES:
  case EPERM: return DENIED;
  case EBUSY: return BUSY;
  case ENOENT:
  case ENODEV:
  case ENXIO:
  case ESHUTDOWN: return GONE;
  case EPIPE: return STALLED;
  case EOVERFLOW: return "it sent more than was asked for";
  case ENOMEM: return "the system is out of memory for it";
  case EMFILE:
  case ENFILE: return "too many open files";
  case EPROTO:
  case EILSEQ:
  case ETIME:
  case ETIMEDOUT:
  case EIO: return UNREACHED;
  default: return "the system refused it";
  }
}

typedef struct { unsigned bus, number; char name[64]; } place;

static int by_place(const void *a, const void *b) {
  const place *m = a, *n = b;
  if (m->bus != n->bus) return m->bus < n->bus ? -1 : 1;
  if (m->number != n->number) return m->number < n->number ? -1 : 1;
  return strcmp(m->name, n->name);
}

/* What a file of a device's folder says, without the line's end; or "". It's in `file`. */
static char *said(const char *device, const char *of, char *file) {
  char path[256];
  snprintf(path, sizeof path, FOLDER "/%s/%s", device, of);
  if (slurp(path, file, MOST + 1) < 0) file[0] = 0;
  file[strcspn(file, "\n")] = 0;
  return file;
}

static char *system_list(int64_t *len) {
  text t = {0};
  append(&t, "", 0);
  char *file = must(malloc(MOST + 1));
  place *places = NULL;
  int count = 0;
  DIR *all = opendir(FOLDER);
  for (struct dirent *e; all && (e = readdir(all));) {
    /* (`1-2:1.0` is an interface of `1-2`.) */
    if (e->d_name[0] == '.' || strchr(e->d_name, ':') || strlen(e->d_name) >= sizeof places->name) continue;
    place p;
    snprintf(p.name, sizeof p.name, "%.63s", e->d_name);
    if (sscanf(said(p.name, "busnum", file), "%u", &p.bus) != 1 || sscanf(said(p.name, "devnum", file), "%u", &p.number) != 1) continue;
    places = must(realloc(places, (size_t)(count + 1) * sizeof *places));
    places[count++] = p;
  }
  if (all) closedir(all);
  if (count) qsort(places, (size_t)count, sizeof *places, by_place);
  for (int i = 0; i < count; i++) {
    const char *name = places[i].name;
    unsigned vendor, product, configuration = 0;
    if (sscanf(said(name, "idVendor", file), "%x", &vendor) != 1 || sscanf(said(name, "idProduct", file), "%x", &product) != 1) continue;
    char path[256];
    snprintf(path, sizeof path, "/dev/bus/usb/%03u/%03u", places[i].bus, places[i].number);
    part(&t, path);
    number_part(&t, vendor);
    number_part(&t, product);
    part(&t, said(name, "product", file));
    part(&t, said(name, "manufacturer", file));
    part(&t, said(name, "serial", file));
    if (sscanf(said(name, "bConfigurationValue", file), "%u", &configuration) != 1) configuration = 0;
    number_part(&t, configuration);
    snprintf(path, sizeof path, FOLDER "/%s/descriptors", name);
    int64_t size = slurp(path, file, MOST + 1);
    last_part(&t, (const unsigned char *)file, size < 0 ? 0 : size);
  }
  free(file);
  free(places);
  *len = t.len;
  return t.at;
}

static system_device *system_open(const char *path, char *about, int64_t *len, const char **code) {
  int fd = open(path, O_RDWR | O_CLOEXEC);
  if (fd < 0) return *code = why(errno), NULL;
  *len = 0;
  for (ssize_t n; *len < MOST && (n = read(fd, about + *len, (size_t)(MOST - *len))) != 0;) {
    if (n > 0) *len += n;
    else if (errno != EINTR) break;
  }
  system_device *s = must(calloc(1, sizeof *s));
  s->fd = fd;
  if (pipe2(s->wake, O_CLOEXEC | O_NONBLOCK) < 0) {
    *code = why(errno);
    close(fd);
    free(s);
    return NULL;
  }
  return s;
}

static void system_wake(system_device *s) {
  char byte = 0;
  while (write(s->wake[1], &byte, 1) < 0 && errno == EINTR) {
  }
}

static void system_listen(system_device *s) {
  int gone = 0, busy;
  while (!is_over(s, &busy)) {
    /* One that's gone would have `poll` return at once, for ever. What it had is over soon after. */
    struct pollfd both[2] = {{.fd = s->wake[0], .events = POLLIN}, {.fd = gone ? -1 : s->fd, .events = POLLOUT}};
    if (poll(both, 2, gone && busy ? 10 : -1) < 0 && errno != EINTR) abort();
    char bytes[64];
    while (read(s->wake[0], bytes, sizeof bytes) > 0) {
    }
    for (;;) {
      struct usbdevfs_urb *u = NULL;
      if (ioctl(s->fd, USBDEVFS_REAPURBNDELAY, &u) < 0) {
        if (errno == EINTR) continue;
        if (errno == ENODEV) gone = 1;
        break;
      }
      int err = -u->status;
      const char *code = !err ? NULL : err == ENOENT || err == ECONNRESET ? ABORTED : why(err);
      over(u->usercontext, code, u->actual_length);
    }
  }
}

static const char *system_claim(system_device *s, int interface, int force) {
  if (s->claimed[interface]) return NULL;
  unsigned n = (unsigned)interface;
  int is = 1;
  if (ioctl(s->fd, USBDEVFS_CLAIMINTERFACE, &n) < 0) {
    if (errno == EBUSY && force) {
      struct usbdevfs_disconnect_claim take = {.interface = n};
      is = 2;
      if (ioctl(s->fd, USBDEVFS_DISCONNECT_CLAIM, &take) < 0) return why(errno);
    } else {
      return errno == ENOENT || errno == EINVAL ? "it has no such interface" : why(errno);
    }
  }
  s->claimed[interface] = (char)is;
  return NULL;
}

static const char *system_release(system_device *s, int interface) {
  unsigned n = (unsigned)interface;
  int was = s->claimed[interface];
  s->claimed[interface] = 0;
  int r = ioctl(s->fd, USBDEVFS_RELEASEINTERFACE, &n);
  /* The driver it was taken from has it back. */
  struct usbdevfs_ioctl back = {.ifno = interface, .ioctl_code = USBDEVFS_CONNECT};
  if (was == 2) ioctl(s->fd, USBDEVFS_IOCTL, &back);
  return r < 0 ? why(errno) : NULL;
}

static void system_close(system_device *s) {
  for (int i = 0; i < 256; i++)
    if (s->claimed[i]) system_release(s, i);
  close(s->fd);
  close(s->wake[0]);
  close(s->wake[1]);
  free(s);
}

static const char *system_alternate(system_device *s, int interface, int alternate) {
  struct usbdevfs_setinterface set = {(unsigned)interface, (unsigned)alternate};
  if (ioctl(s->fd, USBDEVFS_SETINTERFACE, &set) >= 0) return NULL;
  return errno == EINVAL ? "it has no such alternate" : why(errno);
}

static const char *system_clear(system_device *s, int endpoint, int interface) {
  (void)interface;
  unsigned n = (unsigned)endpoint;
  return ioctl(s->fd, USBDEVFS_CLEAR_HALT, &n) < 0 ? why(errno) : NULL;
}

static const char *system_submit(system_device *s, transfer *t) {
  struct usbdevfs_urb *u = t->own = must(calloc(1, sizeof *u));
  /* (The kernel makes it an interrupt transfer when that's what the endpoint has.) */
  u->type = t->control ? USBDEVFS_URB_TYPE_CONTROL : USBDEVFS_URB_TYPE_BULK;
  u->endpoint = (unsigned char)t->endpoint;
  u->buffer = t->data;
  u->buffer_length = (int)t->len;
  u->usercontext = t;
  int r;
  do r = ioctl(s->fd, USBDEVFS_SUBMITURB, u);
  while (r < 0 && errno == EINTR);
  if (r >= 0) return NULL;
  return errno == ENOENT ? "it has no such endpoint" : why(errno);
}

static void system_cancel(system_device *s, transfer *t) {
  /* (One that's over already isn't there any more, which is fine.) */
  if (t->own) ioctl(s->fd, USBDEVFS_DISCARDURB, t->own);
}

#endif
