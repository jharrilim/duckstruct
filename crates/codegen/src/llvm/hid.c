/* The `hid` module's devices: listing them, and reports from and to one (see docs/design/hid.md).
 * Linked, with `net.c`, into a program that uses it, and compiled with it with `DS_HID`.
 *
 * - What only the system can do is at the end, for each: `system_list`, `system_open`,
 *   `system_listen`, `system_stop`, `system_send`, `system_ask` and `system_close`. On Linux a device is a file, `/dev/hidraw0`
 *   say, and on macOS it's IOKit's, which every Mac has.
 * - Each open device has a thread of its own, which takes its reports as they come, into a queue. When a
 *   task waits for one, the thread sends the loop word of it (`ds_loop_post`), once.
 * - What may take the system a while (all but reading) is a job for `net.c`'s helper thread, as those of `files.c` are.
 * - A device is used by the loop, by its thread and by its jobs. The last to be done with it frees it.
 * - A hidden device has no thread nor system: what a test says it sent goes into its queue, and what it was sent is kept.
 * - A report is its bytes as the system has them: with the report's number first, when the device numbers its reports
 *   (as `hid.ds` knows from its descriptor). One that's sent always has a number first, 0 when they have none.
 *
 * Strings and bytes from the program are counted blocks, as in `net.c`: they're copied. */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include <errno.h>
#include <fcntl.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/types.h>
#include <unistd.h>

/* `net.c`'s: a task of ours is waiting, and it's done. */
void ds_net_hold(void);
void ds_net_end_with_data(void *task, int ok, double n, const char *data, int64_t len,
                          const char *text);

/* `net.c`'s: what goes to a loop's inbox, and is given to a helper thread. */
typedef struct letter {
  struct letter *next;
  void (*run)(struct letter *), (*open)(struct letter *);
  void *to;
  int64_t awaited;
} letter;
void ds_loop_help(int64_t which, void *given, void (*run)(letter *), void (*open)(letter *));
void ds_loop_expect(void *sent, void (*open)(letter *));
void ds_loop_post(void *sent);
enum { DEVICES = 4 };

#ifdef DS_THREADS
#define PER_LOOP _Thread_local
#else
#define PER_LOOP
#endif

/* What to do: `__hid`'s first argument in the module's code, and `__hid_now`'s. */
enum { LIST = 0, OPEN = 1, READ = 2, READ_NOW = 3, SEND = 4, SEND_FEATURE = 5, ASK_FEATURE = 6, SENT = 7 };
enum { CLOSE = 0, HIDDEN = 1, ARRIVE = 2, UNPLUG = 3 };

/* The most a report can be (Linux's limit), and how many wait to be read before the oldest is dropped. */
#define MOST 16384
#define KEPT 1024

/* Why something couldn't be done, in the module's words for it. Anything else is the system's own. */
static const char GONE[] = "GONE", DENIED[] = "DENIED", BUSY[] = "BUSY", CLOSED[] = "CLOSED", NOT_HID[] = "NOTHID";

typedef struct report {
  struct report *next;
  int64_t len;
  char data[];
} report;
typedef struct { report *first, *last; int64_t count; } reports;

/* A task that waits for a report. */
typedef struct reader { struct reader *next; void *task; } reader;

typedef struct system_device system_device;

typedef struct device {
  letter news; /* to the loop: there's a report, or no more will come */
  pthread_mutex_t mutex;
  /* These are under it. */
  reports came;
  const char *over; /* why no more come, or NULL */
  int wanted;       /* whether the loop is to be told */
  int users;
  /* The loop's alone. */
  struct device *next;
  int64_t number; /* what the program knows it by, or 0 once it's closed */
  reader *readers;
  int expecting;
  int hidden;
  reports sent;           /* to a hidden one */
  report *features[256];  /* and what it was last given for each */
  system_device *system;
} device;

static PER_LOOP device *devices;
static PER_LOOP int64_t last_number;

static void *must(void *p) {
  if (!p) {
    fputs("duckstruct: out of memory in the hid runtime\n", stderr);
    abort();
  }
  return p;
}

static int64_t block_length(const void *block) { return ((const int64_t *)block)[-2]; }

static const char *why(int err) {
  switch (err) {
  case EACCES:
  case EPERM: return DENIED;
  case EBUSY: return BUSY;
  case ENOENT:
  case ENODEV:
  case ENXIO:
  case ESHUTDOWN: return GONE;
  case ENOTTY:
  case EINVAL: return NOT_HID;
  case EPIPE: return "the device refused it";
  case ETIMEDOUT: return "the device didn't answer";
  case EMFILE:
  case ENFILE: return "too many open files";
  case EIO: return "the device couldn't be reached";
  default: return "the system refused it";
  }
}

/* ---- What the system does, for each below ---- */

/* The devices there are, as the module's code reads them: a text to free. */
static char *system_list(int64_t *len);
/* Opens the device at `path`, or says why not. Its descriptor goes to `about`, `len` long: at most `MOST`. */
static system_device *system_open(const char *path, char *about, int64_t *len, const char **code);
/* On the device's thread: calls `arrived` for each report until `system_stop`, or it's gone. */
static void system_listen(system_device *s, device *d);
static void system_stop(system_device *s);
/* Sends a report, or a feature's, with its number first: why it couldn't, or NULL. */
static const char *system_send(system_device *s, int feature, const char *data, int64_t len);
/* Asks for the feature whose number is in `data`, which has room for `len`: how long it is, with its number first. */
static int64_t system_ask(system_device *s, char *data, int64_t len, const char **code);
static void system_close(system_device *s);

/* ---- Reports ---- */

static report *new_report(const char *data, int64_t len) {
  report *r = must(malloc(sizeof *r + (size_t)len + 1));
  r->next = NULL;
  r->len = len;
  memcpy(r->data, data, (size_t)len);
  return r;
}

static report *take(reports *from) {
  report *r = from->first;
  if (!r) return NULL;
  from->first = r->next;
  if (!r->next) from->last = NULL;
  from->count--;
  return r;
}

static void add(reports *to, const char *data, int64_t len) {
  report *r = new_report(data, len);
  if (to->last) to->last->next = r;
  else to->first = r;
  to->last = r;
  if (++to->count > KEPT) free(take(to));
}

static void free_all(reports *of) {
  for (report *r; (r = take(of));) free(r);
}

/* ---- A device ---- */

static device *new_device(void) {
  device *d = must(calloc(1, sizeof *d));
  pthread_mutex_init(&d->mutex, NULL);
  d->users = 1;
  return d;
}

static void use(device *d) {
  pthread_mutex_lock(&d->mutex);
  d->users++;
  pthread_mutex_unlock(&d->mutex);
}

static void done_with(device *d) {
  pthread_mutex_lock(&d->mutex);
  int left = --d->users;
  pthread_mutex_unlock(&d->mutex);
  if (left) return;
  if (d->system) system_close(d->system);
  free_all(&d->came);
  free_all(&d->sent);
  for (int i = 0; i < 256; i++) free(d->features[i]);
  pthread_mutex_destroy(&d->mutex);
  free(d);
}

/* From any thread: there's a report, or with none no more will come, for the reason `over`. */
static void arrived(device *d, const char *data, int64_t len, const char *over) {
  pthread_mutex_lock(&d->mutex);
  if (data) add(&d->came, data, len);
  else if (!d->over) d->over = over;
  int tell = d->wanted;
  d->wanted = 0;
  pthread_mutex_unlock(&d->mutex);
  if (tell) ds_loop_post(&d->news);
}

static void *listen_to(void *of) {
  device *d = of;
  system_listen(d->system, d);
  done_with(d);
  return NULL;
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

/* The next report, or `over` with none left: whether there was either. */
static int next(device *d, report **r, const char **over) {
  pthread_mutex_lock(&d->mutex);
  *r = take(&d->came);
  *over = *r ? NULL : d->over;
  pthread_mutex_unlock(&d->mutex);
  return *r || *over;
}

static void give(void *task, report *r, const char *over) {
  if (r) ds_net_end_with_data(task, 1, 1, r->data, r->len, "");
  else ds_net_end_with_data(task, 0, 0, NULL, 0, over);
  free(r);
}

static void news(letter *l);

/* Gives those who wait what there is, and asks to be told when there's more for the rest. */
static void serve(device *d) {
  report *r;
  const char *over;
  while (d->readers && next(d, &r, &over)) {
    reader *first = d->readers;
    d->readers = first->next;
    if (d->hidden) ds_net_hold();
    give(first->task, r, over);
    free(first);
  }
  /* (Only this loop itself has anything come to a hidden one.) */
  if (!d->readers || d->expecting || d->hidden) return;
  d->expecting = 1;
  use(d);
  ds_loop_expect(&d->news, news);
  pthread_mutex_lock(&d->mutex);
  int already = d->came.first || d->over;
  d->wanted = !already;
  pthread_mutex_unlock(&d->mutex);
  if (already) ds_loop_post(&d->news);
}

static void news(letter *l) {
  device *d = (device *)l;
  d->expecting = 0;
  serve(d);
  done_with(d);
}

/* ---- Jobs ---- */

typedef struct job {
  letter letter;
  struct job *next, *previous; /* in `jobs` */
  void *task; /* NULL once it's been given up on */
  int what;
  device *of; /* the one it's for, or that an `OPEN` made */
  char *in;   /* a path, or a report */
  int64_t in_len;
  /* What it gave. */
  const char *code; /* NULL when it worked */
  char *out;
  int64_t out_len;
} job;

static PER_LOOP job *jobs;

static void run(letter *l) {
  job *j = (job *)l;
  if (j->what == LIST) {
    j->out = system_list(&j->out_len);
  } else if (j->what == OPEN) {
    j->out = must(malloc(MOST));
    system_device *s = system_open(j->in, j->out, &j->out_len, &j->code);
    if (!s) return;
    device *d = j->of = new_device();
    d->system = s;
    d->users = 2;
    pthread_t thread;
    if (pthread_create(&thread, NULL, listen_to, d) != 0) {
      d->users = 1;
      done_with(d);
      j->of = NULL;
      j->code = "a thread for it couldn't be started";
      return;
    }
    pthread_detach(thread);
  } else if (j->what == ASK_FEATURE) {
    j->out_len = system_ask(j->of->system, j->in, j->in_len, &j->code);
    j->out = j->in;
    j->in = NULL;
  } else {
    j->code = system_send(j->of->system, j->what == SEND_FEATURE, j->in, j->in_len);
  }
}

static void finish(letter *l) {
  job *j = (job *)l;
  if (j->previous) j->previous->next = j->next;
  else jobs = j->next;
  if (j->next) j->next->previous = j->previous;
  double n = 0;
  if (j->what == OPEN && j->of) {
    if (j->task) {
      n = keep(j->of);
    } else {
      /* Nobody wants it any more. */
      system_stop(j->of->system);
      done_with(j->of);
    }
  } else if (j->of) {
    done_with(j->of);
  }
  if (j->task) {
    int ok = j->code == NULL;
    ds_net_end_with_data(j->task, ok, n, ok ? j->out : NULL, j->out_len, ok ? "" : j->code);
  }
  free(j->in);
  free(j->out);
  free(j);
}

static void start(void *task, int what, device *of, const char *in, int64_t len) {
  job *j = must(calloc(1, sizeof *j));
  j->task = task;
  j->what = what;
  j->of = of;
  j->in = must(malloc((size_t)len + 1));
  memcpy(j->in, in, (size_t)len);
  j->in[len] = 0;
  j->in_len = len;
  if (of) use(of);
  j->next = jobs;
  if (jobs) jobs->previous = j;
  jobs = j;
  ds_loop_help(DEVICES, j, run, finish);
}

/* What a hidden device does with one. */
static void pretend(void *task, device *d, int what, const char *data, int64_t len) {
  report **feature = &d->features[len ? (uint8_t)data[0] : 0];
  if (d->over) {
    give(task, NULL, d->over);
  } else if (what == SEND) {
    add(&d->sent, data, len);
    ds_net_end_with_data(task, 1, 0, NULL, 0, "");
  } else if (what == SEND_FEATURE) {
    free(*feature);
    *feature = new_report(data, len);
    ds_net_end_with_data(task, 1, 0, NULL, 0, "");
  } else if (*feature) {
    ds_net_end_with_data(task, 1, 0, (*feature)->data, (*feature)->len, "");
  } else {
    give(task, NULL, why(EPIPE));
  }
}

/* `__hid(what, device, path, data)`. */
void ds_net_hid(void *task, double what, double number, const char *path, const char *data) {
  int w = (int)what;
  if (w == LIST || w == OPEN) {
    ds_net_hold();
    start(task, w, NULL, path, block_length(path));
    return;
  }
  device *d = find(number);
  if (w == READ && d) {
    reader *last = must(malloc(sizeof *last));
    *last = (reader){NULL, task};
    reader **at = &d->readers;
    while (*at) at = &(*at)->next;
    *at = last;
    /* One that waits for a hidden device waits for the program itself, as for a channel. */
    if (!d->hidden) ds_net_hold();
    serve(d);
    return;
  }
  ds_net_hold();
  if (!d) {
    give(task, NULL, CLOSED);
  } else if (w == READ_NOW || w == SENT) {
    report *r = NULL;
    const char *over = NULL;
    if (w == SENT) r = take(&d->sent);
    /* (A task that waits already is first.) */
    else if (!d->readers) next(d, &r, &over);
    if (r || over) give(task, r, over);
    else ds_net_end_with_data(task, 1, 0, NULL, 0, "");
  } else if (d->hidden) {
    pretend(task, d, w, data, block_length(data));
  } else {
    start(task, w, d, data, block_length(data));
  }
}

static double close_device(device *d) {
  device **at = &devices;
  while (*at != d) at = &(*at)->next;
  *at = d->next;
  d->number = 0;
  arrived(d, NULL, 0, CLOSED);
  /* What waits is over at once, and not after what has come. */
  pthread_mutex_lock(&d->mutex);
  free_all(&d->came);
  pthread_mutex_unlock(&d->mutex);
  serve(d);
  if (d->system) system_stop(d->system);
  done_with(d);
  return 1;
}

/* `__hid_now(what, device, data)`: a hidden device's number, or whether it's done. */
double ds_net_hid_now(double what, double number, const char *data) {
  if ((int)what == HIDDEN) {
    device *d = new_device();
    d->hidden = 1;
    return keep(d);
  }
  device *d = find(number);
  if (!d) return 0;
  if ((int)what == CLOSE) return close_device(d);
  if (!d->hidden || d->over) return 0;
  arrived(d, (int)what == ARRIVE ? data : NULL, block_length(data), GONE);
  serve(d);
  return 1;
}

/* Gives up on `task`, if a device or a job has it. It fails, which nobody sees. */
void ds_hid_drop(void *task) {
  for (device *d = devices; d; d = d->next) {
    reader **at = &d->readers;
    while (*at && (*at)->task != task) at = &(*at)->next;
    if (!*at) continue;
    reader *r = *at;
    *at = r->next;
    free(r);
    if (d->hidden) ds_net_hold();
    ds_net_end_with_data(task, 0, 0, NULL, 0, "");
    return;
  }
  job *j = jobs;
  while (j && j->task != task) j = j->next;
  if (!j) return;
  j->task = NULL;
  ds_net_end_with_data(task, 0, 0, NULL, 0, "");
}

/* ---- What there is, as text: each device's parts, between separators ---- */

#define BETWEEN '\x1f'
#define AFTER '\x1e'
typedef struct { char *at; int64_t len, room; } text;

static void append(text *t, const char *from, int64_t len) {
  if (t->len + len + 1 > t->room) {
    t->room = (t->len + len + 1) * 2;
    t->at = must(realloc(t->at, (size_t)t->room));
  }
  memcpy(t->at + t->len, from, (size_t)len);
  t->len += len;
}

/* A part, and what ends it. A name with a separator in it has a space there. */
static void part(text *t, const char *from) {
  int64_t start = t->len;
  append(t, from, (int64_t)strlen(from));
  for (int64_t i = start; i < t->len; i++)
    if ((unsigned char)t->at[i] < ' ') t->at[i] = ' ';
  append(t, &(char){BETWEEN}, 1);
}

static void number_part(text *t, unsigned n) {
  char digits[16];
  snprintf(digits, sizeof digits, "%u", n);
  part(t, digits);
}

static void last_part(text *t, const unsigned char *data, int64_t len) {
  for (int64_t i = 0; i < len; i++) append(t, (char[]){"0123456789abcdef"[data[i] >> 4], "0123456789abcdef"[data[i] & 15]}, 2);
  append(t, &(char){AFTER}, 1);
}

#ifdef __APPLE__

#include <CoreFoundation/CoreFoundation.h>
#include <IOKit/IOKitLib.h>
#include <IOKit/hid/IOHIDLib.h>
#include <IOKit/hid/IOHIDManager.h>

/* A device's path is `ioreg:` and its number in the system's registry, which is its own for as long as it's there. */
#define PREFIX "ioreg:"

struct system_device {
  IOHIDDeviceRef device;
  uint8_t *report; /* where IOKit puts one */
  CFIndex room;
  pthread_mutex_t mutex;
  CFRunLoopRef loop; /* once the thread listens */
  int stopped;
};

static const char *why_not(IOReturn r) {
  switch (r) {
  case kIOReturnNotPermitted:
  case kIOReturnNotPrivileged: return DENIED;
  case kIOReturnExclusiveAccess:
  case kIOReturnBusy: return BUSY;
  case kIOReturnNoDevice:
  case kIOReturnNotAttached: return GONE;
  case kIOReturnTimeout:
  case kIOReturnNotResponding: return why(ETIMEDOUT);
  case kIOReturnUnsupported: return why(EPIPE);
  default: return why(EIO);
  }
}

static unsigned number_of(IOHIDDeviceRef d, CFStringRef key) {
  CFTypeRef is = IOHIDDeviceGetProperty(d, key);
  int32_t n = 0;
  if (is && CFGetTypeID(is) == CFNumberGetTypeID()) CFNumberGetValue((CFNumberRef)is, kCFNumberSInt32Type, &n);
  return (unsigned)n;
}

static void text_part(text *t, IOHIDDeviceRef d, CFStringRef key) {
  char name[1024] = "";
  CFTypeRef is = IOHIDDeviceGetProperty(d, key);
  if (is && CFGetTypeID(is) == CFStringGetTypeID() &&
      !CFStringGetCString((CFStringRef)is, name, sizeof name, kCFStringEncodingUTF8))
    name[0] = 0;
  part(t, name);
}

/* Its descriptor, for as long as the device is there. */
static const unsigned char *descriptor_of(IOHIDDeviceRef d, int64_t *len) {
  CFTypeRef is = IOHIDDeviceGetProperty(d, CFSTR(kIOHIDReportDescriptorKey));
  *len = 0;
  if (!is || CFGetTypeID(is) != CFDataGetTypeID()) return NULL;
  *len = CFDataGetLength((CFDataRef)is);
  if (*len > MOST) *len = MOST;
  return CFDataGetBytePtr((CFDataRef)is);
}

static char *system_list(int64_t *len) {
  text t = {0};
  append(&t, "", 0);
  IOHIDManagerRef manager = IOHIDManagerCreate(kCFAllocatorDefault, kIOHIDOptionsTypeNone);
  CFSetRef all = NULL;
  if (manager) {
    IOHIDManagerSetDeviceMatching(manager, NULL);
    all = IOHIDManagerCopyDevices(manager);
  }
  CFIndex count = all ? CFSetGetCount(all) : 0;
  const void **each = must(calloc((size_t)count + 1, sizeof *each));
  if (all) CFSetGetValues(all, each);
  for (CFIndex i = 0; i < count; i++) {
    IOHIDDeviceRef d = (IOHIDDeviceRef)each[i];
    uint64_t id;
    if (IORegistryEntryGetRegistryEntryID(IOHIDDeviceGetService(d), &id) != KERN_SUCCESS) continue;
    char path[40];
    snprintf(path, sizeof path, PREFIX "%llu", (unsigned long long)id);
    part(&t, path);
    number_part(&t, number_of(d, CFSTR(kIOHIDVendorIDKey)));
    number_part(&t, number_of(d, CFSTR(kIOHIDProductIDKey)));
    text_part(&t, d, CFSTR(kIOHIDProductKey));
    text_part(&t, d, CFSTR(kIOHIDSerialNumberKey));
    int64_t size;
    const unsigned char *about = descriptor_of(d, &size);
    last_part(&t, about, size);
  }
  free(each);
  if (all) CFRelease(all);
  if (manager) CFRelease(manager);
  *len = t.len;
  return t.at;
}

static void on_report(void *of, IOReturn result, void *sender, IOHIDReportType type, uint32_t id, uint8_t *data,
                      CFIndex len) {
  (void)sender, (void)type, (void)id;
  if (result == kIOReturnSuccess) arrived(of, (const char *)data, len, NULL);
}

static void on_removal(void *of, IOReturn result, void *sender) {
  (void)result, (void)sender;
  arrived(of, NULL, 0, GONE);
  CFRunLoopStop(CFRunLoopGetCurrent());
}

static system_device *system_open(const char *path, char *about, int64_t *len, const char **code) {
  char *end;
  if (strncmp(path, PREFIX, strlen(PREFIX))) return *code = NOT_HID, NULL;
  uint64_t id = strtoull(path + strlen(PREFIX), &end, 10);
  /* (The registry frees what's looked for.) */
  io_service_t service = *end ? 0 : IOServiceGetMatchingService((mach_port_t)0, IORegistryEntryIDMatching(id));
  if (!service) return *code = GONE, NULL;
  IOHIDDeviceRef d = IOHIDDeviceCreate(kCFAllocatorDefault, service);
  IOObjectRelease(service);
  if (!d) return *code = NOT_HID, NULL;
  IOReturn opened = IOHIDDeviceOpen(d, kIOHIDOptionsTypeNone);
  if (opened != kIOReturnSuccess) {
    CFRelease(d);
    return *code = why_not(opened), NULL;
  }
  const unsigned char *from = descriptor_of(d, len);
  if (*len) memcpy(about, from, (size_t)*len);
  system_device *s = must(calloc(1, sizeof *s));
  s->device = d;
  s->room = number_of(d, CFSTR(kIOHIDMaxInputReportSizeKey));
  if (s->room < 1 || s->room > MOST) s->room = MOST;
  s->report = must(malloc((size_t)s->room));
  pthread_mutex_init(&s->mutex, NULL);
  return s;
}

static void system_listen(system_device *s, device *d) {
  CFRunLoopRef loop = CFRunLoopGetCurrent();
  IOHIDDeviceRegisterInputReportCallback(s->device, s->report, s->room, on_report, d);
  IOHIDDeviceRegisterRemovalCallback(s->device, on_removal, d);
  IOHIDDeviceScheduleWithRunLoop(s->device, loop, kCFRunLoopDefaultMode);
  pthread_mutex_lock(&s->mutex);
  s->loop = loop;
  int stopped = s->stopped;
  pthread_mutex_unlock(&s->mutex);
  /* (One stopped just before it runs would go on: so it looks up every second.) */
  while (!stopped) {
    int ran = CFRunLoopRunInMode(kCFRunLoopDefaultMode, 1, false);
    pthread_mutex_lock(&s->mutex);
    stopped = s->stopped || ran == kCFRunLoopRunStopped || ran == kCFRunLoopRunFinished;
    pthread_mutex_unlock(&s->mutex);
  }
  pthread_mutex_lock(&s->mutex);
  s->loop = NULL;
  pthread_mutex_unlock(&s->mutex);
  IOHIDDeviceUnscheduleFromRunLoop(s->device, loop, kCFRunLoopDefaultMode);
  IOHIDDeviceRegisterInputReportCallback(s->device, s->report, s->room, NULL, NULL);
  IOHIDDeviceRegisterRemovalCallback(s->device, NULL, NULL);
  arrived(d, NULL, 0, GONE);
}

static void system_stop(system_device *s) {
  pthread_mutex_lock(&s->mutex);
  s->stopped = 1;
  if (s->loop) CFRunLoopStop(s->loop);
  pthread_mutex_unlock(&s->mutex);
}

static const char *system_send(system_device *s, int feature, const char *data, int64_t len) {
  /* Without a number, what's sent is only what's after it. */
  int bare = data[0] == 0;
  IOReturn r = IOHIDDeviceSetReport(s->device, feature ? kIOHIDReportTypeFeature : kIOHIDReportTypeOutput, (uint8_t)data[0],
                                    (const uint8_t *)data + bare, len - bare);
  return r == kIOReturnSuccess ? NULL : why_not(r);
}

static int64_t system_ask(system_device *s, char *data, int64_t len, const char **code) {
  int bare = data[0] == 0;
  CFIndex got = len - bare;
  IOReturn r = IOHIDDeviceGetReport(s->device, kIOHIDReportTypeFeature, (uint8_t)data[0], (uint8_t *)data + bare, &got);
  if (r != kIOReturnSuccess) *code = why_not(r);
  return got + bare;
}

static void system_close(system_device *s) {
  IOHIDDeviceClose(s->device, kIOHIDOptionsTypeNone);
  CFRelease(s->device);
  pthread_mutex_destroy(&s->mutex);
  free(s->report);
  free(s);
}

#else

#include <dirent.h>
#include <linux/hidraw.h>
#include <poll.h>
#include <sys/ioctl.h>

#define CLASS "/sys/class/hidraw"
/* The longest a feature can be with its number: its length is 14 bits of what's asked of `ioctl`. */
#define FEATURE_MOST ((1 << _IOC_SIZEBITS) - 1)

struct system_device {
  int fd;
  int wake[2]; /* a byte in it stops the thread */
};

/* Reads a small file whole, with a NUL after it: how long it is, or -1. */
static int64_t slurp(const char *path, char *to, int64_t room) {
  int fd = open(path, O_RDONLY | O_CLOEXEC);
  if (fd < 0) return -1;
  int64_t len = 0;
  for (ssize_t n; len < room - 1 && (n = read(fd, to + len, (size_t)(room - 1 - len))) != 0;) {
    if (n > 0) len += n;
    else if (errno != EINTR) break;
  }
  close(fd);
  to[len] = 0;
  return len;
}

/* The line of `text` that starts with `key`, after it; or "". It's cut out of `text`. */
static char *line_of(char *text, const char *key, char *line, size_t room) {
  size_t n = strlen(key);
  *line = 0;
  for (char *at = text; at; at = strchr(at, '\n'), at = at ? at + 1 : NULL) {
    if (strncmp(at, key, n)) continue;
    snprintf(line, room, "%.*s", (int)strcspn(at + n, "\n"), at + n);
    break;
  }
  return line;
}

static int by_number(const void *a, const void *b) {
  int m = *(const int *)a, n = *(const int *)b;
  return (m > n) - (m < n);
}

static char *system_list(int64_t *len) {
  text t = {0};
  append(&t, "", 0);
  int *numbers = NULL, count = 0;
  DIR *all = opendir(CLASS);
  for (struct dirent *e; all && (e = readdir(all));) {
    int n, end = 0;
    if (sscanf(e->d_name, "hidraw%d%n", &n, &end) != 1 || e->d_name[end]) continue;
    numbers = must(realloc(numbers, (size_t)(count + 1) * sizeof *numbers));
    numbers[count++] = n;
  }
  if (all) closedir(all);
  if (count) qsort(numbers, (size_t)count, sizeof *numbers, by_number);
  char *file = must(malloc(MOST + 1));
  for (int i = 0; i < count; i++) {
    char path[96], line[512];
    unsigned bus, vendor, product;
    snprintf(path, sizeof path, CLASS "/hidraw%d/device/uevent", numbers[i]);
    if (slurp(path, file, MOST + 1) < 0) continue;
    if (sscanf(line_of(file, "HID_ID=", line, sizeof line), "%x:%x:%x", &bus, &vendor, &product) != 3) continue;
    snprintf(path, sizeof path, "/dev/hidraw%d", numbers[i]);
    part(&t, path);
    number_part(&t, vendor);
    number_part(&t, product);
    part(&t, line_of(file, "HID_NAME=", line, sizeof line));
    part(&t, line_of(file, "HID_UNIQ=", line, sizeof line));
    snprintf(path, sizeof path, CLASS "/hidraw%d/device/report_descriptor", numbers[i]);
    int64_t size = slurp(path, file, MOST + 1);
    last_part(&t, (const unsigned char *)file, size < 0 ? 0 : size);
  }
  free(file);
  free(numbers);
  *len = t.len;
  return t.at;
}

static system_device *system_open(const char *path, char *about, int64_t *len, const char **code) {
  /* (Not blocking, so that a path that's something else, a pipe say, doesn't hold the helper up.) */
  int fd = open(path, O_RDWR | O_CLOEXEC | O_NONBLOCK);
  if (fd < 0) return *code = why(errno), NULL;
  int size = 0;
  struct hidraw_report_descriptor *d = must(calloc(1, sizeof *d));
  int ok = ioctl(fd, HIDIOCGRDESCSIZE, &size) >= 0;
  if (ok) {
    d->size = (uint32_t)size;
    ok = ioctl(fd, HIDIOCGRDESC, d) >= 0;
  }
  if (!ok) *code = why(errno);
  system_device *s = NULL;
  if (ok) {
    s = must(calloc(1, sizeof *s));
    s->fd = fd;
    *len = size < MOST ? size : MOST;
    memcpy(about, d->value, (size_t)*len);
    if (pipe2(s->wake, O_CLOEXEC) < 0) {
      *code = why(errno);
      free(s);
      s = NULL;
    }
  }
  free(d);
  if (!s) close(fd);
  return s;
}

static void system_listen(system_device *s, device *d) {
  char *data = must(malloc(MOST));
  for (;;) {
    struct pollfd both[2] = {{.fd = s->wake[0], .events = POLLIN}, {.fd = s->fd, .events = POLLIN}};
    if (poll(both, 2, -1) < 0) {
      if (errno == EINTR) continue;
      break;
    }
    if (both[0].revents) break;
    ssize_t n = read(s->fd, data, MOST);
    if (n > 0) arrived(d, data, n, NULL);
    else if (n == 0 || (errno != EAGAIN && errno != EINTR) || both[1].revents & (POLLHUP | POLLERR)) break;
  }
  free(data);
  arrived(d, NULL, 0, GONE);
}

static void system_stop(system_device *s) {
  char byte = 0;
  while (write(s->wake[1], &byte, 1) < 0 && errno == EINTR) {
  }
}

static const char *system_send(system_device *s, int feature, const char *data, int64_t len) {
  ssize_t n;
  if (feature && len > FEATURE_MOST) return why(EPIPE);
  do n = feature ? ioctl(s->fd, HIDIOCSFEATURE(len), data) : write(s->fd, data, (size_t)len);
  while (n < 0 && errno == EINTR);
  /* (A report that's too long is refused as EINVAL.) */
  return n >= 0 ? NULL : errno == EINVAL ? why(EPIPE) : why(errno);
}

static int64_t system_ask(system_device *s, char *data, int64_t len, const char **code) {
  int n;
  if (len > FEATURE_MOST) len = FEATURE_MOST;
  do n = ioctl(s->fd, HIDIOCGFEATURE(len), data);
  while (n < 0 && errno == EINTR);
  if (n < 0) *code = errno == EINVAL ? why(EPIPE) : why(errno);
  return n < 0 ? 0 : n;
}

static void system_close(system_device *s) {
  close(s->fd);
  close(s->wake[0]);
  close(s->wake[1]);
  free(s);
}

#endif
