/* Stands in for Linux's USB devices in `usb_uses_devices` (tests/programs.rs), loaded before a program's own
 * libraries (`LD_PRELOAD`). `/sys/bus/usb/devices` is the folder `USB_DIR` names. `/dev/bus/usb/001/002` is a gadget whose
 * endpoint 0x81 sends back what 0x02 is sent, a transfer for each; the others can't be opened. Its descriptors are its folder's.
 * What's done to it is said on stderr, as that's from a thread of its own. */

#define _GNU_SOURCE
#include <dirent.h>
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <linux/usbdevice_fs.h>
#include <poll.h>
#include <pthread.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/eventfd.h>
#include <sys/ioctl.h>
#include <unistd.h>

#define CLASS "/sys/bus/usb/devices"
#define NEXT(name) \
  static __typeof__(&name) next; \
  if (!next) *(void **)&next = dlsym(RTLD_NEXT, #name)

static pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
/* An event for each transfer that's over: where the kernel's is ready to be written to, this one is to be read from. */
static int device = -1, about = -1;
static int gone, halted, partly, driven = 1, taken;
typedef struct { struct usbdevfs_urb *all[64]; int count; } queue;
static queue waiting, over;
static struct { char data[70000]; int len; } echoes[64];
static int echo_count;

static void put(queue *q, struct usbdevfs_urb *u) { q->all[q->count++] = u; }
static struct usbdevfs_urb *take(queue *q, int at) {
  struct usbdevfs_urb *u = q->all[at];
  memmove(q->all + at, q->all + at + 1, (size_t)(--q->count - at) * sizeof u);
  return u;
}
static void end(struct usbdevfs_urb *u, int status, int moved) {
  u->status = status;
  u->actual_length = moved;
  put(&over, u);
  eventfd_write(device, 1);
}

static void echo(void) {
  while (waiting.count && echo_count) {
    struct usbdevfs_urb *u = take(&waiting, 0);
    int n = echoes[0].len < u->buffer_length ? echoes[0].len : u->buffer_length;
    memcpy(u->buffer, echoes[0].data, (size_t)n);
    end(u, echoes[0].len > n ? -EOVERFLOW : 0, n);
    memmove(echoes, echoes + 1, (size_t)--echo_count * sizeof echoes[0]);
  }
}

static const char *real(const char *path, char *to) {
  if (strncmp(path, CLASS, strlen(CLASS))) return path;
  snprintf(to, 512, "%s%s", getenv("USB_DIR"), path + strlen(CLASS));
  return to;
}

DIR *opendir(const char *path) {
  NEXT(opendir);
  char to[512];
  return next(real(path, to));
}

int open(const char *path, int flags, ...) {
  NEXT(open);
  va_list more;
  va_start(more, flags);
  int mode = flags & O_CREAT ? va_arg(more, int) : 0;
  va_end(more);
  unsigned bus, n;
  char to[512];
  if (sscanf(path, "/dev/bus/usb/%u/%u", &bus, &n) != 2) return next(real(path, to), flags, mode);
  if (n != 2) {
    errno = n == 3 ? EACCES : ENOENT;
    return -1;
  }
  pthread_mutex_lock(&mutex);
  about = next(real(CLASS "/1-1/descriptors", to), O_RDONLY | O_CLOEXEC);
  gone = halted = echo_count = 0;
  device = eventfd(0, EFD_CLOEXEC | EFD_SEMAPHORE | EFD_NONBLOCK);
  pthread_mutex_unlock(&mutex);
  return device;
}

ssize_t read(int fd, void *to, size_t n) {
  NEXT(read);
  return next(fd >= 0 && fd == device ? about : fd, to, n);
}

int close(int fd) {
  NEXT(close);
  if (fd >= 0 && fd == device) {
    fprintf(stderr, "closed, with %d going on\n", waiting.count + over.count);
      next(about);
    device = -1;
  }
  return next(fd);
}

int poll(struct pollfd *all, nfds_t count, int wait) {
  NEXT(poll);
  int at = -1;
  for (nfds_t i = 0; i < count; i++)
    if (all[i].fd >= 0 && all[i].fd == device) at = (int)i;
  if (at < 0) return next(all, count, wait);
  all[at].events = POLLIN;
  int n = next(all, count, wait);
  if (all[at].revents) all[at].revents = POLLOUT;
  pthread_mutex_lock(&mutex);
  if (gone) all[at].revents |= POLLHUP;
  pthread_mutex_unlock(&mutex);
  return n;
}

/* What a `cc` that checks sizes by itself (`_FORTIFY_SOURCE`, as Ubuntu's does) calls in place of those. */
ssize_t __read_chk(int fd, void *to, size_t n, size_t room) {
  if (n > room) abort();
  return read(fd, to, n);
}

int __poll_chk(struct pollfd *all, nfds_t count, int wait, size_t room) {
  if (count > room / sizeof *all) abort();
  return poll(all, count, wait);
}

static int refuse(int err) {
  errno = err;
  return -1;
}

static int submit(struct usbdevfs_urb *u) {
  uint8_t *setup = u->buffer;
  if (gone) return refuse(ENODEV);
  if (u->type == USBDEVFS_URB_TYPE_CONTROL) {
    int room = setup[6] | setup[7] << 8;
    if (u->buffer_length != 8 + room) return refuse(EINVAL);
    if (setup[0] == 0xc0 && setup[1] == 1) {
      int n = snprintf((char *)setup + 8, (size_t)room, "value %d index %d", setup[2] | setup[3] << 8, setup[4] | setup[5] << 8);
      end(u, 0, n < room ? n : room - 1);
    } else if (setup[0] == 0x40 && setup[1] == 2) {
      partly = 1;
      end(u, 0, room);
    } else if (setup[0] == 0x40 && setup[1] == 3) {
      gone = 1;
      end(u, 0, room);
      while (waiting.count) end(take(&waiting, 0), -ESHUTDOWN, 0);
    } else {
      end(u, -EPIPE, 0);
    }
  } else if (u->endpoint == 0x81) {
    put(&waiting, u);
    echo();
  } else if (u->endpoint == 0x02) {
    if (u->buffer_length == 5 && !memcmp(u->buffer, "stall", 5)) halted = 1;
    if (!halted) {
      memcpy(echoes[echo_count].data, u->buffer, (size_t)u->buffer_length);
      echoes[echo_count++].len = u->buffer_length;
    }
    end(u, halted ? -EPIPE : 0, halted ? 0 : u->buffer_length);
    echo();
  } else {
    return refuse(ENOENT);
  }
  return 0;
}

static int use(unsigned long what, void *at) {
  if (what == USBDEVFS_REAPURBNDELAY) {
    eventfd_t one;
    if (!over.count) return refuse(gone ? ENODEV : EAGAIN);
    eventfd_read(device, &one);
    *(void **)at = take(&over, 0);
    return 0;
  }
  if (what == USBDEVFS_SUBMITURB) return submit(at);
  if (what == USBDEVFS_DISCARDURB) {
    for (int i = 0; i < waiting.count; i++) {
      if (waiting.all[i] != at) continue;
      struct usbdevfs_urb *u = take(&waiting, i);
      if (partly) memcpy(u->buffer, "part", 4);
      end(u, -ENOENT, partly ? 4 : 0);
      partly = 0;
      return 0;
    }
    return refuse(EINVAL);
  }
  if (gone) return refuse(ENODEV);
  /* Interface 1 is a driver's. */
  if (what == USBDEVFS_CLAIMINTERFACE) return *(int *)at > 1 ? refuse(ENOENT) : *(int *)at == 1 && driven ? refuse(EBUSY) : 0;
  if (what == USBDEVFS_DISCONNECT_CLAIM) {
    driven = 0;
    taken = 1;
    return 0;
  }
  if (what == USBDEVFS_RELEASEINTERFACE) {
    fprintf(stderr, "released %d\n", *(int *)at);
      return 0;
  }
  if (what == USBDEVFS_IOCTL) {
    struct usbdevfs_ioctl *to = at;
    if (to->ioctl_code != USBDEVFS_CONNECT || to->ifno != 1 || !taken) return refuse(EINVAL);
    fprintf(stderr, "%d is its driver's again\n", to->ifno);
      driven = 1;
    return 0;
  }
  if (what == USBDEVFS_SETINTERFACE) return ((struct usbdevfs_setinterface *)at)->altsetting > 1 ? refuse(EINVAL) : 0;
  if (what == USBDEVFS_CLEAR_HALT) return halted = 0;
  return refuse(ENOTTY);
}

int ioctl(int fd, unsigned long what, ...) {
  va_list more;
  va_start(more, what);
  void *at = va_arg(more, void *);
  va_end(more);
  if (fd < 0 || fd != device) return refuse(EBADF);
  pthread_mutex_lock(&mutex);
  int r = use(what, at);
  int err = errno;
  pthread_mutex_unlock(&mutex);
  errno = err;
  return r;
}
