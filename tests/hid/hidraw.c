/* Stands in for Linux's HID devices in `hid_uses_devices` (tests/programs.rs), loaded before a program's own
 * libraries (`LD_PRELOAD`). `/sys/class/hidraw` is the folder `HID_DIR` names. Of `/dev/hidraw*`, 0 is a gadget that
 * sends back what it's sent, and the others can't be used, each for its own reason. */

#define _GNU_SOURCE
#include <dirent.h>
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <linux/hidraw.h>
#include <pthread.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/socket.h>
#include <unistd.h>

#define CLASS "/sys/class/hidraw"
static int device = -1;
/* Numbered reports 1 (8 bytes), and features 2 (6 bytes) and 3 (1 byte). */
static const uint8_t ABOUT[] = {
  0x05, 0x01, 0x09, 0x06, 0xa1, 0x01, 0x85, 0x01, 0x75, 0x08, 0x95, 0x08, 0x81, 0x02, 0xc0,
  0x06, 0xa0, 0xff, 0x09, 0x01, 0xa1, 0x01, 0x85, 0x02, 0x75, 0x08, 0x95, 0x03, 0xb1, 0x02, 0xa4, 0x75, 0x04,
  0x95, 0x02, 0x85, 0x03, 0xb1, 0x02, 0xb4, 0xb1, 0x02, 0xc0,
};

static const char *real(const char *path, char *to) {
  if (strncmp(path, CLASS, strlen(CLASS))) return path;
  snprintf(to, 512, "%s%s", getenv("HID_DIR"), path + strlen(CLASS));
  return to;
}

DIR *opendir(const char *path) {
  static DIR *(*next)(const char *);
  if (!next) *(void **)&next = dlsym(RTLD_NEXT, "opendir");
  char to[512];
  return next(real(path, to));
}

/* The gadget's side. */
static void *gadget(void *of) {
  int fd = (int)(intptr_t)of;
  char data[256];
  for (ssize_t n; (n = recv(fd, data, sizeof data, 0)) > 0;) {
    if (n == 7 && !memcmp(data + 1, "unplug", 6)) break;
    int times = n == 6 && !memcmp(data + 1, "twice", 5) ? 2 : 1;
    while (times--) send(fd, data, (size_t)n, 0);
  }
  close(fd);
  return NULL;
}

int open(const char *path, int flags, ...) {
  static int (*next)(const char *, int, ...);
  if (!next) *(void **)&next = dlsym(RTLD_NEXT, "open");
  va_list more;
  va_start(more, flags);
  int mode = flags & O_CREAT ? va_arg(more, int) : 0;
  va_end(more);
  int n;
  if (sscanf(path, "/dev/hidraw%d", &n) != 1) {
    char to[512];
    return next(real(path, to), flags, mode);
  }
  if (n == 3) return next("/dev/null", flags);
  if (n) {
    errno = n == 1 ? EACCES : n == 2 ? EBUSY : ENOENT;
    return -1;
  }
  int ends[2];
  if ((flags & O_ACCMODE) != O_RDWR || socketpair(AF_UNIX, SOCK_SEQPACKET | SOCK_CLOEXEC, 0, ends) < 0) return -1;
  pthread_t thread;
  pthread_create(&thread, NULL, gadget, (void *)(intptr_t)ends[1]);
  pthread_detach(thread);
  return device = ends[0];
}

int ioctl(int fd, unsigned long what, ...) {
  va_list more;
  va_start(more, what);
  void *at = va_arg(more, void *);
  va_end(more);
  static uint8_t features[256][16];
  static int sizes[256];
  if (fd != device) {
    errno = ENOTTY;
    return -1;
  }
  if (what == HIDIOCGRDESCSIZE) return *(int *)at = sizeof ABOUT, 0;
  if (what == HIDIOCGRDESC) return memcpy(((struct hidraw_report_descriptor *)at)->value, ABOUT, sizeof ABOUT), 0;
  uint8_t id = *(uint8_t *)at;
  int size = (int)_IOC_SIZE(what);
  if (what == HIDIOCSFEATURE(size) && size <= 16) return memcpy(features[id], at, sizes[id] = (size_t)size), size;
  if (what == HIDIOCGFEATURE(size) && sizes[id]) {
    printf("asked for %d bytes of feature %d\n", size, id);
    fflush(stdout);
    int n = size < sizes[id] ? size : sizes[id];
    return memcpy(at, features[id], (size_t)n), n;
  }
  errno = EPIPE;
  return -1;
}
