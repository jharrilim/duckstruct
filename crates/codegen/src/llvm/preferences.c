/* What the system knows of how the user wants programs to look, and SDL doesn't pass on: whether with more contrast,
 * and how many times larger text is. It goes between sdl.c and window.c, whose windows ask for both each time
 * what's happened in them is gathered. What a system doesn't say is as usual.
 *
 * - Linux: desktops say it over D-Bus, by the desktop portal's settings. libdbus is loaded as SDL is, and SDL has
 *   one too: this has a connection of its own to the user's bus. It asks once, and is then told of what's changed.
 * - macOS: AppKit, which SDL has loaded, by way of the Objective-C runtime. It has only the contrast. */

typedef struct { double high_contrast, text_scale; } wishes;

static double now_ms(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (double)t.tv_sec * 1000.0 + (double)t.tv_nsec / 1000000.0;
}

#ifdef __APPLE__

static wishes wished(void) {
  static void *(*class_of)(const char *), *(*selector)(const char *), *send;
  if (!send) {
    void *library = dlopen("/usr/lib/libobjc.A.dylib", RTLD_LAZY);
    if (!library) return (wishes){0, 1};
    *(void **)&class_of = dlsym(library, "objc_getClass");
    *(void **)&selector = dlsym(library, "sel_registerName");
    send = dlsym(library, "objc_msgSend");
    if (!class_of || !selector || !send) {
      send = NULL;
      return (wishes){0, 1};
    }
  }
  void *class = class_of("NSWorkspace");
  if (!class) return (wishes){0, 1};
  void *workspace = ((void *(*)(void *, void *))send)(class, selector("sharedWorkspace"));
  /* (A message to NULL is 0.) */
  signed char more = ((signed char (*)(void *, void *))send)(workspace, selector("accessibilityDisplayShouldIncreaseContrast"));
  return (wishes){more != 0, 1};
}
static void stop_wishing(void) {}

#else

typedef struct DBusConnection DBusConnection;
typedef struct DBusMessage DBusMessage;
/* (Larger than libdbus has it, which is 14 fields of its own.) */
typedef struct { void *fields[16]; } DBusMessageIter;

#define DBUS_FUNCTIONS(X) \
  X(DBusConnection *, bus_get_private, (int bus, void *error)) \
  X(void, bus_add_match, (DBusConnection *bus, const char *rule, void *error)) \
  X(void, connection_set_exit_on_disconnect, (DBusConnection *bus, uint32_t on)) \
  X(uint32_t, connection_send, (DBusConnection *bus, DBusMessage *message, uint32_t *serial)) \
  X(uint32_t, connection_read_write, (DBusConnection *bus, int milliseconds)) \
  X(DBusMessage *, connection_pop_message, (DBusConnection *bus)) \
  X(void, connection_close, (DBusConnection *bus)) \
  X(void, connection_unref, (DBusConnection *bus)) \
  X(DBusMessage *, message_new_method_call, (const char *to, const char *path, const char *interface, const char *method)) \
  X(uint32_t, message_append_args, (DBusMessage *message, int type, ...)) \
  X(uint32_t, message_get_reply_serial, (DBusMessage *message)) \
  X(uint32_t, message_is_signal, (DBusMessage *message, const char *interface, const char *name)) \
  X(uint32_t, message_iter_init, (DBusMessage *message, DBusMessageIter *at)) \
  X(int, message_iter_get_arg_type, (DBusMessageIter *at)) \
  X(void, message_iter_recurse, (DBusMessageIter *at, DBusMessageIter *inside)) \
  X(uint32_t, message_iter_next, (DBusMessageIter *at)) \
  X(void, message_iter_get_basic, (DBusMessageIter *at, void *value)) \
  X(void, message_unref, (DBusMessage *message))

static struct {
#define FIELD(gives, name, takes) gives(*name) takes;
  DBUS_FUNCTIONS(FIELD)
#undef FIELD
} dbus;

#define PORTAL "org.freedesktop.portal.Settings"
/* How long the first window may wait to hear, in milliseconds. */
#define PATIENCE 300

/* What's asked for, and the number of the message that asked, until that's answered. */
enum wish { CONTRAST, TEXT_SCALE, WISHES };
static const char *const ASKED_FOR[WISHES][2] = {
  {"org.freedesktop.appearance", "contrast"},
  {"org.gnome.desktop.interface", "text-scaling-factor"},
};
static DBusConnection *bus;
static uint32_t asked[WISHES];
static wishes latest_wishes = {0, 1};

/* The value at `at`, in as many variants as it's in, for `wish`. */
static void learn(enum wish wish, DBusMessageIter *at) {
  DBusMessageIter inside;
  int depth = 0;
  while (dbus.message_iter_get_arg_type(at) == 'v' && depth++ < 4) {
    dbus.message_iter_recurse(at, &inside);
    *at = inside;
  }
  int type = dbus.message_iter_get_arg_type(at);
  if (wish == CONTRAST && type == 'u') {
    uint32_t value;
    dbus.message_iter_get_basic(at, &value);
    latest_wishes.high_contrast = value == 1;
  } else if (wish == TEXT_SCALE && type == 'd') {
    double value;
    dbus.message_iter_get_basic(at, &value);
    if (value > 0) latest_wishes.text_scale = value;
  }
}

static void hear(DBusMessage *message) {
  DBusMessageIter at;
  uint32_t answers = dbus.message_get_reply_serial(message);
  if (answers) {
    for (int i = 0; i < WISHES; i++) {
      if (asked[i] != answers) continue;
      asked[i] = 0;
      /* (An error, from a desktop that has no such setting, has a text here.) */
      if (dbus.message_iter_init(message, &at)) learn(i, &at);
    }
    return;
  }
  if (!dbus.message_is_signal(message, PORTAL, "SettingChanged")) return;
  const char *names[2];
  if (!dbus.message_iter_init(message, &at)) return;
  for (int i = 0; i < 2; i++) {
    if (dbus.message_iter_get_arg_type(&at) != 's') return;
    dbus.message_iter_get_basic(&at, &names[i]);
    if (!dbus.message_iter_next(&at)) return;
  }
  for (int i = 0; i < WISHES; i++)
    if (!strcmp(names[0], ASKED_FOR[i][0]) && !strcmp(names[1], ASKED_FOR[i][1])) learn(i, &at);
}

static void stop_wishing(void) {
  if (!bus) return;
  dbus.connection_close(bus);
  dbus.connection_unref(bus);
  bus = NULL;
}

/* Takes what has come, waiting up to `milliseconds` for some. */
static void listen_for(int milliseconds) {
  if (!bus) return;
  int is_there = (int)dbus.connection_read_write(bus, milliseconds);
  DBusMessage *message;
  while ((message = dbus.connection_pop_message(bus))) {
    hear(message);
    dbus.message_unref(message);
  }
  if (!is_there) stop_wishing();
}

/* Whether there's a bus to connect to. Without one, libdbus may start one. */
static int has_bus(void) {
  const char *address = getenv("DBUS_SESSION_BUS_ADDRESS"), *folder = getenv("XDG_RUNTIME_DIR");
  if (address && *address) return 1;
  char path[PATH_MAX];
  return folder && *folder && snprintf(path, sizeof path, "%s/bus", folder) < (int)sizeof path && !access(path, F_OK);
}

static void start_wishing(void) {
  void *library = has_bus() ? dlopen("libdbus-1.so.3", RTLD_NOW | RTLD_LOCAL) : NULL;
  if (!library) return;
#define LOAD(gives, name, takes) \
  if (!(*(void **)&dbus.name = dlsym(library, "dbus_" #name))) return;
  DBUS_FUNCTIONS(LOAD)
#undef LOAD
  if (!(bus = dbus.bus_get_private(0, NULL))) return; /* 0 is the user's, not the system's. */
  dbus.connection_set_exit_on_disconnect(bus, 0);
  /* (First, so that nothing changes unheard between the two.) */
  dbus.bus_add_match(bus, "type='signal',interface='" PORTAL "',member='SettingChanged'", NULL);
  for (int i = 0; i < WISHES; i++) {
    /* `Read` is the older of two ways, which every version has. */
    DBusMessage *message = dbus.message_new_method_call("org.freedesktop.portal.Desktop", "/org/freedesktop/portal/desktop", PORTAL, "Read");
    if (!message) continue;
    if (!dbus.message_append_args(message, 's', &ASKED_FOR[i][0], 's', &ASKED_FOR[i][1], 0) || !dbus.connection_send(bus, message, &asked[i])) asked[i] = 0;
    dbus.message_unref(message);
  }
  /* A window is as the user has it from its first frame, unless the desktop is slow to say. */
  double end = now_ms() + PATIENCE, left;
  while (bus && (asked[CONTRAST] || asked[TEXT_SCALE]) && (left = end - now_ms()) > 0) listen_for((int)left + 1);
}

static wishes wished(void) {
  static int has_started;
  if (has_started) listen_for(0);
  else {
    has_started = 1;
    start_wishing();
  }
  return latest_wishes;
}

#endif

