/* Stands in for libdbus in `window_asks_the_desktop` (tests/programs.rs), and for the desktop on the bus: it answers
 * what `preferences.c` asks of the desktop portal's settings, and then says that some have changed. It says what it's
 * called with in the file `SDL_LOG` names. With DESKTOP=silent it never answers, and with DESKTOP=bare it has none of them. */

#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

/* What's in a message: values, up to one of type 0. */
typedef struct value { int type; const char *text; uint32_t number; double real; struct value *inside; } value;
typedef struct { uint32_t answers; const char *signal; value *has; const char *asks[2]; } message;
typedef struct { value *at; } iter;

static void say(const char *format, ...) {
  FILE *to = fopen(getenv("SDL_LOG"), "a");
  va_list args;
  va_start(args, format);
  vfprintf(to, format, args);
  va_end(args);
  fputc('\n', to);
  fclose(to);
}

static int is(const char *how) { return getenv("DESKTOP") && !strcmp(getenv("DESKTOP"), how); }

static message queue[16];
static int first, last;

int dbus_bus_get_private(int which, void *error) { (void)error; say("bus %d", which); return 1; }
void dbus_bus_add_match(void *bus, const char *rule, void *error) { (void)bus, (void)error; say("match %s", rule); }
void dbus_connection_set_exit_on_disconnect(void *bus, uint32_t on) { (void)bus; say("exit with it %u", on); }

message *dbus_message_new_method_call(const char *to, const char *path, const char *interface, const char *method) {
  say("ask %s %s %s.%s", to, path, interface, method);
  return calloc(1, sizeof(message));
}
uint32_t dbus_message_append_args(message *m, int type, ...) {
  va_list args;
  va_start(args, type);
  for (int i = 0; type; i++, type = va_arg(args, int)) m->asks[i] = *va_arg(args, const char **);
  va_end(args);
  return 1;
}

static value *variant(value *inside) {
  value *v = calloc(2, sizeof(value));
  v->type = 'v';
  v->inside = inside;
  return v;
}
static value *of(value it) {
  value *v = calloc(2, sizeof(value));
  *v = it;
  return v;
}
static value *number(uint32_t n) { return of((value){.type = 'u', .number = n}); }
static value *real(double n) { return of((value){.type = 'd', .real = n}); }

uint32_t dbus_connection_send(void *bus, message *m, uint32_t *serial) {
  static uint32_t sent = 40;
  (void)bus;
  *serial = ++sent;
  say("%u: %s %s", sent, m->asks[0], m->asks[1]);
  if (is("silent")) return 1;
  int contrast = !strcmp(m->asks[1], "contrast");
  queue[last++] = (message){.answers = sent, .has = is("bare") ? of((value){.type = 's', .text = "no such setting"})
                                                              : variant(variant(contrast ? number(1) : real(1.25)))};
  return 1;
}

static void changed(const char *space, const char *key, value *to) {
  value *has = calloc(4, sizeof(value));
  has[0] = (value){.type = 's', .text = space};
  has[1] = (value){.type = 's', .text = key};
  has[2] = *variant(to);
  queue[last++] = (message){.signal = "SettingChanged", .has = has};
}

/* What happens at each look that doesn't wait. */
uint32_t dbus_connection_read_write(void *bus, int milliseconds) {
  static int looks;
  (void)bus;
  if (milliseconds) {
    if (first == last) nanosleep(&(struct timespec){0, milliseconds * 1000000L}, NULL);
    return 1;
  }
  switch (is("silent") || is("bare") ? 100 : looks++) {
    case 1: changed("org.freedesktop.appearance", "contrast", number(0)); break;
    case 2:
      changed("org.freedesktop.appearance", "accent-color", number(1));
      changed("org.gnome.desktop.interface", "text-scaling-factor", of((value){.type = 's', .text = "2"}));
      changed("org.gnome.desktop.interface", "text-scaling-factor", real(0));
      break;
    case 3: changed("org.gnome.desktop.interface", "text-scaling-factor", real(1.5)); break;
    case 4: changed("org.freedesktop.appearance", "contrast", number(1)); return 0; /* the desktop is gone */
  }
  return 1;
}
message *dbus_connection_pop_message(void *bus) { (void)bus; return first < last ? &queue[first++] : NULL; }
void dbus_connection_close(void *bus) { (void)bus; say("close"); }
void dbus_connection_unref(void *bus) { (void)bus; say("let go"); }

uint32_t dbus_message_get_reply_serial(message *m) { return m->answers; }
uint32_t dbus_message_is_signal(message *m, const char *interface, const char *name) {
  return m->signal && !strcmp(interface, "org.freedesktop.portal.Settings") && !strcmp(name, m->signal);
}
void dbus_message_unref(message *m) { (void)m; }
uint32_t dbus_message_iter_init(message *m, iter *at) { at->at = m->has; return at->at != NULL; }
int dbus_message_iter_get_arg_type(iter *at) { return at->at->type; }
void dbus_message_iter_recurse(iter *at, iter *inside) { inside->at = at->at->inside; }
uint32_t dbus_message_iter_next(iter *at) { return (++at->at)->type != 0; }
void dbus_message_iter_get_basic(iter *at, void *to) {
  switch (at->at->type) {
    case 's': memcpy(to, &at->at->text, sizeof(char *)); break;
    case 'u': memcpy(to, &at->at->number, 4); break;
    case 'd': memcpy(to, &at->at->real, 8); break;
  }
}
