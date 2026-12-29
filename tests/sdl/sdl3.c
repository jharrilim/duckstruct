/* Stands in for SDL 3 in `window_calls_sdl` (tests/programs.rs), which loads it as the real
 * one: it says in the file `SDL_LOG` names what it's called with, and plays the events below.
 * With no screen, and no SDL installed, that checks what `window.c` makes of each. How it
 * declares SDL's structs is as SDL 3.4's headers do, for the fields that are used. */

#include <stdarg.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct { float x, y, w, h; } SDL_FRect;
typedef struct {
  uint32_t display, format;
  int w, h;
  float pixel_density, refresh_rate;
  int numerator, denominator;
  void *internal;
} SDL_DisplayMode;

static void say(const char *format, ...) {
  FILE *to = fopen(getenv("SDL_LOG"), "a");
  va_list args;
  va_start(args, format);
  vfprintf(to, format, args);
  va_end(args);
  fputc('\n', to);
  fclose(to);
}

/* Each event as its bytes: a field is put where SDL's headers have it. */
#define U8(at, v) event[at] = (v)
#define U16(at, v) do { uint16_t x = (v); memcpy(event + at, &x, 2); } while (0)
#define U32(at, v) do { uint32_t x = (v); memcpy(event + at, &x, 4); } while (0)
#define FLOAT(at, v) do { float x = (v); memcpy(event + at, &x, 4); } while (0)
#define EVENT(type, window) memset(event, 0, 128); U32(0, type); U32(16, window)
#define KEY(type, place, key, mod, down, repeat) \
  EVENT(type, 7); U32(24, place); U32(28, key); U16(32, mod); U8(36, down); U8(37, repeat)
#define DOWN(place, key, mod) KEY(0x300, place, key, mod, 1, 0)
#define UP(place, key, mod) KEY(0x301, place, key, mod, 0, 0)

#define COMPOSED(what, start) \
  EVENT(0x302, 7); { const char *text = what; memcpy(event + 24, &text, sizeof text); } U32(32, (uint32_t)(start))

static int windows[3];
static uint16_t mods;
/* The window the pointer is in, by its number. */
static int pointed;

/* How the screen is, by the variables `SDL_DENSITY` and `SDL_CONTENT`, and how big the window is. */
static int width = 640, height = 480;
static float moved_to = 1;
static float setting(const char *name) { return getenv(name) ? strtof(getenv(name), NULL) : 1; }

static bool turned;
/* The `n`th event, or false where a call of `events` finds no more. */
static bool nth(int n, uint8_t *event) {
  switch (n) {
    case 0: DOWN(80, 0x40000050u, 0); return true;  /* left */
    case 1: DOWN(229, 0x400000e5u, 0x2); return true; /* right shift */
    case 2: DOWN(20, 'q', 0x2); return true;
    case 3: KEY(0x300, 20, 'q', 0x2, 1, 1); return true;
    case 4: DOWN(88, 0x40000058u, 0xf00); return true; /* the number pad's Enter */
    case 5: return false;
    /* The layout has changed since it was pressed: it's still the same key. */
    case 6: UP(20, 'a', 0x40); return true;
    case 7: UP(80, 0x40000050u, 0x80); return true;
    case 8: EVENT(0x303, 7); { const char *text = "\xc3\xa9"; memcpy(event + 24, &text, sizeof text); } return true;
    case 9: EVENT(0x400, 7); FLOAT(28, 1.5f); FLOAT(32, 2.25f); return true;
    case 10: mods = 0x1; EVENT(0x401, 7); U8(24, 1); U8(25, 1); U8(26, 2); FLOAT(28, 3); FLOAT(32, 4); return true;
    case 11: EVENT(0x402, 7); U8(24, 3); U8(26, 1); FLOAT(28, 5); FLOAT(32, 6); return true;
    case 12: EVENT(0x403, 7); FLOAT(24, 0.5f); FLOAT(28, -1); FLOAT(36, 7); FLOAT(40, 8); return true;
    case 13: width = 800, height = 400; EVENT(0x206, 7); U32(20, 800); U32(24, 400); return true;
    case 14: EVENT(0x20d, 7); return true;
    case 15: EVENT(0x20f, 7); return true;
    case 16: EVENT(0x20e, 7); return true;
    case 17: EVENT(0x210, 8); return true; /* the other window's */
    case 18: EVENT(0x210, 99); return true; /* none's */
    case 19: EVENT(0x205, 7); return true; /* moved: not one that's told of */
    case 20: EVENT(0x1000, 0); return true;
    case 21: return false;
    case 22: EVENT(0x204, 7); return true; /* to be drawn again */
    case 23: EVENT(0x207, 7); U32(20, 800); return true; /* its pixels: as was told already */
    case 24: moved_to = 1.5f; EVENT(0x214, 7); return true; /* on a screen that's half as fine again */
    case 25: EVENT(0x100, 0); return true; /* quit, to both */
    case 26: return false;
    /* Something is composed, and becomes text. The keys meanwhile aren't the program's. */
    case 27: EVENT(0x302, 7); return true; /* nothing, and nothing was */
    case 28: COMPOSED("\xe3\x81\xab", 1); return true;
    case 29: DOWN(40, '\r', 0); return true;
    case 30: COMPOSED("\xe3\x81\xab\xe3\x81\xbb", -1); return true;
    case 31: EVENT(0x303, 7); { const char *text = "\xe6\x97\xa5"; memcpy(event + 24, &text, sizeof text); } return true;
    case 32: COMPOSED("", 0); return true;
    case 33: UP(40, '\r', 0); return true;
    case 34: COMPOSED("x", 0); return true;
    case 35: EVENT(0x20f, 7); return true;
    case 36: COMPOSED("y", 0); return true;
    case 37: pointed = 8; EVENT(0x20c, 8); return true;
    case 38: pointed = 7; EVENT(0x20c, 7); return true;
    case 39: return false;
    case 40: turned = true; EVENT(0x108, 0); return true; /* the system's look */
    case 41: EVENT(0x108, 0); return true; /* and again, with nothing changed */
    default: return false;
  }
}

/* Gamepads, with `SDL_PADS`, instead of all that. The number 40 is what's used, and 43 can't be opened. */
static int focused = 7;
static uint32_t held;
static int16_t axes[6];
#define PAD(type, id) EVENT(type, id)
#define PAD_BUTTON(down, id, b) \
  EVENT(down ? 0x651 : 0x652, id); U8(20, b); U8(21, down); if (id == 40) held = down ? held | 1u << b : held & ~(1u << b)
static bool nth_of_pads(int n, uint8_t *event) {
  EVENT(0x650, 40); /* an axis, which is asked for */
  if (getenv("SDL_NO_PADS")) return false;
  switch (n) {
    case 0: PAD(0x653, 40); return true;
    case 1: PAD(0x653, 40); return true; /* told of twice */
    case 2: PAD(0x653, 43); return true;
    case 3: return false;
    case 4: PAD_BUTTON(1, 40, 0); return true;
    case 5: axes[0] = 3000; axes[1] = 2000; axes[2] = -32768; return true; /* the first is at rest */
    case 6: PAD_BUTTON(1, 99, 0); return true; /* none's */
    case 7: return false;
    /* One pressed and let go of at once, and one that has no name. */
    case 8: PAD_BUTTON(1, 40, 1); return true;
    case 9: PAD_BUTTON(0, 40, 1); return true;
    case 10: PAD_BUTTON(1, 40, 20); return true;
    case 11: axes[5] = 15000; return true; /* nearly half way */
    case 12: return false;
    case 13: axes[5] = 32767; return true;
    case 14: return false;
    case 15: axes[5] = 15000; return true; /* still held */
    case 16: return false;
    case 17: axes[5] = 0; return true;
    case 18: return false;
    case 19: PAD(0x653, 41); return true;
    case 20: focused = 0; EVENT(0x20f, 7); return true;
    case 21: return false;
    /* Another in its place. */
    case 22: focused = 7; PAD(0x654, 40); return true;
    case 23: PAD(0x653, 42); return true;
    default: return false;
  }
}

bool SDL_PollEvent(void *event) {
  static int n;
  return getenv("SDL_PADS") ? nth_of_pads(n++, event) : nth(n++, event);
}

void *SDL_OpenGamepad(uint32_t id) {
  static uint32_t pads[4];
  say("open gamepad %u", id);
  if (id == 43) return NULL;
  pads[id - 40] = id;
  return &pads[id - 40];
}
void SDL_CloseGamepad(uint32_t *pad) { say("close gamepad %u", *pad); }
const char *SDL_GetGamepadName(uint32_t *pad) { return *pad == 40 ? "Pad 🎮" : *pad == 41 ? "Two" : NULL; }
bool SDL_GetGamepadButton(uint32_t *pad, int button) { return *pad == 40 && held >> button & 1; }
int16_t SDL_GetGamepadAxis(uint32_t *pad, int axis) { return *pad == 40 ? axes[axis] : 0; }
bool SDL_RumbleGamepad(uint32_t *pad, uint16_t strong, uint16_t weak, uint32_t ms) {
  say("rumble %u %u %u %u", *pad, strong, weak, ms);
  return *pad == 40;
}

const char *SDL_GetError(void) { return "the stand-in's error"; }
bool SDL_SetHint(const char *name, const char *value) { say("hint %s=%s", name, value); return true; }
bool SDL_Init(uint32_t flags) { say("init %x", flags); return !getenv(flags == 0x20 ? "SDL_NO_SCREEN" : "SDL_NO_PADS"); }
void SDL_Quit(void) { say("quit"); }
void SDL_QuitSubSystem(uint32_t flags) { say("quit %x", flags); }
uint32_t SDL_WasInit(uint32_t flags) { (void)flags; return 0; }
void *SDL_CreateWindow(const char *title, int w, int h, uint64_t flags) {
  static int made;
  say("window %d %s %dx%d %llx", made + 7, title, w, h, (unsigned long long)flags);
  windows[made] = made + 7;
  return &windows[made++];
}
void SDL_DestroyWindow(int *w) { say("destroy window %d", *w); }
uint32_t SDL_GetWindowID(int *w) { return (uint32_t)*w; }
/* As on X11, or the system in SDL_SYSTEM. */
uint32_t SDL_GetWindowProperties(int *w) { return (uint32_t)*w + 100; }
static bool is_there(const char *name) {
  const char *system = getenv("SDL_SYSTEM") ? getenv("SDL_SYSTEM") : "x11";
  return !strncmp(name, "SDL.window.", 11) && !strncmp(name + 11, system, strlen(system));
}
void *SDL_GetPointerProperty(uint32_t properties, const char *name, void *otherwise) {
  return is_there(name) ? (void *)(uintptr_t)(0x7f0000000000u + properties + (strstr(name, "display") ? 0x1000 : 0)) : otherwise;
}
int64_t SDL_GetNumberProperty(uint32_t properties, const char *name, int64_t otherwise) {
  return is_there(name) ? (int64_t)properties : otherwise;
}
bool SDL_GetWindowSize(int *window, int *w, int *h) { (void)window; *w = width; *h = height; return true; }
float SDL_GetWindowPixelDensity(int *w) { (void)w; return setting("SDL_DENSITY") * moved_to; }
float SDL_GetWindowDisplayScale(int *w) { return SDL_GetWindowPixelDensity(w) * setting("SDL_CONTENT"); }
bool SDL_GetWindowSizeInPixels(int *window, int *w, int *h) {
  *w = (int)((float)width * SDL_GetWindowPixelDensity(window));
  *h = (int)((float)height * SDL_GetWindowPixelDensity(window));
  return true;
}
/* It turns dark, or light with `SDL_DARK`. */
int SDL_GetSystemTheme(void) { return (getenv("SDL_DARK") != NULL) != turned ? 2 : 1; }
uint32_t SDL_GetPrimaryDisplay(void) { return 5; }
float SDL_GetDisplayContentScale(uint32_t display) { return display == 5 ? setting("SDL_CONTENT") : 0; }
bool SDL_SetWindowTitle(int *w, const char *title) { say("title %d %s", *w, title); return true; }
uint32_t SDL_GetDisplayForWindow(int *w) { (void)w; return 1; }
const SDL_DisplayMode *SDL_GetCurrentDisplayMode(uint32_t display) {
  static SDL_DisplayMode mode = {.refresh_rate = 200};
  return display == 1 ? &mode : NULL;
}
uint16_t SDL_GetModState(void) { return mods; }
bool SDL_StartTextInput(int *w) { say("typing %d", *w); return true; }
bool SDL_StopTextInput(int *w) { say("no typing %d", *w); return true; }
typedef struct { int x, y, w, h; } SDL_Rect;
bool SDL_SetTextInputArea(int *w, const SDL_Rect *at, int cursor) {
  say("typing %d at %d,%d %dx%d %d", *w, at->x, at->y, at->w, at->h, cursor);
  return true;
}
void *SDL_GetKeyboardFocus(void) { return focused ? &windows[focused - 7] : NULL; }
bool SDL_ShowWindow(int *w) { say("show %d", *w); return true; }
bool SDL_HideWindow(int *w) { say("hide %d", *w); return true; }
void *SDL_GetMouseFocus(void) { return pointed ? &windows[pointed - 7] : NULL; }
void *SDL_CreateSystemCursor(int shape) {
  static int cursors[12];
  say("cursor %d", shape);
  cursors[shape] = shape;
  return &cursors[shape];
}
bool SDL_SetCursor(int *cursor) { say("point %d", *cursor); return true; }
/* What another program put there: not all of it is UTF-8. */
static char *clipboard;
char *SDL_GetClipboardText(void) { say("clipboard"); return strdup(clipboard ? clipboard : "caf\xc3\xa9 \xff"); }
bool SDL_SetClipboardText(const char *text) {
  say("to the clipboard %s", text);
  free(clipboard);
  clipboard = strdup(text);
  return true;
}
void SDL_free(void *memory) { say("free"); free(memory); }
void *SDL_CreateRenderer(int *w, const char *name) { say("renderer %d %s", *w, name ? name : "any"); return w; }
void SDL_DestroyRenderer(int *r) { say("destroy renderer %d", *r); }
bool SDL_GetCurrentRenderOutputSize(int *r, int *w, int *h) { (void)r; *w = 800; *h = 401; return true; }
void *SDL_CreateTexture(int *r, uint32_t format, int access, int w, int h) {
  say("texture %d %x %d %dx%d", *r, format, access, w, h);
  return r;
}
void SDL_DestroyTexture(int *t) { say("destroy texture %d", *t); }
bool SDL_SetTextureBlendMode(int *t, uint32_t mode) { (void)t; say("blend %u", mode); return true; }
bool SDL_SetTextureScaleMode(int *t, int mode) { (void)t; say("scale %d", mode); return true; }
bool SDL_UpdateTexture(int *t, const void *rect, const uint8_t *p, int pitch) {
  (void)t;
  say("pixels %s %d %d,%d,%d,%d", rect ? "part" : "all", pitch, p[0], p[1], p[2], p[3]);
  return true;
}
bool SDL_SetRenderDrawColor(int *r, uint8_t red, uint8_t g, uint8_t b, uint8_t a) {
  (void)r;
  say("colour %d,%d,%d,%d", red, g, b, a);
  return true;
}
bool SDL_RenderClear(int *r) { (void)r; say("clear"); return true; }
bool SDL_RenderTexture(int *r, int *t, const SDL_FRect *from, const SDL_FRect *to) {
  (void)r, (void)t;
  say("draw %s at %g,%g %gx%g", from ? "part" : "all", to->x, to->y, to->w, to->h);
  return true;
}
bool SDL_RenderPresent(int *r) { say("present %d", *r); return true; }
