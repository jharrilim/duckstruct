/* The `window` module's leaves for programs compiled through LLVM (see
 * docs/design/window.md, and crates/codegen/src/llvm/window.rs, the program's side). Linked
 * into a program that uses `window`.
 *
 * - SDL 3 does what's different on each system. It's loaded when the first window is opened, by
 *   `sdl.c`, which goes before this. What it doesn't know of the user's preferences is `preferences.c`'s,
 *   between the two.
 * - Open windows are a table of slots. A handle is a slot's index plus 1, plus 65536
 *   times the slot's generation, which goes up each time the slot is freed: so 0 is never
 *   one, and a closed handle never names the window that takes its slot next.
 * - A slot has a queue of what has happened in its window. `gather` takes all that SDL has
 *   and puts each event in its window's queue. `next` takes one out, and `field` and `text`
 *   give its parts until the next `next`. The keys held down and the window's size are those
 *   as of the events taken out, so they always agree with what the program has been told.
 * - A hidden window is a slot with no SDL window. `send` fills its queue, and `show` keeps
 *   what was shown, for `shown`.
 * - Text that's still being composed with an input method is told of as it changes, and as empty
 *   once that's over, before the text it became. Keys pressed meanwhile are the input method's.
 * - The pointer has one shape, and each window its own: a window's is set as the pointer comes
 *   into it.
 * - A gamepad is the program's, and not a window's. Each window is told of them all, and of what's done with them while it has the
 *   keyboard: what SDL says of each is compared with what's in the window's queue already, once for each `gather`.
 * - SDL measures a window in units of its own: `per_unit` of them are one of the module's, and
 *   `scale` pixels are. A Mac's screen has 2 pixels to a unit of SDL's; on X11 one of SDL's is a
 *   pixel, and it's for programs to make what they show larger.
 * - Every number is a double. Strings and bytes from the program are counted blocks: a
 *   pointer to the payload, with the length 16 bytes before it. They're only read during the
 *   call. */

/* The program's side (window.rs): a new counted block holding a copy of `text`. */
extern void *ds_window_block(const char *text, int64_t length);

#define MAX_SLOTS 65536

/* ---- SDL ---- */

typedef struct SDL_Window SDL_Window;
typedef struct SDL_Renderer SDL_Renderer;
typedef struct SDL_Texture SDL_Texture;
typedef struct SDL_Cursor SDL_Cursor;
typedef struct SDL_Gamepad SDL_Gamepad;
typedef struct { int x, y, w, h; } SDL_Rect;
typedef struct { float x, y, w, h; } SDL_FRect;
typedef struct {
  uint32_t display, format;
  int w, h;
  float pixel_density, refresh_rate;
  int refresh_rate_numerator, refresh_rate_denominator;
  void *internal;
} SDL_DisplayMode;

/* An event. Each kind's struct starts with these. (They aren't a struct of their own, whose
 * size would be padded to 24 bytes, where the kinds' own fields start at 20.) */
#define OF_WINDOW \
  uint32_t type, reserved; \
  uint64_t timestamp; \
  uint32_t window
typedef struct { OF_WINDOW; } of_window;
typedef struct { OF_WINDOW; int32_t data1, data2; } window_event;
typedef struct {
  OF_WINDOW;
  uint32_t which, scancode, key;
  uint16_t mod, raw;
  bool down, repeat;
} key_event;
typedef struct { OF_WINDOW; const char *text; } text_event;
typedef struct { OF_WINDOW; const char *text; int32_t start, length; } editing_event;
typedef struct { OF_WINDOW; uint32_t which, state; float x, y, xrel, yrel; } motion_event;
typedef struct {
  OF_WINDOW;
  uint32_t which;
  uint8_t button;
  bool down;
  uint8_t clicks, padding;
  float x, y;
} button_event;
typedef struct {
  OF_WINDOW;
  uint32_t which;
  float x, y;
  uint32_t direction;
  float mouse_x, mouse_y;
} wheel_event;
/* A gamepad's have `which` where the others have the window. */
typedef struct { OF_WINDOW; uint8_t button; bool down; } pad_event;
typedef union {
  of_window of;
  window_event window;
  key_event key;
  text_event text;
  editing_event editing;
  motion_event motion;
  button_event button;
  wheel_event wheel;
  pad_event pad;
  uint8_t padding[128];
} SDL_Event;

enum {
  SDL_EVENT_QUIT = 0x100,
  SDL_EVENT_WINDOW_EXPOSED = 0x204,
  SDL_EVENT_WINDOW_RESIZED = 0x206,
  SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED = 0x207,
  SDL_EVENT_WINDOW_MOUSE_ENTER = 0x20c,
  SDL_EVENT_WINDOW_MOUSE_LEAVE = 0x20d,
  SDL_EVENT_WINDOW_FOCUS_GAINED = 0x20e,
  SDL_EVENT_WINDOW_FOCUS_LOST = 0x20f,
  SDL_EVENT_WINDOW_CLOSE_REQUESTED = 0x210,
  SDL_EVENT_WINDOW_DISPLAY_SCALE_CHANGED = 0x214,
  SDL_EVENT_KEY_DOWN = 0x300,
  SDL_EVENT_KEY_UP = 0x301,
  SDL_EVENT_TEXT_EDITING = 0x302,
  SDL_EVENT_TEXT_INPUT = 0x303,
  SDL_EVENT_MOUSE_MOTION = 0x400,
  SDL_EVENT_MOUSE_BUTTON_DOWN = 0x401,
  SDL_EVENT_MOUSE_BUTTON_UP = 0x402,
  SDL_EVENT_MOUSE_WHEEL = 0x403,
  SDL_EVENT_GAMEPAD_BUTTON_DOWN = 0x651,
  SDL_EVENT_GAMEPAD_BUTTON_UP = 0x652,
  SDL_EVENT_GAMEPAD_ADDED = 0x653,
  SDL_EVENT_GAMEPAD_REMOVED = 0x654,
};
#define SDL_INIT_VIDEO 0x20u
#define SDL_INIT_GAMEPAD 0x2000u
#define SDL_SYSTEM_THEME_DARK 2
#define SDL_WINDOW_HIDDEN 0x8ull
#define SDL_WINDOW_RESIZABLE 0x20ull
#define SDL_WINDOW_HIGH_PIXEL_DENSITY 0x2000ull
#define SDL_KMOD_SHIFT 0x3
#define SDL_KMOD_CTRL 0xc0
#define SDL_KMOD_ALT 0x300
#define SDL_KMOD_GUI 0xc00
#define SDL_TEXTUREACCESS_STREAMING 1
#define SDL_SCALEMODE_NEAREST 0
#define SDL_SCALEMODE_LINEAR 1
#define SDL_BLENDMODE_BLEND 1u
/* Red, green, blue and alpha, a byte each in that order, on a little-endian machine. */
#define SDL_PIXELFORMAT_RGBA32 0x16762004u

#define SDL_FUNCTIONS(X) \
  X(const char *, GetError, (void)) \
  X(bool, SetHint, (const char *name, const char *value)) \
  X(bool, Init, (uint32_t flags)) \
  X(void, Quit, (void)) \
  X(void, QuitSubSystem, (uint32_t flags)) \
  X(uint32_t, WasInit, (uint32_t flags)) \
  X(SDL_Window *, CreateWindow, (const char *title, int w, int h, uint64_t flags)) \
  X(void, DestroyWindow, (SDL_Window *window)) \
  X(uint32_t, GetWindowID, (SDL_Window *window)) \
  X(uint32_t, GetWindowProperties, (SDL_Window *window)) \
  X(void *, GetPointerProperty, (uint32_t properties, const char *name, void *otherwise)) \
  X(int64_t, GetNumberProperty, (uint32_t properties, const char *name, int64_t otherwise)) \
  X(bool, GetWindowSize, (SDL_Window *window, int *w, int *h)) \
  X(bool, GetWindowSizeInPixels, (SDL_Window *window, int *w, int *h)) \
  X(float, GetWindowPixelDensity, (SDL_Window *window)) \
  X(float, GetWindowDisplayScale, (SDL_Window *window)) \
  X(int, GetSystemTheme, (void)) \
  X(uint32_t, GetPrimaryDisplay, (void)) \
  X(float, GetDisplayContentScale, (uint32_t display)) \
  X(bool, SetWindowTitle, (SDL_Window *window, const char *title)) \
  X(uint32_t, GetDisplayForWindow, (SDL_Window *window)) \
  X(const SDL_DisplayMode *, GetCurrentDisplayMode, (uint32_t display)) \
  X(bool, PollEvent, (SDL_Event *event)) \
  X(uint16_t, GetModState, (void)) \
  X(bool, StartTextInput, (SDL_Window *window)) \
  X(bool, StopTextInput, (SDL_Window *window)) \
  X(bool, SetTextInputArea, (SDL_Window *window, const SDL_Rect *area, int cursor)) \
  X(bool, ShowWindow, (SDL_Window *window)) \
  X(bool, HideWindow, (SDL_Window *window)) \
  X(SDL_Window *, GetMouseFocus, (void)) \
  X(SDL_Window *, GetKeyboardFocus, (void)) \
  X(SDL_Gamepad *, OpenGamepad, (uint32_t id)) \
  X(void, CloseGamepad, (SDL_Gamepad *pad)) \
  X(const char *, GetGamepadName, (SDL_Gamepad *pad)) \
  X(bool, GetGamepadButton, (SDL_Gamepad *pad, int button)) \
  X(int16_t, GetGamepadAxis, (SDL_Gamepad *pad, int axis)) \
  X(bool, RumbleGamepad, (SDL_Gamepad *pad, uint16_t strong, uint16_t weak, uint32_t ms)) \
  X(SDL_Cursor *, CreateSystemCursor, (int shape)) \
  X(bool, SetCursor, (SDL_Cursor *cursor)) \
  X(char *, GetClipboardText, (void)) \
  X(bool, SetClipboardText, (const char *text)) \
  X(void, free, (void *memory)) \
  X(SDL_Renderer *, CreateRenderer, (SDL_Window *window, const char *name)) \
  X(void, DestroyRenderer, (SDL_Renderer *renderer)) \
  X(bool, GetCurrentRenderOutputSize, (SDL_Renderer *renderer, int *w, int *h)) \
  X(SDL_Texture *, CreateTexture, (SDL_Renderer *r, uint32_t format, int access, int w, int h)) \
  X(void, DestroyTexture, (SDL_Texture *texture)) \
  X(bool, SetTextureBlendMode, (SDL_Texture *texture, uint32_t mode)) \
  X(bool, SetTextureScaleMode, (SDL_Texture *texture, int mode)) \
  X(bool, UpdateTexture, (SDL_Texture *texture, const void *rect, const void *pixels, int pitch)) \
  X(bool, SetRenderDrawColor, (SDL_Renderer *r, uint8_t red, uint8_t g, uint8_t b, uint8_t a)) \
  X(bool, RenderClear, (SDL_Renderer *renderer)) \
  X(bool, RenderTexture, (SDL_Renderer *r, SDL_Texture *t, const SDL_FRect *from, const SDL_FRect *to)) \
  X(bool, RenderPresent, (SDL_Renderer *renderer))

static struct {
#define FIELD(gives, name, takes) gives(*name) takes;
  SDL_FUNCTIONS(FIELD)
#undef FIELD
} sdl;

/* ---- Windows ---- */

/* What happened, as the module's `__event` reads it, and what `a` to `e` are for each. */
enum kind {
  NOTHING,
  KEY_DOWN,       /* key, held, repeat; and `place`, which key of the keyboard it is */
  KEY_UP,         /* key, held; and `place` */
  TEXT,           /* `text` */
  POINTER_MOVED,  /* x, y */
  POINTER_DOWN,   /* x, y, button, held, clicks */
  POINTER_UP,     /* x, y, button, held */
  SCROLL,         /* x, y, dx, dy, held */
  RESIZED,        /* width, height */
  FOCUS,          /* whether it has it */
  CLOSE_REQUESTED,
  POINTER_LEFT,
  RESCALED,       /* scale */
  COMPOSING,      /* `text`; and where the caret is in it, or -1 for its end */
  ASKED,          /* what, and two numbers for it; `text` is the node's id, and a text for it (window.ds) */
  PREFERENCES_CHANGED, /* the fields of `preferences` */
  PAD_CONNECTED,  /* which gamepad; `text` is its name */
  PAD_DISCONNECTED, /* which */
  PAD_DOWN,       /* which, button */
  PAD_UP,         /* which, button */
  PAD_MOVED,      /* which, axis, and to where */
};
/* The shapes the pointer can have: SDL's numbers for the first of its own. */
#define CURSORS 12
enum held { SHIFT = 1, CTRL = 2, ALT = 4, META = 8 };

/* How big a window is, in the module's units and in pixels, and how many pixels are in a unit. */
typedef struct { double w, h, scale, pixels_w, pixels_h; } measures;

/* How the user has the system set: whether dark, whether with more contrast, and how much larger text is. SDL only
 * knows the first, and preferences.c the others. */
typedef struct { double dark, high_contrast, text_scale; } preferences;

/* Gamepads are numbered from 1, each with the first number that's free. Its buttons are SDL's first ones, and its two triggers,
 * which SDL only has as axes: they're down from half way, until they're a little less than that. */
#define PADS 16
#define SDL_BUTTONS 26
#define LEFT_TRIGGER 28
#define BUTTONS 30
#define AXES 6
#define TRIGGER_AXIS 4
/* How far from its middle a stick can be at rest. */
#define REST 0.15
typedef struct {
  uint32_t id;   /* SDL's for it, or 0 when there's none */
  uint32_t held; /* a bit for each button */
  double axes[AXES];
  char *name;    /* malloc'd, or NULL; only of those as of the events taken out */
  int64_t name_length;
} gamepad;

#define FIELDS 5
typedef struct {
  enum kind kind;
  double fields[FIELDS];
  measures size; /* of a window of SDL's that has another; or all 0 */
  int64_t place;
  char *text; /* malloc'd, or NULL */
  int64_t text_length;
} event;

/* A key held down: which of the keyboard's, and what it was when pressed. */
typedef struct { int64_t place; double key; } pressed;

typedef struct {
  int open;
  int64_t gen;
  SDL_Window *window; /* these are NULL for a hidden window */
  SDL_Renderer *renderer;
  SDL_Texture *texture; /* what was shown last */
  int texture_w, texture_h;
  int smooth;
  uint32_t id;
  int out_of_sight; /* since the program hid it */
  int composing;    /* as of the events put in */
  int cursor;       /* the pointer's shape in it */
  double per_unit;
  int has_text_scaled; /* on X11, where `per_unit` has how much larger text is in it */
  measures size;   /* as of the events taken out */
  measures latest; /* as of those put in */
  preferences preferred, latest_preferred; /* the same */
  gamepad pads[PADS], latest_pads[PADS];
  event *queue; /* a ring */
  int64_t first, waiting, room;
  event now; /* what `next` took out last */
  pressed *down;
  int64_t down_count, down_room;
  char *shown; /* what a hidden window was shown last */
  int64_t shown_length;
  double shown_w, shown_h;
  char *copied; /* a hidden window's clipboard, which is its own */
  int64_t copied_length;
  char *described; /* what it was said to have in it: a hidden window's, or once `keeps` */
  int64_t described_length, descriptions; /* and how many times it was */
  int keeps;
  double due, last; /* when the next frame starts and the last one did, in milliseconds */
} slot;

static PER_LOOP slot *slots;
static PER_LOOP int64_t slot_count;
static PER_LOOP int exit_set;

/* SDL's windows are for the program's first thread only, which macOS insists on. */
static int started;
/* Those that are connected, by their numbers, and whether SDL can tell. */
static struct { SDL_Gamepad *pad; uint32_t id; } plugged[PADS];
static int has_pads;

static slot *find(double handle) {
  int64_t h = (int64_t)handle;
  int64_t i = h % MAX_SLOTS - 1;
  if (h <= 0 || i < 0 || i >= slot_count) return NULL;
  slot *s = &slots[i];
  return s->open && s->gen == h / MAX_SLOTS ? s : NULL;
}

static void release(slot *s) {
  if (s->texture) sdl.DestroyTexture(s->texture);
  if (s->renderer) sdl.DestroyRenderer(s->renderer);
  if (s->window) sdl.DestroyWindow(s->window);
  for (int64_t i = 0; i < s->waiting; i++) free(s->queue[(s->first + i) % s->room].text);
  free(s->queue);
  free(s->now.text);
  free(s->down);
  free(s->shown);
  free(s->copied);
  free(s->described);
  for (int i = 0; i < PADS; i++) free(s->pads[i].name);
  int64_t gen = s->gen + 1;
  memset(s, 0, sizeof(slot));
  s->gen = gen;
}

static void close_all(void) {
  for (int64_t i = 0; i < slot_count; i++)
    if (slots[i].open) release(&slots[i]);
  free(slots);
  slots = NULL;
  slot_count = 0;
  free(message);
  message = NULL;
}

static void at_exit(void) {
  close_all();
  if (started && on_first_thread()) {
    /* (`audio.c` may still have SDL open.) */
    stop_wishing();
    if (has_pads) sdl.QuitSubSystem(SDL_INIT_GAMEPAD);
    has_pads = 0;
    sdl.QuitSubSystem(SDL_INIT_VIDEO);
    if (!sdl.WasInit(0)) sdl.Quit();
  }
  started = 0;
}

#ifdef DS_THREADS
/* `thread.c`'s: a thread's function has returned, and what it opened and didn't close is. */
void ds_window_over(void) { close_all(); }
#endif

static double whole(double n) { return n < 1 ? 1 : (double)(int64_t)(n + 0.5); }

/* A window of `w` by `h` units, each `scale` pixels large. */
static measures sized(double w, double h, double scale) {
  if (!(scale > 0)) scale = 1;
  return (measures){w, h, scale, whole(w * scale), whole(h * scale)};
}

/* A free slot's handle, with the window `w` by `h`; or 0. */
static double add(double w, double h, double scale) {
  int64_t i = 0;
  while (i < slot_count && slots[i].open) i++;
  /* The last index would make a handle's remainder 0. */
  if (i >= MAX_SLOTS - 1) return fail(FAILED, "too many open windows");
  if (i == slot_count) {
    slots = must(realloc(slots, (size_t)(slot_count + 1) * sizeof(slot)));
    memset(&slots[slot_count++], 0, sizeof(slot));
  }
  if (!exit_set) {
    exit_set = 1;
    atexit(at_exit);
  }
  slots[i].open = 1;
  slots[i].per_unit = 1;
  slots[i].size = slots[i].latest = sized(w, h, scale);
  slots[i].preferred = slots[i].latest_preferred = (preferences){0, 0, 1};
  return (double)(slots[i].gen * MAX_SLOTS + i + 1);
}

/* Whether the user's locale can write any text. In one that can't, as C, X11 gives SDL no text for what's
 * being composed, which SDL up to 3.4 at least crashes on. The input method shows it itself there. */
static int locale_has_utf8(void) {
#ifdef __APPLE__
  return 1;
#else
  locale_t users = newlocale(LC_CTYPE_MASK, "", (locale_t)0);
  if (!users) return 0;
  int has = !strcmp(nl_langinfo_l(CODESET, users), "UTF-8");
  freelocale(users);
  return has;
#endif
}

/* Loads SDL and starts it, the first time. */
static int start(void) {
  if (started) return 1;
  if (!on_first_thread()) {
    fail(FAILED, "a window can only be opened by the program's first thread");
    return 0;
  }
  static void *library;
  if (!library) library = load();
  if (!library) return 0;
#define LOAD(gives, name, takes) \
  if (!(*(void **)&sdl.name = dlsym(library, "SDL_" #name))) { \
    fail(NO_SDL, "the SDL 3 that was found is too old: it has no SDL_" #name); \
    return 0; \
  }
  SDL_FUNCTIONS(LOAD)
#undef LOAD
  /* Ctrl-C still ends the program, or goes to `os::on_signal`. */
  sdl.SetHint("SDL_NO_SIGNAL_HANDLERS", "1");
  /* Closing the only window says so once, not once more as a wish to quit. */
  sdl.SetHint("SDL_QUIT_ON_LAST_WINDOW_CLOSE", "0");
  /* The number pad's keys are those it stands for, and a letter's is Latin. */
  sdl.SetHint("SDL_KEYCODE_OPTIONS", "hide_numpad,french_numbers,latin_letters");
  /* What's being composed comes as events, for the program to show where it goes. */
  if (locale_has_utf8()) sdl.SetHint("SDL_IME_IMPLEMENTED_UI", "composition");
  if (!sdl.Init(SDL_INIT_VIDEO)) {
    fail(FAILED, sdl.GetError());
    return 0;
  }
  started = 1;
  /* (A program does without them where they can't be had.) */
  has_pads = sdl.Init(SDL_INIT_GAMEPAD);
  return 1;
}

/* How big SDL says the window is now. */
static measures measure(slot *s) {
  measures now = s->latest;
  double scale = sdl.GetWindowDisplayScale(s->window), density = sdl.GetWindowPixelDensity(s->window);
  if (!(scale > 0)) scale = 1;
  if (!(density > 0)) density = 1;
  s->per_unit = scale / density;
  int w, h;
  if (sdl.GetWindowSize(s->window, &w, &h))
    now = sized(whole(w / s->per_unit), whole(h / s->per_unit), scale);
  if (sdl.GetWindowSizeInPixels(s->window, &w, &h)) {
    now.pixels_w = w;
    now.pixels_h = h;
  }
  return now;
}

static preferences preferences_now(slot *s) {
  wishes also = wished();
  return (preferences){sdl.GetSystemTheme() == SDL_SYSTEM_THEME_DARK, also.high_contrast, s->has_text_scaled ? 1 : also.text_scale};
}

double ds_window_open(const char *title, double w, double h, double resizable, double visible) {
  if (!start()) return 0;
  double handle = add(w, h, 1);
  slot *s = find(handle);
  if (!s) return 0;
  /* It opens on the main screen, unless the user or the system has it otherwise. */
  double by = sdl.GetDisplayContentScale(sdl.GetPrimaryDisplay());
  if (!(by > 0)) by = 1;
  s->window = sdl.CreateWindow(title, (int)whole(w * by), (int)whole(h * by),
                               SDL_WINDOW_HIGH_PIXEL_DENSITY |
                                   (resizable != 0 ? SDL_WINDOW_RESIZABLE : 0) |
                                   (visible != 0 ? 0 : SDL_WINDOW_HIDDEN));
  s->out_of_sight = visible == 0;
  if (s->window) s->renderer = sdl.CreateRenderer(s->window, NULL);
  if (!s->renderer) {
    fail(FAILED, sdl.GetError());
    release(s);
    return 0;
  }
  s->id = sdl.GetWindowID(s->window);
  s->size = s->latest = measure(s);
  /* A desktop has X11 programs make text larger by what it says a screen's dots are, which SDL takes for its scale. */
  s->has_text_scaled = sdl.GetNumberProperty(sdl.GetWindowProperties(s->window), "SDL.window.x11.window", 0) != 0;
  s->preferred = s->latest_preferred = preferences_now(s);
  return handle;
}

double ds_window_hidden(double w, double h, double scale) { return add(w, h, scale); }

double ds_window_why(void) { return why; }

void *ds_window_message(void) {
  const char *m = message ? message : "";
  return ds_window_block(m, (int64_t)strlen(m));
}

/* 1 if it was open. */
double ds_window_close(double handle) {
  slot *s = find(handle);
  if (!s) return 0;
  release(s);
  return 1;
}

double ds_window_is_open(double handle) { return find(handle) != NULL; }

/* ---- What happens in them ---- */

/* A new event at the back of the window's queue. */
static event *put(slot *s, enum kind kind) {
  if (s->waiting == s->room) {
    int64_t room = s->room ? s->room * 2 : 16;
    event *queue = must(malloc((size_t)room * sizeof(event)));
    for (int64_t i = 0; i < s->waiting; i++) queue[i] = s->queue[(s->first + i) % s->room];
    free(s->queue);
    s->queue = queue;
    s->first = 0;
    s->room = room;
  }
  event *e = &s->queue[(s->first + s->waiting++) % s->room];
  memset(e, 0, sizeof(event));
  e->kind = kind;
  return e;
}

static void set_text(event *e, const char *text, int64_t length) {
  e->text = must(malloc((size_t)length + 1));
  memcpy(e->text, text, (size_t)length);
  e->text_length = length;
}

static double held_of(uint16_t mod) {
  return (mod & SDL_KMOD_SHIFT ? SHIFT : 0) | (mod & SDL_KMOD_CTRL ? CTRL : 0) |
         (mod & SDL_KMOD_ALT ? ALT : 0) | (mod & SDL_KMOD_GUI ? META : 0);
}

/* A key as SDL numbers it, with the right one of two (Shift, Ctrl, Alt, the system's) as the
 * left, and the number pad's Enter as Enter. */
static double key_of(uint32_t key) {
  if (key >= 0x400000e4u && key <= 0x400000e7u) return key - 4;
  return key == 0x40000058u ? '\r' : key;
}

/* Draws what was shown last: as large as fits with its shape kept, in the middle, on black. */
static int draw(slot *s) {
  int w, h;
  if (s->out_of_sight) return s->texture != NULL; /* It is once it's seen again. */
  if (!s->texture || !sdl.GetCurrentRenderOutputSize(s->renderer, &w, &h)) return 0;
  double across = (double)w / s->texture_w, down = (double)h / s->texture_h;
  double by = across < down ? across : down;
  int to_w = (int)(s->texture_w * by + 0.5), to_h = (int)(s->texture_h * by + 0.5);
  SDL_FRect to = {(float)((w - to_w) / 2), (float)((h - to_h) / 2), (float)to_w, (float)to_h};
  sdl.SetRenderDrawColor(s->renderer, 0, 0, 0, 255);
  sdl.RenderClear(s->renderer);
  /* Enlarged as squares, a pixel of the window can be right between two of the image's: at 500
   * rows for 240, say. Which it gets is then a matter of rounding, and isn't the same all along
   * the row. A sliver less of the image, from its top left, puts none of them in between. */
  const float sliver = 1 / 64.0f;
  SDL_FRect from = {sliver, sliver, (float)s->texture_w - sliver, (float)s->texture_h - sliver};
  sdl.RenderTexture(s->renderer, s->texture, s->smooth ? NULL : &from, &to);
  return sdl.RenderPresent(s->renderer);
}

static slot *of_id(uint32_t id) {
  for (int64_t i = 0; i < slot_count; i++)
    if (slots[i].open && slots[i].window && slots[i].id == id) return &slots[i];
  return NULL;
}

/* The window may be another size, or on another screen. SDL has an event for each part of that, and
 * a few of them may wait at once: the first here tells of it all. */
static void remeasure(slot *s) {
  measures was = s->latest, now = s->latest = measure(s);
  if (now.scale != was.scale) {
    event *e = put(s, RESCALED);
    e->fields[0] = now.scale;
    e->size = now;
    if (now.w == was.w && now.h == was.h) return;
  } else if (!memcmp(&now, &was, sizeof now)) {
    return;
  }
  event *e = put(s, RESIZED);
  e->fields[0] = now.w;
  e->fields[1] = now.h;
  e->size = now;
}

/* What's being composed is `text` now, or nothing any more. */
static void compose(slot *s, const char *text, int caret) {
  if (!*text && !s->composing) return;
  s->composing = *text != 0;
  event *e = put(s, COMPOSING);
  e->fields[0] = caret;
  set_text(e, text, (int64_t)strlen(text));
}

/* The pointer looks as `s` has it. SDL makes each shape once, and frees them as it ends. */
static int use_cursor(slot *s) {
  static SDL_Cursor *cursors[CURSORS];
  SDL_Cursor **cursor = &cursors[s->cursor];
  if (!*cursor) *cursor = sdl.CreateSystemCursor(s->cursor);
  return *cursor && sdl.SetCursor(*cursor);
}

/* ---- Gamepads ---- */

static event *put_pad(slot *s, enum kind kind, int i) {
  event *e = put(s, kind);
  e->fields[0] = i + 1;
  return e;
}

static void press_pad(slot *s, int i, int button, int down) {
  gamepad *pad = &s->latest_pads[i];
  uint32_t bit = 1u << button;
  if (down == ((pad->held & bit) != 0)) return;
  pad->held ^= bit;
  put_pad(s, down ? PAD_DOWN : PAD_UP, i)->fields[1] = button;
}

/* What the window is to have been told of a gamepad: what's not as it was is put in its queue. */
static void tell_pad(slot *s, int i, const gamepad *now) {
  gamepad *was = &s->latest_pads[i];
  for (int b = 0; b < BUTTONS; b++) press_pad(s, i, b, (now->held >> b) & 1);
  for (int a = 0; a < AXES; a++) {
    if (now->axes[a] == was->axes[a]) continue;
    was->axes[a] = now->axes[a];
    event *e = put_pad(s, PAD_MOVED, i);
    e->fields[1] = a;
    e->fields[2] = now->axes[a];
  }
}

/* The window knows which gamepad has this number, or that none has. */
static void meet_pad(slot *s, int i) {
  gamepad *was = &s->latest_pads[i];
  if (was->id == plugged[i].id) return;
  if (was->id) {
    tell_pad(s, i, &(gamepad){0});
    put_pad(s, PAD_DISCONNECTED, i);
  }
  if ((was->id = plugged[i].id)) {
    const char *name = sdl.GetGamepadName(plugged[i].pad);
    if (!name) name = "";
    set_text(put_pad(s, PAD_CONNECTED, i), name, (int64_t)strlen(name));
  }
}

/* No stick comes back to just the middle: near it is the middle, and what's left goes from there to 1. */
static void settle_stick(double *x, double *y) {
  double far = __builtin_sqrt(*x * *x + *y * *y);
  double to = far > REST ? (far - REST) / (1 - REST) : 0;
  if (to > 1) to = 1;
  *x = to > 0 ? *x * to / far : 0;
  *y = to > 0 ? *y * to / far : 0;
}

static gamepad read_pad(int i, uint32_t held) {
  SDL_Gamepad *pad = plugged[i].pad;
  gamepad now = {0};
  for (int b = 0; b < SDL_BUTTONS; b++)
    if (sdl.GetGamepadButton(pad, b)) now.held |= 1u << b;
  for (int a = 0; a < AXES; a++) {
    double at = sdl.GetGamepadAxis(pad, a);
    now.axes[a] = at < 0 ? at / 32768 : at / 32767;
  }
  settle_stick(&now.axes[0], &now.axes[1]);
  settle_stick(&now.axes[2], &now.axes[3]);
  for (int t = 0; t < 2; t++) {
    uint32_t bit = 1u << (LEFT_TRIGGER + t);
    if (now.axes[TRIGGER_AXIS + t] >= (held & bit ? 0.4 : 0.5)) now.held |= bit;
  }
  return now;
}

/* All that's happened with them, once SDL's events are taken. One without the keyboard has them at rest. */
static void tell_pads(slot *s) {
  int has_keys = sdl.GetKeyboardFocus() == s->window;
  for (int i = 0; i < PADS; i++) {
    meet_pad(s, i);
    if (!plugged[i].id) continue;
    gamepad now = {0};
    if (has_keys) now = read_pad(i, s->latest_pads[i].held);
    tell_pad(s, i, &now);
  }
}

static void take_pad(const SDL_Event *from) {
  uint32_t id = from->pad.window;
  int i = 0;
  if (from->of.type == SDL_EVENT_GAMEPAD_ADDED) {
    for (int j = 0; j < PADS; j++)
      if (plugged[j].id == id) return;
    while (i < PADS && plugged[i].id) i++;
    if (i == PADS || !(plugged[i].pad = sdl.OpenGamepad(id))) return;
    plugged[i].id = id;
    return;
  }
  while (i < PADS && plugged[i].id != id) i++;
  if (i == PADS) return;
  if (from->of.type == SDL_EVENT_GAMEPAD_REMOVED) {
    sdl.CloseGamepad(plugged[i].pad);
    plugged[i].pad = NULL;
    plugged[i].id = 0;
    return;
  }
  /* One pressed and let go of since the last time isn't held by now, so `tell_pads` alone would miss it. */
  SDL_Window *window = sdl.GetKeyboardFocus();
  slot *s = window ? of_id(sdl.GetWindowID(window)) : NULL;
  if (!s || from->pad.button >= SDL_BUTTONS) return;
  meet_pad(s, i);
  press_pad(s, i, from->pad.button, from->pad.down);
}

/* Keeps `pads` as they are after `e`. */
static void hold_pad(slot *s, const event *e) {
  double which = e->fields[0], part = e->fields[1];
  if (!(which >= 1 && which <= PADS)) return;
  gamepad *pad = &s->pads[(int)which - 1];
  if (e->kind == PAD_CONNECTED || e->kind == PAD_DISCONNECTED) {
    free(pad->name);
    *pad = (gamepad){0};
    if (e->kind == PAD_DISCONNECTED) return;
    pad->id = 1;
    pad->name = must(malloc((size_t)e->text_length + 1));
    memcpy(pad->name, e->text, (size_t)e->text_length);
    pad->name_length = e->text_length;
    return;
  }
  if (!pad->id || !(part >= 0)) return;
  if (e->kind == PAD_MOVED) {
    if (part < AXES) pad->axes[(int)part] = e->fields[2];
  } else if (part < BUTTONS) {
    uint32_t bit = 1u << (int)part;
    pad->held = e->kind == PAD_DOWN ? pad->held | bit : pad->held & ~bit;
  }
}

/* A gamepad the window has, as of the events taken out; or NULL. */
static gamepad *pad_of(slot *s, double which) {
  if (!s || !(which >= 1 && which <= PADS)) return NULL;
  gamepad *pad = &s->pads[(int)which - 1];
  return pad->id ? pad : NULL;
}

/* With `part` 0, whether there's one with that number; then what's held of it, as bits; and then its axes. */
double ds_window_pad(double handle, double which, double part) {
  gamepad *pad = pad_of(find(handle), which);
  if (!pad) return 0;
  int i = (int)part;
  return i == 0 ? 1 : i == 1 ? pad->held : i >= 2 && i < 2 + AXES ? pad->axes[i - 2] : 0;
}

void *ds_window_pad_name(double handle, double which) {
  gamepad *pad = pad_of(find(handle), which);
  return pad ? ds_window_block(pad->name, pad->name_length) : ds_window_block("", 0);
}

static uint16_t strength(double of) { return of > 0 ? (uint16_t)((of < 1 ? of : 1) * 65535) : 0; }

double ds_window_rumble(double handle, double which, double strong, double weak, double ms) {
  slot *s = find(handle);
  if (!pad_of(s, which)) return 0;
  if (!s->window) return 1;
  SDL_Gamepad *pad = plugged[(int)which - 1].pad;
  uint32_t length = ms > 0 ? (uint32_t)(ms < 60000 ? ms : 60000) : 0;
  return pad && sdl.RumbleGamepad(pad, strength(strong), strength(weak), length);
}

/* Puts one of SDL's events in its window's queue, if it's one the module tells of. */
static void take(const SDL_Event *from) {
  if (from->of.type == SDL_EVENT_QUIT) {
    /* Cmd-Q, say, which is for all of them. */
    for (int64_t i = 0; i < slot_count; i++)
      if (slots[i].open && slots[i].window) put(&slots[i], CLOSE_REQUESTED);
    return;
  }
  if (from->of.type >= SDL_EVENT_GAMEPAD_BUTTON_DOWN && from->of.type <= SDL_EVENT_GAMEPAD_REMOVED) {
    take_pad(from);
    return;
  }
  if (from->of.type < SDL_EVENT_WINDOW_EXPOSED || from->of.type > SDL_EVENT_MOUSE_WHEEL) return;
  slot *s = of_id(from->of.window);
  if (!s) return;
  event *e;
  switch (from->of.type) {
    case SDL_EVENT_WINDOW_EXPOSED: draw(s); break;
    case SDL_EVENT_WINDOW_RESIZED:
    case SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED:
    case SDL_EVENT_WINDOW_DISPLAY_SCALE_CHANGED: remeasure(s); break;
    case SDL_EVENT_WINDOW_MOUSE_ENTER: use_cursor(s); break;
    case SDL_EVENT_WINDOW_MOUSE_LEAVE: put(s, POINTER_LEFT); break;
    case SDL_EVENT_WINDOW_FOCUS_GAINED: put(s, FOCUS)->fields[0] = 1; break;
    case SDL_EVENT_WINDOW_FOCUS_LOST:
      compose(s, "", 0);
      put(s, FOCUS);
      break;
    case SDL_EVENT_WINDOW_CLOSE_REQUESTED: put(s, CLOSE_REQUESTED); break;
    case SDL_EVENT_KEY_DOWN:
    case SDL_EVENT_KEY_UP:
      /* On a Mac these come here too. */
      if (from->key.down && s->composing) break;
      e = put(s, from->key.down ? KEY_DOWN : KEY_UP);
      e->fields[0] = key_of(from->key.key);
      e->fields[1] = held_of(from->key.mod);
      e->fields[2] = from->key.repeat;
      e->place = from->key.scancode;
      break;
    case SDL_EVENT_TEXT_EDITING:
      if (from->editing.text) compose(s, from->editing.text, from->editing.start);
      break;
    case SDL_EVENT_TEXT_INPUT:
      compose(s, "", 0);
      if (from->text.text)
        set_text(put(s, TEXT), from->text.text, (int64_t)strlen(from->text.text));
      break;
    case SDL_EVENT_MOUSE_MOTION:
      e = put(s, POINTER_MOVED);
      e->fields[0] = from->motion.x / s->per_unit;
      e->fields[1] = from->motion.y / s->per_unit;
      break;
    case SDL_EVENT_MOUSE_BUTTON_DOWN:
    case SDL_EVENT_MOUSE_BUTTON_UP:
      e = put(s, from->button.down ? POINTER_DOWN : POINTER_UP);
      e->fields[0] = from->button.x / s->per_unit;
      e->fields[1] = from->button.y / s->per_unit;
      e->fields[2] = from->button.button;
      e->fields[3] = held_of(sdl.GetModState());
      e->fields[4] = from->button.clicks;
      break;
    case SDL_EVENT_MOUSE_WHEEL:
      e = put(s, SCROLL);
      e->fields[0] = from->wheel.mouse_x / s->per_unit;
      e->fields[1] = from->wheel.mouse_y / s->per_unit;
      e->fields[2] = from->wheel.x;
      e->fields[3] = from->wheel.y;
      e->fields[4] = held_of(sdl.GetModState());
      break;
    default: break;
  }
}

/* How many events wait in the window's queue, with all that has happened by now. */
double ds_window_gather(double handle) {
  slot *s = find(handle);
  if (!s) return 0;
  if (s->window) {
    SDL_Event from;
    while (sdl.PollEvent(&from)) take(&from);
    if (has_pads) tell_pads(s);
    preferences now = preferences_now(s);
    if (memcmp(&now, &s->latest_preferred, sizeof now)) {
      s->latest_preferred = now;
      memcpy(put(s, PREFERENCES_CHANGED)->fields, &now, sizeof now);
    }
  }
  return (double)s->waiting;
}

/* Keeps `down` as it is after `e`, whose key is what it was when it was pressed: a layout
 * changed meanwhile doesn't leave a key held for ever. */
static void press(slot *s, event *e) {
  int64_t i = 0;
  while (i < s->down_count && s->down[i].place != e->place) i++;
  int was = i < s->down_count;
  if (was) e->fields[0] = s->down[i].key;
  if (e->kind == KEY_UP) {
    if (was) s->down[i] = s->down[--s->down_count];
    return;
  }
  if (was) return;
  if (s->down_count == s->down_room) {
    s->down_room = s->down_room ? s->down_room * 2 : 8;
    s->down = must(realloc(s->down, (size_t)s->down_room * sizeof(pressed)));
  }
  s->down[s->down_count++] = (pressed){e->place, e->fields[0]};
}

/* The next event's kind, or 0 when none waits. */
double ds_window_next(double handle) {
  slot *s = find(handle);
  if (!s || !s->waiting) return NOTHING;
  free(s->now.text);
  s->now = s->queue[s->first];
  s->first = (s->first + 1) % s->room;
  s->waiting--;
  event *e = &s->now;
  if (e->kind == KEY_DOWN || e->kind == KEY_UP) press(s, e);
  if (e->kind == FOCUS && !e->fields[0]) s->down_count = 0;
  if (e->kind >= PAD_CONNECTED && e->kind <= PAD_MOVED) hold_pad(s, e);
  if (e->kind == PREFERENCES_CHANGED) memcpy(&s->preferred, e->fields, sizeof(preferences));
  if (e->size.scale > 0) s->size = e->size;
  else if (e->kind == RESIZED) s->size = sized(e->fields[0], e->fields[1], s->size.scale);
  else if (e->kind == RESCALED) s->size = sized(s->size.w, s->size.h, e->fields[0]);
  return e->kind;
}

double ds_window_field(double handle, double which) {
  slot *s = find(handle);
  int i = (int)which;
  return s && i >= 0 && i < FIELDS ? s->now.fields[i] : 0;
}

void *ds_window_text(double handle) {
  slot *s = find(handle);
  if (!s || !s->now.text) return ds_window_block("", 0);
  return ds_window_block(s->now.text, s->now.text_length);
}

double ds_window_send(double handle, double kind, double a, double b, double c, double d, double e,
                      const char *text) {
  slot *s = find(handle);
  if (!s) return 0;
  event *sent = put(s, (enum kind)(int)kind);
  const double fields[FIELDS] = {a, b, c, d, e};
  memcpy(sent->fields, fields, sizeof fields);
  /* None of the keyboard's own keys, which are numbered from 0. */
  sent->place = -1 - (int64_t)a;
  if (sent->kind == TEXT || sent->kind == COMPOSING || sent->kind == ASKED || sent->kind == PAD_CONNECTED) set_text(sent, text, length_of(text));
  return 1;
}

double ds_window_down(double handle, double key) {
  slot *s = find(handle);
  if (!s) return 0;
  for (int64_t i = 0; i < s->down_count; i++)
    if (s->down[i].key == key) return 1;
  return 0;
}

/* 1 has the window give text as it's typed. */
double ds_window_typing(double handle, double on) {
  slot *s = find(handle);
  if (!s) return 0;
  if (!s->window) return 1;
  if (on != 0) return sdl.StartTextInput(s->window);
  compose(s, "", 0);
  return sdl.StopTextInput(s->window);
}

/* Text is typed at `x`, `y`, in letters `h` high: an input method shows its choices beside that. */
double ds_window_typing_at(double handle, double x, double y, double h) {
  slot *s = find(handle);
  if (!s) return 0;
  if (!s->window) return 1;
  const double by = s->per_unit;
  SDL_Rect area = {(int)(x * by), (int)(y * by), 1, (int)whole(h * by)};
  return sdl.SetTextInputArea(s->window, &area, 0);
}

/* ---- The pointer's shape ---- */

double ds_window_set_cursor(double handle, double shape) {
  slot *s = find(handle);
  if (!s || !(shape >= 0 && shape < CURSORS)) return 0;
  s->cursor = (int)shape;
  return !s->window || sdl.GetMouseFocus() != s->window || use_cursor(s);
}

double ds_window_cursor(double handle) {
  slot *s = find(handle);
  return s ? s->cursor : 0;
}

/* ---- The clipboard ---- */

/* The text on it, as bytes: another program may have put any there. Empty when it has none. */
void *ds_window_clipboard(double handle) {
  slot *s = find(handle);
  if (!s) return ds_window_block("", 0);
  if (!s->window) return ds_window_block(s->copied ? s->copied : "", s->copied_length);
  char *text = sdl.GetClipboardText();
  void *block = ds_window_block(text ? text : "", text ? (int64_t)strlen(text) : 0);
  sdl.free(text);
  return block;
}

double ds_window_copy(double handle, const char *text) {
  slot *s = find(handle);
  if (!s) return 0;
  if (s->window) return sdl.SetClipboardText(text);
  int64_t length = length_of(text);
  s->copied = must(realloc(s->copied, (size_t)length + 1));
  memcpy(s->copied, text, (size_t)length);
  s->copied_length = length;
  return 1;
}

/* What's in the picture, for those who can't see it, as window.ds writes it. Nothing here reads it out, so a real
 * window is only told once something else, a package say, wants it kept. */
double ds_window_describes(double handle) {
  slot *s = find(handle);
  return s && (!s->window || s->keeps);
}

double ds_window_keep_described(double handle) {
  slot *s = find(handle);
  if (!s) return 0;
  s->keeps = 1;
  return 1;
}

double ds_window_descriptions(double handle) {
  slot *s = find(handle);
  return s ? (double)s->descriptions : 0;
}

double ds_window_describe(double handle, const char *text) {
  slot *s = find(handle);
  if (!s || (s->window && !s->keeps)) return 0;
  s->descriptions++;
  int64_t length = length_of(text);
  s->described = must(realloc(s->described, (size_t)length + 1));
  memcpy(s->described, text, (size_t)length);
  s->described_length = length;
  return 1;
}

void *ds_window_described(double handle) {
  slot *s = find(handle);
  return s && s->described ? ds_window_block(s->described, s->described_length) : ds_window_block("", 0);
}

/* What the system itself knows the window by: with `part` 0, which kind of system (1 is Cocoa, 2 X11 and 3 Wayland, or 0 for none),
 * and then its one or two parts. (An address fits in a double: no system here has one above 2^53.) */
double ds_window_system(double handle, double part) {
  slot *s = find(handle);
  if (!s || !s->window) return 0;
  uint32_t of = sdl.GetWindowProperties(s->window);
#define ADDRESS(name) (double)(uintptr_t)sdl.GetPointerProperty(of, "SDL.window." name, NULL)
  double cocoa = ADDRESS("cocoa.window");
  if (cocoa != 0) return part == 0 ? 1 : part == 1 ? cocoa : 0;
  double x11 = (double)sdl.GetNumberProperty(of, "SDL.window.x11.window", 0);
  if (x11 != 0) return part == 0 ? 2 : part == 1 ? ADDRESS("x11.display") : x11;
  double wayland = ADDRESS("wayland.surface");
  if (wayland != 0) return part == 0 ? 3 : part == 1 ? ADDRESS("wayland.display") : wayland;
#undef ADDRESS
  return 0;
}

/* ---- What's in them ---- */

double ds_window_size(double handle, double which) {
  slot *s = find(handle);
  /* (A closed window's scale is still one to divide by.) */
  if (!s) return which == 2;
  const double parts[] = {s->size.w, s->size.h, s->size.scale, s->size.pixels_w, s->size.pixels_h};
  int i = (int)which;
  return i >= 0 && i < 5 ? parts[i] : 0;
}

/* One of its `preferences`, by its place in them. */
double ds_window_preference(double handle, double which) {
  slot *s = find(handle);
  if (!s) return which == 2;
  return which == 0 ? s->preferred.dark : which == 1 ? s->preferred.high_contrast : s->preferred.text_scale;
}

double ds_window_title(double handle, const char *title) {
  slot *s = find(handle);
  if (!s) return 0;
  return s->window ? sdl.SetWindowTitle(s->window, title) : 1;
}

/* Hides the window, or shows it again: whether it's now so. */
double ds_window_set_visible(double handle, double on) {
  slot *s = find(handle);
  if (!s) return 0;
  if (s->window && !(on != 0 ? sdl.ShowWindow(s->window) : sdl.HideWindow(s->window))) return 0;
  s->out_of_sight = on == 0;
  if (s->window) draw(s);
  return 1;
}

double ds_window_visible(double handle) {
  slot *s = find(handle);
  return s && !s->out_of_sight;
}

/* Shows an image of `w` by `h` pixels, 4 bytes each: the module has checked its length. */
double ds_window_show(double handle, double w, double h, const char *rgba, double smooth) {
  slot *s = find(handle);
  if (!s) return 0;
  if (!s->window) {
    int64_t length = length_of(rgba);
    if (length != s->shown_length) s->shown = must(realloc(s->shown, (size_t)length + 1));
    memcpy(s->shown, rgba, (size_t)length);
    s->shown_length = length;
    s->shown_w = w;
    s->shown_h = h;
    return 1;
  }
  if (!s->texture || s->texture_w != (int)w || s->texture_h != (int)h) {
    SDL_Texture *texture = sdl.CreateTexture(s->renderer, SDL_PIXELFORMAT_RGBA32,
                                             SDL_TEXTUREACCESS_STREAMING, (int)w, (int)h);
    if (!texture) return 0;
    if (s->texture) sdl.DestroyTexture(s->texture);
    sdl.SetTextureBlendMode(texture, SDL_BLENDMODE_BLEND);
    s->texture = texture;
    s->texture_w = (int)w;
    s->texture_h = (int)h;
  }
  s->smooth = smooth != 0;
  sdl.SetTextureScaleMode(s->texture, smooth != 0 ? SDL_SCALEMODE_LINEAR : SDL_SCALEMODE_NEAREST);
  if (!sdl.UpdateTexture(s->texture, NULL, rgba, (int)w * 4)) return 0;
  return draw(s);
}

/* What a hidden window was shown last: its bytes, and its size (0 by 0 for nothing yet). */
void *ds_window_shown(double handle) {
  slot *s = find(handle);
  if (!s || !s->shown) return ds_window_block("", 0);
  return ds_window_block(s->shown, s->shown_length);
}

double ds_window_shown_size(double handle, double which) {
  slot *s = find(handle);
  return !s ? 0 : which == 0 ? s->shown_w : s->shown_h;
}

/* ---- Frames ---- */

/* How long a frame is, in milliseconds: the window's display's, or a 60th of a second. */
static double period(slot *s) {
  if (s && s->window) {
    const SDL_DisplayMode *mode = sdl.GetCurrentDisplayMode(sdl.GetDisplayForWindow(s->window));
    if (mode && mode->refresh_rate >= 10 && mode->refresh_rate <= 1000)
      return 1000.0 / mode->refresh_rate;
  }
  return 1000.0 / 60.0;
}

/* How long to sleep until the next frame, in milliseconds. Frames start a period apart, so one
 * that's a little late doesn't make those after it late too; but after one that's a whole
 * period late, they're counted from there. */
double ds_window_wait(double handle) {
  slot *s = find(handle);
  /* A closed window's loop, if it goes on, still doesn't take the whole processor. */
  if (!s) return period(NULL);
  if (!s->window) return 0;
  double now = now_ms();
  s->due += period(s);
  if (s->due < now) s->due = now;
  /* A sleep ends up to 2 ms after it's meant to, and never before. */
  double wait = s->due - now - 1;
  return wait > 0 ? wait : 0;
}

/* The next frame starts: how long since the last one did, in milliseconds. A hidden window's
 * are always a 60th of a second. */
double ds_window_frame(double handle) {
  slot *s = find(handle);
  if (!s || !s->window) return period(NULL);
  double now = now_ms(), since = s->last ? now - s->last : period(s);
  s->last = now;
  return since;
}
