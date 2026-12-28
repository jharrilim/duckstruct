/* The `audio` module's leaves for programs compiled through LLVM (see docs/design/audio.md, and
 * crates/codegen/src/llvm/audio.rs, the program's side). Linked into a program that uses `audio`, with
 * `sdl.c` before it, which loads SDL.
 *
 * - Speakers are a device of SDL's, and each sound that's playing a stream of SDL's that goes to it. SDL
 *   mixes them on a thread of its own, and changes their rate, loudness and speed. No Duckstruct runs
 *   there: only `again`, below, which gives a sound that repeats once more.
 * - Both are kept in tables, of `speakers` and of `voice`s. A handle is a place in the table plus 1, plus
 *   65536 times the place's generation, which goes up each time it's freed: so 0 is never one, and an old
 *   handle never names what takes its place next.
 * - A sound that's played once is over when SDL has taken all of it, and what the device still had has been
 *   heard. That's seen when the program next asks, and by `play`, which frees those that are.
 * - Hidden and silent speakers have no device. A sound on hidden ones takes the time that `pass` says has
 *   passed, and on silent ones the time that has. What hidden ones were given is kept for `next`.
 * - A microphone is a device of SDL's too, with one stream that comes from it, which keeps what's heard until
 *   the program reads it: `forget`, on SDL's thread, drops what's older than a minute. A hidden one has what
 *   it's given.
 * - Every number is a double. Sounds are 16-bit samples, low byte first, those of each channel in turn. */

/* The program's side (audio.rs): a new counted block holding a copy of `text`. */
extern void *ds_audio_block(const char *text, int64_t length);

#define MAX_SLOTS 65536
#define MAX_GIVEN 256
#define MAX_HEARD 60 /* seconds */

/* ---- SDL ---- */

typedef struct SDL_AudioStream SDL_AudioStream;
typedef struct { uint32_t format; int channels, freq; } SDL_AudioSpec;
typedef void (*SDL_AudioStreamCallback)(void *data, SDL_AudioStream *stream, int more, int total);
#define SDL_INIT_AUDIO 0x10u
#define SDL_AUDIO_S16LE 0x8010u
#define SDL_DEFAULT_PLAYBACK 0xFFFFFFFFu
#define SDL_DEFAULT_RECORDING 0xFFFFFFFEu

#define SDL_FUNCTIONS(X) \
  X(const char *, GetError, (void)) \
  X(bool, SetHint, (const char *name, const char *value)) \
  X(bool, InitSubSystem, (uint32_t flags)) \
  X(void, QuitSubSystem, (uint32_t flags)) \
  X(uint32_t, WasInit, (uint32_t flags)) \
  X(void, Quit, (void)) \
  X(void, free, (void *memory)) \
  X(uint32_t *, GetAudioPlaybackDevices, (int *count)) \
  X(uint32_t *, GetAudioRecordingDevices, (int *count)) \
  X(const char *, GetAudioDeviceName, (uint32_t device)) \
  X(bool, GetAudioDeviceFormat, (uint32_t device, SDL_AudioSpec *spec, int *frames)) \
  X(uint32_t, OpenAudioDevice, (uint32_t device, const SDL_AudioSpec *spec)) \
  X(void, CloseAudioDevice, (uint32_t device)) \
  X(bool, SetAudioDeviceGain, (uint32_t device, float gain)) \
  X(SDL_AudioStream *, CreateAudioStream, (const SDL_AudioSpec *from, const SDL_AudioSpec *to)) \
  X(void, DestroyAudioStream, (SDL_AudioStream *stream)) \
  X(bool, BindAudioStream, (uint32_t device, SDL_AudioStream *stream)) \
  X(void, UnbindAudioStream, (SDL_AudioStream *stream)) \
  X(bool, GetAudioStreamFormat, (SDL_AudioStream *s, SDL_AudioSpec *from, SDL_AudioSpec *to)) \
  X(bool, SetAudioStreamGain, (SDL_AudioStream *stream, float gain)) \
  X(bool, SetAudioStreamFrequencyRatio, (SDL_AudioStream *stream, float ratio)) \
  X(bool, SetAudioStreamGetCallback, (SDL_AudioStream *s, SDL_AudioStreamCallback f, void *data)) \
  X(bool, SetAudioStreamPutCallback, (SDL_AudioStream *s, SDL_AudioStreamCallback f, void *data)) \
  X(bool, PutAudioStreamData, (SDL_AudioStream *stream, const void *data, int length)) \
  X(int, GetAudioStreamData, (SDL_AudioStream *stream, void *data, int length)) \
  X(int, GetAudioStreamAvailable, (SDL_AudioStream *stream)) \
  X(bool, FlushAudioStream, (SDL_AudioStream *stream))

static struct {
#define FIELD(gives, name, takes) gives(*name) takes;
  SDL_FUNCTIONS(FIELD)
#undef FIELD
} sdl;

static int started;

/* Loads SDL and starts its audio, the first time. */
static int start(void) {
  if (started) return 1;
  if (!on_first_thread()) {
    fail(FAILED, "speakers and microphones can only be opened by the program's first thread");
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
  if (!sdl.InitSubSystem(SDL_INIT_AUDIO)) {
    fail(FAILED, sdl.GetError());
    return 0;
  }
  started = 1;
  return 1;
}

/* ---- Speakers, and what's playing ---- */

/* A sound that hidden speakers were given. */
typedef struct { double rate, channels; char *pcm; int64_t length; } given;

typedef struct {
  int open;
  int64_t gen;
  uint32_t device;    /* 0 for hidden and silent ones */
  int silent;
  double latency;     /* how long what SDL has taken may still be heard for, in milliseconds */
  given *given;       /* those not asked for yet */
  int64_t given_count, given_room;
  given last;         /* the one that was */
} speakers;

enum mode { ONCE, REPEATED, FED };

/* A sound that repeats, for SDL's thread. */
typedef struct { char *pcm; int length; } repeated;

typedef struct {
  int open;
  int64_t gen;
  int64_t on; /* which speakers, by their place */
  enum mode mode;
  SDL_AudioStream *stream; /* NULL without a device */
  repeated *again;
  double ended; /* when the last of it will have been heard, once that's known */
  double rate, channels, speed, pan;
  int paused;
  /* Without a device: how much of it there's still to play, in milliseconds at its own speed; and on silent
   * speakers, as of when. */
  double rest, since;
} voice;

typedef struct {
  int open;
  int64_t gen;
  uint32_t device; /* 0 for a hidden one */
  SDL_AudioStream *stream;
  int rate, size;  /* `size` is the bytes of a sample for each channel */
  char *heard;     /* what a hidden one was given, and wasn't read */
  int64_t length;
} microphone;

static PER_LOOP microphone *mics;
static PER_LOOP int64_t mic_count;
static PER_LOOP speakers *outs;
static PER_LOOP int64_t out_count;
static PER_LOOP voice *voices;
static PER_LOOP int64_t voice_count;
static PER_LOOP int exit_set;

static double now_ms(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (double)t.tv_sec * 1000.0 + (double)t.tv_nsec / 1000000.0;
}

/* The place in a table of `count` that a handle names, or -1. */
static int64_t place(double handle, int64_t count) {
  int64_t h = (int64_t)handle, i = h % MAX_SLOTS - 1;
  return h <= 0 || i < 0 || i >= count ? -1 : i;
}
static double handle_of(int64_t gen, int64_t i) { return (double)(gen * MAX_SLOTS + i + 1); }

static speakers *find(double handle) {
  int64_t i = place(handle, out_count);
  return i >= 0 && outs[i].open && outs[i].gen == (int64_t)handle / MAX_SLOTS ? &outs[i] : NULL;
}
static voice *find_voice(double handle) {
  int64_t i = place(handle, voice_count);
  return i >= 0 && voices[i].open && voices[i].gen == (int64_t)handle / MAX_SLOTS ? &voices[i] : NULL;
}

static microphone *find_mic(double handle) {
  int64_t i = place(handle, mic_count);
  return i >= 0 && mics[i].open && mics[i].gen == (int64_t)handle / MAX_SLOTS ? &mics[i] : NULL;
}

static void end_mic(microphone *m) {
  if (m->stream) sdl.DestroyAudioStream(m->stream);
  if (m->device) sdl.CloseAudioDevice(m->device);
  free(m->heard);
  int64_t gen = m->gen + 1;
  memset(m, 0, sizeof(microphone));
  m->gen = gen;
}

static void end_voice(voice *v) {
  /* (It isn't in `again` by the time this returns.) */
  if (v->stream) sdl.DestroyAudioStream(v->stream);
  if (v->again) free(v->again->pcm);
  free(v->again);
  int64_t gen = v->gen + 1;
  memset(v, 0, sizeof(voice));
  v->gen = gen;
}

static void release(speakers *s) {
  for (int64_t i = 0; i < voice_count; i++)
    if (voices[i].open && &outs[voices[i].on] == s) end_voice(&voices[i]);
  if (s->device) sdl.CloseAudioDevice(s->device);
  for (int64_t i = 0; i < s->given_count; i++) free(s->given[i].pcm);
  free(s->given);
  free(s->last.pcm);
  int64_t gen = s->gen + 1;
  memset(s, 0, sizeof(speakers));
  s->gen = gen;
}

static void close_all(void) {
  for (int64_t i = 0; i < out_count; i++)
    if (outs[i].open) release(&outs[i]);
  for (int64_t i = 0; i < mic_count; i++)
    if (mics[i].open) end_mic(&mics[i]);
  free(outs);
  free(voices);
  free(mics);
  outs = NULL;
  voices = NULL;
  mics = NULL;
  out_count = voice_count = mic_count = 0;
  free(message);
  message = NULL;
}

static void at_exit(void) {
  close_all();
  if (started && on_first_thread()) {
    /* (`window.c` may still have SDL open.) */
    sdl.QuitSubSystem(SDL_INIT_AUDIO);
    if (!sdl.WasInit(0)) sdl.Quit();
  }
  started = 0;
}

#ifdef DS_THREADS
/* `thread.c`'s: a thread's function has returned, and what it opened and didn't close is. */
void ds_audio_over(void) { close_all(); }
#endif

static void end_at_exit(void) {
  if (exit_set) return;
  exit_set = 1;
  atexit(at_exit);
}

/* New speakers' handle, or 0. */
static double add(uint32_t device, double latency) {
  int64_t i = 0;
  while (i < out_count && outs[i].open) i++;
  if (i >= MAX_SLOTS - 1) return fail(FAILED, "too many open speakers");
  if (i == out_count) {
    outs = must(realloc(outs, (size_t)(out_count + 1) * sizeof(speakers)));
    memset(&outs[out_count++], 0, sizeof(speakers));
  }
  end_at_exit();
  outs[i].open = 1;
  outs[i].device = device;
  outs[i].latency = latency;
  return handle_of(outs[i].gen, i);
}

/* The one called `name` of a list of SDL's, which it frees; or 0. */
static uint32_t named(const char *name, uint32_t *all, int count) {
  uint32_t which = 0;
  for (int i = 0; all && i < count && !which; i++) {
    const char *called = sdl.GetAudioDeviceName(all[i]);
    if (called && !strcmp(called, name)) which = all[i];
  }
  sdl.free(all);
  return which;
}

/* The speakers called `name`, or for "" those the system has sound go to. */
double ds_audio_open(const char *name) {
  if (!start()) return 0;
  uint32_t which = SDL_DEFAULT_PLAYBACK;
  if (*name) {
    int count = 0;
    uint32_t *all = sdl.GetAudioPlaybackDevices(&count);
    which = named(name, all, count);
    if (!which) return fail(FAILED, "there are no speakers of that name");
  }
  uint32_t device = sdl.OpenAudioDevice(which, NULL);
  if (!device) return fail(FAILED, sdl.GetError());
  SDL_AudioSpec spec;
  int frames = 0;
  double latency = 40;
  /* What it's playing, and what waits behind that. */
  if (sdl.GetAudioDeviceFormat(device, &spec, &frames) && spec.freq > 0 && frames > 0)
    latency = 2000.0 * frames / spec.freq;
  double handle = add(device, latency);
  if (!handle) sdl.CloseAudioDevice(device);
  return handle;
}

double ds_audio_hidden(double silent) {
  double handle = add(0, 0);
  speakers *s = find(handle);
  if (s) s->silent = silent != 0;
  return handle;
}

double ds_audio_why(void) { return why; }

void *ds_audio_message(void) {
  const char *m = message ? message : "";
  return ds_audio_block(m, (int64_t)strlen(m));
}

/* The names of the speakers there are, or the microphones, each with a line break after it. */
void *ds_audio_devices(double heard) {
  if (!start()) return ds_audio_block("", 0);
  int count = 0;
  uint32_t *all = heard ? sdl.GetAudioRecordingDevices(&count) : sdl.GetAudioPlaybackDevices(&count);
  char *names = NULL;
  size_t length = 0;
  for (int i = 0; all && i < count; i++) {
    const char *name = sdl.GetAudioDeviceName(all[i]);
    if (!name) continue;
    size_t n = strlen(name);
    names = must(realloc(names, length + n + 1));
    memcpy(names + length, name, n);
    names[length + n] = '\n';
    length += n + 1;
  }
  sdl.free(all);
  void *block = ds_audio_block(names ? names : "", (int64_t)length);
  free(names);
  return block;
}

double ds_audio_close(double handle) {
  speakers *s = find(handle);
  if (!s) return 0;
  release(s);
  return 1;
}

double ds_audio_is_open(double handle) { return find(handle) != NULL; }

/* Without a device: `ms` milliseconds have passed. */
static void go_by(voice *v, double ms) {
  if (v->paused || v->mode == REPEATED) return;
  v->rest -= ms * v->speed;
  if (v->rest < 1e-9) v->rest = 0;
}

/* The time that has passed on silent speakers. */
static void settle(voice *v) {
  if (!outs[v->on].silent) return;
  double now = now_ms();
  go_by(v, now - v->since);
  v->since = now;
}

/* How long there's still to hear of a sound, in milliseconds: 0 once it's over, and -1 for one that repeats. */
static double left_of(voice *v) {
  if (v->mode == REPEATED) return -1;
  if (!v->stream) {
    settle(v);
    return v->rest / v->speed;
  }
  SDL_AudioSpec to;
  int waiting = sdl.GetAudioStreamAvailable(v->stream);
  if (waiting > 0 && sdl.GetAudioStreamFormat(v->stream, NULL, &to) && to.freq > 0) {
    v->ended = 0;
    return waiting / ((to.format & 0xff) / 8.0 * to.channels) / to.freq * 1000.0 + outs[v->on].latency;
  }
  if (v->mode == FED) return 0;
  double now = now_ms();
  if (!v->ended) v->ended = now + outs[v->on].latency;
  return v->ended > now ? v->ended - now : 0;
}

/* Whether it's still playing. One that's over is freed. */
static int goes_on(voice *v) {
  if (v->mode != ONCE || v->paused || left_of(v) > 0) return 1;
  end_voice(v);
  return 0;
}

/* SDL's thread asks for `more` bytes. */
static void again(void *data, SDL_AudioStream *stream, int more, int total) {
  (void)total;
  const repeated *r = data;
  for (int put = 0; put < more; put += r->length)
    if (!sdl.PutAudioStreamData(stream, r->pcm, r->length)) return;
}

/* `pcm` as the voice's stream takes it: with a pan, on two channels, the one it's away from quieter. Malloc'd. */
static char *panned(const voice *v, const char *pcm, int64_t length, int64_t *now) {
  int channels = (int)v->channels;
  if (v->pan == 0 || channels > 2) {
    char *copy = must(malloc((size_t)length + 1));
    memcpy(copy, pcm, (size_t)length);
    *now = length;
    return copy;
  }
  int64_t frames = length / (2 * channels);
  double left = v->pan > 0 ? 1 - v->pan : 1, right = v->pan < 0 ? 1 + v->pan : 1;
  int16_t *to = must(malloc((size_t)frames * 4 + 1));
  for (int64_t i = 0; i < frames; i++) {
    int16_t from[2];
    memcpy(from, pcm + i * 2 * channels, (size_t)channels * 2);
    if (channels == 1) from[1] = from[0];
    to[2 * i] = (int16_t)(from[0] * left);
    to[2 * i + 1] = (int16_t)(from[1] * right);
  }
  *now = frames * 4;
  return (char *)to;
}

static double length_ms(const voice *v, int64_t length) { return length / (2 * v->channels) / v->rate * 1000.0; }

static int put(voice *v, const char *pcm, int64_t length) {
  if (!v->stream) {
    settle(v);
    v->rest += length_ms(v, length);
    return 1;
  }
  int64_t now;
  char *data = panned(v, pcm, length, &now);
  if (now > INT32_MAX) {
    free(data);
    return 0;
  }
  if (v->mode == REPEATED) {
    v->again = must(malloc(sizeof(repeated)));
    *v->again = (repeated){data, (int)now};
    return now > 0 ? sdl.SetAudioStreamGetCallback(v->stream, again, v->again) : 1;
  }
  int done = sdl.PutAudioStreamData(v->stream, data, (int)now);
  free(data);
  /* What the change of rate holds back is wanted too, with nothing to come after it. */
  return done && (v->mode == FED || sdl.FlushAudioStream(v->stream));
}

/* A sound that's playing now, or 0. */
double ds_audio_play(double handle, double rate, double channels, const char *pcm, double volume, double speed,
                     double pan, double mode) {
  speakers *s = find(handle);
  if (!s) return 0;
  int64_t i = 0;
  while (i < voice_count && voices[i].open && (voices[i].mode != ONCE || goes_on(&voices[i]))) i++;
  if (i >= MAX_SLOTS - 1) return 0;
  if (i == voice_count) {
    voices = must(realloc(voices, (size_t)(voice_count + 1) * sizeof(voice)));
    memset(&voices[voice_count++], 0, sizeof(voice));
  }
  voice *v = &voices[i];
  v->open = 1;
  v->on = s - outs;
  v->mode = (enum mode)(int)mode;
  v->rate = rate;
  v->channels = channels;
  v->speed = speed;
  v->pan = pan;
  v->since = now_ms();
  int64_t length = length_of(pcm);
  if (!s->device) {
    if (v->mode != FED && !s->silent) {
      if (s->given_count == MAX_GIVEN) {
        free(s->given[0].pcm);
        memmove(s->given, s->given + 1, (size_t)--s->given_count * sizeof(given));
      }
      if (s->given_count == s->given_room) {
        s->given_room = s->given_room ? s->given_room * 2 : 8;
        s->given = must(realloc(s->given, (size_t)s->given_room * sizeof(given)));
      }
      given *g = &s->given[s->given_count++];
      *g = (given){rate, channels, must(malloc((size_t)length + 1)), length};
      memcpy(g->pcm, pcm, (size_t)length);
    }
    put(v, pcm, length);
    return handle_of(v->gen, i);
  }
  SDL_AudioSpec from = {SDL_AUDIO_S16LE, pan != 0 && channels == 1 ? 2 : (int)channels, (int)rate}, to = from;
  sdl.GetAudioDeviceFormat(s->device, &to, NULL);
  v->stream = sdl.CreateAudioStream(&from, &to);
  if (!v->stream || !sdl.SetAudioStreamGain(v->stream, (float)volume) ||
      !sdl.SetAudioStreamFrequencyRatio(v->stream, (float)speed) || !put(v, pcm, length) ||
      !sdl.BindAudioStream(s->device, v->stream)) {
    end_voice(v);
    return 0;
  }
  return handle_of(v->gen, i);
}

/* More of a sound that's fed. */
double ds_audio_push(double handle, const char *pcm) {
  voice *v = find_voice(handle);
  return v && v->mode == FED && put(v, pcm, length_of(pcm));
}

double ds_audio_stop(double handle) {
  voice *v = find_voice(handle);
  if (!v || !goes_on(v)) return 0;
  end_voice(v);
  return 1;
}

double ds_audio_playing(double handle) {
  voice *v = find_voice(handle);
  return v && goes_on(v);
}

double ds_audio_left(double handle) {
  voice *v = find_voice(handle);
  return v ? left_of(v) : 0;
}

/* How long to sleep before asking again whether it's over. On hidden speakers that time has passed instead. */
double ds_audio_wait(double handle) {
  voice *v = find_voice(handle);
  if (!v) return 0;
  double left = left_of(v);
  if (!v->stream && !outs[v->on].silent && v->mode == ONCE && !v->paused) {
    v->rest = 0;
    return 0;
  }
  return left < 0 || left > 20 || v->paused ? 20 : left < 1 ? 1 : left;
}

double ds_audio_volume(double handle, double volume) {
  speakers *s = find(handle);
  return s && (!s->device || sdl.SetAudioDeviceGain(s->device, (float)volume));
}

double ds_audio_voice_volume(double handle, double volume) {
  voice *v = find_voice(handle);
  return v && goes_on(v) && (!v->stream || sdl.SetAudioStreamGain(v->stream, (float)volume));
}

double ds_audio_speed(double handle, double speed) {
  voice *v = find_voice(handle);
  if (!v || !goes_on(v) || (v->stream && !sdl.SetAudioStreamFrequencyRatio(v->stream, (float)speed))) return 0;
  settle(v);
  v->speed = speed;
  return 1;
}

double ds_audio_pause(double handle, double on) {
  voice *v = find_voice(handle);
  if (!v || !goes_on(v)) return 0;
  if (v->paused == (on != 0)) return 1;
  settle(v);
  if (v->stream) {
    if (on != 0) sdl.UnbindAudioStream(v->stream);
    else if (!sdl.BindAudioStream(outs[v->on].device, v->stream)) return 0;
  }
  v->paused = on != 0;
  return 1;
}

/* ---- Hidden ones ---- */

/* `ms` milliseconds have passed. */
double ds_audio_pass(double handle, double ms) {
  speakers *s = find(handle);
  if (!s || s->device || s->silent) return 0;
  for (int64_t i = 0; i < voice_count; i++)
    if (voices[i].open && &outs[voices[i].on] == s) go_by(&voices[i], ms);
  return 1;
}

/* Takes out the next sound that was played, if there's one: `given` has its parts. */
double ds_audio_next(double handle) {
  speakers *s = find(handle);
  if (!s || !s->given_count) return 0;
  free(s->last.pcm);
  s->last = s->given[0];
  memmove(s->given, s->given + 1, (size_t)--s->given_count * sizeof(given));
  return 1;
}
double ds_audio_given(double handle, double which) {
  speakers *s = find(handle);
  return !s ? 0 : which == 0 ? s->last.rate : s->last.channels;
}
void *ds_audio_given_pcm(double handle) {
  speakers *s = find(handle);
  return s && s->last.pcm ? ds_audio_block(s->last.pcm, s->last.length) : ds_audio_block("", 0);
}

/* ---- Microphones ---- */

/* SDL's thread has put some in: drops the oldest of more than `data` bytes. */
static void forget(void *data, SDL_AudioStream *stream, int more, int total) {
  (void)more, (void)total;
  char dropped[4096];
  int over = sdl.GetAudioStreamAvailable(stream) - (int)(intptr_t)data;
  while (over > 0) {
    int n = sdl.GetAudioStreamData(stream, dropped, over < (int)sizeof dropped ? over : (int)sizeof dropped);
    if (n <= 0) return;
    over -= n;
  }
}

static double add_mic(microphone made) {
  int64_t i = 0;
  while (i < mic_count && mics[i].open) i++;
  if (i >= MAX_SLOTS - 1) return fail(FAILED, "too many open microphones");
  if (i == mic_count) {
    mics = must(realloc(mics, (size_t)(mic_count + 1) * sizeof(microphone)));
    memset(&mics[mic_count++], 0, sizeof(microphone));
  }
  end_at_exit();
  made.open = 1;
  made.gen = mics[i].gen;
  mics[i] = made;
  return handle_of(made.gen, i);
}

/* The microphone called `name`, or for "" the one the system has programs hear with. */
double ds_audio_mic_open(const char *name, double rate, double channels) {
  if (!start()) return 0;
  uint32_t which = SDL_DEFAULT_RECORDING;
  if (*name) {
    int count = 0;
    uint32_t *all = sdl.GetAudioRecordingDevices(&count);
    which = named(name, all, count);
    if (!which) return fail(FAILED, "there's no microphone of that name");
  }
  uint32_t device = sdl.OpenAudioDevice(which, NULL);
  if (!device) return fail(FAILED, sdl.GetError());
  int size = 2 * (int)channels;
  SDL_AudioSpec to = {SDL_AUDIO_S16LE, (int)channels, (int)rate}, from = to;
  sdl.GetAudioDeviceFormat(device, &from, NULL);
  SDL_AudioStream *stream = sdl.CreateAudioStream(&from, &to);
  if (!stream || !sdl.SetAudioStreamPutCallback(stream, forget, (void *)(intptr_t)(MAX_HEARD * (int)rate * size)) ||
      !sdl.BindAudioStream(device, stream)) {
    fail(FAILED, sdl.GetError());
    if (stream) sdl.DestroyAudioStream(stream);
    sdl.CloseAudioDevice(device);
    return 0;
  }
  double handle = add_mic((microphone){.device = device, .stream = stream, .rate = (int)rate, .size = size});
  if (!handle) {
    sdl.DestroyAudioStream(stream);
    sdl.CloseAudioDevice(device);
  }
  return handle;
}

double ds_audio_mic_hidden(double rate, double channels) {
  return add_mic((microphone){.rate = (int)rate, .size = 2 * (int)channels});
}

/* A hidden one hears `pcm`. */
double ds_audio_mic_hear(double handle, const char *pcm) {
  microphone *m = find_mic(handle);
  if (!m || m->device) return 0;
  int64_t length = length_of(pcm), most = (int64_t)MAX_HEARD * m->rate * m->size;
  m->heard = must(realloc(m->heard, (size_t)(m->length + length) + 1));
  memcpy(m->heard + m->length, pcm, (size_t)length);
  m->length += length;
  int64_t over = m->length - most;
  if (over > 0) memmove(m->heard, m->heard + over, (size_t)(m->length = most));
  return 1;
}

/* What was heard and wasn't read yet: at most `count` samples for each channel. */
void *ds_audio_mic_take(double handle, double count) {
  microphone *m = find_mic(handle);
  if (!m) return ds_audio_block("", 0);
  int64_t length = m->stream ? sdl.GetAudioStreamAvailable(m->stream) : m->length;
  if (length < 0) length = 0;
  length -= length % m->size;
  if (count * m->size < (double)length) length = (int64_t)count * m->size;
  if (!m->stream) {
    void *block = ds_audio_block(m->heard ? m->heard : "", length);
    if (length) memmove(m->heard, m->heard + length, (size_t)(m->length -= length));
    return block;
  }
  char *pcm = must(malloc((size_t)length + 1));
  int got = length ? sdl.GetAudioStreamData(m->stream, pcm, (int)length) : 0;
  void *block = ds_audio_block(pcm, got > 0 ? got : 0);
  free(pcm);
  return block;
}

/* How long to sleep before there may be `count` more samples, in milliseconds. 0 when there won't be: it's closed, or
 * hidden, which hears nothing meanwhile. */
double ds_audio_mic_wait(double handle, double count) {
  microphone *m = find_mic(handle);
  if (!m || !m->device) return 0;
  double ms = count / m->rate * 1000.0;
  return ms > 20 ? 20 : ms < 1 ? 1 : ms;
}

double ds_audio_mic_is_open(double handle) { return find_mic(handle) != NULL; }

double ds_audio_mic_close(double handle) {
  microphone *m = find_mic(handle);
  if (!m) return 0;
  end_mic(m);
  return 1;
}
