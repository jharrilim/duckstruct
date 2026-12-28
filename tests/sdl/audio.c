/* Stands in for SDL 3 in `audio_calls_sdl` (tests/programs.rs), as sdl3.c does in `window_calls_sdl`: it says in
 * the file `SDL_LOG` names what it's called with. Its one device takes everything that's put in a stream each
 * time it's asked how much is left. */

#include <stdarg.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct { uint32_t format; int channels, freq; } SDL_AudioSpec;
typedef struct stream stream;
typedef void (*callback)(void *data, stream *s, int more, int total);
struct stream { int number, waiting; SDL_AudioSpec from, to; callback get; void *data; };

static int streams;

static void say(const char *format, ...) {
  FILE *to = fopen(getenv("SDL_LOG"), "a");
  va_list args;
  va_start(args, format);
  vfprintf(to, format, args);
  va_end(args);
  fputc('\n', to);
  fclose(to);
}

const char *SDL_GetError(void) { return "the stand-in's error"; }
bool SDL_SetHint(const char *name, const char *value) { say("hint %s=%s", name, value); return true; }
bool SDL_InitSubSystem(uint32_t flags) { say("init %x", flags); return !getenv("SDL_NO_AUDIO"); }
void SDL_QuitSubSystem(uint32_t flags) { say("quit %x", flags); }
/* Something else is open too when `SDL_ALSO` is set. */
uint32_t SDL_WasInit(uint32_t flags) { (void)flags; return getenv("SDL_ALSO") ? 0x20 : 0; }
void SDL_Quit(void) { say("quit"); }
void SDL_free(void *memory) { say("free"); free(memory); }

uint32_t *SDL_GetAudioPlaybackDevices(int *count) {
  uint32_t *all = calloc(3, sizeof *all);
  all[0] = 11, all[1] = 12, *count = 2;
  return all;
}
const char *SDL_GetAudioDeviceName(uint32_t device) { return device == 11 ? "Speakers" : "Headphones 🎧"; }
bool SDL_GetAudioDeviceFormat(uint32_t device, SDL_AudioSpec *spec, int *frames) {
  (void)device;
  *spec = (SDL_AudioSpec){0x8120, 2, 48000};
  if (frames) *frames = 480;
  return true;
}
uint32_t SDL_OpenAudioDevice(uint32_t device, const SDL_AudioSpec *spec) {
  say("open %x %s", device, spec ? "as asked" : "as it is");
  return getenv("SDL_NO_DEVICE") ? 0 : 7;
}
void SDL_CloseAudioDevice(uint32_t device) { say("close %u", device); }
bool SDL_SetAudioDeviceGain(uint32_t device, float gain) { say("device %u at %g", device, gain); return true; }

stream *SDL_CreateAudioStream(const SDL_AudioSpec *from, const SDL_AudioSpec *to) {
  stream *s = calloc(1, sizeof *s);
  s->number = ++streams, s->from = *from, s->to = *to;
  say("stream %d from %x %d %d to %x %d %d", s->number, from->format, from->channels, from->freq, to->format,
      to->channels, to->freq);
  return s;
}
void SDL_DestroyAudioStream(stream *s) { say("destroy %d", s->number); free(s); }
bool SDL_PutAudioStreamData(stream *s, const void *data, int length) {
  char hex[65] = "";
  for (int i = 0; i < length && i < 32; i++) sprintf(hex + 2 * i, "%02x", ((const uint8_t *)data)[i]);
  say("put %d %d %s", s->number, length, hex);
  s->waiting += length;
  return true;
}
bool SDL_BindAudioStream(uint32_t device, stream *s) {
  say("bind %d to %u", s->number, device);
  /* The device's thread asks for what it needs. */
  if (s->get) s->get(s->data, s, 10, 10);
  return true;
}
void SDL_UnbindAudioStream(stream *s) { say("unbind %d", s->number); }
bool SDL_GetAudioStreamFormat(stream *s, SDL_AudioSpec *from, SDL_AudioSpec *to) {
  if (from) *from = s->from;
  if (to) *to = s->to;
  return true;
}
bool SDL_SetAudioStreamGain(stream *s, float gain) { say("gain %d %g", s->number, gain); return true; }
bool SDL_SetAudioStreamFrequencyRatio(stream *s, float ratio) { say("ratio %d %g", s->number, ratio); return true; }
bool SDL_SetAudioStreamGetCallback(stream *s, callback get, void *data) {
  say("asks %d", s->number);
  s->get = get, s->data = data;
  return true;
}
int SDL_GetAudioStreamAvailable(stream *s) {
  int now = s->waiting / (2 * s->from.channels) * 8;
  s->waiting = 0;
  return now;
}
bool SDL_FlushAudioStream(stream *s) { say("flush %d", s->number); return true; }
