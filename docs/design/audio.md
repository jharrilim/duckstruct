# Audio: playing sounds

Status: the first part is built, natively for Linux and macOS, and in a page: playing sounds, feeding one as it's played, and WAV
files. Asked for in [#50](https://github.com/jharrilim/duckstruct/issues/50). Run on Linux only so far, with SDL's `disk` driver,
which writes what would be heard to a file: no real sound card, and not macOS. The user docs are
`site/src/content/docs/docs/reference/audio.md`.

## Goal

Sound effects and music for games, and sound a program makes itself, on both backends. Tests of a program that plays sounds should run
with no speakers.

## Decisions

### 1. No Duckstruct code on the audio thread

A sound card asks for samples from a thread of its own, every few milliseconds, and a late answer is heard. Most libraries have the program answer in a callback.
Here that would be Duckstruct code on a thread it doesn't expect: reference counts aren't atomic, and freeing or waiting there is heard.

So a program hands sounds over and never answers. SDL 3's audio streams work this way: each sound is an `SDL_AudioStream` bound to the
device, with its samples put in it, and SDL mixes, and changes the rate, loudness and speed, on its thread. The one callback is C's own, `again`
in `audio.c`: SDL asks it for more of a sound that repeats, and it puts in the same samples, from a copy that nothing else touches.

In a page Web Audio does the same: a sound is an `AudioBufferSourceNode`, which the browser's thread plays.

### 2. A sound is a value, and what's playing is a handle

`Sound` is `rate`, `channels` and 16-bit samples as bytes, as `gfx`'s `Image` is a size and bytes. Bytes rather than an array of
floats is what makes a minute of music 5 MB, and a 16-bit WAV file's samples a slice of the file. 16 bits is what files mostly have. Effects made
from floats lose nothing that's heard.

`play` returns a `Playing`, a handle into the runtime's table, as a window is. It can be ignored: a sound that's over frees its place when the next one
is played.

### 3. SDL is loaded as `window` loads it

`sdl.c` has what `window.c` and `audio.c` share: finding SDL beside the program or installed, and why it couldn't be loaded. Each has a copy
of it before it, as each runtime is one C file, linked on its own. `dlopen` returns the same library to both. At the end
each ends its own part of SDL with `SDL_QuitSubSystem`, and the last of them ends the rest: `SDL_Quit` in the first would take
the other's from under it.

A program that uses only the types of either module isn't linked with its runtime.

### 4. When it's over

SDL has taken all of a stream some time before it's heard: what the device has is still to come. So a sound is over when the stream is empty and
two of the device's buffers have passed. `finished()` sleeps until about then rather than polling often.

### 5. Hidden speakers, and silent ones

Tests want to see what was played, and time that passes when they say so: `hidden()`, `played()` and `pass(ms)`. A game on a machine with no sound card wants to go on as
if it had one: `silent()`, where time is real and nothing is kept.

### 6. In a page

Browsers play nothing until the page is clicked. An `AudioContext`'s clock stands still until then, so sounds played meanwhile would all start together at
the click. Instead one that ends goes by unheard, in real time, and only one that repeats or is fed waits for the click.

Pausing and changing speed stop the source nodes and start them again from where they were, as a node can't be paused.

## Checked

- `tests/programs/audio_*.ds`, on both backends: WAV files of each kind, and hidden and silent speakers.
- `audio_calls_sdl` in `tests/programs.rs`: what SDL is asked for, with a stand-in for it (`tests/sdl/audio.c`).
- `tests/browser/programs/audio_page.ds`: in Chromium, before and after a click.
- By hand, with SDL 3.4.22's `disk` driver: the pitch, loudness, side and length of what was written, for a sound played plainly, at twice the speed on the left,
  repeated, paused, fed, and five at once. The same in Chromium, by what reached the destination. `audio.c` under the address, undefined-behaviour and thread sanitizers.

## Next

1. **MP3, FLAC and Ogg Vorbis.** In a page `decodeAudioData` reads most of them. Natively it's a decoder in Duckstruct, as `image`'s are, or a C one bundled.
2. **The microphone**: a stream the other way, whose samples the program reads when it likes. In a page it needs the user's permission.
