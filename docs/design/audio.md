# Audio: playing and hearing sounds

Status: built, natively for Linux and macOS, and in a page: playing sounds, feeding one as it's played, writing WAV files, reading
WAV, FLAC, MP3 and Ogg Vorbis files, and hearing with a microphone. Asked for in [#50](https://github.com/jharrilim/duckstruct/issues/50). Run on Linux only so far, with SDL's `disk` driver,
which writes what would be heard to a file and hears one: no real sound card or microphone, and not macOS. The user docs are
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

### 7. Files are read by Duckstruct code, but in a page by the browser

`flac.ds`, `mp3.ds` and `vorbis.ds` are written in Duckstruct, as `image`'s decoders are, rather than being a C library: there's nothing more to build
or bundle, the same code runs on both backends with the same samples, and a damaged file can't write over memory. Natively a
three-minute song takes about half a second. Only a program that calls `Sound::read` has them in it.

In JavaScript they're 10 to 50 times slower, which is too slow for a song, and they'd hold up the page. So there `Sound::read` asks the browser
(`decodeAudioData`) first, and is a task on both backends. Three things keep what the browser gives the same:

- It's asked at the file's own rate, which the module reads from the file. An `AudioContext` would change it to the speakers'.
- It's only asked for the kinds of file that the module reads. Otherwise a page would read an Opus file, and a native program wouldn't.
- An Ogg file with all its sound in one page (the format's own pages, of up to 64 KB) isn't given to it: Chrome loses the end of one, up to a block of
  samples. Those are short, so reading them here is quick.

`Sound::from_wav` stays, as it needn't be waited for.

Where decoders differ on MP3 files that no encoder makes (intensity stereo at the lower rates), the standard was followed.

### 8. A microphone keeps what it hears until it's asked

As in the first decision, no Duckstruct code runs when sound arrives. SDL puts it in a stream, at the rate that was asked for, and `read` takes
out what's there. `listen(ms)` is a sleep and a `read`, again and again. A program that stops reading would fill memory, so what's older than a minute is
dropped: natively by a callback on SDL's thread, `forget` in `audio.c`.

In a page an `AudioWorklet` passes on what's heard, from the browser's thread for sound, so a busy page loses nothing. Its few lines
come from a `Blob`, as the program is one file. It runs at the context's own rate, and `audio.js` changes that to what was asked for: Firefox can't connect a
microphone to a context of another rate.

`Microphone::open` is a task on both backends, as a page has to ask first. Each sound says its rate and channels, as any does, so what's heard can be
played, written or given to code that takes a `Sound`.

A hidden microphone hears what a test gives it. `listen` doesn't wait on one, as nothing would arrive meanwhile.

## Checked

- `tests/programs/audio_*.ds`, on both backends: WAV files of each kind, and hidden and silent speakers.
- `audio_calls_sdl` in `tests/programs.rs`: what SDL is asked for, with a stand-in for it (`tests/sdl/audio.c`).
- `tests/browser/programs/audio_page.ds`: in Chromium, before and after a click.
- `tests/programs/audio_files.ds`, on both backends and in a page: a tone in a file of each kind, and files that were cut off, damaged or something else.
- `tests/programs/audio_microphone.ds`: a hidden one, on both backends. `tests/browser/programs/audio_page_microphone.ds`: Chromium's fake one, which beeps.
- By hand, a 440 Hz tone heard at four rates, through SDL's `disk` driver and by Chromium from a file: its pitch, loudness and length, with no breaks. In
  Chromium the first 40 ms are silent, before the change of rate too.
- By hand, against other decoders: 28 FLAC files (8 to 24 bits, 1 to 6 channels) have the same samples as libsndfile's. 10 MP3 files and 9 Ogg ones (each from
  mono at 8,000 Hz up, and by more than one encoder) are ffmpeg's but for rounding. 7,500 damaged files, with their checksums put right so
  that the damage is read, stopped nothing. In Chromium, 12 files are within 1 in 32,768 of the module's own.
- By hand, with SDL 3.4.22's `disk` driver: the pitch, loudness, side and length of what was written, for a sound played plainly, at twice the speed on the left,
  repeated, paused, fed, and five at once. The same in Chromium, by what reached the destination. `audio.c` under the address, undefined-behaviour and thread sanitizers.
