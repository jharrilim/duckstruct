---
title: audio
description: Sounds - playing them over each other, making them as they're played, hearing them with a microphone, and reading WAV, FLAC, MP3 and Ogg Vorbis files.
tableOfContents:
  maxHeadingLevel: 4
---

Sounds: playing them, several at once, reading them from WAV, FLAC, MP3 and Ogg Vorbis files, writing them as WAV files, and hearing them with a microphone. It's for a game's effects and music, and for
programs that make their own sound, or record it.

```duckstruct nocheck
use audio::{ Microphone, Sound, Speakers }
```

**Backends:** both. See [Targets](../../cli/#targets). To play or record anything, a native program needs
[SDL 3](../window/#sdl) where it runs, as `window` does. [In a page](#in-a-page) the browser does it. Reading, making and
writing sounds needs neither.

[`Speakers::open`](#speakersopen) opens the speakers, and [`play`](#speakersplay) starts a sound and returns at once. The sound
goes on by itself while the program does something else.

```duckstruct nocheck
use audio::{ Sound, Speakers }
use file::{ read_bytes }

let speakers = Speakers::open()?
let music = Sound::read(read_bytes("music.mp3").await?).await?
let bang = Sound::from_wav(read_bytes("bang.wav").await?)?

speakers.play(music, volume=0.4, repeat=true)
speakers.play(bang).finished().await
```

[`Microphone::open`](#microphoneopen) opens a microphone, which hears from then on. [`listen`](#microphonelisten) waits for some
of it, and [`read`](#microphoneread) returns what there is.

```duckstruct nocheck
use audio::{ Microphone }
use file::{ write_bytes }

let mic = Microphone::open().await?
let said = mic.listen(3000).await
mic.close()
write_bytes("said.wav", said.to_wav()).await?
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`devices`](#devices) | Returns the names of the speakers there are. |
| [`microphones`](#microphones) | Returns the names of the microphones there are. |

### Types

| Name | Description |
| --- | --- |
| [`AudioError`](#audioerror) | Why speakers or a microphone couldn't be opened, or a sound couldn't be read. |
| [`Microphone`](#microphone) | A microphone that's open. |
| [`Playing`](#playing) | A sound that's playing. |
| [`Sound`](#sound) | A sound, as samples. |
| [`Speakers`](#speakers) | What sounds come out of. |

## Functions

### `devices`

```duckstruct nocheck
f devices(): [string]
```

Returns the names of the speakers there are. They're the system's, and [`Speakers::open`](#speakersopen) takes one. The list is
empty when there are none, without SDL, and always in a page, which isn't told them.

```duckstruct nocheck
print(devices())   // e.g. ["Built-in Audio", "USB Headset"]
```

### `microphones`

```duckstruct nocheck
f microphones(): [string]
```

Returns the names of the microphones there are. They're the system's, and [`Microphone::open`](#microphoneopen) takes one. The list
is empty when there are none, without SDL, and always in a page.

## Types

### `AudioError`

```duckstruct nocheck
pub enum AudioError {
  NoSdl { message: string },
  Failed { message: string },
  BadSound { message: string },
}
```

Why speakers or a microphone couldn't be opened, or a sound couldn't be read. `message()` returns the message of any of them.

- `NoSdl`: SDL 3 isn't installed where the program runs, or is too old.
- `Failed`: the speakers or the microphone couldn't be opened. There are none, say, or a page's visitor said no.
- `BadSound`: the bytes aren't a WAV file, or are one of a kind that can't be read.

### `Microphone`

```duckstruct nocheck
pub opaque struct Microphone
```

A microphone that's open. Copies of it are the same one. It belongs to the thread that opened it, and closes when the program
ends.

It hears from when it's opened until it's closed, whatever the program does meanwhile. What isn't read is kept for a minute, and
then the oldest is dropped.

#### `Microphone.close`

```duckstruct nocheck
f close(self): boolean
```

Closes the microphone, and returns whether it was open. What wasn't read is gone.

#### `Microphone.hear`

```duckstruct nocheck
f hear(self, samples: [f64]): boolean
```

Has a [hidden](#microphonehidden) microphone hear samples, after what it has heard already. They're as [`Sound::of`](#soundof) takes
them, at the microphone's own rate. It returns `false`, and does nothing, for any other microphone.

**Stops the program** when there aren't as many samples for each channel.

#### `Microphone::hidden`

```duckstruct nocheck
f hidden(rate: i32 = 48000, channels: i32 = 1): Microphone
```

Returns a microphone that hears only what [`hear`](#microphonehear) gives it, for testing a program that listens. It needs neither a real
one nor SDL. [`listen`](#microphonelisten) doesn't wait on it: it returns what there is.

**Stops the program** for a `rate` or `channels` that [`Sound::of`](#soundof) wouldn't take.

```duckstruct
use audio::{ Microphone }

let mic = Microphone::hidden(rate=8000)
mic.hear([0.5, -0.5, 0.25])
print(mic.read().samples())   // [0.5, -0.5, 0.25]
print(mic.read().samples())   // []
```

#### `Microphone.is_open`

```duckstruct nocheck
f is_open(self): boolean
```

Returns whether the microphone is open. It is until [`close`](#microphoneclose), or in a page until it's unplugged or no
longer allowed.

#### `Microphone.listen`

```duckstruct nocheck
f listen(self, ms: number): Task<Sound>
```

Waits until the microphone has heard `ms` milliseconds, and returns them. They start where the last `read` or `listen` ended, so
one after another they miss nothing. Other tasks run meanwhile. When the microphone is closed before that, it returns what
there was. So with `infinity` it listens until then.

#### `Microphone::open`

```duckstruct nocheck
f open(device: string = "", rate: i32 = 48000, channels: i32 = 1): Task<Result<Microphone, AudioError>>
```

Opens a microphone: the one the system has programs use, or the one named `device`, of [`microphones`](#microphones). What it hears
comes as `rate` samples a second for each of `channels`, whatever the microphone's own are.

Natively that's done at once. In a page the browser first asks the visitor, [if it may](#in-a-page). On macOS the system asks,
for the terminal that the program runs in, or for the program's own app: one in a bundle needs `NSMicrophoneUsageDescription` in its
`Info.plist`.

**Errors:** `NoSdl` without SDL. `Failed` when there's no microphone, or none of that name, when a page isn't allowed to use it, and in a thread
other than the program's first.
**Stops the program** for a `rate` or `channels` that [`Sound::of`](#soundof) wouldn't take.

#### `Microphone.read`

```duckstruct nocheck
f read(self): Sound
```

Returns what the microphone has heard since the last `read` or `listen`. It doesn't wait, so that can be nothing: a sound without
samples. A program that draws how loud it is, say, calls it once a frame:

```duckstruct nocheck
let loudest = for s in mic.read().samples() |0.0| |most| if s > most { s } else { most }
```

### `Playing`

```duckstruct nocheck
pub opaque struct Playing
```

A sound that's playing. [`Speakers.play`](#speakersplay) and [`Speakers.feed`](#speakersfeed) return one, which can be
ignored. Copies of it are the same sound.

Its methods that change something return `false` once it's over, and do nothing then.

#### `Playing.finished`

```duckstruct nocheck
f finished(self): Task<boolean>
```

Waits until the sound is over, or stopped, and returns `true`. Other tasks run meanwhile. One that repeats, or is
[fed](#speakersfeed), is only over when it's stopped. On [hidden speakers](#speakershidden) a sound that ends does so at once.

#### `Playing.is_playing`

```duckstruct nocheck
f is_playing(self): boolean
```

Returns whether the sound isn't over yet. A paused one isn't, and one that's fed isn't until it's stopped, even with
nothing left to play.

#### `Playing.left`

```duckstruct nocheck
f left(self): f64
```

Returns how long there's still to hear of the sound, in milliseconds. It's 0 once it's over, and `infinity` for one that
repeats. It counts the speakers' own delay, so it can start a little above the sound's length.

#### `Playing.pause`

```duckstruct nocheck
f pause(self): boolean
```

Holds the sound where it is, until [`resume`](#playingresume).

#### `Playing.push`

```duckstruct nocheck
f push(self, samples: [f64]): boolean
```

Adds samples to a sound that's [fed](#speakersfeed), after those it has. They're as [`Sound::of`](#soundof) takes them. It
returns `false` for any other sound.

#### `Playing.resume`

```duckstruct nocheck
f resume(self): boolean
```

Goes on with a sound that was paused.

#### `Playing.set_speed`

```duckstruct nocheck
f set_speed(self, speed: number): boolean
```

Changes how fast the sound is played, and so how high it is, as [`play`](#speakersplay)'s `speed` does.

#### `Playing.set_volume`

```duckstruct nocheck
f set_volume(self, volume: number): boolean
```

Changes how loud the sound is, where 1 is as it was made.

#### `Playing.stop`

```duckstruct nocheck
f stop(self): boolean
```

Ends the sound, and returns whether it was still playing.

### `Sound`

```duckstruct nocheck
pub struct Sound {
  rate: i32,       // samples a second, for each channel
  channels: i32,
  pcm: bytes,      // 16-bit samples, the low byte first
}
```

A sound, as samples. With two channels they're the left and the right, and `pcm` has a sample of each in turn. `==`
compares two sounds' samples.

#### `Sound.duration`

```duckstruct nocheck
f duration(self): f64
```

Returns how long the sound is, in milliseconds.

#### `Sound::from_wav`

```duckstruct nocheck
f from_wav(data: bytes): Result<Sound, AudioError>
```

Reads a WAV file. Its samples can have 8, 16, 24 or 32 bits, or be floats of 32 or 64, and are kept as 16 bits. It can have up
to 8 channels, and from 1,000 to 384,000 samples a second. A file that was cut off is read as far as it goes.

**Errors:** when it isn't a WAV file, has no samples, or has them packed in another way (ADPCM, for example).

[`Sound::read`](#soundread) reads these too, and other kinds, but has to be waited for.

#### `Sound::of`

```duckstruct nocheck
f of(rate: i32, samples: [f64], channels: i32 = 1): Sound
```

Makes a sound from samples, each from -1 to 1. What's outside that is cut off there. With more than one channel, `samples` has one of
each in turn.

**Stops the program** when `rate` isn't from 1,000 to 384,000, `channels` isn't from 1 to 8, or there aren't as many samples for each
channel.

```duckstruct
use audio::{ Sound }
use math::{ Math, pi }

// Half a second of the A above middle C.
let a = Sound::of(44100, for i in 0..22050 { (2.0 * pi * 440.0 * (i as f64) / 44100.0).sin() * 0.5 })
print(a.duration())           // 500
print(a.to_wav().length())    // 44144
```

#### `Sound::read`

```duckstruct nocheck
f read(data: bytes): Task<Result<Sound, AudioError>>
```

Reads a sound file: WAV, FLAC, MP3 or Ogg Vorbis. Which one it is comes from what the file starts with, not from its name.

| Format | What can be read |
| --- | --- |
| WAV | What [`Sound::from_wav`](#soundfrom_wav) reads. |
| FLAC | All of it. |
| MP3 | MPEG 1, 2 and 2.5, layer 3. The silence an encoder puts at each end is left out when the file says how long that is. |
| Ogg Vorbis | All but what some of the first encoders made ("floor 0"). Of a file with several streams, the first. |

The samples are kept as 16 bits, and there can be up to 8 channels, in the order a WAV file has them. The whole file is read at
once: a three-minute song takes about half a second, and 32 MB. Nothing else in the program runs meanwhile, but in a page,
[where the browser reads it](#reading-files-in-a-page).

**Errors:** when it's another kind of file, is damaged, or has no samples. An MP3 file that's damaged or cut off is read around that.
Opus files can't be read.

```duckstruct nocheck
use audio::{ Sound }
use file::{ read_bytes }

let song = Sound::read(read_bytes("song.ogg").await?).await?
print(song.duration())   // e.g. 183920.5
```

#### `Sound.samples`

```duckstruct nocheck
f samples(self): [f64]
```

Returns the samples, each from -1 to 1, as [`Sound::of`](#soundof) takes them.

```duckstruct
use audio::{ Sound }

print(Sound::of(8000, [0.0, 0.5, -1.0]).samples())   // [0, 0.5, -1]
```

#### `Sound.to_wav`

```duckstruct nocheck
f to_wav(self): bytes
```

Returns the sound as a WAV file, of 16 bits.

### `Speakers`

```duckstruct nocheck
pub opaque struct Speakers
```

What sounds come out of. Copies of it are the same speakers. They belong to the thread that opened them.
They close when the program ends, which cuts off what's playing.

#### `Speakers.close`

```duckstruct nocheck
f close(self): boolean
```

Closes the speakers, which stops everything playing on them. It returns whether they were open.

#### `Speakers.feed`

```duckstruct nocheck
f feed(self, rate: i32, channels: i32 = 1, volume: number = 1): Playing
```

Starts a sound that's made as it's played. It's silent until [`push`](#playingpush) adds some, and again when that runs out. So a program
keeps a little ahead: [`left`](#playingleft) returns how far.

```duckstruct nocheck
use audio::{ Speakers }
use math::{ Math, pi }
use time::{ sleep }

// Two seconds of a siren, a tenth of a second at a time.
let speakers = Speakers::open()?
let siren = speakers.feed(44100)
f wave(i: i32): f64 {
  let seconds = (i as f64) / 44100.0
  (2.0 * pi * 600.0 * seconds + 100.0 * (seconds * 6.0).sin()).sin() * 0.2
}
for n in 0..20 {
  siren.push(for i in n * 4410..(n + 1) * 4410 { wave(i) })
  sleep(siren.left() - 200.0).await
}
sleep(siren.left()).await
```

**Stops the program** when `rate`, `channels` or `volume` isn't one that a sound can have.

#### `Speakers::hidden`

```duckstruct nocheck
f hidden(): Speakers
```

Returns speakers that nothing is heard from, for tests. [`played`](#speakersplayed) returns what they were given, and time only
passes for their sounds when [`pass`](#speakerspass) says so. They need no SDL and no page.

```duckstruct
use audio::{ Sound, Speakers }

let speakers = Speakers::hidden()
let beep = Sound::of(1000, for i in 0..500 { if i % 4 < 2 { 0.5 } else { -0.5 } })
let playing = speakers.play(beep)
speakers.pass(400)
print(playing.left())                 // 100
speakers.pass(100)
print(playing.is_playing())           // false
print(speakers.played() == [beep])    // true
```

#### `Speakers.is_open`

```duckstruct nocheck
f is_open(self): boolean
```

Returns whether the speakers are open: until [`close`](#speakersclose).

#### `Speakers::open`

```duckstruct nocheck
f open(device: string = ""): Result<Speakers, AudioError>
```

Opens the speakers that the system has sound go to, or those that [`devices`](#devices) calls `device`. Without a name they follow the system: when
the user plugs in headphones, the sound goes there.

**Errors:** when there are no speakers, or none of that name; when SDL 3 [isn't there](../window/#sdl); and on any thread but the
program's first. A program that's as good without sound can go on with [silent ones](#speakerssilent).

#### `Speakers.pass`

```duckstruct nocheck
f pass(self, ms: number): boolean
```

Has `ms` milliseconds pass for [hidden speakers](#speakershidden). It returns `false` for any others, whose time is the real one.

#### `Speakers.play`

```duckstruct nocheck
f play(
  self,
  sound: Sound,
  volume: number = 1,
  speed: number = 1,
  pan: number = 0,
  repeat: boolean = false,
): Playing
```

Plays a sound, over whatever else is playing, and returns at once.

- `volume` is 1 for as loud as it was made, and 0.5 for half that. Many loud sounds together are cut off at the loudest there is, so
  make them quieter if they crackle.
- `speed` is 2 for twice as fast, which is also an octave higher. It's from 0.01 to 100.
- `pan` goes from -1, only on the left, to 1, only on the right. It does nothing for a sound with more than two channels.
- `repeat` starts it again each time it ends, with no gap, until it's [stopped](#playingstop).

**Stops the program** when `volume` is below 0, or `speed` or `pan` isn't in its range.

```duckstruct nocheck
speakers.play(step, volume=0.5, speed=0.9 + random() * 0.2, pan=-0.3)
```

#### `Speakers.played`

```duckstruct nocheck
f played(self): [Sound]
```

Returns the sounds that [hidden speakers](#speakershidden) were given to play since the last call, in order. They keep the last 256.

#### `Speakers.set_volume`

```duckstruct nocheck
f set_volume(self, volume: number): boolean
```

Changes how loud everything is, on top of each sound's own volume. It returns whether the speakers are open.

#### `Speakers::silent`

```duckstruct nocheck
f silent(): Speakers
```

Returns speakers that nothing is heard from, where each sound takes as long as it would. They're for a program to go on with when it can't
open any:

```duckstruct nocheck
let speakers = match Speakers::open() {
  Result::Ok { value } => value,
  Result::Err {} => Speakers::silent(),
}
```

## Notes

### Who mixes the sounds

None of a program's own code runs while the speakers wait for it. A sound is handed over whole, and SDL, or the browser, mixes
those that are playing on a thread of its own. So a slow frame, or a busy program, doesn't make a sound stutter. Only one that's
[fed](#speakersfeed) can run out, if the program is late with more.

### In a page

In JavaScript, the browser plays the sounds, and listens, with its Web Audio.

- **A page may play nothing until it's clicked,** or a key is pressed in it. [`open`](#speakersopen) works before that, but a
  sound goes by unheard, taking as long as it would. One that repeats or is [fed](#speakersfeed) starts at the click.
- **There's one device,** the one the browser uses, so [`devices`](#devices) returns `[]`.

- **The visitor is asked for the microphone,** the first time [`Microphone::open`](#microphoneopen) is called, and can say no. Browsers only
  allow it on a page that came over HTTPS, or from `localhost`. It can't be opened with `sync`. What a browser does to a voice in a call
  (taking out echoes and noise) is off, so it's heard as it would be natively.

In a [worker](../browser/#workers), or run with Node, there's no page, so `open` returns an error, and hidden and silent speakers work
as they do anywhere, as hidden microphones do.

### Reading files in a page

[`Sound::read`](#soundread) has the browser read FLAC, MP3 and Ogg files, on a thread of its own, so the page goes on. A sample may
differ by 1 in 32,768 from what's read natively.

Where there's no page (a worker, or Node), or the browser can't read the file, the module's own code does it instead. In JavaScript that's 10
to 50 times slower, and nothing else runs meanwhile. It also reads an Ogg file of about a second or less, whose end Chrome would
leave out. That code adds about 250 KB to the script of a program that calls `Sound::read`.

## See also

- [`window`](../window/), for a game's window, and [how to give SDL with it](../window/#sdl-beside-the-program).
- [A brick breaker](https://github.com/jharrilim/duckstruct/tree/main/examples/brick-breaker), a game that makes its own sounds.
- [`browser`](../browser/), for all of a browser's Web Audio.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/audio.md).
