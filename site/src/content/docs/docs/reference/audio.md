---
title: audio
description: Sounds - playing them over each other, making them as they're played, and reading and writing WAV files.
tableOfContents:
  maxHeadingLevel: 4
---

Sounds: playing them, several at once, and reading and writing them as WAV files. It's for a game's effects and music, and for
programs that make their own sound.

```duckstruct nocheck
use audio::{ Sound, Speakers }
```

**Backends:** both. See [Targets](../../cli/#targets). To play anything, a native program needs
[SDL 3](../window/#sdl) where it runs, as `window` does. [In a page](#in-a-page) the browser plays it. Reading, making and
writing sounds needs neither.

[`Speakers::open`](#speakersopen) opens the speakers, and [`play`](#speakersplay) starts a sound and returns at once. The sound
goes on by itself while the program does something else.

```duckstruct nocheck
use audio::{ Sound, Speakers }
use file::{ read_bytes }

let speakers = Speakers::open()?
let music = Sound::from_wav(read_bytes("music.wav").await?)?
let bang = Sound::from_wav(read_bytes("bang.wav").await?)?

speakers.play(music, volume=0.4, repeat=true)
speakers.play(bang).finished().await
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`devices`](#devices) | Returns the names of the speakers there are. |

### Types

| Name | Description |
| --- | --- |
| [`AudioError`](#audioerror) | Why speakers couldn't be opened, or a sound couldn't be read. |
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

## Types

### `AudioError`

```duckstruct nocheck
pub enum AudioError {
  NoSdl { message: string },
  Failed { message: string },
  BadSound { message: string },
}
```

Why speakers couldn't be opened, or a sound couldn't be read. `message()` returns the message of any of them.

- `NoSdl`: SDL 3 isn't installed where the program runs, or is too old.
- `Failed`: the speakers couldn't be opened. There are none, say.
- `BadSound`: the bytes aren't a WAV file, or are one of a kind that can't be read.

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

**Errors:** when it isn't a WAV file, has no samples, or has them packed in another way (ADPCM, for example). MP3, FLAC and Ogg
files can't be read yet.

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

In JavaScript, the browser plays the sounds, with its Web Audio.

- **A page may play nothing until it's clicked,** or a key is pressed in it. [`open`](#speakersopen) works before that, but a
  sound goes by unheard, taking as long as it would. One that repeats or is [fed](#speakersfeed) starts at the click.
- **There's one device,** the one the browser uses, so [`devices`](#devices) returns `[]`.

In a [worker](../browser/#workers), or run with Node, there's no page, so `open` returns an error, and hidden and silent speakers work
as they do anywhere.

### What it doesn't do yet

- Reading MP3, FLAC and Ogg files, and recording from a microphone.

## See also

- [`window`](../window/), for a game's window, and [how to give SDL with it](../window/#sdl-beside-the-program).
- [A brick breaker](https://github.com/jharrilim/duckstruct/tree/main/examples/brick-breaker), a game that makes its own sounds.
- [`browser`](../browser/), for all of a browser's Web Audio.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/audio.md).
