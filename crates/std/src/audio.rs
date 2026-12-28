//! Standard library `audio` module (`use audio::{ Sound, Speakers }`): sounds, and playing them (see
//! docs/design/audio.md): natively by SDL's mixing, and in a page by Web Audio's.
//!
//! `Speakers`, `Playing` and `Microphone` are opaque: handles into the runtime's tables, which only this module's code
//! reads. The leaves are the LLVM backend's, by name, in `audio.c`, and `js/audio.js`'s. None waits: `wait` says how
//! long until it's worth asking again whether a sound is over, which the module then sleeps for. But `decode` and `mic_ask`, a page's only, are waited for (`audio.js.ds` and `audio.native.ds`).

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

/// The module's source, with the target's own part.
macro_rules! source {
  ($own:literal) => {
    concat!(
      include_str!($own),
      include_str!("../ds/audio/audio.ds"),
      include_str!("../ds/audio/flac.ds"),
      include_str!("../ds/audio/mp3_tables.ds"),
      include_str!("../ds/audio/mp3.ds"),
      include_str!("../ds/audio/vorbis.ds"),
    )
  };
}
const SOURCE: &str = source!("../ds/audio/audio.native.ds");
const JS_SOURCE: &str = source!("../ds/audio/audio.js.ds");

/// A leaf's signature, written with a letter for each type: `n`umber, `s`tring, `b`ytes.
fn signature(params: &str, ret: char) -> Ty {
  let ty = |c| match c {
    's' => Ty::String(None),
    'b' => Ty::Bytes(None),
    _ => Ty::number(),
  };
  Ty::Function {
    params: params.chars().map(ty).collect(),
    ret: Some(Box::new(ty(ret))),
  }
}

const fn leaf(name: &'static str, signature: fn() -> Ty) -> ExternalDescriptor {
  ExternalDescriptor {
    name,
    backends: BackendSet::ALL,
    signature,
  }
}

/// `__audio_decode(data, rate)`: the samples and then how many channels there are, or nothing. A task, as the browser
/// takes its time.
fn decode_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Bytes(None), Ty::number()],
    ret: Some(Box::new(Ty::Task(Box::new(Ty::Bytes(None))))),
  }
}

/// `__audio_mic_ask(name, rate, channels)`: `__audio_mic_open` in a page, a task, as the person is asked.
fn ask_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None), Ty::number(), Ty::number()],
    ret: Some(Box::new(Ty::Task(Box::new(Ty::number())))),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "audio",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: Some(JS_SOURCE),
  globals: &[],
  externals: &[
    leaf("__audio_open", || signature("s", 'n')),
    leaf("__audio_hidden", || signature("n", 'n')),
    leaf("__audio_why", || signature("", 'n')),
    leaf("__audio_message", || signature("", 's')),
    leaf("__audio_devices", || signature("n", 's')),
    leaf("__audio_close", || signature("n", 'n')),
    leaf("__audio_is_open", || signature("n", 'n')),
    leaf("__audio_play", || signature("nnnbnnnn", 'n')),
    leaf("__audio_push", || signature("nb", 'n')),
    leaf("__audio_stop", || signature("n", 'n')),
    leaf("__audio_playing", || signature("n", 'n')),
    leaf("__audio_left", || signature("n", 'n')),
    leaf("__audio_wait", || signature("n", 'n')),
    leaf("__audio_volume", || signature("nn", 'n')),
    leaf("__audio_voice_volume", || signature("nn", 'n')),
    leaf("__audio_speed", || signature("nn", 'n')),
    leaf("__audio_pause", || signature("nn", 'n')),
    leaf("__audio_pass", || signature("nn", 'n')),
    leaf("__audio_next", || signature("n", 'n')),
    leaf("__audio_given", || signature("nn", 'n')),
    leaf("__audio_given_pcm", || signature("n", 'b')),
    leaf("__audio_mic_hidden", || signature("nn", 'n')),
    leaf("__audio_mic_hear", || signature("nb", 'n')),
    leaf("__audio_mic_take", || signature("nn", 'b')),
    leaf("__audio_mic_wait", || signature("nn", 'n')),
    leaf("__audio_mic_is_open", || signature("n", 'n')),
    leaf("__audio_mic_close", || signature("n", 'n')),
    ExternalDescriptor {
      name: "__audio_mic_open",
      backends: BackendSet::LLVM,
      signature: || signature("snn", 'n'),
    },
    ExternalDescriptor {
      name: "__audio_mic_ask",
      backends: BackendSet::JS,
      signature: ask_ty,
    },
    ExternalDescriptor {
      name: "__audio_decode",
      backends: BackendSet::JS,
      signature: decode_ty,
    },
  ],
};
