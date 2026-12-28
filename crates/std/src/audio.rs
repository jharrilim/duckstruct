//! Standard library `audio` module (`use audio::{ Sound, Speakers }`): sounds, and playing them (see
//! docs/design/audio.md): natively by SDL's mixing, and in a page by Web Audio's.
//!
//! `Speakers` and `Playing` are opaque: handles into the runtime's tables, which only this module's code
//! reads. The leaves are the LLVM backend's, by name, in `audio.c`, and `js/audio.js`'s. None waits: `wait` says how
//! long until it's worth asking again whether a sound is over, which the module then sleeps for.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = concat!(
  include_str!("../ds/audio/audio.ds"),
  include_str!("../ds/audio/flac.ds"),
  include_str!("../ds/audio/mp3_tables.ds"),
  include_str!("../ds/audio/mp3.ds"),
  include_str!("../ds/audio/vorbis.ds"),
);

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

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "audio",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    leaf("__audio_open", || signature("s", 'n')),
    leaf("__audio_hidden", || signature("n", 'n')),
    leaf("__audio_why", || signature("", 'n')),
    leaf("__audio_message", || signature("", 's')),
    leaf("__audio_devices", || signature("", 's')),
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
  ],
};
