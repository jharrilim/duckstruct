//! Standard library `url` module (`use url`, then `url::parse`, `url::join`, `url::encode`,
//! `url::decode`, `url::parse_query`, `url::encode_query`, `url::Url`, `url::UrlError`):
//! URLs taken apart, put back together and resolved against each other, by RFC 3986, on
//! both backends. Written in Duckstruct, with no leaves.
//!
//! A `Url` keeps its path, query and fragment as written, still encoded: written back, it's
//! the text it was parsed from (with its scheme and host in lowercase), an encoded `/`
//! (`%2F`) in a path stays apart from a real one, and `join` works on the text as RFC
//! 3986 says to. `query_pairs()` and `decode` decode. `user` and `password` are kept
//! decoded, and encoded again when written.
//!
//! Decoding never fails, as a browser's doesn't: a `%` without two hex digits stays as it
//! is, and bytes that aren't UTF-8 become `�`. `encode` writes a space as `%20`;
//! `encode_query` writes one as `+`, as a browser's form does, and `parse_query` reads `+`
//! as a space.
//!
//! `Pair` is the prelude's (the `url` module's part of it), so the `http` module's `Pair`,
//! declared the same, is this one.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/url.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "url",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
