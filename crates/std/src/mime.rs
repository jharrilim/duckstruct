//! Standard library `mime` module (`use mime`, then `mime::type_of`, `mime::parse`,
//! `mime::parse_list`, `mime::MediaType`, `mime::MimeError`): the media type a file name says, and
//! `content-type` and `accept` headers taken apart (RFC 9110), on both backends. Written in
//! Duckstruct, with no leaves.
//!
//! `type_of` looks the file's extension up, ignoring case, in a table of about 100 common
//! ones; text types say `; charset=utf-8`, as strings are UTF-8. An extension it doesn't
//! have is `Option::None`, not a guess.
//!
//! `parse` takes one media type: its type and subtype in lowercase, then its
//! parameters in order, each name in lowercase and each value as written (a quoted one
//! unquoted). Space around `/` isn't allowed; around `;` and `=`'s parameter it is. An empty
//! parameter (`;;`, or a `;` at the end) is skipped; one named twice is an error.
//! `parse_list` takes a list of them, as an `accept` header has it: split at commas
//! outside quotes, empty entries skipped. `q` is a parameter like any other.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/mime.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "mime",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
