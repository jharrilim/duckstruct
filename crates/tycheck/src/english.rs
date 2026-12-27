//! Writing messages in English.

/// `thing` in backticks after "a" or "an", by how it's read out: "an `Option`", "an
/// `array`", "an `E`" (a letter read "ee"), "a `User`", "a `[number]`".
pub(crate) fn a(thing: impl std::fmt::Display) -> String {
  let thing = thing.to_string();
  format!("{} `{}`", article(&thing), thing)
}

/// `items` joined as a list in a sentence: "`A`", "`A` and `B`", "`A`, `B` and `C`".
pub(crate) fn and_list(items: &[String]) -> String {
  match items {
    [] => String::new(),
    [one] => one.clone(),
    [rest @ .., last] => format!("{} and {}", rest.join(", "), last),
  }
}

/// "a" or "an" for `word`, as it's read out.
fn article(word: &str) -> &'static str {
  // (Another module's type is written without the module: `simd/f32x4` is "an `f32x4`".)
  let ends = |c: char| !c.is_alphanumeric() && !"_/".contains(c);
  let name = &word[..word.find(ends).unwrap_or(word.len())];
  let own = name.rfind('/').map_or(word, |at| &word[at + 1..]);
  // Letters read by their names: "an `HTMLElement`", "a `UIEvent`".
  let mut letters = own.chars();
  if let (Some(first), Some(second)) = (letters.next(), letters.next()) {
    if first.is_ascii_uppercase() && second.is_ascii_uppercase() {
      return match "AEFHILMNORSX".contains(first) {
        true => "an",
        false => "a",
      };
    }
  }
  let lower = own.to_lowercase();
  let mut chars = lower.chars();
  let Some(first) = chars.next() else {
    return "a";
  };
  let rest: String = chars.collect();
  let an = match first {
    // A letter on its own, or before digits, is read by its name: "an `F`", "a `T`",
    // "an `f64`", "a `u8`".
    c if c.is_ascii_alphabetic() && !rest.starts_with(|c: char| c.is_ascii_alphabetic()) => {
      "aefhilmnorsx".contains(c)
    }
    'a' | 'e' | 'i' | 'o' => true,
    // "a `Union`", "a `User`", "a `Utility`", but "an `Unknown`".
    'u' => {
      let mut next = rest.chars();
      !matches!(
        (next.next(), next.next()),
        (Some('n' | 's' | 't'), Some('a' | 'e' | 'i' | 'o' | 'u'))
      )
    }
    // "an `8`", "an `11`", "an `18`", "an `80`".
    '8' => true,
    '1' => matches!(lower.as_str(), "11" | "18"),
    _ => false,
  };
  if an {
    "an"
  } else {
    "a"
  }
}

#[cfg(test)]
mod tests {
  use super::{a, and_list};

  #[test]
  fn lists() {
    let items = |xs: &[&str]| xs.iter().map(|x| x.to_string()).collect::<Vec<_>>();
    assert_eq!(and_list(&items(&["`A`"])), "`A`");
    assert_eq!(and_list(&items(&["`A`", "`B`"])), "`A` and `B`");
    assert_eq!(and_list(&items(&["`A`", "`B`", "`C`"])), "`A`, `B` and `C`");
  }

  #[test]
  fn articles() {
    for (thing, written) in [
      ("Option", "an `Option`"),
      ("array", "an `array`"),
      ("object", "an `object`"),
      ("E", "an `E`"),
      ("T", "a `T`"),
      ("Union", "a `Union`"),
      ("User", "a `User`"),
      ("Unknown", "an `Unknown`"),
      ("number", "a `number`"),
      ("string", "a `string`"),
      ("boolean", "a `boolean`"),
      ("Task<string>", "a `Task<string>`"),
      ("[number]", "a `[number]`"),
      ("8", "an `8`"),
      ("11", "an `11`"),
      ("12", "a `12`"),
      ("u8", "a `u8`"),
      ("f64", "an `f64`"),
      ("simd/f32x4", "an `simd/f32x4`"),
      ("shapes/Circle", "a `shapes/Circle`"),
      ("[simd/f32x4]", "a `[simd/f32x4]`"),
      ("i32", "an `i32`"),
      ("Error", "an `Error`"),
      ("E::A", "an `E::A`"),
    ] {
      assert_eq!(a(thing), written);
    }
  }
}
