//! The file an index is kept in, the same as `examples/vector-db/src/disk.ds` describes.

use std::fs::File;
use std::io::{self, BufReader, Read, Write};
use std::path::{Path, PathBuf};

use crate::graph::Graph;
use crate::index::Index;

const FORMAT: &[u8] = b"DUCKVEC1";

/// What's written to the file for `index`.
pub fn bytes(index: &Index) -> Vec<u8> {
  let mut out = Vec::with_capacity(index.ids.len() * (index.dimensions * 4 + 200));
  let Index {
    ids, tags, graph, ..
  } = index;
  out.extend(FORMAT);
  let sizes = [
    index.dimensions,
    ids.len(),
    graph.layers.len(),
    graph.entry as usize,
  ];
  numbers(&mut out, sizes.into_iter().map(|n| n as u32));
  texts(&mut out, ids.iter());
  numbers(
    &mut out,
    index.removed.iter().map(|&removed| u32::from(removed)),
  );
  numbers(&mut out, tags.iter().map(|own| own.len() as u32));
  texts(&mut out, tags.iter().flat_map(|own| own.keys()));
  texts(&mut out, tags.iter().flat_map(|own| own.values()));
  numbers(&mut out, graph.same.iter().map(|&place| place as u32));
  for links in &graph.layers {
    numbers(&mut out, links.iter().map(|own| own.len() as u32));
    numbers(&mut out, links.iter().flatten().copied());
  }
  for vector in &index.vectors {
    out.extend(vector.iter().flat_map(|x| x.to_le_bytes()));
  }
  out
}

/// A list of numbers: how many there are, and then each.
fn numbers(out: &mut Vec<u8>, xs: impl Iterator<Item = u32>) {
  let at = out.len();
  out.extend([0; 4]);
  out.extend(xs.flat_map(u32::to_le_bytes));
  let count = (out.len() - at) / 4 - 1;
  out[at..at + 4].copy_from_slice(&(count as u32).to_le_bytes());
}

/// Texts as how many bytes each takes, and then all of them.
fn texts<'a>(out: &mut Vec<u8>, xs: impl Iterator<Item = &'a String> + Clone) {
  numbers(out, xs.clone().map(|x| x.len() as u32));
  for x in xs {
    out.extend(x.as_bytes());
  }
}

/// Writes `data` beside the file at `path`, and then puts it in its place.
pub fn write(path: &Path, data: &[u8]) -> io::Result<()> {
  let mut beside = path.as_os_str().to_owned();
  beside.push(".new");
  let beside = PathBuf::from(beside);
  let mut out = File::create(&beside)?;
  out.write_all(data)?;
  out.sync_all()?;
  std::fs::rename(beside, path)
}

pub fn load(path: &Path) -> io::Result<Index> {
  let mut from = BufReader::with_capacity(1 << 20, File::open(path)?);
  let mut format = [0; 8];
  from.read_exact(&mut format)?;
  if format != FORMAT {
    return Err(wrong("not a file of vectors"));
  }
  let sizes = read_numbers(&mut from)?;
  let [dimensions, count, layer_count, entry] = sizes[..] else {
    return Err(wrong("damaged"));
  };
  let ids = read_texts(&mut from)?;
  let removed: Vec<bool> = read_numbers(&mut from)?
    .into_iter()
    .map(|mark| mark == 1)
    .collect();
  let tag_counts = read_numbers(&mut from)?;
  let names = read_texts(&mut from)?;
  let mut pairs = names.into_iter().zip(read_texts(&mut from)?);
  let same = read_numbers(&mut from)?
    .into_iter()
    .map(|place| place as i32)
    .collect();
  let mut layers = Vec::new();
  for _ in 0..layer_count {
    let counts = read_numbers(&mut from)?;
    let links = read_numbers(&mut from)?;
    let mut rest = &links[..];
    let layer = counts.into_iter().map(|count| {
      let (own, others) = rest.split_at(count as usize);
      rest = others;
      own.to_vec()
    });
    layers.push(layer.collect());
  }
  let mut row = vec![0; dimensions as usize * 4];
  let mut vectors = Vec::with_capacity(count as usize);
  for _ in 0..count {
    from.read_exact(&mut row)?;
    let numbers = row
      .chunks_exact(4)
      .map(|x| f32::from_le_bytes(x.try_into().unwrap()));
    vectors.push(numbers.collect());
  }
  Ok(Index {
    dimensions: dimensions as usize,
    vectors,
    tags: tag_counts
      .into_iter()
      .map(|count| pairs.by_ref().take(count as usize).collect())
      .collect(),
    removed_count: removed.iter().filter(|&&removed| removed).count(),
    places: ids
      .iter()
      .enumerate()
      .filter(|(place, _)| !removed[*place])
      .map(|(place, id)| (id.clone(), place))
      .collect(),
    removed,
    ids,
    graph: Graph {
      layers,
      entry,
      same,
    },
  })
}

fn wrong(what: &str) -> io::Error {
  io::Error::new(io::ErrorKind::InvalidData, what)
}

fn read_numbers(from: &mut impl Read) -> io::Result<Vec<u32>> {
  let mut count = [0; 4];
  from.read_exact(&mut count)?;
  let mut data = vec![0; u32::from_le_bytes(count) as usize * 4];
  from.read_exact(&mut data)?;
  Ok(
    data
      .chunks_exact(4)
      .map(|x| u32::from_le_bytes(x.try_into().unwrap()))
      .collect(),
  )
}

fn read_texts(from: &mut impl Read) -> io::Result<Vec<String>> {
  let sizes = read_numbers(from)?;
  let mut read = |size| {
    let mut text = vec![0; size as usize];
    from.read_exact(&mut text)?;
    String::from_utf8(text).map_err(|_| wrong("damaged"))
  };
  sizes.into_iter().map(&mut read).collect()
}
