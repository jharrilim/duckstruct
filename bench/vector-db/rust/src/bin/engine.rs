//! The index by itself, without a server: `engine COUNT DIMENSIONS FILE`. `../../engine.ds` is the
//! same in Duckstruct, and has to print the same but for the times.

use std::path::Path;
use std::time::Instant;

use vector_db::disk;
use vector_db::index::{Index, Tags, Wanted};
use vector_db::sample::Sample;

fn ms(since: Instant) -> f64 {
  since.elapsed().as_secs_f64() * 1000.0
}

fn main() {
  let args: Vec<String> = std::env::args().collect();
  let (count, dimensions): (i32, i32) = (args[1].parse().unwrap(), args[2].parse().unwrap());
  let path = Path::new(&args[3]);
  let made = Sample {
    seed: 5,
    dimensions,
    clusters: (count / 20).max(1),
    spread: 0.5,
  };
  let vectors: Vec<Vec<f32>> = (0..count).map(|at| made.vector(at)).collect();
  let queries: Vec<Vec<f32>> = (count..count + 1000).map(|at| made.vector(at)).collect();

  let start = Instant::now();
  let mut index = Index::new(dimensions as usize);
  for (i, vector) in vectors.into_iter().enumerate() {
    let tags = Tags::from([("n".to_string(), (i % 4).to_string())]);
    index.put(format!("v{i}"), vector, tags);
  }
  println!("ms build {}", ms(start));

  let near = searches("graph", &index, &queries, Tags::new(), false);
  let nearest = searches("exact", &index, &queries, Tags::new(), true);
  let tagged = Tags::from([("n".to_string(), "1".to_string())]);
  searches("tagged", &index, &queries, tagged, false);
  let pairs = near.iter().zip(&nearest);
  let found: usize = pairs
    .map(|(near, nearest)| near.iter().filter(|id| nearest.contains(id)).count())
    .sum();
  println!("found {found} of {}", queries.len() * 10);

  let start = Instant::now();
  disk::write(path, &disk::bytes(&index)).unwrap();
  println!("ms save {}", ms(start));
  let start = Instant::now();
  let loaded = disk::load(path).unwrap();
  println!("ms load {}", ms(start));
  println!("vectors {}", loaded.places.len());
}

/// Searches for each of `queries`, and gives the ids each found.
fn searches(
  what: &str,
  index: &Index,
  queries: &[Vec<f32>],
  tags: Tags,
  exact: bool,
) -> Vec<Vec<String>> {
  let mut times = Vec::new();
  let mut ids = Vec::new();
  let mut scores = 0.0;
  for query in queries {
    let start = Instant::now();
    let wanted = Wanted {
      query: query.clone(),
      k: 10,
      tags: tags.clone(),
      candidates: 50,
      exact,
    };
    let found = index.search(&wanted);
    times.push(ms(start));
    scores += found.iter().map(|one| f64::from(one.score)).sum::<f64>();
    ids.push(found.iter().map(|one| one.id.to_string()).collect());
  }
  times.sort_by(f64::total_cmp);
  println!("ms {what} {}", times[times.len() / 2]);
  println!("ms {what}-slow {}", times[times.len() * 99 / 100]);
  println!("scores {what} {scores}");
  ids
}
