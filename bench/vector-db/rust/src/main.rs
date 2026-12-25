//! The server, with the requests and answers of `examples/vector-db/src/api.ds`.

use std::path::PathBuf;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, RwLock};

use axum::extract::{Path, State};
use axum::http::StatusCode;
use axum::response::{IntoResponse, Response};
use axum::routing::{get, post};
use axum::{body::Bytes, Json, Router};
use serde::{Deserialize, Serialize};

use vector_db::disk;
use vector_db::index::{Index, Tags, Wanted};

const MOST: usize = 1000;

struct Db {
  index: RwLock<Index>,
  searches: AtomicU64,
  saving: tokio::sync::Mutex<()>,
  path: Option<PathBuf>,
}

#[derive(Deserialize)]
struct NewVector {
  vector: Vec<f32>,
  #[serde(default)]
  tags: Tags,
}

#[derive(Deserialize)]
struct Query {
  vector: Vec<f32>,
  k: Option<usize>,
  #[serde(default)]
  tags: Tags,
  candidates: Option<usize>,
  #[serde(default)]
  exact: bool,
}

#[derive(Serialize)]
struct Stored {
  id: String,
}

#[derive(Serialize)]
struct Results<T> {
  results: T,
}

#[derive(Serialize)]
struct Stats {
  vectors: usize,
  dimensions: usize,
  searches: u64,
}

#[derive(Serialize)]
struct Saved {
  vectors: usize,
  bytes: usize,
}

struct Problem(StatusCode, String);

impl IntoResponse for Problem {
  fn into_response(self) -> Response {
    #[derive(Serialize)]
    struct Body {
      error: String,
    }
    (self.0, Json(Body { error: self.1 })).into_response()
  }
}

fn bad(error: impl ToString) -> Problem {
  Problem(StatusCode::BAD_REQUEST, error.to_string())
}

type Answer = Result<Response, Problem>;

async fn put(State(db): State<Arc<Db>>, Path(id): Path<String>, body: Bytes) -> Answer {
  let NewVector { vector, tags } = serde_json::from_slice(&body).map_err(bad)?;
  let mut index = db.index.write().unwrap();
  let ready = index.fitting(&vector).map_err(bad)?;
  let replaced = index.put(id.clone(), ready, tags);
  let status = if replaced {
    StatusCode::OK
  } else {
    StatusCode::CREATED
  };
  Ok((status, Json(Stored { id })).into_response())
}

async fn get_one(State(db): State<Arc<Db>>, Path(id): Path<String>) -> Answer {
  let index = db.index.read().unwrap();
  let kept = index.get(&id).ok_or_else(|| not_found(&id))?;
  Ok(Json(kept).into_response())
}

async fn delete(State(db): State<Arc<Db>>, Path(id): Path<String>) -> Answer {
  if !db.index.write().unwrap().remove(&id) {
    return Err(not_found(&id));
  }
  Ok(Json(Stored { id }).into_response())
}

fn not_found(id: &str) -> Problem {
  Problem(StatusCode::NOT_FOUND, format!("no vector {id}"))
}

async fn search(State(db): State<Arc<Db>>, body: Bytes) -> Answer {
  let asked: Query = serde_json::from_slice(&body).map_err(bad)?;
  let (k, candidates) = (asked.k.unwrap_or(10), asked.candidates.unwrap_or(50));
  let index = db.index.read().unwrap();
  let query = index.fitting(&asked.vector).map_err(bad)?;
  if !(1..=MOST).contains(&k) {
    return Err(bad(format!("`k` must be from 1 to {MOST}")));
  }
  if !(1..=MOST).contains(&candidates) {
    return Err(bad(format!("`candidates` must be from 1 to {MOST}")));
  }
  db.searches.fetch_add(1, Ordering::Relaxed);
  let wanted = Wanted {
    query,
    k,
    tags: asked.tags,
    candidates,
    exact: asked.exact,
  };
  Ok(
    Json(Results {
      results: index.search(&wanted),
    })
    .into_response(),
  )
}

async fn save(State(db): State<Arc<Db>>) -> Answer {
  let Some(path) = db.path.clone() else {
    let why = "there's no file to save to: start it with `DATA` set to one";
    return Err(Problem(StatusCode::CONFLICT, why.to_string()));
  };
  let _one_at_a_time = db.saving.lock().await;
  let (vectors, data) = {
    let mut index = db.index.write().unwrap();
    index.pack();
    (index.places.len(), disk::bytes(&index))
  };
  let bytes = data.len();
  tokio::task::spawn_blocking(move || disk::write(&path, &data))
    .await
    .unwrap()
    .map_err(|error| Problem(StatusCode::INTERNAL_SERVER_ERROR, error.to_string()))?;
  Ok(Json(Saved { vectors, bytes }).into_response())
}

async fn stats(State(db): State<Arc<Db>>) -> Response {
  let index = db.index.read().unwrap();
  Json(Stats {
    vectors: index.places.len(),
    dimensions: index.dimensions,
    searches: db.searches.load(Ordering::Relaxed),
  })
  .into_response()
}

fn main() {
  let setting = |name: &str| std::env::var(name).ok();
  let number = |name: &str| setting(name).map(|n| n.parse::<usize>().expect("a whole number"));
  let path = setting("DATA").map(PathBuf::from);
  let index = match &path {
    Some(path) if path.exists() => disk::load(path).expect("a file of vectors"),
    _ => Index::new(number("DIMENSIONS").unwrap_or(384)),
  };
  let address = match setting("PORT") {
    Some(port) => format!("0.0.0.0:{port}"),
    None => "127.0.0.1:8080".to_string(),
  };
  // The Duckstruct program has the same setting.
  let runtime = match number("THREADS").unwrap_or(1) {
    1 => tokio::runtime::Builder::new_current_thread()
      .enable_all()
      .build(),
    n => tokio::runtime::Builder::new_multi_thread()
      .worker_threads(n)
      .enable_all()
      .build(),
  };
  let count = index.places.len();
  let dimensions = index.dimensions;
  let db = Arc::new(Db {
    index: RwLock::new(index),
    searches: AtomicU64::new(0),
    saving: tokio::sync::Mutex::new(()),
    path,
  });
  let app = Router::new()
    .route("/vectors/{id}", get(get_one).put(put).delete(delete))
    .route("/search", post(search))
    .route("/save", post(save))
    .route("/stats", get(stats))
    .with_state(db);
  runtime.unwrap().block_on(async {
    let listener = tokio::net::TcpListener::bind(&address).await.unwrap();
    println!("listening on http://{address}, with {count} vectors of {dimensions} numbers");
    axum::serve(listener, app).await.unwrap();
  });
}
