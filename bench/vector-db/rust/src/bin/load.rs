//! Asks a server what a program using it would, and times the answers: `load PORT COUNT
//! DIMENSIONS CONNECTIONS`. It writes HTTP by hand, so that what's timed is the server.

use std::io::{BufRead, BufReader, Read, Write};
use std::net::TcpStream;
use std::time::{Duration, Instant};

use vector_db::sample::Sample;

struct Connection(BufReader<TcpStream>);

impl Connection {
  fn open(port: u16) -> Connection {
    let stream = TcpStream::connect(("127.0.0.1", port)).unwrap();
    stream.set_nodelay(true).unwrap();
    Connection(BufReader::new(stream))
  }

  /// Sends `request`, and gives the body of its answer.
  fn ask(&mut self, request: &[u8]) -> String {
    self.0.get_mut().write_all(request).unwrap();
    let (mut line, mut length, mut first) = (String::new(), 0, String::new());
    loop {
      line.clear();
      assert!(
        self.0.read_line(&mut line).unwrap() > 0,
        "the server hung up"
      );
      if first.is_empty() {
        first.clone_from(&line);
      }
      let header = line.trim_end().to_ascii_lowercase();
      if let Some(value) = header.strip_prefix("content-length:") {
        length = value.trim().parse().unwrap();
      }
      if header.is_empty() {
        break;
      }
    }
    let mut body = vec![0; length];
    self.0.read_exact(&mut body).unwrap();
    let body = String::from_utf8(body).unwrap();
    assert!(first.starts_with("HTTP/1.1 20"), "{first}{body}");
    body
  }
}

fn request(method: &str, path: &str, body: &str) -> Vec<u8> {
  let length = body.len();
  format!("{method} {path} HTTP/1.1\r\nHost: localhost\r\nContent-Length: {length}\r\n\r\n{body}")
    .into_bytes()
}

/// The middle time, and the one that one in a hundred is slower than.
fn print(what: &str, mut times: Vec<Duration>) {
  times.sort();
  let ms = |at: usize| times[at].as_secs_f64() * 1000.0;
  println!("ms {what} {}", ms(times.len() / 2));
  println!("ms {what}-slow {}", ms(times.len() * 99 / 100));
}

fn main() {
  let args: Vec<i32> = std::env::args()
    .skip(1)
    .map(|n| n.parse().unwrap())
    .collect();
  let [port, count, dimensions, connections] = args[..] else {
    panic!("load PORT COUNT DIMENSIONS CONNECTIONS");
  };
  let port = port as u16;
  let made = Sample {
    seed: 5,
    dimensions,
    clusters: (count / 20).max(1),
    spread: 0.5,
  };
  let numbers = |at: i32| serde_json::to_string(&made.vector(at)).unwrap();
  let puts: Vec<Vec<u8>> = (0..count)
    .map(|i| {
      let body = format!(r#"{{"vector":{},"tags":{{"n":"{}"}}}}"#, numbers(i), i % 4);
      request("PUT", &format!("/vectors/v{i}"), &body)
    })
    .collect();
  let search = |numbers: String| {
    request("POST", "/search", &format!(r#"{{"vector":{numbers}}}"#))
  };
  let asked = count..count + 1000;
  let searches: Vec<Vec<u8>> = asked.clone().map(|i| search(numbers(i))).collect();
  // The same vectors, as a language that has no `f32`, like Python, writes them: with up to 17 digits.
  let long_searches: Vec<Vec<u8>> = asked
    .map(|i| {
      let wide: Vec<f64> = made.vector(i).into_iter().map(f64::from).collect();
      search(serde_json::to_string(&wide).unwrap())
    })
    .collect();

  // One after another, so that each server's graph is the same.
  let mut one = Connection::open(port);
  let mut timed = |requests: &[Vec<u8>], what: &str| {
    let mut times = Vec::with_capacity(requests.len());
    let mut answers = Vec::with_capacity(requests.len());
    for request in requests {
      let start = Instant::now();
      answers.push(one.ask(request));
      times.push(start.elapsed());
    }
    print(what, times);
    answers
  };
  // (`NO_PUTS=1` for a server that has them already, from its file.)
  if std::env::var_os("NO_PUTS").is_none() {
    timed(&puts, "put");
  }
  let answers = timed(&searches, "search");

  // Then as many as it can answer, for two seconds: searches alone, and with one more connection that
  // replaces vectors all the while.
  let busy = |what: &str, searches: &[Vec<u8>], and_put: bool| {
    let start = Instant::now();
    let going = || start.elapsed() < Duration::from_secs(2);
    let answered: usize = std::thread::scope(|scope| {
      let putting = and_put.then(|| {
        scope.spawn(|| {
          let (mut own, mut times) = (Connection::open(port), Vec::new());
          for request in puts.iter().cycle().take_while(|_| going()) {
            let start = Instant::now();
            own.ask(request);
            times.push(start.elapsed());
          }
          times
        })
      });
      let asking: Vec<_> = (0..connections as usize)
        .map(|from| {
          let going = &going;
          scope.spawn(move || {
            let mut own = Connection::open(port);
            let mut asked = 0;
            while going() {
              own.ask(&searches[(from * 37 + asked) % searches.len()]);
              asked += 1;
            }
            asked
          })
        })
        .collect();
      let answered = asking.into_iter().map(|one| one.join().unwrap()).sum();
      if let Some(putting) = putting {
        let times = putting.join().unwrap();
        println!(
          "puts-per-second {}",
          times.len() as f64 / start.elapsed().as_secs_f64()
        );
        print("busy-put", times);
      }
      answered
    });
    println!("{what} {}", answered as f64 / start.elapsed().as_secs_f64());
  };
  busy("per-second", &searches, false);
  busy("long-per-second", &long_searches, false);
  busy("busy-per-second", &searches, true);

  // The ids found, to see that every server gives the same.
  for answer in &answers {
    let answer: serde_json::Value = serde_json::from_str(answer).unwrap();
    let ids = answer["results"].as_array().unwrap().iter();
    println!(
      "found {}",
      ids
        .map(|one| one["id"].as_str().unwrap())
        .collect::<Vec<_>>()
        .join(" ")
    );
  }
}
