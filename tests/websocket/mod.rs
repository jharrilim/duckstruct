//! `websocket`'s client against a server that sends exactly the bytes it's told to
//! (`websocket` in tests/tls/server.py), and writes down what it hears. What a web page can do
//! too runs on both backends, held to the same output: JavaScript with Node's `WebSocket`.

use super::servers::Servers;
#[cfg(feature = "llvm")]
use super::tls::build;
use super::*;

/// What each program starts with. `tell(name, steps)` prints everything there is to receive,
/// twice past the end, and then what the server heard.
const TELL: &str = r#"
use websocket::{ connect, Message, WebSocket }
use time::{ now, sleep, within }

let place = "THE SERVER"

f shown(m: Message): string = match m {
  Message::Text { text } => if text.length() < 50 { "text " + text } else { "text of ${text.length()}" },
  Message::Binary { data } => "binary " + data.to_hex(),
  Message::Closed { code, reason } => "closed ${code} ${reason}",
}
f all_of(ws: WebSocket, url: string): Task<string> = {
  let end = while s.left > 0 |{ said: "", left: 2 }| |s| match ws.receive().await {
    Result::Ok { value: Message::Closed { code, reason } } => { said: s.said + "closed ${code} ${reason}; ", left: 1 },
    Result::Ok { value } => { said: s.said + shown(value) + "; ", left: s.left },
    Result::Err { error } => { said: s.said + error.message().replace(url, "URL") + "; ", left: s.left - 1 },
  }
  end.said
}
f heard(name: string): Task<string> = match connect("${place}/${name}/s").await {
  Result::Ok { value: ws } => {
    let got = match ws.receive().await { Result::Ok { value: Message::Text { text } } => text, _ => "nothing came" }
    ws.close()
    got
  },
  Result::Err { error } => error.message(),
}
f tell(name: string, steps: string): Task<number> = {
  let url = "${place}/${name}/${steps}"
  match connect(url, max_message=100000).await {
    Result::Ok { value: ws } => {
      let got = all_of(ws, url).await
      print("${name}: ${got}heard ${heard(name).await}")
      1
    },
    Result::Err { error } => { print("${name}: " + error.message().replace(url, "URL")); 0 },
  }
}
"#;

/// `program` after `TELL`, for the server `server`, over `scheme`.
fn source(servers: &Servers, program: &str, scheme: &str, server: &str) -> String {
  let place = format!("{scheme}://localhost:{}", servers.port(server));
  format!("{TELL}{program}").replace("THE SERVER", &place)
}

/// What a program prints, compiled natively.
#[cfg(feature = "llvm")]
fn run_native(servers: &Servers, source: &str) -> String {
  let (_dir, exe) = build("websocket", source);
  let (stdout, stderr) = run_with_stderr(
    Command::new("sh")
      // Few enough file handles that one left open each time is noticed.
      .args(["-c", "ulimit -n 64 && exec \"$0\""])
      .arg(&exe)
      .env("SSL_CERT_FILE", servers.path("ca.pem")),
  )
  .expect("runs");
  assert!(stderr.contains("ds-memory: live=0 "), "{}", stderr);
  stdout
}

/// What a program prints, compiled to JavaScript: `None` without a Node that has `WebSocket`.
fn run_in_node(source: &str) -> Option<String> {
  let has = Command::new("node")
    .args([
      "-e",
      "process.exit(typeof WebSocket === 'function' ? 0 : 1)",
    ])
    .status();
  if !has.is_ok_and(|s| s.success()) {
    eprintln!("skipping JavaScript: no `node` with a `WebSocket`");
    return None;
  }
  let dir = tempfile::tempdir().expect("temp dir");
  let entry = dir.path().join("main.ds");
  fs::write(&entry, source).expect("writes");
  Compiler::new()
    .compile_file(entry, None, TargetLang::Javascript)
    .expect("compiles");
  let js = dir.path().join("main.js");
  let (stdout, _) = run_with_stderr(Command::new("node").arg(js)).expect("runs");
  Some(stdout)
}

/// Runs `program` on both backends, which must print `expected`.
fn check(servers: &Servers, program: &str, expected: &str) {
  let source = source(servers, program, "ws", "websocket");
  if let Some(got) = run_in_node(&source) {
    assert_eq!(got, expected, "in JavaScript");
  }
  #[cfg(feature = "llvm")]
  assert_eq!(run_native(servers, &source), expected, "natively");
}

#[test]
fn websocket_messages() {
  let servers = Servers::start();
  let program = r#"
// (The first is from RFC 6455, 5.7.)
tell("hello", "810548656c6c6f-880203e8").await
tell("empty", "8100-8200-8800").await
tell("binary", "820300ff07-880503e8627965").await
tell("lengths", "t0-t125-t126-t65535-t65536-8800").await
tell("with_the_answer", "8101618101628800").await
// In pieces, with a ping, a pong and an empty piece between.
tell("pieces", "010161-890170-000162-8a00-0000-800163-810164-8800").await
// Split inside a character.
tell("split_character", "0101c3-8001a9-8800").await
tell("ping", "8900-89020102-w20-8800").await
tell("app_code", "88060fa46475636b").await
// Closed without saying so: between messages, in one, in a frame, and in its header.
tell("gone", "810161-x").await
tell("gone_in_pieces", "010161-x").await
tell("gone_in_a_frame", "810561-x").await
tell("gone_in_a_header", "817e01-x").await
"#;
  let expected = "\
hello: text Hello; closed 1000 ; DONE; heard 8:03e8
empty: text ; binary ; closed 1005 ; DONE; heard 8:
binary: binary 00ff07; closed 1000 bye; DONE; heard 8:03e8
lengths: text ; text of 125; text of 126; text of 65535; text of 65536; closed 1005 ; DONE; heard 8:
with_the_answer: text a; text b; closed 1005 ; DONE; heard 8:
pieces: text abc; text d; closed 1005 ; DONE; heard 10:70 8:
split_character: text é; closed 1005 ; DONE; heard 8:
ping: closed 1005 ; DONE; heard 10: 10:0102 8:
app_code: closed 4004 duck; DONE; heard 8:0fa4
gone: text a; LOST; DONE; heard nothing
gone_in_pieces: LOST; DONE; heard nothing
gone_in_a_frame: LOST; DONE; heard nothing
gone_in_a_header: LOST; DONE; heard nothing
";
  let expected = expected
    .replace("DONE", "the WebSocket to URL is closed")
    .replace("LOST", "the connection to URL ended without being closed");
  check(&servers, program, &expected);
}

/// What breaks a rule ends the connection, and the other side is told which kind it was.
#[cfg(feature = "llvm")]
#[test]
fn websocket_rules() {
  let servers = Servers::start();
  let program = r#"
tell("extension", "c10161").await
tell("kind_3", "830161").await
tell("kind_11", "8b00").await
tell("masked", "818101020304").await
tell("ping_in_pieces", "0900").await
tell("long_ping", "897e0080").await
tell("nothing_to_go_on_with", "800161").await
tell("two_at_once", "010161-810162").await
tell("length_over_63_bits", "827f8000000000000000").await
// (The rest of neither is waited for.)
tell("too_large", "827f00000000000186a1").await
tell("too_large_in_pieces", "01050102030405-807f000000000001869c").await
tell("just_fits", "t100000-8800").await
tell("not_text", "8102c328").await
tell("not_text_at_the_end", "8101c3").await
tell("half_a_code", "880103").await
tell("code_1005", "880203ed").await
tell("code_999", "880203e7").await
tell("code_5000", "88021388").await
tell("reason_not_text", "880403e8c328").await
// What came before is still given.
tell("after_one", "810161-830161").await
"#;
  let said = |name: &str, problem: &str, code: &str| {
    format!(
      "{name}: bad message from URL: {problem}; the WebSocket to URL is closed; heard 8:{code}\n"
    )
  };
  let expected = [
    said(
      "extension",
      "a frame uses an extension nobody asked for",
      "03ea",
    ),
    said("kind_3", "a frame is of an unknown kind", "03ea"),
    said("kind_11", "a frame is of an unknown kind", "03ea"),
    said("masked", "a frame is masked", "03ea"),
    said(
      "ping_in_pieces",
      "a control frame is in pieces, or too long",
      "03ea",
    ),
    said(
      "long_ping",
      "a control frame is in pieces, or too long",
      "03ea",
    ),
    said(
      "nothing_to_go_on_with",
      "a frame goes on with a message that hasn't started",
      "03ea",
    ),
    said(
      "two_at_once",
      "a message starts before the last one ends",
      "03ea",
    ),
    said("length_over_63_bits", "a frame's length isn't one", "03ea"),
    said("too_large", "a message is too large", "03f1"),
    said("too_large_in_pieces", "a message is too large", "03f1"),
    "just_fits: text of 100000; closed 1005 ; the WebSocket to URL is closed; heard 8:\n"
      .to_string(),
    said("not_text", "a text message isn't UTF-8", "03ef"),
    said("not_text_at_the_end", "a text message isn't UTF-8", "03ef"),
    said(
      "half_a_code",
      "it closed with a code that isn't one",
      "03ea",
    ),
    said("code_1005", "it closed with a code that isn't one", "03ea"),
    said("code_999", "it closed with a code that isn't one", "03ea"),
    said("code_5000", "it closed with a code that isn't one", "03ea"),
    said("reason_not_text", "its reason to close isn't UTF-8", "03ef"),
    said("after_one", "a frame is of an unknown kind", "03ea")
      .replace("after_one: ", "after_one: text a; "),
  ]
  .concat();
  let got = run_native(&servers, &source(&servers, program, "ws", "websocket"));
  assert_eq!(got, expected);
}

/// A `receive` that's given up on loses nothing, wherever it was: the message comes a byte at a
/// time, in two pieces with a ping between, and no wait is long enough for more than a few.
#[test]
fn websocket_gives_up_on_a_message() {
  let servers = Servers::start();
  let program = r#"
let steps = "01036162638901708003646566810167"
let slowly = for i in 0..steps.length() / 2 |""| |acc| acc + steps.slice(i * 2, i * 2 + 2) + "-w12-"
let ws = connect("${place}/slow/${slowly}8800").await?
let got = while s.messages < 3 |{ messages: 0, late: 0, said: "" }| |s| match within(5, ws.receive()).await {
  Result::Ok { value } => { messages: s.messages + 1, late: s.late, said: s.said + shown(value?) + "; " },
  Result::Err { error } => { messages: s.messages, late: s.late + 1, said: s.said },
}
print(got.said)
print(got.late > 10)
print(heard("slow").await)
// Nobody waits for the answer to a ping, so nothing takes it back.
let quiet = connect("${place}/quiet/8900-w30-8900").await?
match within(60, quiet.receive()).await { Result::Ok { value } => print("a message"), Result::Err { error } => print("nothing") }
print(quiet.finish().await)
print(heard("quiet").await)
"#;
  let expected =
    "text abcdef; text g; closed 1005 ; \ntrue\n10:70 8:\nnothing\nfalse\n10: 10: 8:03e8\n";
  check(&servers, program, expected);
}

#[test]
fn websocket_sending_and_closing() {
  let servers = Servers::start();
  let program = r#"
f opened(name: string, steps: string): Task<WebSocket> = match connect("${place}/${name}/${steps}").await {
  Result::Ok { value } => value,
  Result::Err { error } => { print(error.message()); opened(name, steps).await },
}
f why(r: Result<number, WebSocketError>): string = match r {
  Result::Ok { value } => "sent ${value}",
  Result::Err { error: WebSocketError::Finished { url } } => "finished",
  Result::Err { error } => "lost",
}
let a = opened("sends", "").await
print(why(a.send("héllo").await) + ", " + why(a.send("").await) + ", " + why(a.send_bytes(b"\x00\xff").await))
print(why(a.send("x".repeat(125)).await) + ", " + why(a.send("x".repeat(126)).await) + ", " + why(a.send("x".repeat(70000)).await))
print(a.close())
print(a.close())
print(why(a.send("late").await))
print(a.finish().await)
print(heard("sends").await)
// What's waiting to go when it's closed goes first.
let b = opened("leaves", "").await
let first = b.send("first")
b.close()
print(why(first.await))
print(heard("leaves").await)
// Politely: the other side answers, after a message nobody reads.
let c = opened("polite", "810161-w30-880203e8").await
print(c.finish(4001, reason="bye").await)
print(heard("polite").await)
// While another task is receiving, which gets the answer.
let d = opened("both", "w30-88020fa1").await
let reader = d.receive()
let finished = d.finish(4001)
print(shown(reader.await?))
print(finished.await)
// It never answers.
let e = opened("rude", "w9000").await
let before = now()
print(e.finish().await)
let took = now() - before
print(took >= 4900 && took < 8000)
// Its protocol, of those offered.
let p = connect("${place}/protocol/8800", protocols=["duck", "goose"]).await?
print(p.protocol())
p.close()
let n = opened("none", "").await
print(n.protocol() == "")
// (Node goes on running while one is open.)
n.close()
"#;
  let expected = "\
sent 6, sent 0, sent 2
sent 125, sent 126, sent 70000
true
false
finished
false
1:68c3a96c6c6f 1: 2:00ff 1:125 bytes 1:126 bytes 1:70000 bytes 8:03e8
sent 5
1:6669727374 8:03e8
true
8:0fa1627965
closed 4001 
true
false
true
goose
true
";
  check(&servers, program, expected);
}

/// What can go wrong with connecting, and that it never leaves the connection open: each is
/// done more times than there are file handles.
#[cfg(feature = "llvm")]
#[test]
fn websocket_connecting() {
  let servers = Servers::start();
  let program = r#"
f why(url: string, protocols: [string] = []): Task<string> = match connect(url, protocols=protocols, timeout=300).await {
  Result::Ok { value } => { value.close(); "connected" },
  Result::Err { error } => error.message().replace(place, "PLACE"),
}
for url in ["http://localhost", "ws://", "ws:/x", "wss:localhost", "ws://a b/", "", "WS://localhost:1/x"] { print(why(url).await) }
for wrong in ["404", "more", "key", "upgrade", "extension", "protocol"] { print(why("${place}/no/${wrong}").await) }
print(why(place, ["a,b"]).await)
print(why(place, ["a\r\nx: y"]).await)
print(why("${place}/no/answer").await.starts_with("timed out waiting for localhost:"))
print(why("${place}/fine/#part").await)
for i in 0..70 { let _ = why("${place}/no/key").await }
for i in 0..70 { let _ = within(3, connect("${place}/no/answer")).await }
for i in 0..70 { with let ws = connect("${place}/fine/").await? { ws.send("a").await? } }
print("none left open")
"#;
  let got = run_native(&servers, &source(&servers, program, "ws", "websocket"));
  let refused = |path: &str, problem: &str| format!("no WebSocket at PLACE{path}: {problem}\n");
  let expected = [
    "not a ws:// or wss:// URL: http://localhost\n".to_string(),
    "not a ws:// or wss:// URL: ws://\n".to_string(),
    "not a ws:// or wss:// URL: ws:/x\n".to_string(),
    "not a ws:// or wss:// URL: wss:localhost\n".to_string(),
    "not a ws:// or wss:// URL: ws://a b/\n".to_string(),
    "not a ws:// or wss:// URL: \n".to_string(),
    "connection refused by localhost:1\n".to_string(),
    refused("/no/404", "it answered with status 404"),
    refused("/no/more", "the server closed without answering"),
    refused("/no/key", "its answer to the key is wrong"),
    refused("/no/upgrade", "it didn't say it's a WebSocket"),
    refused("/no/extension", "it uses an extension nobody asked for"),
    refused(
      "/no/protocol",
      "it picked a protocol that wasn't offered: swan",
    ),
    refused("", "`a,b` can't be the name of a protocol"),
    refused("", "`a\r\nx: y` can't be the name of a protocol"),
    "true\nconnected\nnone left open\n".to_string(),
  ]
  .concat();
  assert_eq!(got, expected);
}

/// Over TLS, and for longer than connecting may take: that limit ends once it's connected.
#[cfg(feature = "llvm")]
#[test]
fn websocket_over_tls() {
  let servers = Servers::start();
  let program = r#"
let ws = connect("${place}/tls/810161-w900-810162-w10-8800", timeout=600).await?
print(shown(ws.receive().await?))
print(match within(50, ws.receive()).await { Result::Ok { value } => shown(value?), Result::Err { error } => "not yet" })
print(shown(ws.receive().await?))
ws.send("x".repeat(100000)).await?
print(shown(ws.receive().await?))
print(heard("tls").await)
tell("cut", "810161-x").await
"#;
  let got = run_native(&servers, &source(&servers, program, "wss", "websocket_tls"));
  assert_eq!(
    got,
    "text a\nnot yet\ntext b\nclosed 1005 \n1:100000 bytes 8:\ncut: text a; the connection to URL ended without being closed; the WebSocket to URL is closed; heard nothing\n"
  );
}

/// What a web page sees of what goes wrong, which is less.
#[test]
fn websocket_in_a_page() {
  let servers = Servers::start();
  let program = r#"
f why(url: string, protocols: [string] = []): Task<string> = match connect(url, protocols=protocols, timeout=300).await {
  Result::Ok { value } => { value.close(); "connected" },
  Result::Err { error } => error.message().replace(place, "PLACE"),
}
for url in ["http://localhost", "/here", "", "ws://a b/"] { print(why(url).await) }
for wrong in ["404", "more", "key"] { print(why("${place}/no/${wrong}").await) }
print(why(place, ["a,b"]).await)
print(why("${place}/no/answer").await.starts_with("timed out waiting for localhost:"))
print(why("${place}/fine/#part").await)
tell("too_large", "t100001-t5-8800").await
tell("just_fits", "t100000-8800").await
tell("broken", "810161-830161").await
"#;
  let expected = "\
not a ws:// or wss:// URL: http://localhost
not a ws:// or wss:// URL: /here
not a ws:// or wss:// URL: \n\
not a ws:// or wss:// URL: ws://a b/
no WebSocket at PLACE/no/404: the browser couldn't connect
no WebSocket at PLACE/no/more: the browser couldn't connect
no WebSocket at PLACE/no/key: the browser couldn't connect
no WebSocket at PLACE: `a,b` can't be the name of a protocol
true
connected
";
  let Some(got) = run_in_node(&source(&servers, program, "ws", "websocket")) else {
    return;
  };
  assert!(got.starts_with(expected), "{}", got);
  let rest: Vec<&str> = got[expected.len()..].lines().collect();
  // (What the server hears is up to the browser.)
  let ended = [
    "too_large: bad message from URL: a message is too large; the WebSocket to URL is closed; ",
    "just_fits: text of 100000; closed 1005 ; the WebSocket to URL is closed; ",
    "broken: text a; the connection to URL ended without being closed; the WebSocket to URL is closed; ",
  ];
  assert_eq!(rest.len(), ended.len(), "{}", got);
  for (line, start) in rest.iter().zip(ended) {
    assert!(line.starts_with(start), "{}", line);
  }
}

/// `sync` blocks, so nothing could arrive: it says so rather than carrying on with a promise.
#[test]
fn websocket_with_sync_in_a_page() {
  let dir = tempfile::tempdir().expect("temp dir");
  let entry = dir.path().join("main.ds");
  let program =
    "use websocket::{ connect }\nf go() = { connect(\"ws://localhost:1\").await?; 1 }\nprint(sync go())\n";
  fs::write(&entry, program).expect("writes");
  Compiler::new()
    .compile_file(entry, None, TargetLang::Javascript)
    .expect("compiles");
  if has_node() {
    let failed = run_with_stderr(Command::new("node").arg(dir.path().join("main.js"))).unwrap_err();
    assert!(
      failed.contains("`sync` can't wait for a WebSocket in JavaScript"),
      "{}",
      failed
    );
  }
}
