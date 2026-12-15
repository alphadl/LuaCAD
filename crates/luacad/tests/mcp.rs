//! `luacad mcp`, spoken to the way a client does: JSON-RPC over the stdin and
//! stdout of the real binary.
#![cfg(feature = "mcp")]

use std::io::{BufRead, BufReader, Write};
use std::path::PathBuf;
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};
use std::time::{Duration, Instant};

use base64::Engine as _;
use serde_json::{Value, json};

struct Client {
  server: Child,
  stdin: Option<ChildStdin>,
  stdout: BufReader<ChildStdout>,
  next_id: u64,
}

impl Client {
  fn start(args: &[&str]) -> Client {
    let mut server = Command::new(env!("CARGO_BIN_EXE_luacad"))
      .arg("mcp")
      .args(args)
      .stdin(Stdio::piped())
      .stdout(Stdio::piped())
      .spawn()
      .unwrap();
    Client {
      stdin: server.stdin.take(),
      stdout: BufReader::new(server.stdout.take().unwrap()),
      server,
      next_id: 1,
    }
  }

  /// A client past the handshake that protocol versions before 2026-07-28
  /// begin with.
  fn initialized(args: &[&str]) -> Client {
    let mut client = Client::start(args);
    let reply = client.request(
      "initialize",
      json!({
        "protocolVersion": "2025-06-18",
        "capabilities": {},
        "clientInfo": { "name": "test", "version": "0" },
      }),
    );
    assert_eq!(reply["result"]["protocolVersion"], "2025-06-18", "{reply}");
    assert_eq!(reply["result"]["serverInfo"]["name"], "luacad");
    client.send(json!({
      "jsonrpc": "2.0",
      "method": "notifications/initialized",
    }));
    client
  }

  fn send(&mut self, message: Value) {
    writeln!(self.stdin.as_mut().unwrap(), "{message}").unwrap();
  }

  fn send_request(&mut self, method: &str, params: Value) -> u64 {
    let id = self.next_id;
    self.next_id += 1;
    self.send(json!({
      "jsonrpc": "2.0", "id": id, "method": method, "params": params,
    }));
    id
  }

  /// Send a request and return the reply. Every line the server writes has
  /// to be a protocol message, so anything else fails the test here.
  fn request(&mut self, method: &str, params: Value) -> Value {
    let id = self.send_request(method, params);
    let mut line = String::new();
    self.stdout.read_line(&mut line).unwrap();
    let reply: Value = serde_json::from_str(&line)
      .unwrap_or_else(|e| panic!("not a protocol message ({e}): {line:?}"));
    assert_eq!(reply["id"], id, "{reply}");
    reply
  }

  fn call(&mut self, tool: &str, arguments: Value) -> Value {
    let reply = self.request(
      "tools/call",
      json!({ "name": tool, "arguments": arguments }),
    );
    assert!(reply["error"].is_null(), "{reply}");
    reply["result"].clone()
  }

  /// The text of a call that is expected to succeed.
  fn call_ok(&mut self, tool: &str, arguments: Value) -> String {
    let result = self.call(tool, arguments);
    assert_ne!(result["isError"], true, "{result}");
    result["content"][0]["text"].as_str().unwrap().to_string()
  }

  /// The text of a call that is expected to fail.
  fn call_err(&mut self, tool: &str, arguments: Value) -> String {
    let result = self.call(tool, arguments);
    assert_eq!(result["isError"], true, "{result}");
    result["content"][0]["text"].as_str().unwrap().to_string()
  }

  fn wait_for_exit(&mut self) {
    let start = Instant::now();
    while self.server.try_wait().unwrap().is_none() {
      assert!(start.elapsed() < Duration::from_secs(20), "still running");
      std::thread::sleep(Duration::from_millis(20));
    }
  }
}

impl Drop for Client {
  fn drop(&mut self) {
    let _ = self.server.kill();
    let _ = self.server.wait();
  }
}

fn example(path: &str) -> PathBuf {
  PathBuf::from(env!("CARGO_MANIFEST_DIR"))
    .join("../../examples")
    .join(path)
}

/// Width and height from a PNG's header.
fn png_size(png: &[u8]) -> (u32, u32) {
  assert_eq!(&png[1..4], b"PNG");
  let int = |at: usize| u32::from_be_bytes(png[at..at + 4].try_into().unwrap());
  (int(16), int(20))
}

#[test]
fn lists_its_tools_with_schemas() {
  let mut client = Client::initialized(&[]);
  let reply = client.request("tools/list", json!({}));
  let tools = reply["result"]["tools"].as_array().unwrap();
  let mut names: Vec<_> =
    tools.iter().map(|t| t["name"].as_str().unwrap()).collect();
  names.sort_unstable();
  assert_eq!(names, ["api_docs", "convert", "info", "lint", "render"]);
  for tool in tools {
    assert_eq!(tool["inputSchema"]["type"], "object", "{tool}");
    // A model runs arbitrary Lua, which no client should take for harmless.
    let runs_code =
      !["api_docs", "lint"].contains(&tool["name"].as_str().unwrap());
    let read_only = tool["annotations"]["readOnlyHint"] == true;
    assert_ne!(runs_code, read_only, "{tool}");
  }
  let render = tools.iter().find(|t| t["name"] == "render").unwrap();
  for param in ["path", "code", "working_dir", "azimuth", "raytrace"] {
    let schema = &render["inputSchema"]["properties"][param];
    assert!(schema["description"].is_string(), "{param}: {render}");
  }
}

/// Protocol version 2026-07-28 has no handshake; each request names the
/// version it speaks.
#[test]
fn serves_clients_that_do_not_initialize() {
  let meta = json!({
    "io.modelcontextprotocol/protocolVersion": "2026-07-28",
    "io.modelcontextprotocol/clientCapabilities": {},
    "io.modelcontextprotocol/clientInfo": { "name": "test", "version": "0" },
  });
  let mut client = Client::start(&[]);
  let reply = client.request("server/discover", json!({ "_meta": meta }));
  let versions = reply["result"]["supportedVersions"].as_array().unwrap();
  assert!(versions.contains(&json!("2026-07-28")), "{reply}");

  let reply = client.request(
    "tools/call",
    json!({
      "_meta": meta,
      "name": "info",
      "arguments": { "code": "return cube(10)" },
    }),
  );
  assert_eq!(reply["result"]["resultType"], "complete", "{reply}");
  let text = reply["result"]["content"][0]["text"].as_str().unwrap();
  assert!(text.contains("Triangles:  12"), "{text}");
}

#[test]
fn info_passes_on_what_the_script_prints() {
  let mut client = Client::initialized(&[]);
  let text = client.call_ok(
    "info",
    json!({
      "code": "print('hello')\nio.write('raw\\n')\nreturn cube(10, 20, 30)",
    }),
  );
  assert!(text.contains("hello"), "{text}");
  assert!(text.contains("raw"), "{text}");
  assert!(text.contains("(H: 30.000)"), "{text}");
}

#[test]
fn scripts_cannot_take_the_server_down() {
  let mut client = Client::initialized(&["--timeout", "2"]);

  let text = client.call_err("info", json!({ "code": "return cube(" }));
  assert!(text.contains("model.lua:1"), "{text}");

  let text = client.call_err("info", json!({ "code": "os.exit(7)" }));
  assert!(text.contains('7'), "{text}");

  let text = client.call_err("info", json!({ "code": "while true do end" }));
  assert!(text.contains("2 seconds"), "{text}");

  // Would block on, or consume, the protocol stream if stdin were inherited.
  let text = client.call_ok(
    "info",
    json!({ "code": "print(io.read())\nreturn cube(1)" }),
  );
  assert!(text.contains("Objects:    1"), "{text}");

  let text = client.call_ok(
    "info",
    json!({ "code": "io.write(('x'):rep(1e6))\nreturn cube(1)" }),
  );
  assert!(text.len() < 40_000, "{}", text.len());
  assert!(text.contains("output omitted"));
}

#[test]
fn the_model_is_either_a_path_or_code() {
  let mut client = Client::initialized(&[]);
  let both = json!({ "path": "a.lua", "code": "return cube(1)" });
  assert!(client.call_err("info", both).contains("either"));
  assert!(client.call_err("info", json!({})).contains("either"));
  let text = client.call_err("info", json!({ "path": "missing.lua" }));
  assert!(text.contains("missing.lua"), "{text}");
}

#[test]
fn render_returns_an_image() {
  let dir = tempfile::tempdir().unwrap();
  let mut client = Client::initialized(&[]);
  let result = client.call(
    "render",
    json!({
      "path": example("simple/simple.lua"),
      "working_dir": dir.path(),
      "azimuth": -90,
      "elevation": 0,
      "output": "front.png",
    }),
  );
  assert_ne!(result["isError"], true, "{result}");
  let image = &result["content"][0];
  assert_eq!(image["mimeType"], "image/png");
  let png = base64::engine::general_purpose::STANDARD
    .decode(image["data"].as_str().unwrap())
    .unwrap();
  assert_eq!(png_size(&png), (1024, 768));
  // The copy on disk keeps the renderer's resolution.
  let saved = std::fs::read(dir.path().join("front.png")).unwrap();
  assert_eq!(png_size(&saved), (2048, 1536));

  let result = client.call("render", json!({ "code": "return cube(1)" }));
  assert_eq!(result["content"][1]["text"], "OK: 1 object", "{result}");
}

#[test]
fn convert_resolves_paths_against_the_working_dir() {
  let dir = tempfile::tempdir().unwrap();
  let mut client = Client::initialized(&[]);
  client.call_ok(
    "convert",
    json!({
      "code": "return cube(10)",
      "working_dir": dir.path(),
      "output": "cube.stl",
    }),
  );
  assert!(dir.path().join("cube.stl").exists());

  // The file just written is found by a script in the same directory.
  let text = client.call_ok(
    "info",
    json!({
      "code": "return import('cube.stl'):translate(5, 0, 0)",
      "working_dir": dir.path(),
    }),
  );
  assert!(text.contains("X: 5.000 .. 15.000"), "{text}");

  let text = client.call_err(
    "convert",
    json!({ "code": "return cube(1)", "output": "cube.step" }),
  );
  assert!(text.contains("Supported formats"), "{text}");
}

#[test]
fn lint_reports_findings() {
  let mut client = Client::initialized(&[]);
  let text = client.call_err("lint", json!({ "code": "return cubee(1)" }));
  assert!(text.contains("cubee"), "{text}");
}

#[test]
fn api_docs_are_searchable() {
  let mut client = Client::initialized(&[]);
  let text = client.call_ok("api_docs", json!({ "query": "cylinder" }));
  assert!(text.contains("function cylinder("), "{text}");
}

#[test]
fn the_server_ends_with_its_client() {
  let mut client = Client::initialized(&[]);
  client.call_ok("info", json!({ "code": "return cube(1)" }));
  drop(client.stdin.take());
  client.wait_for_exit();
}

/// A client that gives up on the server sends SIGTERM. A model that would run
/// forever has to go with it, or it keeps a core busy unnoticed.
#[cfg(unix)]
#[test]
fn terminating_the_server_stops_running_models() {
  let dir = tempfile::tempdir().unwrap();
  let beat = dir.path().join("beat");
  let mut client = Client::initialized(&[]);
  client.send_request(
    "tools/call",
    json!({ "name": "info", "arguments": {
      "code": "while true do local f = io.open('beat', 'w') f:close() end",
      "working_dir": dir.path(),
    } }),
  );
  let start = Instant::now();
  while !beat.exists() {
    assert!(start.elapsed() < Duration::from_secs(20), "never started");
    std::thread::sleep(Duration::from_millis(20));
  }

  let pid = client.server.id().to_string();
  assert!(Command::new("kill").arg(&pid).status().unwrap().success());
  client.wait_for_exit();
  std::thread::sleep(Duration::from_millis(300));
  let _ = std::fs::remove_file(&beat);
  std::thread::sleep(Duration::from_millis(300));
  assert!(!beat.exists(), "the model is still running");
}
