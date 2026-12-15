//! `luacad mcp`: LuaCAD as a Model Context Protocol server on stdio.
//!
//! Every tool that runs a model does so by running this same binary again
//! with the matching subcommand, rather than by calling the engine in
//! process:
//!
//! - stdout belongs to the protocol. A script writes to it with `print()`
//!   and `io.write()`, and a single such line would corrupt the stream.
//! - A script may loop forever, call `os.exit()` or run the geometry kernel
//!   out of memory. A child process can be killed, and its death is a result
//!   to report instead of the end of the server.

mod api_docs;

use std::path::{Path, PathBuf};
use std::process::Stdio;
use std::time::Duration;

use base64::Engine as _;
use rmcp::handler::server::wrapper::Parameters;
use rmcp::model::{
  CallToolResult, ContentBlock, Implementation, ServerCapabilities,
  ServerConfig,
};
use rmcp::service::RequestContext;
use rmcp::{
  RoleServer, ServerHandler, ServiceExt, schemars, serde, tool, tool_handler,
  tool_router,
};
use tokio::io::{AsyncRead, AsyncReadExt};

use crate::render::{CAMERA_AZIMUTH, CAMERA_ELEVATION};

/// How much of each output stream of a script is passed on.
const MAX_OUTPUT_BYTES: usize = 32 * 1024;

/// Renders are halved before they are returned: models see images at a
/// fraction of the renderer's 2048 × 1536 and charge for every pixel.
const IMAGE_SCALE: usize = 2;

const INSTRUCTIONS: &str = "\
LuaCAD builds 2D and 3D CAD models from Lua scripts (Lua 5.4).

- A script outputs the shapes it returns or passes to render(). Each becomes \
its own object.
- Combine shapes with + (union), - (difference) and * (intersection). \
Transform them with methods that return a new shape: \
cube(10):translate(5, 0, 0):rotate(0, 0, 45).
- Z is up, angles are in degrees, lengths are in mm.
- The bosl table holds a port of OpenSCAD's BOSL2 library (rounded shapes, \
gears, threads, screws, …). Its shapes take one table: \
bosl.cuboid { {30, 20, 10}, rounding = 2 }.
- Files in the OpenSCAD language (.scad) work wherever a path is taken.

Example:

  local plate = cube { size = {40, 30, 5}, center = true }
  local hole = cylinder { h = 10, r = 3, center = true }
  return plate - hole:translate(12, 0, 0) - hole:translate(-12, 0, 0)

Look functions up with api_docs instead of guessing their arguments. After \
each change, check dimensions with info and look at the result with render, \
from more than one side where it matters. Write the final file with convert.";

/// The model a tool works on.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
#[serde(crate = "rmcp::serde")]
#[schemars(crate = "rmcp::schemars")]
struct Source {
  /// Path of a LuaCAD script (.lua) or an OpenSCAD file (.scad). Give either
  /// this or `code`.
  path: Option<PathBuf>,
  /// LuaCAD (Lua) source code to run instead of a file.
  code: Option<String>,
  /// Directory that relative paths are resolved against, including those the
  /// script passes to import(). Defaults to the directory the server was
  /// started in.
  working_dir: Option<PathBuf>,
}

#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
#[serde(crate = "rmcp::serde")]
#[schemars(crate = "rmcp::schemars")]
struct RenderParams {
  #[serde(flatten)]
  source: Source,
  /// Degrees the camera is orbited around the vertical axis: -90 looks at
  /// the front (from -Y, X pointing right), 0 at the right side (from +X),
  /// 90 at the back, 180 at the left side. Default: -30
  azimuth: Option<f32>,
  /// Degrees the camera is raised above the model: 0 is level with it, 90
  /// straight above, -90 straight below. Default: 30
  elevation: Option<f32>,
  /// Path trace the image, with soft shadows and realistic materials. Slower;
  /// leave it off for checking geometry.
  #[serde(default)]
  raytrace: bool,
  /// Also save the image, in full resolution, as this PNG file.
  output: Option<PathBuf>,
}

#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
#[serde(crate = "rmcp::serde")]
#[schemars(crate = "rmcp::schemars")]
struct ConvertParams {
  #[serde(flatten)]
  source: Source,
  /// File to write, replacing an existing one. Its extension selects the
  /// format: 3mf, stl, obj, ply, off, amf, svg (2D models only) or scad.
  output: PathBuf,
  /// Let an installed OpenSCAD do the export. Only needed for models using
  /// scad() or importing DXF files.
  #[serde(default)]
  via_openscad: bool,
}

#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
#[serde(crate = "rmcp::serde")]
#[schemars(crate = "rmcp::schemars")]
struct ApiDocsParams {
  /// A function or method name ('cube', 'Solid:translate', 'bosl.cuboid') for
  /// its full documentation, or keywords to search for ('gear', 'rounding').
  /// Leave it out for an overview.
  query: Option<String>,
}

/// A [`Source`] as a file the CLI can open.
struct Script {
  path: PathBuf,
  working_dir: PathBuf,
  /// Holds the file when the model came as code, and deletes it on drop.
  _temp_dir: Option<tempfile::TempDir>,
}

impl Source {
  fn into_script(self) -> Result<Script, String> {
    let current_dir = std::env::current_dir()
      .map_err(|e| format!("Cannot determine the working directory: {e}"))?;
    let working_dir = match self.working_dir {
      Some(dir) => current_dir.join(dir),
      None => current_dir,
    };
    if !working_dir.is_dir() {
      return Err(format!("{} is not a directory", working_dir.display()));
    }

    match (self.path, self.code) {
      (Some(path), None) => Ok(Script {
        path,
        working_dir,
        _temp_dir: None,
      }),
      (None, Some(code)) => {
        let dir = temp_dir()?;
        let path = dir.path().join("model.lua");
        std::fs::write(&path, code)
          .map_err(|e| format!("Cannot write {}: {e}", path.display()))?;
        Ok(Script {
          path,
          working_dir,
          _temp_dir: Some(dir),
        })
      }
      _ => Err("Give either `path` or `code`".to_string()),
    }
  }
}

fn temp_dir() -> Result<tempfile::TempDir, String> {
  tempfile::Builder::new()
    .prefix("luacad-mcp-")
    .tempdir()
    .map_err(|e| format!("Cannot create a temporary directory: {e}"))
}

struct LuacadServer {
  /// The binary to run the subcommands of.
  luacad: PathBuf,
  timeout: Duration,
}

#[tool_router]
impl LuacadServer {
  /// Run a model and report its object count, triangle count and bounding
  /// box, along with anything it printed. The quickest way to find out
  /// whether a script works.
  #[tool(annotations(title = "Inspect model"))]
  async fn info(
    &self,
    Parameters(source): Parameters<Source>,
    context: RequestContext<RoleServer>,
  ) -> CallToolResult {
    let result = async {
      let script = source.into_script()?;
      self.run(&["info"], &script, None, &context).await
    };
    text_result(result.await)
  }

  /// Render a model to an image, to see what it looks like. The camera is
  /// fitted to the model.
  #[tool(annotations(title = "Render model"))]
  async fn render(
    &self,
    Parameters(params): Parameters<RenderParams>,
    context: RequestContext<RoleServer>,
  ) -> CallToolResult {
    match self.render_image(params, &context).await {
      Ok((log, png)) => CallToolResult::success(vec![
        ContentBlock::image(
          base64::engine::general_purpose::STANDARD.encode(png),
          "image/png",
        ),
        ContentBlock::text(log),
      ]),
      Err(e) => text_result(Err(e)),
    }
  }

  /// Export a model to a file for 3D printing, laser cutting or further
  /// editing: 3MF, STL, OBJ, PLY, OFF, AMF, SVG or OpenSCAD.
  #[tool(annotations(title = "Export model"))]
  async fn convert(
    &self,
    Parameters(params): Parameters<ConvertParams>,
    context: RequestContext<RoleServer>,
  ) -> CallToolResult {
    let result = async {
      let script = params.source.into_script()?;
      let mut args = vec!["convert"];
      if params.via_openscad {
        args.push("--via-openscad");
      }
      self
        .run(&args, &script, Some(&params.output), &context)
        .await
    };
    text_result(result.await)
  }

  /// Check a LuaCAD script for mistakes such as undefined or unused
  /// variables, without running it. Lua only, not OpenSCAD files.
  #[tool(annotations(
    title = "Lint script",
    read_only_hint = true,
    open_world_hint = false
  ))]
  async fn lint(
    &self,
    Parameters(source): Parameters<Source>,
    context: RequestContext<RoleServer>,
  ) -> CallToolResult {
    let result = async {
      let script = source.into_script()?;
      self.run(&["lint"], &script, None, &context).await
    };
    text_result(result.await)
  }

  /// Look up LuaCAD's API: the documentation of one function, a keyword
  /// search, or an overview.
  #[tool(annotations(
    title = "Look up the LuaCAD API",
    read_only_hint = true,
    open_world_hint = false
  ))]
  async fn api_docs(
    &self,
    Parameters(params): Parameters<ApiDocsParams>,
  ) -> String {
    api_docs::lookup(params.query.as_deref())
  }
}

#[tool_handler]
impl ServerHandler for LuacadServer {
  fn get_info(&self) -> ServerConfig {
    ServerConfig::new(ServerCapabilities::builder().enable_tools().build())
      .with_server_info(
        Implementation::new("luacad", crate::version::VERSION)
          .with_title("LuaCAD"),
      )
      .with_instructions(INSTRUCTIONS)
  }
}

impl LuacadServer {
  async fn render_image(
    &self,
    params: RenderParams,
    context: &RequestContext<RoleServer>,
  ) -> Result<(String, Vec<u8>), String> {
    let script = params.source.into_script()?;
    let image_dir = temp_dir()?;
    let image = match &params.output {
      Some(output) => script.working_dir.join(output),
      None => image_dir.path().join("render.png"),
    };

    let camera = format!(
      "--camera={},{}",
      params.azimuth.unwrap_or(CAMERA_AZIMUTH),
      params.elevation.unwrap_or(CAMERA_ELEVATION)
    );
    let mut args = vec!["render", &camera];
    if params.raytrace {
      args.push("--raytrace");
    }
    let mut log = self.run(&args, &script, Some(&image), context).await?;
    if params.output.is_none() {
      // "Rendered to …" would name a file that is about to be deleted.
      let image = image.display().to_string();
      log = log
        .lines()
        .filter(|line| !line.contains(&image))
        .collect::<Vec<_>>()
        .join("\n");
    }
    let png = shrink_png(&image)
      .map_err(|e| format!("Cannot read {}: {e}", image.display()))?;
    Ok((log, png))
  }

  /// Run `luacad <args> -- <script> [output]` and return what it printed, as
  /// an error when it failed, took too long or the client gave up on it.
  async fn run(
    &self,
    args: &[&str],
    script: &Script,
    output: Option<&Path>,
    context: &RequestContext<RoleServer>,
  ) -> Result<String, String> {
    let mut child = tokio::process::Command::new(&self.luacad)
      .args(args)
      .arg("--")
      .arg(&script.path)
      .args(output)
      .current_dir(&script.working_dir)
      // Not inherited: the server's stdin carries the protocol, and a script
      // calling io.read() would swallow requests.
      .stdin(Stdio::null())
      .stdout(Stdio::piped())
      .stderr(Stdio::piped())
      // Covers every way out of this function, and of the server.
      .kill_on_drop(true)
      .spawn()
      .map_err(|e| format!("Cannot run {}: {e}", self.luacad.display()))?;
    let stdout = child.stdout.take().expect("stdout is piped");
    let stderr = child.stderr.take().expect("stderr is piped");

    let finished = async {
      tokio::join!(read_capped(stdout), read_capped(stderr), child.wait())
    };
    let (stdout, stderr, status) = tokio::select! {
      finished = finished => finished,
      () = tokio::time::sleep(self.timeout) => {
        return Err(format!(
          "Stopped after {} seconds. The model may contain an endless loop, \
           or be too detailed. The limit is set with \
           `luacad mcp --timeout <seconds>`.",
          self.timeout.as_secs()
        ));
      }
      () = context.ct.cancelled() => return Err("Cancelled".to_string()),
    };
    let status =
      status.map_err(|e| format!("Lost track of the luacad process: {e}"))?;

    let log = [stdout, stderr]
      .iter()
      .map(|text| text.trim_end())
      .filter(|text| !text.is_empty())
      .collect::<Vec<_>>()
      .join("\n");
    if status.success() {
      Ok(log)
    } else if status.code() == Some(1) && !log.is_empty() {
      Err(log)
    } else {
      // Not one of the CLI's own errors, so the output does not explain it:
      // a crash, or a script that called os.exit().
      Err(format!("{log}\nluacad ended with {status}").trim().into())
    }
  }
}

fn text_result(result: Result<String, String>) -> CallToolResult {
  match result {
    Ok(text) => CallToolResult::success(vec![ContentBlock::text(text)]),
    Err(text) => CallToolResult::error(vec![ContentBlock::text(text)]),
  }
}

/// Read `stream` to its end, keeping only the first [`MAX_OUTPUT_BYTES`].
///
/// The rest is still read: a full pipe would block the process writing to it.
async fn read_capped(mut stream: impl AsyncRead + Unpin) -> String {
  let mut kept = Vec::new();
  let mut dropped = 0;
  let mut chunk = [0; 8192];
  while let Ok(count @ 1..) = stream.read(&mut chunk).await {
    let room = (MAX_OUTPUT_BYTES - kept.len()).min(count);
    kept.extend_from_slice(&chunk[..room]);
    dropped += count - room;
  }
  let mut text = String::from_utf8_lossy(&kept).into_owned();
  if dropped > 0 {
    text += &format!("\n… {dropped} more bytes of output omitted");
  }
  text
}

/// Read one of the renderer's PNG files and scale it down by [`IMAGE_SCALE`].
fn shrink_png(path: &Path) -> Result<Vec<u8>, Box<dyn std::error::Error>> {
  let file = std::io::BufReader::new(std::fs::File::open(path)?);
  let mut reader = png::Decoder::new(file).read_info()?;
  let size = reader
    .output_buffer_size()
    .ok_or("the image is too large")?;
  let mut pixels = vec![0; size];
  let info = reader.next_frame(&mut pixels)?;
  let channels = info.color_type.samples();
  let (width, height) = (
    info.width as usize / IMAGE_SCALE,
    info.height as usize / IMAGE_SCALE,
  );

  let mut shrunk = Vec::with_capacity(width * height * channels);
  for y in 0..height {
    for x in 0..width {
      for channel in 0..channels {
        let mut sum = 0;
        for dy in 0..IMAGE_SCALE {
          for dx in 0..IMAGE_SCALE {
            let row = (y * IMAGE_SCALE + dy) * info.line_size;
            let column = (x * IMAGE_SCALE + dx) * channels;
            sum += usize::from(pixels[row + column + channel]);
          }
        }
        shrunk.push((sum / (IMAGE_SCALE * IMAGE_SCALE)) as u8);
      }
    }
  }

  let mut png = Vec::new();
  let mut encoder = png::Encoder::new(&mut png, width as u32, height as u32);
  encoder.set_color(info.color_type);
  encoder.set_depth(info.bit_depth);
  let mut writer = encoder.write_header()?;
  writer.write_image_data(&shrunk)?;
  writer.finish()?;
  Ok(png)
}

/// Serve MCP on stdin and stdout until the client closes the connection.
///
/// `timeout` limits how long a single tool call may run a model.
pub fn serve(timeout: Duration) -> Result<(), String> {
  let server = LuacadServer {
    luacad: std::env::current_exe()
      .map_err(|e| format!("Cannot locate the luacad binary: {e}"))?,
    timeout,
  };
  // One thread is enough: the work happens in the child processes.
  let runtime = tokio::runtime::Builder::new_current_thread()
    .enable_all()
    .build()
    .map_err(|e| format!("Cannot start the async runtime: {e}"))?;

  let result = runtime.block_on(async {
    let connection = async {
      let service = server
        .serve(rmcp::transport::stdio())
        .await
        .map_err(|e| format!("Cannot start the MCP server: {e}"))?;
      service
        .waiting()
        .await
        .map_err(|e| format!("The MCP server failed: {e}"))?;
      Ok(())
    };
    tokio::select! {
      result = connection => result,
      () = termination() => Ok(()),
    }
  });
  // Drops the tool calls still running, which kills their processes, without
  // waiting for the thread that is blocked reading stdin.
  runtime.shutdown_background();
  result
}

/// Resolves when the process is asked to stop. Exiting right away, which is
/// what happens without a handler, would leave running models behind.
async fn termination() {
  #[cfg(unix)]
  {
    use tokio::signal::unix::{SignalKind, signal};
    if let Ok(mut terminate) = signal(SignalKind::terminate()) {
      tokio::select! {
        _ = terminate.recv() => {}
        _ = tokio::signal::ctrl_c() => {}
      }
      return;
    }
  }
  let _ = tokio::signal::ctrl_c().await;
}
