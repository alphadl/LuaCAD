//! Parts built by running BOSL2 itself.
//!
//! Screws, threads, masks, hinges, joiners and the like depend on hundreds of
//! tables and special cases in BOSL2's sources, and every one of them has to
//! be right for a printed part to fit. Instead of being ported, they are
//! evaluated: LuaCAD reads OpenSCAD anyway (see [`crate::scad_import`]), and
//! the files it takes are embedded in the binary.
//!
//! A call is written out as OpenSCAD source, which is what a `.scad` export
//! needs as well, evaluated together with the library, and the tree that comes
//! back is what LuaCAD renders. Reading the library takes tens of
//! milliseconds, so results are kept for calls that come again.
//!
//! `make vendor-bosl2` updates the embedded copy and the parameter lists.

use std::collections::HashMap;
use std::path::Path;
use std::sync::{LazyLock, Mutex};

use mlua::{Lua, Result as LuaResult, Value as LuaValue};
use openrscad_eval::{FileResolver, LoadedFile, Value};

use crate::bosl::args::Args;
use crate::bosl::signature::{self, Returns};
use crate::facets::Facets;
use crate::geometry::{CsgGeometry, CsgSketch};
use crate::scad_export::ScadNode;

#[path = "upstream_data.rs"]
mod data;

use Returns::{Sketch, Solid};

/// BOSL2's own modules that LuaCAD offers by running them, by the file they
/// are in.
pub const PARTS: &[(&str, &[(&str, Returns)])] = &[
  (
    "masks2d.scad",
    &[
      ("mask2d_roundover", Sketch),
      ("mask2d_cove", Sketch),
      ("mask2d_chamfer", Sketch),
      ("mask2d_rabbet", Sketch),
      ("mask2d_dovetail", Sketch),
      ("mask2d_teardrop", Sketch),
      ("mask2d_ogee", Sketch),
    ],
  ),
  (
    "masks3d.scad",
    &[
      ("chamfer_edge_mask", Solid),
      ("chamfer_corner_mask", Solid),
      ("chamfer_cylinder_mask", Solid),
      ("rounding_edge_mask", Solid),
      ("rounding_corner_mask", Solid),
      ("rounding_angled_edge_mask", Solid),
      ("rounding_angled_corner_mask", Solid),
      ("rounding_cylinder_mask", Solid),
      ("rounding_hole_mask", Solid),
      ("teardrop_edge_mask", Solid),
      ("teardrop_corner_mask", Solid),
    ],
  ),
  (
    "partitions.scad",
    &[("partition_mask", Solid), ("partition_cut_mask", Solid)],
  ),
  (
    "threading.scad",
    &[
      ("threaded_rod", Solid),
      ("threaded_nut", Solid),
      ("trapezoidal_threaded_rod", Solid),
      ("trapezoidal_threaded_nut", Solid),
      ("acme_threaded_rod", Solid),
      ("acme_threaded_nut", Solid),
      ("npt_threaded_rod", Solid),
      ("buttress_threaded_rod", Solid),
      ("buttress_threaded_nut", Solid),
      ("square_threaded_rod", Solid),
      ("square_threaded_nut", Solid),
      ("ball_screw_rod", Solid),
      ("generic_threaded_rod", Solid),
      ("generic_threaded_nut", Solid),
      ("thread_helix", Solid),
    ],
  ),
  (
    "screw_drive.scad",
    &[
      ("phillips_mask", Solid),
      ("hex_drive_mask", Solid),
      ("torx_mask", Solid),
      ("torx_mask2d", Sketch),
      ("robertson_mask", Solid),
    ],
  ),
  (
    "screws.scad",
    &[
      ("screw", Solid),
      ("screw_hole", Solid),
      ("shoulder_screw", Solid),
      ("nut", Solid),
      ("nut_trap_side", Solid),
      ("nut_trap_inline", Solid),
    ],
  ),
  (
    "joiners.scad",
    &[
      ("half_joiner", Solid),
      ("half_joiner2", Solid),
      ("half_joiner_clear", Solid),
      ("joiner", Solid),
      ("joiner_clear", Solid),
      ("dovetail", Solid),
      ("snap_pin", Solid),
      ("snap_pin_socket", Solid),
      ("rabbit_clip", Solid),
      ("hirth", Solid),
    ],
  ),
  ("sliders.scad", &[("slider", Solid), ("rail", Solid)]),
  (
    "walls.scad",
    &[
      ("sparse_wall", Solid),
      ("sparse_wall2d", Sketch),
      ("sparse_cuboid", Solid),
      ("hex_panel", Solid),
      ("corrugated_wall", Solid),
      ("thinning_wall", Solid),
      ("thinning_triangle", Solid),
      ("narrowing_strut", Solid),
    ],
  ),
  (
    "cubetruss.scad",
    &[
      ("cubetruss", Solid),
      ("cubetruss_corner", Solid),
      ("cubetruss_support", Solid),
      ("cubetruss_clip", Solid),
      ("cubetruss_foot", Solid),
      ("cubetruss_joiner", Solid),
      ("cubetruss_uclip", Solid),
      ("cubetruss_segment", Solid),
    ],
  ),
  (
    "hinges.scad",
    &[
      ("knuckle_hinge", Solid),
      ("living_hinge_mask", Solid),
      ("folding_hinge_mask", Solid),
      ("snap_lock", Solid),
      ("snap_socket", Solid),
    ],
  ),
  (
    "bottlecaps.scad",
    &[
      ("pco1810_neck", Solid),
      ("pco1810_cap", Solid),
      ("pco1881_neck", Solid),
      ("pco1881_cap", Solid),
      ("generic_bottle_neck", Solid),
      ("generic_bottle_cap", Solid),
      ("bottle_adapter_neck_to_cap", Solid),
      ("bottle_adapter_cap_to_cap", Solid),
      ("bottle_adapter_neck_to_neck", Solid),
      ("sp_neck", Solid),
      ("sp_cap", Solid),
    ],
  ),
  ("ball_bearings.scad", &[("ball_bearing", Solid)]),
  (
    "linear_bearings.scad",
    &[
      ("linear_bearing", Solid),
      ("linear_bearing_housing", Solid),
      ("lmXuu_bearing", Solid),
      ("lmXuu_housing", Solid),
    ],
  ),
  (
    "nema_steppers.scad",
    &[("nema_stepper_motor", Solid), ("nema_mount_mask", Solid)],
  ),
  ("wiring.scad", &[("wire_bundle", Solid)]),
  ("modular_hose.scad", &[("modular_hose", Solid)]),
  ("tripod_mounts.scad", &[("manfrotto_rc2_plate", Solid)]),
  ("polyhedra.scad", &[("regular_polyhedron", Solid)]),
];

/// BOSL2's functions that say what those parts measure.
pub const FUNCTIONS: &[(&str, &[&str])] = &[
  (
    "screws.scad",
    &["screw_info", "nut_info", "thread_specification"],
  ),
  (
    "screw_drive.scad",
    &[
      "phillips_diam",
      "phillips_depth",
      "torx_info",
      "torx_diam",
      "torx_depth",
    ],
  ),
  ("nema_steppers.scad", &["nema_motor_info"]),
  ("linear_bearings.scad", &["lmXuu_info"]),
  ("ball_bearings.scad", &["ball_bearing_info"]),
  ("cubetruss.scad", &["cubetruss_dist"]),
];

/// The parameters of one of [`PARTS`] or [`FUNCTIONS`], from its own source.
pub fn params(name: &str) -> &'static [&'static str] {
  data::PARAMS
    .iter()
    .find(|(n, _)| *n == name)
    .map_or(&[], |(_, params)| params)
}

/// What one of [`PARTS`] makes.
pub(crate) fn returns(part: &str) -> Returns {
  PARTS
    .iter()
    .flat_map(|(_, parts)| *parts)
    .find(|(name, _)| *name == part)
    .map_or(Solid, |(_, returns)| *returns)
}

/// The `import()` a wrapped shape stands in for, see [`Call::child`].
pub(crate) const CHILD: &str = "luacad-child";

/// BOSL2's files, as `include <BOSL2/…>` and their own includes find them.
struct Embedded;

impl FileResolver for Embedded {
  fn load(&self, path: &str, _: &str) -> Option<LoadedFile> {
    let name = path.rsplit('/').next()?;
    let (name, source) = data::FILES.iter().find(|(n, _)| *n == name)?;
    Some(LoadedFile {
      key: name.to_string(),
      source: source.to_string(),
      dir: String::new(),
    })
  }

  fn load_bytes(&self, path: &str, _: &str) -> Option<Vec<u8>> {
    (path == CHILD).then(Vec::new)
  }
}

/// A call to one of BOSL2's modules.
pub struct Call<'a> {
  pub file: &'a str,
  pub module: &'a str,
  /// The arguments as OpenSCAD source.
  pub args: &'a str,
  /// The shape the module is wrapped around, for those that take one.
  pub child: Option<&'a ScadNode>,
}

/// What a call came to: its shape, and what BOSL2 had to say about it.
#[derive(Clone)]
struct Built {
  node: ScadNode,
  messages: Vec<String>,
}

/// Results of earlier calls, by their source.
static BUILT: LazyLock<Mutex<HashMap<String, Built>>> =
  LazyLock::new(Default::default);

/// How many results are kept. A model repeats a handful of parts, and Studio
/// runs the whole script again on every edit.
const KEEP: usize = 256;

fn includes(file: &str) -> String {
  let mut out = "include <BOSL2/std.scad>\n".to_string();
  if file != "std.scad" {
    out.push_str(&format!("include <BOSL2/{file}>\n"));
  }
  out
}

/// What to include for a file: `std.scad`, if that brings it along.
fn including(file: &'static str) -> &'static str {
  let include = format!("include <{file}>");
  let std = data::FILES.iter().find(|(name, _)| *name == "std.scad");
  match std {
    Some((name, source)) if source.contains(&include) => name,
    _ => file,
  }
}

impl Call<'_> {
  fn build(&self) -> Result<Built, String> {
    let source = format!(
      "{}{}({}){}",
      includes(self.file),
      self.module,
      self.args,
      match self.child {
        Some(_) => format!(" import(\"{CHILD}\");"),
        None => ";".to_string(),
      }
    );
    // A wrapped shape is not part of the source.
    let cached = self.child.is_none();
    if cached
      && let Ok(built) = BUILT.lock()
      && let Some(built) = built.get(&source)
    {
      return Ok(built.clone());
    }

    let built = on_a_deep_stack(|| {
      crate::scad_import::evaluate(
        &source,
        Path::new(""),
        &Embedded,
        self.child,
      )
    })?;
    let mut messages = built.echoes;
    messages.extend(built.warnings);
    let built = Built {
      node: built.node,
      messages,
    };
    if cached && let Ok(mut all) = BUILT.lock() {
      if all.len() >= KEEP {
        all.clear();
      }
      all.insert(source, built.clone());
    }
    Ok(built)
  }

  /// The shape the call makes.
  ///
  /// What BOSL2 echoes goes where the script's own output goes.
  pub fn node(&self, lua: &Lua, a: &Args) -> LuaResult<ScadNode> {
    match self.build() {
      Ok(built) => {
        if !built.messages.is_empty() {
          let print: mlua::Function = lua.globals().get("print")?;
          for message in &built.messages {
            let message = message.trim_start_matches("ECHO: ");
            print.call::<()>(format!("bosl.{}(): {message}", a.func()))?;
          }
        }
        Ok(built.node)
      }
      Err(message) => a.err(explain(&message)),
    }
  }

  /// The call as a geometry that exports to `.scad` as itself.
  pub fn geometry(
    &self,
    lua: &Lua,
    a: &Args,
    returns: Returns,
  ) -> LuaResult<LuaValue> {
    let node = crate::bosl::bosl_node_with_children(
      self.file,
      self.module,
      self.args.to_string(),
      self.child.cloned().into_iter().collect(),
      Some(self.node(lua, a)?),
    );
    Ok(LuaValue::UserData(match returns {
      Solid => lua.create_userdata(CsgGeometry {
        name: None,
        mesh: None,
        color: None,
        material: None,
        scad: Some(node),
      })?,
      Sketch => lua.create_userdata(CsgSketch {
        #[cfg(feature = "csgrs")]
        sketch: crate::geometry::empty_sketch(),
        #[cfg(not(feature = "csgrs"))]
        sketch: (),
        color: None,
        material: None,
        scad: Some(node),
      })?,
    }))
  }
}

/// An evaluation error without the position in source nobody wrote.
fn explain(message: &str) -> &str {
  let message = match message.split_once(": ") {
    Some((at, rest)) if at.starts_with("line ") => rest,
    _ => message,
  };
  match message.strip_prefix("Assertion failed:").map(str::trim) {
    Some("") => "BOSL2 rejects these arguments without saying why",
    Some(reason) => reason,
    None => message,
  }
}

/// Evaluate one of BOSL2's functions.
pub fn value(
  a: &Args,
  file: &str,
  function: &str,
  args: &str,
) -> LuaResult<Data> {
  static VALUES: LazyLock<Mutex<HashMap<String, Data>>> =
    LazyLock::new(Default::default);
  let source = format!("{}result = {function}({args});", includes(file));
  if let Ok(all) = VALUES.lock()
    && let Some(result) = all.get(&source)
  {
    return Ok(result.clone());
  }
  let result = on_a_deep_stack(|| {
    let program =
      openrscad_syntax::parse(&source).map_err(|e| e.message.clone())?;
    openrscad_eval::eval_variable(&program, &Embedded, "", "result")
      .map(|v| Data::from(&v))
      .map_err(|e| e.message)
  });
  match result {
    Ok(result) => {
      if let Ok(mut all) = VALUES.lock() {
        if all.len() >= KEEP {
          all.clear();
        }
        all.insert(source, result.clone());
      }
      Ok(result)
    }
    Err(message) => a.err(explain(&message)),
  }
}

/// A value one of BOSL2's functions returned.
#[derive(Clone, Debug, PartialEq)]
pub enum Data {
  Undef,
  Bool(bool),
  Num(f64),
  Str(String),
  List(Vec<Data>),
}

impl From<&Value> for Data {
  fn from(value: &Value) -> Data {
    match value {
      Value::Bool(b) => Data::Bool(*b),
      Value::Number(n) => Data::Num(*n),
      Value::Str(s) => Data::Str(s.to_string()),
      Value::Vector(v) => Data::List(v.iter().map(Data::from).collect()),
      Value::Undef | Value::Range { .. } | Value::Function(_) => Data::Undef,
    }
  }
}

impl Data {
  /// BOSL2's structs, lists of `["key", value]` pairs, become tables with
  /// those keys.
  pub fn to_lua(&self, lua: &Lua) -> LuaResult<LuaValue> {
    Ok(match self {
      Data::Undef => LuaValue::Nil,
      Data::Bool(b) => LuaValue::Boolean(*b),
      Data::Num(n) => LuaValue::Number(*n),
      Data::Str(s) => LuaValue::String(lua.create_string(s)?),
      Data::List(items) => {
        let table = lua.create_table()?;
        let fields: Option<Vec<(&str, &Data)>> = items
          .iter()
          .map(|item| match item {
            Data::List(pair) => match pair.as_slice() {
              [Data::Str(key), value] => Some((key.as_str(), value)),
              _ => None,
            },
            _ => None,
          })
          .collect();
        match fields {
          Some(fields) if !fields.is_empty() => {
            for (key, value) in fields {
              table.set(key, value.to_lua(lua)?)?;
            }
          }
          _ => {
            for (i, item) in items.iter().enumerate() {
              table.set(i + 1, item.to_lua(lua)?)?;
            }
          }
        }
        LuaValue::Table(table)
      }
    })
  }
}

/// BOSL2 recurses deeper than a thread's default stack reaches.
#[cfg(not(target_family = "wasm"))]
fn on_a_deep_stack<T: Send>(
  f: impl FnOnce() -> Result<T, String> + Send,
) -> Result<T, String> {
  std::thread::scope(|scope| {
    std::thread::Builder::new()
      .stack_size(256 << 20)
      .spawn_scoped(scope, f)
      .map_err(|e| format!("starting a thread: {e}"))?
      .join()
      .unwrap_or_else(|_| Err("the evaluation panicked".to_string()))
  })
}

/// A browser has no threads to give; its stack is set when linking.
#[cfg(target_family = "wasm")]
fn on_a_deep_stack<T>(
  f: impl FnOnce() -> Result<T, String>,
) -> Result<T, String> {
  f()
}

/// Refuse the placement parameters a module does not have.
///
/// [`Args`] lets them through for every shape, and OpenSCAD only warns.
pub fn check_placement(
  a: &Args,
  params: &'static [&'static str],
) -> LuaResult<()> {
  for name in ["anchor", "spin", "orient"] {
    if a.has(name) && !params.contains(&name) {
      return a.err(format!("BOSL2's module takes no '{name}'"));
    }
  }
  Ok(())
}

pub fn register(lua: &Lua, bosl: &mlua::Table) -> LuaResult<()> {
  for &(file, parts) in PARTS {
    let file = including(file);
    for &(name, returns) in parts {
      let params = params(name);
      signature::record_shape(name, params, returns);
      bosl.set(
        name,
        lua.create_function(move |lua, args: mlua::MultiValue| {
          let a =
            Args::parse(name, params, &args)?.with_facets(Facets::read(lua));
          check_placement(&a, params)?;
          let call = Call {
            file,
            module: name,
            args: a.scad_args(),
            child: None,
          };
          call.geometry(lua, &a, returns)
        })?,
      )?;
    }
  }
  Ok(())
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn every_part_is_defined_where_the_table_says() {
    for (file, name) in PARTS
      .iter()
      .flat_map(|(f, parts)| parts.iter().map(move |(n, _)| (f, *n, "module")))
      .chain(
        FUNCTIONS.iter().flat_map(|(f, names)| {
          names.iter().map(move |n| (f, *n, "function"))
        }),
      )
      .map(|(file, name, kind)| (file, format!("{kind} {name}(")))
    {
      let source = data::FILES.iter().find(|(n, _)| n == file);
      let (_, source) = source.unwrap_or_else(|| panic!("{file} is missing"));
      assert!(source.contains(&name), "{file} has no {name}");
    }
    for parts in PARTS.iter().flat_map(|(_, parts)| *parts) {
      assert!(!params(parts.0).is_empty(), "{} takes nothing", parts.0);
    }
  }

  #[test]
  fn a_struct_becomes_a_table_with_its_keys() {
    let lua = Lua::new();
    let pair =
      |key: &str, value| Data::List(vec![Data::Str(key.into()), value]);
    let data = Data::List(vec![
      pair("pitch", Data::Num(1.0)),
      pair("drive", Data::Undef),
    ]);
    let LuaValue::Table(table) = data.to_lua(&lua).unwrap() else {
      panic!("not a table");
    };
    assert_eq!(table.get::<f64>("pitch").unwrap(), 1.0);
    assert!(table.get::<LuaValue>("drive").unwrap().is_nil());
  }
}
