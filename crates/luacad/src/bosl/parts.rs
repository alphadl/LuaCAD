//! Names on the `bosl` table that are not simply one of BOSL2's modules.
//!
//! Some take a shape to work on, some are BOSL2's functions rather than its
//! modules, and some are older or LuaCAD's own names for a module. All of them
//! end in [`upstream`](super::upstream), except for a few parts BOSL2 never
//! had.

use mlua::{Lua, Result as LuaResult, Value as LuaValue};

use crate::bosl::args::Args;
use crate::bosl::attach::{Attachable, Geom, reorient, transform};
use crate::bosl::signature::{self, Returns};
use crate::bosl::upstream::{self, Call};
use crate::bosl::value::{Val, register_pure, register_shape};
use crate::bosl::vecmath::Mat4;
use crate::geometry::{CsgGeometry, CsgSketch};
use crate::scad_export::ScadNode;

// ---------------------------------------------------------------------------
// Modules around a shape
// ---------------------------------------------------------------------------

/// BOSL2's modules that work on their children. LuaCAD passes the shape as `p`.
const AROUND: &[(&str, &str, &[&str])] = &[
  ("std.scad", "half_of", &["v", "cp", "s", "planar", "p"]),
  ("std.scad", "left_half", &["s", "x", "planar", "p"]),
  ("std.scad", "right_half", &["s", "x", "planar", "p"]),
  ("std.scad", "front_half", &["s", "y", "planar", "p"]),
  ("std.scad", "back_half", &["s", "y", "planar", "p"]),
  ("std.scad", "bottom_half", &["s", "z", "p"]),
  ("std.scad", "top_half", &["s", "z", "p"]),
  (
    "std.scad",
    "partition",
    &[
      "size", "spread", "cutsize", "cutpath", "gap", "spin", "p", "slop",
    ],
  ),
  (
    "hinges.scad",
    "apply_folding_hinges_and_snaps",
    &[
      "thick",
      "foldangle",
      "hinges",
      "snaps",
      "sockets",
      "snaplen",
      "snapdiam",
      "hingegap",
      "layerheight",
      "p",
      "slop",
    ],
  ),
];

fn around(
  lua: &Lua,
  a: &Args,
  file: &str,
  module: &str,
  params: &'static [&'static str],
) -> LuaResult<LuaValue> {
  upstream::check_placement(a, params)?;
  let (child, returns) = match a.raw("p") {
    Some(LuaValue::UserData(ud)) => {
      if let Ok(g) = ud.borrow::<CsgGeometry>() {
        (g.scad.clone(), Returns::Solid)
      } else if let Ok(s) = ud.borrow::<CsgSketch>() {
        (s.scad.clone(), Returns::Sketch)
      } else {
        return a.err("p must be a shape");
      }
    }
    _ => return a.err("p must be a shape"),
  };
  let mut args = a.named_scad_args();
  args.retain(|(name, _)| name != "p");
  if returns == Returns::Sketch
    && params.contains(&"planar")
    && !a.has("planar")
  {
    args.push(("planar".to_string(), "true".to_string()));
  }
  let call = Call {
    file,
    module,
    args: &join(&args),
    child: Some(&child.unwrap_or(ScadNode::Union(vec![]))),
  };
  call.geometry(lua, a, returns)
}

fn join(args: &[(String, String)]) -> String {
  args
    .iter()
    .map(|(name, value)| format!("{name} = {value}"))
    .collect::<Vec<_>>()
    .join(", ")
}

// ---------------------------------------------------------------------------
// Functions
// ---------------------------------------------------------------------------

/// `screw_head()` takes the struct `screw_info()` returns. LuaCAD also takes
/// what `screw_info()` does and puts the two together.
fn screw_head(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let info = upstream::params("screw_info");
  let (mut spec, rest): (Vec<_>, Vec<_>) = a
    .named_scad_args()
    .into_iter()
    .partition(|(name, _)| info.contains(&name.as_str()));
  let spec = match a.raw("name") {
    Some(LuaValue::Table(_)) => spec.remove(0).1,
    Some(_) => format!("screw_info({})", join(&spec)),
    None => return a.err("which screw? Pass a name such as \"M6\""),
  };
  let args = [
    vec![spec],
    rest.iter().map(|r| join(std::slice::from_ref(r))).collect(),
  ]
  .concat()
  .join(", ");
  let call = Call {
    file: "screws.scad",
    module: "screw_head",
    args: &args,
    child: None,
  };
  call.geometry(lua, a, Returns::Solid)
}

/// The struct a screw is described by, from its name or as it is.
fn screw_spec(a: &Args, name: &str, value: &str) -> String {
  match a.raw(name) {
    Some(LuaValue::Table(_)) => value.to_string(),
    _ => format!("screw_info({value})"),
  }
}

/// `thread_specification()` of a screw, which LuaCAD also takes by name.
fn thread_specification(
  lua: &Lua,
  mut args: mlua::MultiValue,
) -> LuaResult<LuaValue> {
  const NAME: &str = "thread_specification";
  // A `screw_info()` has nothing but string keys, as a table of named
  // arguments does, so it is moved to where it can only be the first argument.
  if let Some(LuaValue::Table(info)) = args.front()
    && info.contains_key("diameter")?
  {
    let call = lua.create_table()?;
    call.push(info.clone())?;
    if let Some(LuaValue::Table(named)) = args.get(1) {
      for pair in named.pairs::<LuaValue, LuaValue>() {
        let (key, value) = pair?;
        call.set(key, value)?;
      }
    }
    args = mlua::MultiValue::from_iter([LuaValue::Table(call)]);
  }
  let a = match args.front() {
    Some(LuaValue::Table(_)) => {
      Args::parse(NAME, upstream::params(NAME), &args)
    }
    _ => Args::parse_pure(NAME, upstream::params(NAME), &args),
  }?;
  let mut args = a.named_scad_args();
  for (name, value) in &mut args {
    if name == "screw_spec" {
      *value = screw_spec(&a, name, value);
    }
  }
  upstream::value(&a, "screws.scad", NAME, &join(&args))?.to_lua(lua)
}

/// One entry of what `nema_motor_info()` returns.
fn nema_field(index: usize) -> impl Fn(&Lua, &Args) -> LuaResult<LuaValue> {
  move |lua, a| {
    let info = upstream::value(
      a,
      "nema_steppers.scad",
      "nema_motor_info",
      &join(&a.named_scad_args()),
    )?;
    match info {
      upstream::Data::List(info) if index < info.len() => {
        info[index].to_lua(lua)
      }
      _ => a.err("BOSL2 has no such motor"),
    }
  }
}

// ---------------------------------------------------------------------------
// Other names for a module
// ---------------------------------------------------------------------------

/// A name for one of BOSL2's modules with some of its parameters settled.
struct Alias {
  name: &'static str,
  file: &'static str,
  module: &'static str,
  /// Parameters BOSL2 names differently, as (LuaCAD's, BOSL2's).
  renamed: &'static [(&'static str, &'static str)],
  settled: &'static [(&'static str, &'static str)],
}

const fn alias(
  name: &'static str,
  file: &'static str,
  module: &'static str,
  settled: &'static [(&'static str, &'static str)],
) -> Alias {
  Alias {
    name,
    file,
    module,
    renamed: &[],
    settled,
  }
}

const NEMA: &str = "nema_steppers.scad";

const ALIASES: &[Alias] = &[
  alias(
    "nema11_stepper",
    NEMA,
    "nema_stepper_motor",
    &[("size", "11")],
  ),
  alias(
    "nema14_stepper",
    NEMA,
    "nema_stepper_motor",
    &[("size", "14")],
  ),
  alias(
    "nema17_stepper",
    NEMA,
    "nema_stepper_motor",
    &[("size", "17")],
  ),
  alias(
    "nema23_stepper",
    NEMA,
    "nema_stepper_motor",
    &[("size", "23")],
  ),
  alias(
    "nema34_stepper",
    NEMA,
    "nema_stepper_motor",
    &[("size", "34")],
  ),
  alias("nema_mount_holes", NEMA, "nema_mount_mask", &[]),
  alias(
    "nema11_mount_holes",
    NEMA,
    "nema_mount_mask",
    &[("size", "11")],
  ),
  alias(
    "nema14_mount_holes",
    NEMA,
    "nema_mount_mask",
    &[("size", "14")],
  ),
  alias(
    "nema17_mount_holes",
    NEMA,
    "nema_mount_mask",
    &[("size", "17")],
  ),
  alias(
    "nema23_mount_holes",
    NEMA,
    "nema_mount_mask",
    &[("size", "23")],
  ),
  alias(
    "nema34_mount_holes",
    NEMA,
    "nema_mount_mask",
    &[("size", "34")],
  ),
  alias("mask2d_smooth", "std.scad", "mask2d_roundover", &[]),
  alias("sparse_strut", "walls.scad", "sparse_wall", &[]),
  Alias {
    name: "wiring",
    file: "wiring.scad",
    module: "wire_bundle",
    renamed: &[("n", "wires")],
    settled: &[],
  },
];

fn register_alias(
  lua: &Lua,
  bosl: &mlua::Table,
  alias: &'static Alias,
) -> LuaResult<()> {
  let params: Vec<&'static str> = upstream::params(alias.module)
    .iter()
    .filter(|p| !alias.settled.iter().any(|(name, _)| name == *p))
    .map(|p| {
      let renamed = alias.renamed.iter().find(|(_, known)| known == p);
      renamed.map_or(*p, |(name, _)| name)
    })
    .collect();
  // Registered once per Lua state, from a table of fixed length.
  let params: &'static [&'static str] = params.leak();
  let returns = upstream::returns(alias.module);
  register_shape(lua, bosl, alias.name, params, move |lua, a| {
    upstream::check_placement(a, params)?;
    let mut args = a.named_scad_args();
    for (name, _) in &mut args {
      if let Some((_, known)) = alias.renamed.iter().find(|(n, _)| n == name) {
        *name = known.to_string();
      }
    }
    args.extend(
      alias
        .settled
        .iter()
        .map(|(name, value)| (name.to_string(), value.to_string())),
    );
    let call = Call {
      file: alias.file,
      module: alias.module,
      args: &join(&args),
      child: None,
    };
    call.geometry(lua, a, returns)
  })
}

/// British Standard Pipe Parallel, which BOSL2 has no module for: a 55 degree
/// Whitworth thread, 0.640327 of the pitch deep.
fn bspp_threaded_rod(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  upstream::check_placement(a, BSPP_PARAMS)?;
  let pitch = a.need_num("pitch")?;
  let mut args = a.named_scad_args();
  args.push(("thread_angle".to_string(), "55".to_string()));
  args.push((
    "thread_depth".to_string(),
    format!("{:.6}", 0.640327 * pitch),
  ));
  let call = Call {
    file: "threading.scad",
    module: "trapezoidal_threaded_rod",
    args: &join(&args),
    child: None,
  };
  call.geometry(lua, a, Returns::Solid)
}

const BSPP_PARAMS: &[&str] = &[
  "d",
  "l",
  "pitch",
  "left_handed",
  "bevel",
  "bevel1",
  "bevel2",
  "starts",
  "internal",
  "d1",
  "d2",
  "length",
  "h",
  "height",
  "blunt_start",
  "blunt_start1",
  "blunt_start2",
  "lead_in",
  "lead_in1",
  "lead_in2",
  "lead_in_ang",
  "lead_in_ang1",
  "lead_in_ang2",
  "end_len",
  "end_len1",
  "end_len2",
  "lead_in_shape",
  "teardrop",
  "anchor",
  "spin",
  "orient",
  "slop",
];

// ---------------------------------------------------------------------------
// Modules that need a parent
// ---------------------------------------------------------------------------

/// Modules that put a profile on the edges of the shape they are attached to.
const ATTACHED: &[&str] = &[
  "edge_mask",
  "corner_mask",
  "face_mask",
  "edge_profile",
  "edge_profile_asym",
  "corner_profile",
  "face_profile",
  "polygon_edge_mask",
];

fn needs_a_parent(
  function: &'static str,
) -> impl Fn(&Lua, &Args) -> LuaResult<LuaValue> {
  move |_lua, a| {
    a.err(format!(
      "{function}() attaches a profile to a parent shape's edges, which \
       LuaCAD has no equivalent for. Use bosl.cuboid {{ …, rounding = … }} \
       or subtract bosl.rounding_edge_mask() yourself."
    ))
  }
}

// ---------------------------------------------------------------------------
// Parts BOSL2 never had
// ---------------------------------------------------------------------------

fn cube(w: f64, d: f64, h: f64) -> ScadNode {
  ScadNode::Cube {
    w: w as f32,
    d: d as f32,
    h: h as f32,
    center: true,
  }
}

/// Place a part by its bounding box. There is no BOSL2 call to export, so the
/// shape is written out as it is.
fn placed(
  lua: &Lua,
  a: &Args,
  node: ScadNode,
  size: [f64; 3],
) -> LuaResult<LuaValue> {
  let geometry = Attachable::new(Geom::Prismoid {
    size,
    size2: [size[0], size[1]],
    shift: [0.0, 0.0],
    axis: [0.0, 0.0, 1.0],
  });
  Ok(LuaValue::UserData(lua.create_userdata(CsgGeometry {
    name: None,
    mesh: None,
    color: None,
    material: None,
    scad: Some(reorient(node, a, &geometry)?),
  })?))
}

fn sparse_strut3d(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let h = a.num_or("h", 50.0);
  let l = a.num_or("l", 100.0);
  let w = a.num_or("w", 50.0);
  let strut = a.num_or("strut", 5.0);
  let plate =
    |z: f64| transform(cube(l, w, strut), Mat4::translate([0.0, 0.0, z]));
  let z = (h - strut) / 2.0;
  let node = ScadNode::Union(vec![
    cube(l, strut, h),
    cube(strut, w, h),
    plate(-z),
    plate(z),
  ]);
  placed(lua, a, node, [l, w, h])
}

fn tripod_mount(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let size = a.num_or("size", 40.0);
  let thickness = a.num_or("thickness", 6.0);
  // A plate with a hole for the standard 1/4-20 screw through it.
  let node = ScadNode::Difference(vec![
    cube(size, size, thickness),
    ScadNode::Cylinder {
      r1: 6.35 / 2.0,
      r2: 6.35 / 2.0,
      h: thickness as f32 + 1.0,
      segments: 24,
      center: true,
    },
  ]);
  placed(lua, a, node, [size, size, thickness])
}

/// The offsets of `n` circles packed in a hexagonal bundle.
fn hex_offsets_of(n: usize) -> Vec<[f64; 2]> {
  let mut out = vec![[0.0, 0.0]];
  let mut ring = 1usize;
  while out.len() < n {
    // Each ring holds six times its index, spaced round the hexagon.
    for side in 0..6 {
      for step in 0..ring {
        if out.len() >= n {
          break;
        }
        let a1 = 60.0 * side as f64;
        let a2 = 60.0 * (side as f64 + 2.0);
        let (s1, c1) = a1.to_radians().sin_cos();
        let (s2, c2) = a2.to_radians().sin_cos();
        let t = step as f64;
        out.push([ring as f64 * c1 + t * c2, ring as f64 * s1 + t * s2]);
      }
    }
    ring += 1;
  }
  out.truncate(n);
  out
}

fn hex_offsets(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let n = a.need_num("n")?.max(0.0) as usize;
  let d = a.num_or("d", 1.0);
  Val::list(
    hex_offsets_of(n)
      .iter()
      .map(|p| Val::vec([p[0] * d, p[1] * d])),
  )
  .to_lua(lua)
}

fn hex_offset_ring(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let d = a.num_or("d", 1.0);
  let lev = a.num_or("lev", 1.0).max(0.0) as usize;
  if lev == 0 {
    return Val::list([Val::vec([0.0, 0.0])]).to_lua(lua);
  }
  // Just the one ring, rather than the whole bundle.
  let inner = if lev == 1 { 1 } else { 1 + 3 * (lev - 1) * lev };
  let outer = 1 + 3 * lev * (lev + 1);
  let all = hex_offsets_of(outer);
  Val::list(all[inner..].iter().map(|p| Val::vec([p[0] * d, p[1] * d])))
    .to_lua(lua)
}

// ---------------------------------------------------------------------------
// Registration
// ---------------------------------------------------------------------------

pub fn register(lua: &Lua, bosl: &mlua::Table) -> LuaResult<()> {
  for &(file, name, params) in AROUND {
    register_shape(lua, bosl, name, params, move |lua, a| {
      around(lua, a, file, name, params)
    })?;
  }
  for alias in ALIASES {
    register_alias(lua, bosl, alias)?;
  }
  for &(file, functions) in upstream::FUNCTIONS {
    for &name in functions {
      let params = upstream::params(name);
      register_pure(lua, bosl, name, params, move |lua, a| {
        let args = join(&a.named_scad_args());
        upstream::value(a, file, name, &args)?.to_lua(lua)
      })?;
    }
  }
  bosl.set(
    "thread_specification",
    lua.create_function(thread_specification)?,
  )?;
  signature::record(
    "thread_specification",
    signature::Call::Value,
    upstream::params("thread_specification"),
  );
  for name in ATTACHED {
    register_shape(
      lua,
      bosl,
      name,
      &["edges", "except", "excess"],
      needs_a_parent(name),
    )?;
  }
  register_shape(lua, bosl, "screw_head", SCREW_HEAD_PARAMS, screw_head)?;
  register_shape(
    lua,
    bosl,
    "bspp_threaded_rod",
    BSPP_PARAMS,
    bspp_threaded_rod,
  )?;
  for (index, name) in [
    "nema_motor_width",
    "nema_motor_plinth_height",
    "nema_motor_plinth_diam",
    "nema_motor_screw_spacing",
    "nema_motor_screw_size",
    "nema_motor_screw_depth",
  ]
  .into_iter()
  .enumerate()
  {
    register_pure(lua, bosl, name, &["size"], nema_field(index))?;
  }
  register_shape(
    lua,
    bosl,
    "sparse_strut3d",
    &["h", "l", "w", "strut", "anchor", "spin", "orient"],
    sparse_strut3d,
  )?;
  register_shape(
    lua,
    bosl,
    "tripod_mount",
    &["size", "thickness", "anchor", "spin", "orient"],
    tripod_mount,
  )?;
  register_pure(lua, bosl, "hex_offsets", &["n", "d"], hex_offsets)?;
  register_pure(lua, bosl, "hex_offset_ring", &["d", "lev"], hex_offset_ring)
}

/// What `screw_info()` takes, then what `screw_head()` takes besides it.
const SCREW_HEAD_PARAMS: &[&str] = &[
  "name",
  "head",
  "drive",
  "thread",
  "drive_size",
  "shaft_oversize",
  "head_oversize",
  "details",
  "counterbore",
  "flat_height",
  "teardrop",
  "slop",
];

#[cfg(test)]
mod tests {
  use crate::bosl::register_bosl;
  use mlua::Lua;

  fn eval<T: mlua::FromLua>(code: &str) -> T {
    let lua = Lua::new();
    register_bosl(&lua).unwrap();
    lua
      .load(format!("return {code}"))
      .eval()
      .unwrap_or_else(|e| panic!("evaluating {code}: {e}"))
  }

  fn error(code: &str) -> String {
    match crate::lua_engine::execute_lua(&format!("render({code})")) {
      Ok(_) => panic!("{code} was accepted"),
      Err(e) => e.to_string(),
    }
  }

  /// The volume and the bounding box of a shape.
  fn measure(code: &str) -> (f64, [f32; 3], [f32; 3]) {
    let geoms =
      crate::lua_engine::execute_lua(&format!("render({code})")).unwrap();
    let node = geoms[0].scad.clone().unwrap();
    let m = crate::export::materialize_scad_manifold(&node);
    let (lo, hi) = m.bounding_box();
    (m.volume(), lo, hi)
  }

  #[track_caller]
  fn near(a: f32, b: f32) {
    assert!((a - b).abs() < 1e-3, "{a} is not {b}");
  }

  #[test]
  fn a_screw_has_the_head_it_is_given_and_no_other() {
    let (_, lo, hi) = measure("bosl.screw{'M6,20'}");
    near(hi[2] - lo[2], 20.0);
    let (_, lo, hi) = measure("bosl.screw{'M6,20', head = 'socket'}");
    near(hi[2] - lo[2], 26.0);
    near(hi[0] - lo[0], 10.0);
  }

  #[test]
  fn a_nut_is_as_thick_as_iso_says() {
    let (_, lo, hi) = measure("bosl.nut{'M6'}");
    near(hi[2] - lo[2], 5.2);
  }

  #[test]
  fn what_screw_info_returns_can_be_changed_and_built() {
    let (_, lo, hi) = measure(
      "(function()
        local info = bosl.screw_info('M6,12', {head = 'socket'})
        info.head_height = 9
        return bosl.screw{info}
      end)()",
    );
    near(hi[2] - lo[2], 21.0);
  }

  #[test]
  fn a_thread_is_specified_by_name_or_by_struct() {
    for spec in [
      "'M6'",
      "bosl.screw_info('M6')",
      "{bosl.screw_info('M6')}",
      "bosl.screw_info('M6'), {internal = false}",
    ] {
      let major: Vec<f64> =
        eval(&format!("bosl.thread_specification({spec}).d_major"));
      assert_eq!(major, [5.974, 5.79715], "{spec}");
    }
  }

  #[test]
  fn sizes_come_from_bosl2_s_tables() {
    assert_eq!(eval::<f64>("bosl.nema_motor_width(17)"), 42.3);
    assert_eq!(
      eval::<f64>("bosl.nema_motor_screw_spacing{size = 17}"),
      31.0
    );
    assert_eq!(eval::<Vec<f64>>("bosl.lmXuu_info(8)"), [15.0, 24.0]);
    assert_eq!(eval::<f64>("bosl.torx_diam(30)"), 5.6);
    assert_eq!(eval::<f64>("bosl.nut_info('M6').thickness"), 5.2);
    assert_eq!(eval::<f64>("bosl.ball_bearing_info('608')[2]"), 22.0);
  }

  #[test]
  fn bosl2_s_own_message_is_the_error() {
    let e = error("bosl.screw{'M6,20', head = 'sockt'}");
    assert!(
      e.contains("bosl.screw(): Screw head \"sockt\" unknown"),
      "{e}"
    );
    assert!(!e.contains("Assertion"), "{e}");
    let e = error("bosl.nema_motor_width(99)");
    assert!(e.contains("Unsupported NEMA size"), "{e}");
  }

  #[test]
  fn a_parameter_the_module_lacks_is_refused() {
    let e = error("bosl.screw{'M6,20', hed = 'socket'}");
    assert!(e.contains("Did you mean 'head'?"), "{e}");
    let e = error("bosl.mask2d_roundover{3, orient = {1, 0, 0}}");
    assert!(e.contains("takes no 'orient'"), "{e}");
  }

  #[test]
  fn a_part_can_be_cut_out_of_a_block() {
    for part in [
      "screw{'M6,30'}",
      "screw{'M6,30', head = 'socket', drive = 'hex'}",
      "screw_hole{'M6,20', thread = true}",
      "screw_hole{'M6,20', head = 'flat', counterbore = 3}",
      "nut_trap_inline{10, 'M6'}",
      "threaded_rod{d = 10, l = 25, pitch = 2, internal = true}",
      "dovetail{'female', width = 15, height = 8, slide = 30}",
    ] {
      let (part_volume, ..) = measure(&format!("bosl.{part}"));
      let (left, ..) = measure(&format!(
        "cube{{{{100, 100, 100}}, center = true}} - bosl.{part}"
      ));
      let cut = 1e6 - left;
      assert!(part_volume > 1.0, "{part} is empty");
      assert!(
        (cut - part_volume).abs() < 0.002 * part_volume,
        "{part} of {part_volume} cuts {cut}"
      );
    }
  }

  #[test]
  fn half_of_cuts_along_a_slanted_plane() {
    // The plane x + y = 0 through a cube's middle leaves half of it, and
    // all of the corner it points at.
    let (v, lo, hi) =
      measure("bosl.half_of{{1, 1, 0}, p = cube{{10, 10, 10}, center = true}}");
    assert!((v - 500.0).abs() < 1e-2, "{v}");
    near(lo[0], -5.0);
    near(hi[0], 5.0);
    let (v, ..) = measure(
      "bosl.half_of{{1, 1, 0}, {4, 4, 0},
        p = cube{{10, 10, 10}, center = true}}",
    );
    assert!((v - 20.0).abs() < 1e-2, "{v}");
  }

  #[test]
  fn each_half_keeps_the_side_its_name_says() {
    for (half, axis, side) in [
      ("left", 0, -1.0),
      ("right", 0, 1.0),
      ("front", 1, -1.0),
      ("back", 1, 1.0),
      ("bottom", 2, -1.0),
      ("top", 2, 1.0),
    ] {
      let (_, lo, hi) = measure(&format!(
        "bosl.{half}_half{{p = cube{{{{10, 10, 10}}, center = true}}}}"
      ));
      near((lo[axis] + hi[axis]) / 2.0, side * 2.5);
    }
  }

  #[test]
  fn a_flat_shape_is_halved_flat() {
    let (v, ..) = measure(
      "bosl.left_half{p = square{{10, 10}, center = true}}:linear_extrude(2)",
    );
    assert!((v - 100.0).abs() < 1e-2, "{v}");
  }

  #[test]
  fn other_names_build_the_same_part() {
    for (other, own) in [
      ("nema17_stepper{h = 34}", "nema_stepper_motor{17, h = 34}"),
      (
        "nema17_mount_holes{depth = 5}",
        "nema_mount_mask{17, depth = 5}",
      ),
      ("sparse_strut{h = 40}", "sparse_wall{h = 40}"),
      (
        "wiring{{{0, 0, 0}, {50, 0, 0}, {50, 50, 0}}, n = 3}",
        "wire_bundle{{{0, 0, 0}, {50, 0, 0}, {50, 50, 0}}, wires = 3}",
      ),
    ] {
      let a = measure(&format!("bosl.{other}"));
      assert!(a.0 > 0.0, "{other} is empty");
      assert_eq!(a, measure(&format!("bosl.{own}")), "{other}");
    }
  }

  #[test]
  fn hex_offsets_pack_a_bundle_of_wires() {
    let seven: Vec<Vec<f64>> = eval("bosl.hex_offsets(7)");
    assert_eq!(seven.len(), 7);
    for p in &seven[1..] {
      assert!((p[0].hypot(p[1]) - 1.0).abs() < 1e-9, "{p:?}");
    }
  }

  #[test]
  fn a_tripod_mount_is_a_drilled_plate() {
    let (v, lo, hi) = measure("bosl.tripod_mount()");
    assert!(v < 40.0 * 40.0 * 6.0, "{v}");
    near(hi[0] - lo[0], 40.0);
  }

  #[test]
  fn the_attachment_only_helpers_explain_themselves() {
    let e = error("bosl.edge_profile()");
    assert!(e.contains("rounding_edge_mask"), "{e}");
  }
}
