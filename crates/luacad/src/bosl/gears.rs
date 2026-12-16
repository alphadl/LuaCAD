//! BOSL2's `gears.scad`: involute spur, helical, bevel, worm and rack gears.
//!
//! A gear is described by its tooth count and its size, and the size can be
//! given four interchangeable ways: the circular pitch (arc length between
//! teeth at the pitch circle), the module (millimetres of pitch diameter per
//! tooth), the diametral pitch (teeth per inch of diameter), or the older
//! `pitch` spelling of the circular pitch. Everything below works from the
//! circular pitch, converting on the way in.
//!
//! The tooth outlines themselves live in [`super::gear_profile`].

use std::f64::consts::PI;

use mlua::{Lua, Result as LuaResult, Value as LuaValue};

use crate::bosl::args::Anchor;
use crate::bosl::attach::{Attachable, Geom, reorient, reorient_at, transform};
use crate::bosl::gear_profile::{
  GearSpec, INCH, RackSpec, auto_profile_shift, cos, inverse_involute,
  involute_function, lookup, module_of, pitch_radius, polar, resample, rotate,
  sin, tan, theta, transverse_angle, wrap,
};
use crate::bosl::shapes2d::path_node;
use crate::bosl::value::Args;
use crate::bosl::vecmath::{Mat4, V2, V3, cross, dot};
use crate::bosl::vnf::{Caps, Vnf};
use crate::geometry::{CsgGeometry, CsgSketch};
use crate::scad_export::ScadNode;

/// Spellings LuaCAD accepts on top of BOSL2's, and what to export them as.
const THICKNESS_ALIASES: &[(&str, &str)] =
  &[("h", "thickness"), ("height", "thickness")];

/// The call as it is written to a `.scad` file, carrying the shape built here.
fn bosl_call(a: &Args, native: ScadNode) -> ScadNode {
  let aliases: &[(&str, &str)] = match a.func() {
    "worm" => &[("length", "l")],
    _ => THICKNESS_ALIASES,
  };
  crate::bosl::bosl_node_with_children(
    "gears.scad",
    a.func(),
    a.scad_args_renamed(aliases),
    vec![],
    Some(native),
  )
}

fn as_geometry(lua: &Lua, node: ScadNode) -> LuaResult<LuaValue> {
  Ok(LuaValue::UserData(lua.create_userdata(CsgGeometry {
    name: None,
    mesh: None,
    color: None,
    material: None,
    scad: Some(node),
  })?))
}

fn as_sketch(lua: &Lua, node: ScadNode) -> LuaResult<LuaValue> {
  Ok(LuaValue::UserData(lua.create_userdata(CsgSketch {
    #[cfg(feature = "csgrs")]
    sketch: crate::geometry::empty_sketch(),
    #[cfg(not(feature = "csgrs"))]
    sketch: (),
    color: None,
    material: None,
    scad: Some(node),
  })?))
}

// ---------------------------------------------------------------------------
// Reading the parameters
// ---------------------------------------------------------------------------

/// The circular pitch, whichever way the size was given.
fn circ_pitch_of(a: &Args) -> LuaResult<f64> {
  if let Some(p) = a.num("pitch") {
    return ok_positive(a, p, "pitch");
  }
  if let Some(p) = a.num("circ_pitch") {
    return ok_positive(a, p, "circ_pitch");
  }
  if let Some(dp) = a.num("diam_pitch") {
    let dp = ok_positive(a, dp, "diam_pitch")?;
    return Ok(PI / dp * INCH);
  }
  if let Some(m) = a.num("mod") {
    return Ok(ok_positive(a, m, "mod")? * PI);
  }
  a.err("give one of circ_pitch, mod, pitch or diam_pitch")
}

fn ok_positive(a: &Args, v: f64, name: &str) -> LuaResult<f64> {
  if v > 0.0 {
    Ok(v)
  } else {
    a.err(format!("{name} must be positive"))
  }
}

/// A tooth count, which has to be a whole number of at least `min`.
fn teeth_of(a: &Args, name: &str, min: usize) -> LuaResult<f64> {
  let teeth = a.need_num(name)?;
  if teeth.fract() != 0.0 {
    return a.err(format!("{name} must be a whole number"));
  }
  if teeth < min as f64 {
    return a.err(format!("{name} must be at least {min}"));
  }
  Ok(teeth)
}

fn pressure_angle_of(a: &Args) -> LuaResult<f64> {
  let angle = a.num_or("pressure_angle", 20.0);
  if (0.0..90.0).contains(&angle) {
    Ok(angle)
  } else {
    a.err("pressure_angle must be from 0 up to, but not including, 90")
  }
}

fn helical_of(a: &Args) -> LuaResult<f64> {
  let angle = a.num_or("helical", 0.0);
  if angle.abs() < 90.0 {
    Ok(angle)
  } else {
    a.err("helical must be between -90 and 90")
  }
}

/// The profile shift given under `name`, or the one that avoids undercutting.
fn shift_of(
  a: &Args,
  name: &str,
  teeth: f64,
  pressure_angle: f64,
  helical: f64,
) -> f64 {
  a.num(name).unwrap_or_else(|| {
    auto_profile_shift(teeth, pressure_angle, helical, None, false)
  })
}

fn read_gear(a: &Args) -> LuaResult<GearSpec> {
  let circ_pitch = circ_pitch_of(a)?;
  let teeth = a.need_num("teeth")?;
  if teeth <= 3.0 {
    return a.err("a gear needs more than three teeth");
  }
  let teeth = teeth_of(a, "teeth", 4)?;
  let pressure_angle = pressure_angle_of(a)?;
  let helical = helical_of(a)?;
  Ok(GearSpec {
    circ_pitch,
    teeth,
    pressure_angle,
    clearance: a.num("clearance"),
    backlash: a.num_or("backlash", 0.0),
    helical,
    profile_shift: shift_of(a, "profile_shift", teeth, pressure_angle, helical),
    shorten: a.num_or("shorten", 0.0),
    internal: a.bool_or("internal", false),
  })
}

fn thickness_of(a: &Args) -> LuaResult<f64> {
  let thickness = a
    .num("thickness")
    .or_else(|| a.num("h"))
    .or_else(|| a.num("height"))
    .unwrap_or(10.0);
  ok_positive(a, thickness, "thickness")
}

/// How far the base sits below the pitch line, which `bottom`, `backing` and
/// the named overall size each give in their own way.
fn bottom_of(
  a: &Args,
  overall: &str,
  addendum: f64,
  dedendum: f64,
) -> LuaResult<f64> {
  if let Some(bottom) = a.num("bottom") {
    return if bottom > dedendum {
      Ok(bottom)
    } else {
      a.err("bottom is too small for the teeth")
    };
  }
  if let Some(size) = a.num(overall) {
    return if size > addendum + dedendum {
      Ok(size - addendum)
    } else {
      a.err(format!(
        "{overall} is too small for the teeth, which are {} tall",
        addendum + dedendum
      ))
    };
  }
  if let Some(backing) = a.num("backing") {
    return Ok(ok_positive(a, backing, "backing")? + dedendum);
  }
  Ok(2.0 * dedendum + addendum)
}

// ---------------------------------------------------------------------------
// The size functions
// ---------------------------------------------------------------------------

fn circular_pitch(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  Ok(LuaValue::Number(circ_pitch_of(a)?))
}

fn diametral_pitch(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  // The exact inverse of the conversion the other way, so the four ways of
  // naming a size round-trip.
  Ok(LuaValue::Number(PI * INCH / circ_pitch_of(a)?))
}

fn module_value(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  Ok(LuaValue::Number(module_of(circ_pitch_of(a)?)))
}

fn pitch_radius_fn(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  Ok(LuaValue::Number(pitch_radius(
    circ_pitch_of(a)?,
    a.need_num("teeth")?,
    helical_of(a)?,
  )))
}

fn outer_radius(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  Ok(LuaValue::Number(read_gear(a)?.outer_radius()))
}

fn root_radius(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  Ok(LuaValue::Number(read_gear(a)?.root_radius()))
}

fn auto_profile_shift_fn(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let shift = match a.num("profile_shift") {
    Some(given) => given,
    None => auto_profile_shift(
      a.need_num("teeth")?,
      pressure_angle_of(a)?,
      helical_of(a)?,
      a.num("min_teeth"),
      a.bool_or("get_min", false),
    ),
  };
  Ok(LuaValue::Number(shift))
}

/// The total profile shift that puts two gears a given distance apart.
fn get_profile_shift(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let desired = a.need_num("desired")?;
  let teeth = a.need_num("teeth1")? + a.need_num("teeth2")?;
  let m = module_of(circ_pitch_of(a)?);
  let helical = helical_of(a)?;
  let pa = pressure_angle_of(a)?;
  let transverse = transverse_angle(pa, helical);
  let working = teeth * m * cos(transverse) / (2.0 * desired * cos(helical));
  if !(0.0..=1.0).contains(&working) {
    return a.err("no profile shift brings the gears to that distance");
  }
  let working = working.acos().to_degrees();
  Ok(LuaValue::Number(
    teeth * (involute_function(working) - involute_function(transverse))
      / 2.0
      / tan(pa),
  ))
}

fn bevel_pitch_angle(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let teeth = a.need_num("teeth")?;
  let mate = a.need_num("mate_teeth")?;
  let drive = a.num_or("drive_angle", 90.0);
  Ok(LuaValue::Number(
    (sin(drive) / ((mate / teeth) + cos(drive)))
      .atan()
      .to_degrees(),
  ))
}

// ---------------------------------------------------------------------------
// Where meshing gears sit
// ---------------------------------------------------------------------------

/// Two gears about to mesh on parallel shafts.
struct Pair {
  /// Negative for the gear that sits inside the other one.
  teeth: [f64; 2],
  shifts: [f64; 2],
  helical: f64,
  pressure_angle: f64,
}

impl Pair {
  fn read(a: &Args) -> LuaResult<Pair> {
    let (t1, t2) = (a.need_num("teeth1")?, a.num_or("teeth2", 0.0));
    let helical = helical_of(a)?;
    let pa = pressure_angle_of(a)?;
    let shift1 = shift_of(a, "profile_shift1", t1, pa, helical);
    let shift2 = shift_of(a, "profile_shift2", t2, pa, helical);
    let internal1 = a.bool_or("internal1", false);
    let internal2 = a.bool_or("internal2", false);
    if internal1 && internal2 {
      return a.err("two internal gears cannot mesh");
    }
    if t1 < 0.0 || t2 < 0.0 || t1 + t2 <= 0.0 {
      return a.err("the tooth counts must be positive, or 0 for a rack");
    }
    if (internal1 || internal2) && (t1 == 0.0 || t2 == 0.0) {
      return a.err("an internal gear cannot mesh with a rack");
    }
    let (s1, s2) = (
      if internal2 { -1.0 } else { 1.0 },
      if internal1 { -1.0 } else { 1.0 },
    );
    let pair = Pair {
      teeth: [t1 * s1, t2 * s2],
      shifts: [shift1 * s1, shift2 * s2],
      helical,
      pressure_angle: pa,
    };
    if pair.teeth_sum() <= 0.0 {
      return a.err("the internal gear needs more teeth than its partner");
    }
    Ok(pair)
  }

  fn teeth_sum(&self) -> f64 {
    self.teeth[0] + self.teeth[1]
  }

  fn shift_sum(&self) -> f64 {
    self.shifts[0] + self.shifts[1]
  }

  /// The distance between the shafts in modules, or `None` when the shifts
  /// leave no place where the teeth would mesh.
  fn distance(&self) -> Option<f64> {
    let teeth = self.teeth_sum();
    let standard = teeth / 2.0 / cos(self.helical);
    if self.teeth.contains(&0.0) {
      // Against a rack the contact stays at the pitch circle.
      return Some(standard + self.shift_sum());
    }
    let transverse = transverse_angle(self.pressure_angle, self.helical);
    let working = inverse_involute(
      2.0 * self.shift_sum() / teeth * cos(self.helical) * tan(transverse)
        + involute_function(transverse),
      1.0,
      75.0,
    )?;
    Some(standard * cos(transverse) / cos(working))
  }
}

const NO_MESH: &str = "the profile shifts leave no distance at which the gears \
                       mesh";

/// The distance between the shafts of two meshing gears, or from a gear to a
/// rack's pitch line.
fn gear_dist(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let m = module_of(circ_pitch_of(a)?);
  let pair = Pair::read(a)?;
  let Some(distance) = pair.distance() else {
    return a.err(NO_MESH);
  };
  let inward = pair.teeth.iter().any(|t| *t < 0.0);
  let backlash = a.num_or("backlash", 0.0) * cos(pair.helical)
    / tan(pair.pressure_angle)
    * if inward { -1.0 } else { 1.0 };
  Ok(LuaValue::Number(m * distance + backlash))
}

/// Two helical gears about to mesh on crossed shafts.
struct SkewPair {
  teeth: [f64; 2],
  helical: [f64; 2],
  shifts: [f64; 2],
  pressure_angle: f64,
}

impl SkewPair {
  fn read(a: &Args) -> LuaResult<SkewPair> {
    let teeth = [a.need_num("teeth1")?, a.num_or("teeth2", 0.0)];
    let helical = [a.num_or("helical1", 0.0), a.num_or("helical2", 0.0)];
    let pa = pressure_angle_of(a)?;
    if teeth.iter().any(|t| *t < 0.0) || teeth == [0.0, 0.0] {
      return a.err("the tooth counts must be positive, or 0 for a rack");
    }
    Ok(SkewPair {
      teeth,
      helical,
      shifts: [
        shift_of(a, "profile_shift1", teeth[0], pa, helical[0]),
        shift_of(a, "profile_shift2", teeth[1], pa, helical[1]),
      ],
      pressure_angle: pa,
    })
  }

  fn meshes_with_rack(&self) -> bool {
    self.teeth.contains(&0.0)
  }

  /// The distance in modules at which unshifted gears mesh.
  fn standard(&self) -> f64 {
    self.teeth[0] / 2.0 / cos(self.helical[0])
      + self.teeth[1] / 2.0 / cos(self.helical[1])
  }

  /// The distance between the shafts in modules.
  fn distance(&self) -> Option<f64> {
    let shift = self.shifts[0] + self.shifts[1];
    if self.meshes_with_rack() {
      return Some(self.standard() + shift);
    }
    // The tooth count of the spur gear with the same teeth, seen square on.
    let virtual_teeth = self.teeth[0] / cos(self.helical[0]).powi(3)
      + self.teeth[1] / cos(self.helical[1]).powi(3);
    let pa = self.pressure_angle;
    let working = inverse_involute(
      2.0 * shift / virtual_teeth * tan(pa) + involute_function(pa),
      5.0,
      75.0,
    )?;
    Some(self.standard() + 0.5 * virtual_teeth * (cos(pa) / cos(working) - 1.0))
  }
}

fn gear_dist_skew(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let m = module_of(circ_pitch_of(a)?);
  let pair = SkewPair::read(a)?;
  let Some(distance) = pair.distance() else {
    return a.err(NO_MESH);
  };
  let backlash = if pair.meshes_with_rack() {
    0.0
  } else {
    a.num_or("backlash", 0.0) * cos((pair.helical[0] - pair.helical[1]) / 2.0)
      / tan(pair.pressure_angle)
  };
  Ok(LuaValue::Number(m * distance + backlash))
}

/// The angle between the shafts of two crossed helical gears.
fn gear_skew_angle(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let pair = SkewPair::read(a)?;
  let [h1, h2] = pair.helical;
  if pair.shifts == [0.0, 0.0] || pair.meshes_with_rack() {
    return Ok(LuaValue::Number(h1 + h2));
  }
  // Shifted gears roll on circles larger than their pitch circles, where the
  // helix is steeper.
  let Some(distance) = pair.distance() else {
    return a.err(NO_MESH);
  };
  let grow = distance / pair.standard();
  let working = |h: f64| (grow * tan(h)).atan().to_degrees();
  Ok(LuaValue::Number(working(h1) + working(h2)))
}

/// How much shorter the teeth of a shifted pair have to be, in modules, to
/// keep their clearance.
fn gear_shorten(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let pair = Pair::read(a)?;
  if pair.teeth.contains(&0.0) {
    return Ok(LuaValue::Number(0.0));
  }
  let Some(distance) = pair.distance() else {
    return a.err(NO_MESH);
  };
  let moved = distance - pair.teeth_sum() / 2.0 / cos(pair.helical);
  Ok(LuaValue::Number(pair.shift_sum() - moved))
}

fn gear_shorten_skew(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let pair = SkewPair::read(a)?;
  if pair.meshes_with_rack() {
    return Ok(LuaValue::Number(0.0));
  }
  let Some(distance) = pair.distance() else {
    return a.err(NO_MESH);
  };
  Ok(LuaValue::Number(
    pair.shifts[0] + pair.shifts[1] - (distance - pair.standard()),
  ))
}

/// The distance between a worm's axis and its gear's.
fn worm_dist(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let d = a.need_num("d")?;
  let m = module_of(circ_pitch_of(a)?);
  let lead = lead_angle(a, m * PI, a.num_or("starts", 1.0), d)?;
  let gear_diam = m * a.need_num("teeth")? / cos(lead);
  Ok(LuaValue::Number(
    (d + gear_diam) / 2.0
      + a.num_or("profile_shift", 0.0) * m
      + a.num_or("backlash", 0.0) * cos(lead) / tan(pressure_angle_of(a)?),
  ))
}

/// The angle a worm's thread climbs at.
fn lead_angle(
  a: &Args,
  circ_pitch: f64,
  starts: f64,
  d: f64,
) -> LuaResult<f64> {
  let sine = starts * circ_pitch / PI / d;
  if sine > 0.0 && sine < 1.0 {
    Ok(sine.asin().to_degrees())
  } else {
    a.err("the worm is too thin for teeth of this size")
  }
}

// ---------------------------------------------------------------------------
// Building blocks
// ---------------------------------------------------------------------------

/// The mesh with its faces pointing out of the solid.
fn facing_out(vnf: Vnf) -> Vnf {
  let mut volume = 0.0;
  for face in &vnf.faces {
    for i in 1..face.len() - 1 {
      let [a, b, c] =
        [face[0], face[i], face[i + 1]].map(|index| vnf.points[index]);
      volume += dot(a, cross(b, c));
    }
  }
  if volume < 0.0 { vnf.reversed() } else { vnf }
}

/// Join two halves that mirror each other about the XY plane, given the upper
/// one. They overlap slightly so that no seam is left between them.
fn mirrored_about_z(
  thickness: f64,
  half: impl Fn(f64) -> ScadNode,
) -> ScadNode {
  const OVERLAP: f64 = 0.01;
  let upper = transform(
    half(thickness / 2.0 + OVERLAP),
    Mat4::translate([0.0, 0.0, -OVERLAP]),
  );
  let lower = transform(upper.clone(), Mat4::scale([1.0, 1.0, -1.0]));
  ScadNode::Union(vec![upper, lower])
}

/// Extrude a gear's outline, twisting it through `twist` degrees overall.
fn extrude_gear(
  outline: ScadNode,
  thickness: f64,
  twist: f64,
  slices: u32,
  herringbone: bool,
) -> ScadNode {
  let extrude = |height: f64, twist: f64, slices: u32, center: bool| {
    ScadNode::LinearExtrude {
      height: height as f32,
      center,
      twist: twist as f32,
      slices,
      scale: [1.0, 1.0],
      child: Box::new(outline.clone()),
    }
  };
  if herringbone {
    return mirrored_about_z(thickness, |h| {
      extrude(h, twist / 2.0, slices.div_ceil(2), false)
    });
  }
  // The twist runs from the bottom up, so turn the gear back by half of it
  // to leave the teeth where they belong at mid-height.
  transform(
    extrude(thickness, twist, slices, true),
    Mat4::zrot(twist / 2.0),
  )
}

/// How far a helix turns over a gear's thickness, and how many slices that
/// takes.
fn twist_of(a: &Args, spec: &GearSpec, thickness: f64) -> (f64, u32) {
  let pr = spec.pitch_radius();
  let twist = (thickness * tan(spec.helical) / pr).to_degrees();
  if twist == 0.0 {
    return (0.0, 1);
  }
  let slices = a.int("slices").map_or_else(
    || (twist.abs() / 360.0 * a.segments(pr) as f64 + 1.0).ceil() as u32,
    |n| n.max(1) as u32,
  );
  (twist, slices)
}

/// A cylinder centred on the origin, as an anchoring shape.
fn cylinder_geom(r: f64, l: f64) -> Attachable {
  Attachable::new(Geom::Conoid {
    r1: [r, r],
    r2: [r, r],
    l,
    shift: [0.0, 0.0],
    axis: [0.0, 0.0, 1.0],
  })
}

/// Drill a shaft hole through a solid.
fn bore(a: &Args, node: ScadNode, height: f64) -> LuaResult<ScadNode> {
  let d = a.num_or("shaft_diam", 0.0);
  if d < 0.0 {
    return a.err("shaft_diam must not be negative");
  }
  if d == 0.0 {
    return Ok(node);
  }
  Ok(ScadNode::Difference(vec![
    node,
    ScadNode::Cylinder {
      r1: (d / 2.0) as f32,
      r2: (d / 2.0) as f32,
      h: height as f32,
      segments: a.segments(d / 2.0).max(12),
      center: true,
    },
  ]))
}

// ---------------------------------------------------------------------------
// Spur and ring gears
// ---------------------------------------------------------------------------

/// The flat outline of a spur gear, shaft hole included.
fn spur_outline(a: &Args, spec: &GearSpec) -> LuaResult<ScadNode> {
  let hide = a.int("hide").unwrap_or(0);
  if hide < 0 || hide as f64 >= spec.teeth {
    return a.err("hide must leave at least one tooth");
  }
  let outline =
    path_node(&spec.outline(hide as usize, a.num_or("gear_spin", 0.0)));
  let shaft = a.num_or("shaft_diam", 0.0);
  // A partial gear comes to a point at the centre, with nothing to drill.
  if shaft <= 0.0 || hide > 0 {
    return Ok(outline);
  }
  Ok(ScadNode::Difference(vec![
    outline,
    ScadNode::Circle {
      r: (shaft / 2.0) as f32,
      segments: a.segments(shaft / 2.0).max(16),
    },
  ]))
}

/// The root radius BOSL2 anchors and sizes rims by, which leaves out that a
/// helix makes the gear larger.
fn straight_root_radius(spec: &GearSpec) -> f64 {
  GearSpec {
    helical: 0.0,
    ..spec.clone()
  }
  .root_radius()
}

/// The radius a spur gear is anchored on.
fn spur_anchor_radius(a: &Args, spec: &GearSpec) -> LuaResult<f64> {
  match a.string("atype").as_deref().unwrap_or("pitch") {
    "pitch" => Ok(spec.pitch_radius()),
    "tip" => Ok(spec.outer_radius()),
    "root" => Ok(straight_root_radius(spec)),
    _ => a.err("atype must be 'root', 'tip' or 'pitch'"),
  }
}

fn spur_gear2d(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let spec = read_gear(a)?;
  let r = spur_anchor_radius(a, &spec)?;
  let attachable = Attachable::new(Geom::Ellipse { r: [r, r] });
  let node = reorient(spur_outline(a, &spec)?, a, &attachable)?;
  as_sketch(lua, bosl_call(a, node))
}

fn spur_gear(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let spec = read_gear(a)?;
  let thickness = thickness_of(a)?;
  let (twist, slices) = twist_of(a, &spec, thickness);
  let node = extrude_gear(
    spur_outline(a, &spec)?,
    thickness,
    twist,
    slices,
    a.bool_or("herringbone", false),
  );
  let attachable = cylinder_geom(spur_anchor_radius(a, &spec)?, thickness);
  as_geometry(lua, bosl_call(a, reorient(node, a, &attachable)?))
}

/// A ring gear's teeth and the radius of the rim around them.
fn read_ring(a: &Args) -> LuaResult<(GearSpec, f64)> {
  let spec = GearSpec {
    internal: true,
    // A ring is shifted to suit the gear inside it, so never on its own.
    profile_shift: a.num_or("profile_shift", 0.0),
    ..read_gear(a)?
  };
  let tip = spec.cut_radius();
  let root = straight_root_radius(&spec);
  let rim = a
    .num("or")
    .or_else(|| a.num("od").map(|d| d / 2.0))
    .or_else(|| a.num("width").map(|w| root + w))
    .or_else(|| a.num("backing").map(|b| tip + b))
    .unwrap_or(2.0 * tip - root);
  if rim <= tip {
    return a.err("the rim is too small to hold the teeth");
  }
  Ok((spec, rim))
}

/// A solid ring gear. Only the teeth follow the helix: twisting the rim as
/// well would put waves into the facets of its outside.
fn ring_solid(
  a: &Args,
  spec: &GearSpec,
  rim: f64,
  thickness: f64,
  herringbone: bool,
) -> ScadNode {
  // The cut runs past both faces so that it leaves no film.
  let cut = thickness * 1.02;
  // The helix angle is that of the gear inside, whose teeth lean the other
  // way.
  let (twist, slices) = twist_of(a, spec, cut);
  let node = ScadNode::Difference(vec![
    ScadNode::Cylinder {
      r1: rim as f32,
      r2: rim as f32,
      h: thickness as f32,
      segments: a.segments(rim),
      center: true,
    },
    extrude_gear(
      path_node(&spec.outline(0, 0.0)),
      cut,
      -twist,
      slices,
      herringbone,
    ),
  ]);
  transform(node, Mat4::zrot(a.num_or("gear_spin", 0.0)))
}

/// A ring gear: teeth cut into the inside of a rim.
fn ring_gear(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let (spec, rim) = read_ring(a)?;
  let thickness = thickness_of(a)?;
  let herringbone = a.bool_or("herringbone", false);
  let node = ring_solid(a, &spec, rim, thickness, herringbone);
  let r = match a.string("atype").as_deref() {
    Some("outside") => rim,
    _ => spec.pitch_radius(),
  };
  let node = reorient(node, a, &cylinder_geom(r, thickness))?;
  as_geometry(lua, bosl_call(a, node))
}

fn ring_gear2d(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let (spec, rim) = read_ring(a)?;
  let node = ScadNode::Rotate {
    x: 0.0,
    y: 0.0,
    z: a.num_or("gear_spin", 0.0) as f32,
    child: Box::new(ScadNode::Difference(vec![
      ScadNode::Circle {
        r: rim as f32,
        segments: a.segments(rim),
      },
      path_node(&spec.outline(0, 0.0)),
    ])),
  };
  let r = match a.string("atype").as_deref() {
    None | Some("pitch") => spec.pitch_radius(),
    _ => rim,
  };
  let attachable = Attachable::new(Geom::Ellipse { r: [r, r] });
  as_sketch(lua, bosl_call(a, reorient(node, a, &attachable)?))
}

// ---------------------------------------------------------------------------
// Racks
// ---------------------------------------------------------------------------

/// A rack's teeth and how far its base sits below the pitch line.
fn read_rack(a: &Args) -> LuaResult<(RackSpec, f64)> {
  let spec = RackSpec {
    circ_pitch: circ_pitch_of(a)?,
    teeth: teeth_of(a, "teeth", 1)? as usize,
    pressure_angle: pressure_angle_of(a)?,
    clearance: a.num("clearance"),
    backlash: a.num_or("backlash", 0.0),
    helical: helical_of(a)?,
    profile_shift: a.num_or("profile_shift", 0.0),
    rounding: a.bool_or("rounding", true),
  };
  let bottom = bottom_of(a, "width", spec.addendum(), spec.dedendum())?;
  Ok((spec, bottom))
}

fn rack_outline(a: &Args, spec: &RackSpec, bottom: f64) -> ScadNode {
  let travel = a.num_or("gear_travel", 0.0);
  let path: Vec<V2> = spec
    .outline(bottom)
    .iter()
    .map(|p| [p[0] + travel, p[1]])
    .collect();
  path_node(&path)
}

fn rack2d(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let (spec, bottom) = read_rack(a)?;
  let half = spec.length() / 2.0;
  let (tip, root) = (spec.addendum(), -spec.dedendum());
  // The shape is anchored as if it reached as far above the pitch line as
  // below it, with the tips standing in for the back.
  let mut attachable = Attachable::new(Geom::Trapezoid {
    size: [2.0 * half, 2.0 * bottom],
    size2: 2.0 * half,
    shift: 0.0,
  })
  .with_named("root", [0.0, root, 0.0])
  .with_named("root-left", [-half, root, 0.0])
  .with_named("root-right", [half, root, 0.0]);
  for x in [-1.0, 0.0, 1.0] {
    attachable = attachable.with_override([x, 1.0, 0.0], [x * half, tip, 0.0]);
  }
  let node = reorient(rack_outline(a, &spec, bottom), a, &attachable)?;
  as_sketch(lua, bosl_call(a, node))
}

fn rack(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let (spec, bottom) = read_rack(a)?;
  let thickness = thickness_of(a)?;
  let outline = rack_outline(a, &spec, bottom);
  // Leaning the teeth shears the bar instead of twisting it.
  let extrude = |height: f64, center: bool, lean: f64| {
    let mut skew = Mat4::identity();
    skew.0[2] = tan(lean);
    transform(
      ScadNode::LinearExtrude {
        height: height as f32,
        center,
        twist: 0.0,
        slices: 1,
        scale: [1.0, 1.0],
        child: Box::new(outline.clone()),
      },
      skew,
    )
  };
  let node = if a.bool_or("herringbone", false) {
    mirrored_about_z(thickness, |h| extrude(h, false, -spec.helical))
  } else {
    extrude(thickness, true, spec.helical)
  };
  // A rack lies with its teeth up and its length along X.
  let node = transform(node, Mat4::xrot(90.0));

  let half = spec.length() / 2.0;
  let depth = thickness / 2.0;
  let (tip, root) = (spec.addendum(), -spec.dedendum());
  let lean = sin(spec.helical) * depth;
  let mut attachable = Attachable::new(Geom::Prismoid {
    size: [2.0 * half, thickness, 2.0 * bottom],
    size2: [2.0 * half, thickness],
    shift: [0.0, 0.0],
    axis: [0.0, 0.0, 1.0],
  })
  .with_named("root", [0.0, 0.0, root])
  .with_named("root-left", [-half, 0.0, root])
  .with_named("root-right", [half, 0.0, root])
  .with_named("root-front", [0.0, -depth, root])
  .with_named("root-back", [0.0, depth, root]);
  for x in [-1.0, 0.0, 1.0] {
    for y in [-1.0, 0.0, 1.0] {
      let at = |z: f64| [x * half - lean * y, y * depth, z];
      attachable = attachable.with_override([x, y, 1.0], at(tip));
      if x != 0.0 {
        attachable = attachable
          .with_override([x, y, 0.0], at(0.0))
          .with_override([x, y, -1.0], at(-bottom));
      }
    }
  }
  as_geometry(lua, bosl_call(a, reorient(node, a, &attachable)?))
}

// ---------------------------------------------------------------------------
// Bevel and crown gears
// ---------------------------------------------------------------------------

/// The angle facing side `c` of a triangle.
fn law_of_cosines(a: f64, b: f64, c: f64) -> f64 {
  ((a * a + b * b - c * c) / (2.0 * a * b))
    .clamp(-1.0, 1.0)
    .acos()
    .to_degrees()
}

/// A bevel gear: teeth on a cone, shrinking toward its apex. They run
/// straight, or along the circular arc a spiral cutter would leave.
fn bevel_gear(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let circ_pitch = circ_pitch_of(a)?;
  let m = module_of(circ_pitch);
  let teeth = teeth_of(a, "teeth", 3)?;
  let mate = match a.has("mate_teeth") {
    true => teeth_of(a, "mate_teeth", 3)?,
    false => teeth,
  };
  let shaft_angle = a
    .num("shaft_angle")
    .or_else(|| a.num("drive_angle"))
    .unwrap_or(90.0);
  if shaft_angle <= 0.0 || shaft_angle >= 180.0 {
    return a.err("shaft_angle must be between 0 and 180");
  }
  let spiral = a.num_or("spiral", 35.0);
  if !(0.0..90.0).contains(&spiral) {
    return a.err("spiral must be from 0 up to, but not including, 90");
  }
  let spec = GearSpec {
    circ_pitch,
    teeth,
    pressure_angle: pressure_angle_of(a)?,
    clearance: a.num("clearance"),
    backlash: a.num_or("backlash", 0.0),
    helical: 0.0,
    profile_shift: 0.0,
    shorten: 0.0,
    internal: false,
  };

  let pitch_angle = (sin(shaft_angle) / (mate / teeth + cos(shaft_angle)))
    .atan()
    .to_degrees()
    .rem_euclid(180.0);
  let pr = spec.pitch_radius();
  let pitchoff = (pr - spec.root_radius()) * sin(pitch_angle);
  // How far the teeth's outer and inner ends are from the cone's apex.
  let outer = if pitch_angle < 90.0 {
    pr / sin(pitch_angle)
  } else {
    pitch_radius(circ_pitch, mate, 0.0) / sin(shaft_angle - pitch_angle)
  };
  let face = a.num("face_width").unwrap_or((outer / 3.0).min(10.0 * m));
  if face <= 0.0 || face >= outer {
    return a.err(format!("face_width must be between 0 and {outer}"));
  }
  let inner = outer - face;

  let (cutter, slices) = match a.num("cutter_radius") {
    Some(r) if r < 0.0 => {
      return a.err("cutter_radius must not be negative");
    }
    // A cutter too large to curve leaves straight teeth.
    Some(0.0) => (face * 100.0, 1),
    r => (
      r.unwrap_or(face * 2.0 / cos(spiral)),
      a.int("slices").unwrap_or(5).max(1) as usize,
    ),
  };
  let centre = polar(cutter, 180.0 + spiral);
  let centre = [centre[0], centre[1] + (inner + outer) / 2.0];
  let reach = centre[0].hypot(centre[1]);
  let angle_at =
    |r: f64| theta(centre) - (180.0 - law_of_cosines(cutter, reach, r));
  let (from, to) = (angle_at(outer), angle_at(inner));

  // The tooth, standing on the pitch circle.
  let profile: Vec<V3> = spec
    .tooth()
    .iter()
    .rev()
    .map(|p| [p[0], p[1] - pr, 0.0])
    .collect();
  let rows: Vec<Vec<V3>> = (0..=slices)
    .map(|i| {
      let on_arc = polar(cutter, from + (to - from) * i as f64 / slices as f64);
      let p = [centre[0] + on_arc[0], centre[1] + on_arc[1]];
      let u = p[0].hypot(p[1]) / outer;
      let place = Mat4::translate([
        0.0,
        0.0,
        (1.0 - u) * pr / tan(pitch_angle) + pitchoff,
      ])
      .mul(&Mat4::zrot((theta(p) - 90.0) / sin(pitch_angle)))
      .mul(&Mat4::translate([0.0, u * pr, 0.0]))
      .mul(&Mat4::xrot(pitch_angle))
      .mul(&Mat4::scale([u, u, u]));
      let mut row: Vec<V3> = (0..teeth as usize)
        .flat_map(|t| {
          let m = Mat4::scale([-1.0, 1.0, 1.0])
            .mul(&Mat4::zrot(360.0 * t as f64 / teeth))
            .mul(&place);
          profile.iter().map(move |p| m.apply(*p)).collect::<Vec<_>>()
        })
        .collect();
      row.reverse();
      row
    })
    .collect();

  let bottom_z = rows[0][0][2];
  let top_z = rows[slices][0][2];
  let height = top_z - bottom_z;
  let backing = if let Some(backing) = a.num("backing") {
    if backing < 0.0 || (backing == 0.0 && height <= 0.0) {
      return a.err("backing must be positive");
    }
    backing - height.min(0.0)
  } else if let Some(thickness) = a.num("thickness") {
    if thickness < height.abs() || (thickness == height.abs() && height < 0.0) {
      return a.err(format!(
        "thickness is too small for the teeth, which take {}",
        height.abs()
      ));
    }
    thickness - height
  } else if let Some(bottom) = a.num("bottom") {
    if bottom - pitchoff <= -height.min(0.0) {
      return a.err(format!(
        "bottom is too small for the teeth, and must exceed {}",
        pitchoff - height.min(0.0)
      ));
    }
    bottom - pitchoff
  } else if height > face / 2.0 {
    0.0
  } else {
    face / 2.0 - height
  };

  let middle = (top_z + bottom_z - backing) / 2.0;
  let vnf = bevel_mesh(
    &rows,
    profile.len(),
    backing,
    if a.bool_or("cone_backing", true) {
      tan(pitch_angle - 90.0) * backing
    } else {
      0.0
    },
  );
  let mirror = if a.bool_or("right_handed", false) {
    1.0
  } else {
    -1.0
  };
  let place = Mat4::zrot(a.num_or("gear_spin", 0.0))
    .mul(&Mat4::translate([0.0, 0.0, -middle]));
  let vnf =
    facing_out(vnf.map_points(|p| place.apply([p[0] * mirror, p[1], p[2]])));

  let total = height + backing;
  let base = pitchoff + (backing - height) / 2.0;
  let apex = if pitch_angle < 90.0 { outer } else { inner };
  let attachable = Attachable::new(Geom::VnfExtent {
    points: vnf.points.clone(),
  })
  .with_named("pitchbase", [0.0, 0.0, base])
  .with_named("flattop", [0.0, 0.0, total / 2.0])
  .with_named("apex", [0.0, 0.0, base + apex * cos(pitch_angle)]);
  let anchor = a
    .anchor()?
    .unwrap_or(Anchor::Named("pitchbase".to_string()));
  let node = bore(a, vnf.to_node(), 2.0 * total)?;
  let node = reorient_at(node, a, &attachable, Some(anchor))?;
  as_geometry(lua, bosl_call(a, node))
}

/// Close the sheet of teeth a bevel gear is made of: a flat top, and below it
/// a backing whose rim moves outward by `flare`.
///
/// Each row holds the points of every tooth in turn, `per_tooth` at a time,
/// from the bottom of the gear to its top.
fn bevel_mesh(
  rows: &[Vec<V3>],
  per_tooth: usize,
  backing: f64,
  flare: f64,
) -> Vnf {
  let around = rows[0].len();
  let teeth = around / per_tooth;
  let mut vnf = Vnf::vertex_array(rows, Caps::NONE, true, false).reversed();

  // Both ends are filled the same way: the teeth first, then the disc that is
  // left inside them.
  let close = |start: usize, rim: &dyn Fn(usize) -> usize, hub: usize| {
    let mut faces: Vec<Vec<usize>> = Vec::new();
    for t in 0..teeth {
      let (first, last) = (t * per_tooth, (t + 1) * per_tooth - 1);
      for j in 0..per_tooth.div_ceil(2) {
        let (a, b) = (start + first + j, start + last - j);
        faces.push(vec![a, b, b - 1]);
        faces.push(vec![a, b - 1, a + 1]);
      }
      let next = rim((2 * t + 2) % (2 * teeth));
      faces.push(vec![hub, rim(2 * t + 1), rim(2 * t)]);
      faces.push(vec![hub, next, rim(2 * t + 1)]);
    }
    faces
  };
  // The first and last point of each tooth, numbered round the gear.
  let edge = |i: usize| (i / 2) * per_tooth + (i % 2) * (per_tooth - 1);

  let top = (rows.len() - 1) * around;
  let top_hub = vnf.points.len();
  vnf.points.push([0.0, 0.0, rows[rows.len() - 1][0][2]]);
  vnf.faces.extend(close(top, &|i| top + edge(i), top_hub));

  let bottom_hub = vnf.points.len();
  let bottom_z = rows[0][0][2];
  vnf.points.push([0.0, 0.0, bottom_z - backing]);
  let mut bottom = if backing == 0.0 {
    close(0, &edge, bottom_hub)
  } else {
    let rim = vnf.points.len();
    for i in 0..2 * teeth {
      let p = rows[0][edge(i)];
      let k = 1.0 + flare / p[0].hypot(p[1]);
      vnf.points.push([p[0] * k, p[1] * k, p[2] - backing]);
    }
    let mut faces = close(0, &|i| rim + i, bottom_hub);
    for i in 0..2 * teeth {
      let next = (i + 1) % (2 * teeth);
      faces.push(vec![rim + i, rim + next, edge(next)]);
      faces.push(vec![rim + i, edge(next), edge(i)]);
    }
    faces
  };
  for face in &mut bottom {
    face.reverse();
  }
  vnf.faces.extend(bottom);
  vnf
    .faces
    .retain(|f| f[0] != f[1] && f[1] != f[2] && f[2] != f[0]);
  vnf
}

/// A crown gear: teeth standing on the face of a disc rather than its rim.
fn crown_gear(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let circ_pitch = circ_pitch_of(a)?;
  let teeth = teeth_of(a, "teeth", 3)?;
  let pa = pressure_angle_of(a)?;
  let face = a.num_or("face_width", 10.0);
  ok_positive(a, face, "face_width")?;
  let slices = a.int("slices").unwrap_or(10).max(2) as usize;
  let spin = a.num_or("gear_spin", 0.0);
  let mut spec = RackSpec {
    circ_pitch,
    teeth: 1,
    pressure_angle: pa,
    clearance: a.num("clearance"),
    backlash: a.num_or("backlash", 0.0),
    helical: 0.0,
    profile_shift: a.num_or("profile_shift", 0.0),
    rounding: false,
  };
  let bottom = bottom_of(a, "thickness", spec.addendum(), spec.dedendum())?;

  let inner = pitch_radius(circ_pitch, teeth, 0.0);
  let outer = inner + face;
  let mut rows: Vec<Vec<V3>> = Vec::with_capacity(slices + 2);
  for i in 0..slices {
    let r = outer - face * i as f64 / (slices - 1) as f64;
    // The flanks grow steeper toward the middle, as the mating gear's do.
    spec.pressure_angle = (inner * cos(pa) / r).acos().to_degrees();
    let tooth = spec.tooth();
    let mut flanks = [tooth[1], tooth[2], tooth[3], tooth[4]];
    if flanks[3][0] > circ_pitch * r / inner / 2.0 {
      return a.err(
        "face_width is too wide for these teeth: make it smaller, or use a \
         larger module or more teeth",
      );
    }
    if flanks[1][0] > 0.0 {
      // The flanks cross before the tip, so the tooth ends in a ridge.
      let [p, q] = [flanks[0], flanks[1]];
      let ridge = [0.0, p[1] - (q[1] - p[1]) / (q[0] - p[0]) * p[0]];
      flanks[1] = ridge;
      flanks[2] = ridge;
    }
    rows.push(
      (0..teeth as usize)
        .flat_map(|t| {
          let ang = spin - t as f64 * 360.0 / teeth;
          flanks.map(|p| {
            let q = rotate([p[0], r], ang);
            [q[0], q[1], p[1]]
          })
        })
        .collect(),
    );
  }
  let flat = |row: &[V3], z: f64| -> Vec<V3> {
    row.iter().map(|p| [p[0], p[1], z]).collect()
  };
  let floor = rows[slices - 1][0][2];
  let last = flat(&rows[slices - 1], floor);
  rows.insert(0, flat(&rows[0], -bottom));
  rows.push(last);
  let vnf = facing_out(Vnf::vertex_array(&rows, Caps::BOTH, true, false));

  let attachable = cylinder_geom(outer, 2.0 * bottom);
  as_geometry(lua, bosl_call(a, reorient(vnf.to_node(), a, &attachable)?))
}

// ---------------------------------------------------------------------------
// Worms and worm gears
// ---------------------------------------------------------------------------

/// A worm: a screw whose thread is a rack's teeth wound round a cylinder.
fn worm(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let circ_pitch = circ_pitch_of(a)?;
  let d = ok_positive(a, a.num_or("d", 15.0), "d")?;
  let l = a.num("l").or_else(|| a.num("length")).unwrap_or(100.0);
  ok_positive(a, l, "l")?;
  let starts = a.int("starts").unwrap_or(1).max(1) as f64;
  let spec = RackSpec {
    circ_pitch,
    teeth: 1,
    pressure_angle: pressure_angle_of(a)?,
    clearance: a.num("clearance"),
    backlash: a.num_or("backlash", 0.0),
    helical: lead_angle(a, circ_pitch, starts, d)?,
    profile_shift: 0.0,
    rounding: true,
  };
  let pitch = spec.transverse_pitch();
  let tooth = spec.tooth();

  let around = a.segments(d / 2.0).max(36) as usize;
  let along = (l / pitch / starts * around as f64).ceil() as usize;
  let rows: Vec<Vec<V3>> = (0..=along)
    .map(|j| {
      let z = l * (j as f64 / along as f64 - 0.5);
      // Counting down picks the diagonals BOSL2 splits the quads along.
      (0..around)
        .rev()
        .map(|i| {
          let u = i as f64 / around as f64 - 0.5;
          // Every tooth is the same, so look the height up in just the one.
          let at = z + pitch * starts * u;
          let h = lookup(at - (at / pitch).round() * pitch, &tooth);
          let p = polar(d / 2.0 + h, 360.0 * u + 90.0);
          [p[0], p[1], z]
        })
        .collect()
    })
    .collect();
  let mirror = if a.bool_or("left_handed", false) {
    1.0
  } else {
    -1.0
  };
  let spin = a.num_or("gear_spin", 0.0);
  let vnf = Vnf::vertex_array(&rows, Caps::BOTH, true, false).map_points(|p| {
    let q = rotate([p[0] * mirror, p[1]], spin);
    [q[0], q[1], p[2]]
  });
  let node = facing_out(vnf).to_node();
  let node = reorient(node, a, &cylinder_geom(d / 2.0, l))?;
  as_geometry(lua, bosl_call(a, node))
}

/// A worm with a waist, which wraps round its gear and so touches more teeth.
fn enveloping_worm(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let circ_pitch = circ_pitch_of(a)?;
  let mate = teeth_of(a, "mate_teeth", 11)?;
  let d = ok_positive(a, a.need_num("d")?, "d")?;
  let starts = a.int("starts").unwrap_or(1).max(1) as f64;
  let pa = pressure_angle_of(a)?;
  let arc = a.num_or("arc", 2.0 * pa);
  if arc <= 10.0 || arc > 2.0 * pa {
    return a.err("arc must be more than 10 and at most twice pressure_angle");
  }
  let pr =
    pitch_radius(circ_pitch, mate, lead_angle(a, circ_pitch, starts, d)?);

  // How much of the tooth's height is left toward the ends of the worm.
  let taper: Vec<V2> = if a.bool_or("taper", true) {
    [(1.0, 0.0), (0.85, 0.75), (0.8, 0.93), (0.75, 1.0)]
  } else {
    [(1.0 + 1e-6, 0.0), (1.0, 1.0), (0.9, 1.0), (0.8, 1.0)]
  }
  .iter()
  .flat_map(|(at, v)| [[arc / 2.0 * at, *v], [-arc / 2.0 * at, *v]])
  .collect();

  let tooth_arc = 360.0 / mate;
  let spec = RackSpec {
    circ_pitch,
    teeth: ((mate * arc / 360.0).ceil() / 2.0).ceil() as usize * 2
      + 1
      + 2 * starts as usize,
    pressure_angle: pa,
    clearance: None,
    backlash: 0.0,
    helical: 0.0,
    profile_shift: 0.0,
    rounding: a.bool_or("rounding", true),
  };
  let add = spec.addendum();
  let teeth = spec.teeth_path();
  let steps = a.segments(d / 2.0) as usize;
  let columns: Vec<Vec<V3>> = (0..steps)
    .map(|i| {
      let u = i as f64 / steps as f64;
      // The rack stood on end and bent round the gear: angle to radius.
      let radii: Vec<V2> = teeth
        .iter()
        .map(|p| {
          let ang = (p[0] + circ_pitch * starts * u) * tooth_arc / circ_pitch;
          let height = (-p[1] - add) * lookup(ang, &taper);
          [ang, pr + height + add]
        })
        .filter(|p| p[0].abs() <= arc + tooth_arc)
        .collect();
      (0..steps)
        .map(|j| {
          let phi = (j as f64 / (steps - 1) as f64 - 0.5) * arc;
          let p = polar(lookup(phi, &radii), 180.0 - phi);
          let q = rotate([p[0] + d / 2.0 + pr, 0.0], (1.0 - u) * 360.0);
          [q[0], q[1], p[1]]
        })
        .collect()
    })
    .collect();
  let rows: Vec<Vec<V3>> = (0..steps)
    .map(|j| columns.iter().map(|c| c[j]).collect())
    .collect();

  let mirror = if a.bool_or("left_handed", false) {
    1.0
  } else {
    -1.0
  };
  let spin = a.num_or("gear_spin", 0.0);
  let vnf = Vnf::vertex_array(&rows, Caps::BOTH, true, false).map_points(|p| {
    let q = rotate([p[0], p[1]], 90.0);
    let q = rotate([q[0] * mirror, q[1]], spin);
    [q[0], q[1], p[2]]
  });
  let vnf = facing_out(vnf);
  let span = |axis: usize| {
    let values = vnf.points.iter().map(|p| p[axis]);
    values.clone().fold(f64::MIN, f64::max) - values.fold(f64::MAX, f64::min)
  };
  let attachable = cylinder_geom(span(0).max(span(1)) / 2.0, span(2));
  let node = reorient(vnf.to_node(), a, &attachable)?;
  as_geometry(lua, bosl_call(a, node))
}

/// The mesh of a worm gear, and half its thickness.
fn worm_gear_mesh(a: &Args) -> LuaResult<(Vnf, f64, GearSpec)> {
  let circ_pitch = circ_pitch_of(a)?;
  let teeth = teeth_of(a, "teeth", 11)?;
  let pa = pressure_angle_of(a)?;
  let worm_diam = ok_positive(a, a.need_num("worm_diam")?, "worm_diam")?;
  let starts = a.int("worm_starts").unwrap_or(1).max(1) as f64;
  let arc = a.num_or("worm_arc", 45.0);
  if arc <= 0.0 || arc > 60.0 {
    return a.err("worm_arc must be more than 0 and at most 60");
  }
  let crowning = a.num_or("crowning", 0.1);
  let hand = if a.bool_or("left_handed", false) {
    1.0
  } else {
    -1.0
  };
  let slices = a.int("slices").unwrap_or(10).max(1) as usize;
  let spec = GearSpec {
    circ_pitch,
    teeth,
    pressure_angle: pa,
    clearance: a.num("clearance"),
    backlash: 0.0,
    helical: lead_angle(a, circ_pitch, starts, worm_diam)?,
    // BOSL2 turns the shift round, since the teeth here are cut from the
    // worm's side.
    profile_shift: -shift_of(a, "profile_shift", teeth, pa, 0.0),
    shorten: 0.0,
    internal: false,
  };
  let pr = spec.pitch_radius();
  let turn = 360.0 / teeth;

  // The tooth lying on its side, a touch smaller so that it runs freely.
  let tooth: Vec<V3> = spec
    .tooth()
    .iter()
    .map(|p| {
      let q = rotate([p[0] * 0.99, (p[1] - pr) * 0.99], 90.0);
      [q[0], q[1], 0.0]
    })
    .collect();
  let half = tooth.len() / 2;
  // Each flank is swept along the arc the worm's thread takes past it.
  let spread = ((teeth * 2.0 * pa / 360.0 / 2.0).floor() + 0.5) * turn;
  let steps = slices * 4;
  let rows: Vec<Vec<V3>> = tooth
    .iter()
    .enumerate()
    .map(|(k, p)| {
      let dir = if k < half { 1.0 } else { -1.0 };
      (0..=steps)
        .map(|i| {
          let along = arc * (i as f64 / steps as f64 - 0.5);
          let drift = along / 360.0 * turn * starts * hand;
          let about = |x: f64, ang: f64| {
            Mat4::translate([x, 0.0, 0.0])
              .mul(&Mat4::zrot(ang))
              .mul(&Mat4::translate([-x, 0.0, 0.0]))
          };
          about(worm_diam / 2.0 + pr, dir * spread + drift)
            .mul(&Mat4::translate([-crowning, 0.0, 0.0]))
            .mul(&Mat4::yrot(along))
            .mul(&Mat4::translate([worm_diam / 2.0 + crowning, 0.0, 0.0]))
            .mul(&about(pr, -dir * spread + drift))
            .mul(&Mat4::xrot(180.0))
            .apply(*p)
        })
        .collect()
    })
    .collect();

  // Toward the faces the flanks can cross. The gear ends where they do.
  let good: Vec<usize> = (0..=steps)
    .filter(|&i| rows[half - 1][i][1] > rows[half][i][1])
    .collect();
  if good.len() < 2 {
    return a.err("the teeth do not fit: use a smaller worm_arc");
  }
  let rows: Vec<Vec<V3>> = rows
    .iter()
    .map(|row| good.iter().map(|i| row[*i]).collect())
    .collect();
  let heights = rows.iter().flatten().map(|p| p[2]);
  let low = heights.clone().fold(f64::MAX, f64::min);
  let high = heights.fold(f64::MIN, f64::max);
  let top = low.abs().max(high.abs()) + 0.05;
  let twist = {
    let (first, last) = (rows[0][0], rows[0][good.len() - 1]);
    wrap(theta([first[0], first[1]]) - theta([last[0], last[1]])) / (high - low)
  };
  // Carry each edge on to the flat faces, following the twist of the tooth.
  let onto = |p: V3, z: f64| {
    let q = rotate([p[0], p[1]], twist * (z - p[2]));
    [q[0], q[1], z]
  };
  let edges: Vec<Vec<V3>> = rows
    .iter()
    .map(|row| {
      let row = resample(row, slices, 30.0);
      let (first, last) = (row[0], row[row.len() - 1]);
      let mut out = vec![onto(first, top)];
      out.extend(row);
      out.push(onto(last, -top));
      out
    })
    .collect();

  let around: Vec<Vec<V3>> = (0..teeth as usize)
    .flat_map(|t| {
      let m = Mat4::zrot(t as f64 * turn)
        .mul(&Mat4::translate([0.0, pr, 0.0]))
        .mul(&Mat4::zrot(-90.0))
        .mul(&Mat4::translate([-worm_diam / 2.0, 0.0, 0.0]));
      edges
        .iter()
        .map(move |e| e.iter().map(|p| m.apply(*p)).collect::<Vec<V3>>())
        .collect::<Vec<_>>()
    })
    .collect();
  let layers: Vec<Vec<V3>> = (0..edges[0].len())
    .map(|i| around.iter().map(|column| column[i]).collect())
    .collect();
  let vnf = Vnf::vertex_array(&layers, Caps::BOTH, true, false);
  Ok((facing_out(vnf), top, spec))
}

/// A worm gear: teeth hollowed to wrap the worm that drives them.
fn worm_gear(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let (vnf, top, spec) = worm_gear_mesh(a)?;
  let node = bore(a, vnf.to_node(), 2.0 * top + 1.0)?;
  let node = transform(node, Mat4::zrot(a.num_or("gear_spin", 0.0)));
  // BOSL2 anchors this one half-way between its middle and its faces.
  let attachable = cylinder_geom(spec.pitch_radius(), top);
  as_geometry(lua, bosl_call(a, reorient(node, a, &attachable)?))
}

fn worm_gear_thickness(_lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  Ok(LuaValue::Number(2.0 * worm_gear_mesh(a)?.1))
}

// ---------------------------------------------------------------------------
// Planetary gears
// ---------------------------------------------------------------------------

/// A planetary set: the sun, its planets and the ring around them.
///
/// BOSL2's function of this name only computes the numbers for such a set, so
/// this builds the gears from them and exports as plain geometry.
fn planetary_gears(lua: &Lua, a: &Args) -> LuaResult<LuaValue> {
  let circ_pitch = circ_pitch_of(a)?;
  let sun_teeth = teeth_of(a, "sun_teeth", 4)?;
  let ring_teeth = teeth_of(a, "ring_teeth", 4)?;
  let n = a.int("n").unwrap_or(3).max(1) as usize;
  let thickness = thickness_of(a)?;
  let pa = pressure_angle_of(a)?;
  let helical = helical_of(a)?;
  let planet_teeth = (ring_teeth - sun_teeth) / 2.0;
  if planet_teeth <= 3.0 {
    return a.err("the ring and sun tooth counts leave no room for planets");
  }
  if planet_teeth.fract() != 0.0 {
    return a.err("sun_teeth and ring_teeth must both be even or both be odd");
  }

  let sun_shift = shift_of(a, "profile_shift", sun_teeth, pa, helical);
  let planet_shift = shift_of(a, "profile_shift", planet_teeth, pa, helical);
  let pair = Pair {
    teeth: [sun_teeth, planet_teeth],
    shifts: [sun_shift, planet_shift],
    helical,
    pressure_angle: pa,
  };
  let Some(orbit) = pair.distance() else {
    return a.err(NO_MESH);
  };
  let orbit = orbit * module_of(circ_pitch);
  let spec = |teeth: f64, shift: f64, helical: f64, internal: bool| GearSpec {
    circ_pitch,
    teeth,
    pressure_angle: pa,
    clearance: a.num("clearance"),
    backlash: a.num_or("backlash", 0.0),
    helical,
    profile_shift: shift,
    shorten: 0.0,
    internal,
  };
  let solid = |spec: &GearSpec, spin: f64| {
    let (twist, slices) = twist_of(a, spec, thickness);
    let outline = path_node(&spec.outline(0, spin));
    extrude_gear(outline, thickness, twist, slices, false)
  };

  let sun = spec(sun_teeth, sun_shift, helical, false);
  // The ring has to clear the planets wherever the shifts have moved them.
  let ring = spec(ring_teeth, sun_shift + 2.0 * planet_shift, helical, true);
  let planet = spec(planet_teeth, planet_shift, -helical, false);
  let (tip, root) = (ring.outer_radius(), ring.root_radius());
  let rim = a.num("backing").map_or(2.0 * tip - root, |b| tip + b);
  let ring_spin = if sun_teeth % 2.0 == 0.0 {
    180.0 / ring_teeth
  } else {
    0.0
  };

  let mut parts = vec![
    solid(&sun, 0.0),
    transform(
      ring_solid(a, &ring, rim, thickness, false),
      Mat4::zrot(ring_spin),
    ),
  ];
  // Planets only fit where the teeth of the sun and the ring line up.
  let step = 360.0 / (sun_teeth + ring_teeth);
  for i in 0..n {
    let ang = (360.0 * i as f64 / n as f64 / step).round() * step;
    let spin = sun_teeth / planet_teeth * (ang - 90.0)
      + 90.0
      + ang
      + 180.0 / planet_teeth;
    let at = polar(orbit, ang);
    parts.push(transform(
      solid(&planet, spin),
      Mat4::translate([at[0], at[1], 0.0]),
    ));
  }
  let attachable = cylinder_geom(rim, thickness);
  as_geometry(lua, reorient(ScadNode::Union(parts), a, &attachable)?)
}

// ---------------------------------------------------------------------------
// Registration
// ---------------------------------------------------------------------------

// Each list starts with BOSL2's own parameters in its order, which is what
// decides the positional ones. LuaCAD's extra spellings follow.

const SIZE_PARAMS: &[&str] = &["circ_pitch", "mod", "pitch", "diam_pitch"];

const RADIUS_PARAMS: &[&str] = &[
  "circ_pitch",
  "teeth",
  "clearance",
  "internal",
  "helical",
  "profile_shift",
  "pressure_angle",
  "shorten",
  "mod",
  "pitch",
  "diam_pitch",
  "backlash",
];

const SPUR_PARAMS: &[&str] = &[
  "circ_pitch",
  "teeth",
  "thickness",
  "shaft_diam",
  "hide",
  "pressure_angle",
  "clearance",
  "backlash",
  "helical",
  "internal",
  "profile_shift",
  "slices",
  "herringbone",
  "shorten",
  "pitch",
  "diam_pitch",
  "mod",
  "atype",
  "gear_spin",
  "anchor",
  "spin",
  "orient",
  "h",
  "height",
];

const SPUR2D_PARAMS: &[&str] = &[
  "circ_pitch",
  "teeth",
  "hide",
  "pressure_angle",
  "clearance",
  "backlash",
  "internal",
  "profile_shift",
  "helical",
  "shorten",
  "shaft_diam",
  "pitch",
  "diam_pitch",
  "mod",
  "gear_spin",
  "atype",
  "anchor",
  "spin",
];

const RING_PARAMS: &[&str] = &[
  "circ_pitch",
  "teeth",
  "thickness",
  "backing",
  "pressure_angle",
  "helical",
  "herringbone",
  "profile_shift",
  "clearance",
  "backlash",
  "or",
  "od",
  "width",
  "pitch",
  "diam_pitch",
  "mod",
  "slices",
  "gear_spin",
  "anchor",
  "atype",
  "spin",
  "orient",
  "h",
  "height",
];

const RING2D_PARAMS: &[&str] = &[
  "circ_pitch",
  "teeth",
  "backing",
  "pressure_angle",
  "helical",
  "profile_shift",
  "clearance",
  "backlash",
  "or",
  "od",
  "width",
  "pitch",
  "diam_pitch",
  "mod",
  "atype",
  "gear_spin",
  "shorten",
  "anchor",
  "spin",
];

const RACK_PARAMS: &[&str] = &[
  "pitch",
  "teeth",
  "thickness",
  "backing",
  "width",
  "bottom",
  "pressure_angle",
  "backlash",
  "clearance",
  "helical",
  "herringbone",
  "profile_shift",
  "gear_travel",
  "circ_pitch",
  "diam_pitch",
  "mod",
  "anchor",
  "spin",
  "orient",
  "h",
  "height",
];

const RACK2D_PARAMS: &[&str] = &[
  "pitch",
  "teeth",
  "backing",
  "width",
  "bottom",
  "pressure_angle",
  "backlash",
  "clearance",
  "helical",
  "profile_shift",
  "gear_travel",
  "circ_pitch",
  "diam_pitch",
  "mod",
  "rounding",
  "anchor",
  "spin",
];

const BEVEL_PARAMS: &[&str] = &[
  "teeth",
  "mate_teeth",
  "shaft_angle",
  "bottom",
  "backing",
  "thickness",
  "cone_backing",
  "face_width",
  "shaft_diam",
  "pressure_angle",
  "clearance",
  "backlash",
  "cutter_radius",
  "spiral",
  "right_handed",
  "slices",
  "pitch",
  "diam_pitch",
  "circ_pitch",
  "mod",
  "anchor",
  "spin",
  "gear_spin",
  "orient",
  "drive_angle",
];

const CROWN_PARAMS: &[&str] = &[
  "circ_pitch",
  "teeth",
  "backing",
  "face_width",
  "pressure_angle",
  "clearance",
  "backlash",
  "profile_shift",
  "slices",
  "bottom",
  "thickness",
  "diam_pitch",
  "pitch",
  "mod",
  "gear_spin",
  "anchor",
  "spin",
  "orient",
];

const WORM_PARAMS: &[&str] = &[
  "circ_pitch",
  "d",
  "l",
  "starts",
  "left_handed",
  "pressure_angle",
  "backlash",
  "clearance",
  "pitch",
  "diam_pitch",
  "mod",
  "gear_spin",
  "anchor",
  "spin",
  "orient",
  "length",
];

const ENVELOPING_WORM_PARAMS: &[&str] = &[
  "circ_pitch",
  "mate_teeth",
  "d",
  "left_handed",
  "starts",
  "arc",
  "pressure_angle",
  "gear_spin",
  "rounding",
  "taper",
  "diam_pitch",
  "mod",
  "pitch",
  "anchor",
  "spin",
  "orient",
];

const WORM_GEAR_PARAMS: &[&str] = &[
  "circ_pitch",
  "teeth",
  "worm_diam",
  "worm_starts",
  "worm_arc",
  "crowning",
  "left_handed",
  "pressure_angle",
  "backlash",
  "clearance",
  "profile_shift",
  "slices",
  "shaft_diam",
  "gear_spin",
  "pitch",
  "diam_pitch",
  "mod",
  "anchor",
  "spin",
  "orient",
];

const PLANETARY_PARAMS: &[&str] = &[
  "circ_pitch",
  "sun_teeth",
  "ring_teeth",
  "n",
  "thickness",
  "backing",
  "pressure_angle",
  "clearance",
  "backlash",
  "helical",
  "slices",
  "profile_shift",
  "mod",
  "pitch",
  "diam_pitch",
  "h",
  "height",
  "anchor",
  "spin",
  "orient",
];

const MESH_PARAMS: &[&str] = &[
  "teeth1",
  "teeth2",
  "helical",
  "profile_shift1",
  "profile_shift2",
  "internal1",
  "internal2",
  "backlash",
  "pressure_angle",
  "diam_pitch",
  "circ_pitch",
  "mod",
  "pitch",
];

const SKEW_PARAMS: &[&str] = &[
  "teeth1",
  "teeth2",
  "helical1",
  "helical2",
  "profile_shift1",
  "profile_shift2",
  "pressure_angle",
  "mod",
  "circ_pitch",
  "diam_pitch",
  "pitch",
  "backlash",
];

pub fn register(lua: &Lua, bosl: &mlua::Table) -> LuaResult<()> {
  use crate::bosl::value::register_pure as register_one;

  type Function = fn(&Lua, &Args) -> LuaResult<LuaValue>;
  let functions: &[(&'static str, &'static [&'static str], Function)] = &[
    ("circular_pitch", SIZE_PARAMS, circular_pitch),
    ("diametral_pitch", SIZE_PARAMS, diametral_pitch),
    ("module_value", SIZE_PARAMS, module_value),
    (
      "pitch_radius",
      &[
        "circ_pitch",
        "teeth",
        "helical",
        "mod",
        "diam_pitch",
        "pitch",
      ],
      pitch_radius_fn,
    ),
    ("outer_radius", RADIUS_PARAMS, outer_radius),
    ("root_radius", RADIUS_PARAMS, root_radius),
    (
      "auto_profile_shift",
      &[
        "teeth",
        "pressure_angle",
        "helical",
        "min_teeth",
        "profile_shift",
        "get_min",
      ],
      auto_profile_shift_fn,
    ),
    (
      "get_profile_shift",
      &[
        "desired",
        "teeth1",
        "teeth2",
        "helical",
        "pressure_angle",
        "mod",
        "diam_pitch",
        "circ_pitch",
      ],
      get_profile_shift,
    ),
    (
      "bevel_pitch_angle",
      &["teeth", "mate_teeth", "drive_angle"],
      bevel_pitch_angle,
    ),
    ("gear_dist", MESH_PARAMS, gear_dist),
    ("gear_dist_skew", SKEW_PARAMS, gear_dist_skew),
    ("gear_skew_angle", SKEW_PARAMS, gear_skew_angle),
    ("gear_shorten", MESH_PARAMS, gear_shorten),
    ("gear_shorten_skew", SKEW_PARAMS, gear_shorten_skew),
    (
      "worm_dist",
      &[
        "d",
        "starts",
        "teeth",
        "mod",
        "profile_shift",
        "diam_pitch",
        "circ_pitch",
        "pressure_angle",
        "backlash",
      ],
      worm_dist,
    ),
    (
      "worm_gear_thickness",
      &[
        "circ_pitch",
        "teeth",
        "worm_diam",
        "worm_arc",
        "pressure_angle",
        "crowning",
        "clearance",
        "diam_pitch",
        "mod",
        "pitch",
      ],
      worm_gear_thickness,
    ),
    ("spur_gear", SPUR_PARAMS, spur_gear),
    ("spur_gear2d", SPUR2D_PARAMS, spur_gear2d),
    ("ring_gear", RING_PARAMS, ring_gear),
    ("ring_gear2d", RING2D_PARAMS, ring_gear2d),
    ("rack", RACK_PARAMS, rack),
    ("rack2d", RACK2D_PARAMS, rack2d),
    ("bevel_gear", BEVEL_PARAMS, bevel_gear),
    ("crown_gear", CROWN_PARAMS, crown_gear),
    ("worm", WORM_PARAMS, worm),
    ("enveloping_worm", ENVELOPING_WORM_PARAMS, enveloping_worm),
    ("worm_gear", WORM_GEAR_PARAMS, worm_gear),
    ("planetary_gears", PLANETARY_PARAMS, planetary_gears),
  ];
  for (name, params, f) in functions {
    register_one(lua, bosl, name, params, *f)?;
  }
  Ok(())
}

#[cfg(test)]
mod tests {
  use crate::bosl::register_bosl;
  use mlua::Lua;

  fn eval<T: mlua::FromLua>(code: &str) -> T {
    let lua = Lua::new();
    register_bosl(&lua).unwrap();
    lua
      .load(code)
      .eval()
      .unwrap_or_else(|e| panic!("evaluating {code}: {e}"))
  }

  fn measure(code: &str) -> (f64, ([f32; 3], [f32; 3])) {
    let geoms = crate::lua_engine::execute_lua(code).unwrap();
    let node = geoms[0].scad.clone().unwrap();
    let m = crate::export::materialize_scad_manifold(&node);
    (m.volume(), m.bounding_box())
  }

  #[test]
  fn the_four_ways_of_naming_a_size_agree() {
    // A module of 2 is a circular pitch of 2 pi.
    let cp: f64 = eval("return bosl.circular_pitch({mod = 2})");
    assert!((cp - 2.0 * std::f64::consts::PI).abs() < 1e-9, "{cp}");
    let m: f64 = eval("return bosl.module_value({circ_pitch = 2 * math.pi})");
    assert!((m - 2.0).abs() < 1e-9, "{m}");
    // Diametral pitch is teeth per inch of pitch diameter.
    let dp: f64 = eval("return bosl.diametral_pitch({mod = 25.4})");
    assert!((dp - 1.0).abs() < 1e-9, "{dp}");
  }

  #[test]
  fn the_pitch_radius_is_half_the_module_times_the_teeth() {
    let r: f64 = eval("return bosl.pitch_radius({mod = 2, teeth = 20})");
    assert!((r - 20.0).abs() < 1e-9, "{r}");
  }

  #[test]
  fn the_tip_and_root_sit_a_module_either_side_of_the_pitch_circle() {
    // With enough teeth there is no profile shift to complicate it.
    let outer: f64 = eval("return bosl.outer_radius({mod = 2, teeth = 30})");
    let root: f64 = eval("return bosl.root_radius({mod = 2, teeth = 30})");
    assert!((outer - 32.0).abs() < 1e-6, "{outer}");
    // The root also allows a quarter module of clearance.
    assert!((root - (30.0 - 2.0 - 0.5)).abs() < 1e-6, "{root}");
  }

  #[test]
  fn a_small_gear_is_shifted_to_avoid_undercutting() {
    let shift: f64 = eval("return bosl.auto_profile_shift({teeth = 10})");
    assert!(shift > 0.0, "{shift}");
    let none: f64 = eval("return bosl.auto_profile_shift({teeth = 30})");
    assert_eq!(none, 0.0);
  }

  #[test]
  fn meshing_gears_sit_at_the_sum_of_their_pitch_radii() {
    let d: f64 =
      eval("return bosl.gear_dist({mod = 2, teeth1 = 20, teeth2 = 30})");
    assert!((d - 50.0).abs() < 1e-6, "{d}");
  }

  #[test]
  fn a_spur_gear_fits_inside_its_tip_circle() {
    let (v, (lo, hi)) =
      measure("render(bosl.spur_gear({mod = 2, teeth = 20, thickness = 5}))");
    assert!(v > 0.0);
    // The tip radius of a 20-tooth module-2 gear is 22.
    assert!(hi[0] <= 22.1 && hi[0] > 20.0, "{hi:?}");
    assert!(lo[0] >= -22.1 && lo[0] < -20.0, "{lo:?}");
    assert!((hi[2] - 2.5).abs() < 1e-3, "{hi:?}");
  }

  #[test]
  fn a_gear_has_less_metal_than_its_tip_circle_and_more_than_its_root() {
    let (v, _) =
      measure("render(bosl.spur_gear({mod = 2, teeth = 20, thickness = 5}))");
    let tip = std::f64::consts::PI * 22.0f64.powi(2) * 5.0;
    let root = std::f64::consts::PI * 17.5f64.powi(2) * 5.0;
    assert!(v < tip && v > root, "{v} not between {root} and {tip}");
  }

  #[test]
  fn a_shaft_hole_removes_material() {
    let (plain, _) =
      measure("render(bosl.spur_gear({mod = 2, teeth = 20, thickness = 5}))");
    let (bored, _) = measure(
      "render(bosl.spur_gear({mod = 2, teeth = 20, thickness = 5,
                              shaft_diam = 8, fn = 128}))",
    );
    let hole = std::f64::consts::PI * 16.0 * 5.0;
    assert!(
      (plain - bored - hole).abs() / hole < 0.02,
      "{plain} {bored}"
    );
  }

  #[test]
  fn more_teeth_make_a_larger_gear() {
    let (_, (_, small)) =
      measure("render(bosl.spur_gear({mod = 2, teeth = 12, thickness = 5}))");
    let (_, (_, big)) =
      measure("render(bosl.spur_gear({mod = 2, teeth = 40, thickness = 5}))");
    assert!(big[0] > small[0] * 2.5, "{small:?} {big:?}");
  }

  #[test]
  fn a_gear_outline_is_a_sketch_that_extrudes() {
    let (v, _) = measure(
      "render((bosl.spur_gear2d({mod = 2, teeth = 20})):linear_extrude(5))",
    );
    assert!(v > 0.0);
  }

  #[test]
  fn a_helical_gear_is_twisted_along_its_face() {
    let (straight, _) =
      measure("render(bosl.spur_gear({mod = 2, teeth = 20, thickness = 10}))");
    let (helical, _) = measure(
      "render(bosl.spur_gear({mod = 2, teeth = 20, thickness = 10,
                              helical = 25}))",
    );
    // A helical gear of the same tooth count is a little larger, since its
    // pitch radius grows with the helix angle.
    assert!(helical > straight, "{helical} vs {straight}");
  }

  #[test]
  fn a_ring_gear_is_a_rim_with_teeth_inside_it() {
    let (v, (_, hi)) =
      measure("render(bosl.ring_gear({mod = 2, teeth = 30, thickness = 5}))");
    assert!(v > 0.0);
    // The rim reaches past the tip circle by the backing.
    assert!(hi[0] > 30.0, "{hi:?}");
  }

  #[test]
  fn a_rack_is_as_long_as_its_teeth_make_it() {
    let (v, (lo, hi)) =
      measure("render(bosl.rack({mod = 2, teeth = 10, width = 5}))");
    assert!(v > 0.0);
    let length = 10.0 * 2.0 * std::f64::consts::PI;
    let span = (hi[0] - lo[0]) as f64;
    assert!((span - length).abs() < 0.5, "{span} vs {length}");
  }

  #[test]
  fn a_bevel_gear_tapers_toward_its_apex() {
    let (v, (lo, hi)) = measure(
      "render(bosl.bevel_gear({mod = 2, teeth = 20, mate_teeth = 20}))",
    );
    assert!(v > 0.0);
    assert!(hi[2] > lo[2], "{lo:?} {hi:?}");
  }

  #[test]
  fn a_worm_is_a_threaded_cylinder() {
    let (v, (lo, hi)) = measure("render(bosl.worm({mod = 2, d = 20, l = 30}))");
    assert!(v > 0.0);
    let span = (hi[2] - lo[2]) as f64;
    assert!((span - 30.0).abs() < 0.5, "{span}");
    // `d` is the pitch diameter, so the crests stand a module proud of it.
    assert!((hi[0] as f64 - 12.0).abs() < 0.2, "{hi:?}");
  }

  #[test]
  fn a_worm_gear_is_hollowed_where_the_worm_runs() {
    let (v, _) =
      measure("render(bosl.worm_gear({mod = 2, teeth = 30, worm_diam = 20}))");
    assert!(v > 0.0);
    let thickness: f64 = eval(
      "return bosl.worm_gear_thickness({mod = 2, teeth = 30,
                                        worm_diam = 20})",
    );
    assert!(thickness > 0.0, "{thickness}");
  }

  #[test]
  fn the_gears_of_a_planetary_set_mesh_without_touching() {
    // Were two of them to overlap, the union would hold less than its parts.
    let set = |n: u32| {
      measure(&format!(
        "render(bosl.planetary_gears({{mod = 1, sun_teeth = 12,
                                       ring_teeth = 42, n = {n},
                                       thickness = 5, backlash = 0.05}}))"
      ))
      .0
    };
    let part = |call: &str| measure(&format!("render(bosl.{call})")).0;
    let common = "mod = 1, thickness = 5, backlash = 0.05";
    let sun = part(&format!("spur_gear({{{common}, teeth = 12}})"));
    let planet = part(&format!("spur_gear({{{common}, teeth = 15}})"));
    assert!((set(4) - set(3) - planet).abs() / planet < 1e-3);
    let ring = set(3) - sun - 3.0 * planet;
    let shift = "2 * bosl.auto_profile_shift({teeth = 15}) \
                 + bosl.auto_profile_shift({teeth = 12})";
    let expected = part(&format!(
      "ring_gear({{{common}, teeth = 42, profile_shift = {shift}}})"
    ));
    assert!(
      (ring - expected).abs() / expected < 1e-3,
      "{ring} {expected}"
    );
  }

  #[test]
  fn a_gear_call_exports_with_its_arguments() {
    let scad = |code: &str| {
      let geoms = crate::lua_engine::execute_lua(code).unwrap();
      crate::scad_export::generate_scad(&[geoms[0].scad.clone().unwrap()])
    };
    let out = scad("render(bosl.spur_gear({mod = 2, teeth = 20, h = 5}))");
    assert!(
      out.contains("spur_gear(thickness = 5, mod = 2, teeth = 20);"),
      "{out}"
    );
    // BOSL2 has no module to call for this one.
    let out = scad(
      "render(bosl.planetary_gears({1, sun_teeth = 12, ring_teeth = 42}))",
    );
    assert!(!out.contains("planetary_gears"), "{out}");
  }

  #[test]
  fn a_planetary_set_holds_a_sun_a_ring_and_its_planets() {
    let (v, _) = measure(
      "render(bosl.planetary_gears({mod = 1, sun_teeth = 20,
                                    ring_teeth = 60, n = 3,
                                    thickness = 5}))",
    );
    assert!(v > 0.0);
  }

  #[test]
  fn a_crown_gear_has_teeth_on_its_face() {
    let (v, _) = measure("render(bosl.crown_gear({mod = 2, teeth = 20}))");
    assert!(v > 0.0);
  }

  #[test]
  fn a_bevel_pitch_angle_splits_the_drive_angle() {
    // Two equal gears at right angles each take half the angle.
    let ang: f64 =
      eval("return bosl.bevel_pitch_angle({teeth = 20, mate_teeth = 20})");
    assert!((ang - 45.0).abs() < 1e-6, "{ang}");
  }

  #[test]
  fn a_gear_needs_more_than_three_teeth() {
    let lua = Lua::new();
    register_bosl(&lua).unwrap();
    let err = lua
      .load("return bosl.spur_gear({mod = 2, teeth = 3})")
      .eval::<mlua::Value>()
      .unwrap_err()
      .to_string();
    assert!(err.contains("three teeth"), "{err}");
  }

  #[test]
  fn a_gear_with_no_size_given_is_reported() {
    let lua = Lua::new();
    register_bosl(&lua).unwrap();
    let err = lua
      .load("return bosl.spur_gear({teeth = 20})")
      .eval::<mlua::Value>()
      .unwrap_err()
      .to_string();
    assert!(err.contains("circ_pitch"), "{err}");
  }
}
