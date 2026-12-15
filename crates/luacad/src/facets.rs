//! How finely round shapes are facetted.
//!
//! A call can always say so itself, with `segments` or `fn`. What happens
//! when it does not is decided here, from the script's `settings` table —
//! the counterpart of OpenSCAD's `$fn`, `$fa` and `$fs`.

/// Segments on a full circle when neither the call nor `settings` says.
pub const DEFAULT_SEGMENTS: u32 = 32;

/// OpenSCAD's own defaults for `$fa` and `$fs`.
const DEFAULT_ANGLE: f64 = 12.0;
const DEFAULT_SIZE: f64 = 2.0;

/// The facet settings in force when a shape is created.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Facets {
  /// A fixed number of segments, or `None` to go by the other two.
  pub count: Option<u32>,
  /// The smallest angle a segment spans, in degrees.
  pub angle: f64,
  /// The smallest length a segment has.
  pub size: f64,
}

impl Default for Facets {
  fn default() -> Facets {
    Facets {
      count: None,
      angle: DEFAULT_ANGLE,
      size: DEFAULT_SIZE,
    }
  }
}

impl Facets {
  /// Read the script's `settings`, ignoring anything that is not a usable
  /// number.
  pub fn read(lua: &mlua::Lua) -> Facets {
    let Ok(settings) = lua.globals().get::<mlua::Table>("settings") else {
      return Facets::default();
    };
    let positive = |key: &str| {
      settings
        .get::<mlua::Value>(key)
        .ok()
        .and_then(|v| crate::bosl::args::as_num(&v))
        .filter(|v| *v > 0.0)
    };
    Facets {
      count: positive("fn").map(|n| (n as u32).max(3)),
      angle: positive("fa").unwrap_or(DEFAULT_ANGLE),
      size: positive("fs").unwrap_or(DEFAULT_SIZE),
    }
  }

  fn is_default(&self) -> bool {
    *self == Facets::default()
  }

  /// OpenSCAD's rule for a circle of radius `r`.
  pub fn fragments(&self, r: f64) -> u32 {
    self.count.unwrap_or_else(|| {
      let by_angle = 360.0 / self.angle;
      let by_length = r.abs() * 2.0 * std::f64::consts::PI / self.size;
      by_angle.min(by_length).ceil().max(5.0) as u32
    })
  }

  /// The segments LuaCAD's own primitives get: a fixed number until the
  /// script asks for something else, whatever the radius.
  pub fn segments(&self, r: f64) -> u32 {
    self.changed_segments(r).unwrap_or(DEFAULT_SEGMENTS)
  }

  /// The segments a script's own settings ask for, or `None` while it has not
  /// touched them.
  pub fn changed_segments(&self, r: f64) -> Option<u32> {
    (!self.is_default()).then(|| self.fragments(r))
  }

  /// The settings a script has changed, as arguments for an OpenSCAD call,
  /// leaving out those for which `given` is true.
  pub fn scad_args(&self, given: impl Fn(&str) -> bool) -> Vec<String> {
    let mut out = Vec::new();
    if let Some(count) = self.count
      && !given("fn")
    {
      out.push(format!("$fn = {count}"));
    }
    if self.angle != DEFAULT_ANGLE && !given("fa") {
      out.push(format!("$fa = {}", self.angle));
    }
    if self.size != DEFAULT_SIZE && !given("fs") {
      out.push(format!("$fs = {}", self.size));
    }
    out
  }
}

#[cfg(test)]
mod tests {
  use crate::lua_engine::execute_lua;
  use crate::scad_export::generate_scad;

  fn scad(code: &str) -> String {
    let nodes: Vec<_> = execute_lua(code)
      .unwrap()
      .iter()
      .filter_map(|g| g.scad.clone())
      .collect();
    generate_scad(&nodes)
  }

  #[test]
  fn primitives_have_32_segments_until_told_otherwise() {
    for shape in ["sphere(5)", "cylinder(4, 5)", "circle(5)"] {
      let out = scad(&format!("render({shape})"));
      assert!(out.contains("$fn = 32"), "{out}");
    }
  }

  #[test]
  fn settings_fn_applies_to_every_round_primitive() {
    for shape in [
      "sphere(5)",
      "sphere { r = 5 }",
      "cylinder(4, 5)",
      "cylinder { h = 4, r = 5 }",
      "circle(5)",
      "circle { r = 5 }",
      "torus(5, 1)",
      "torus { R = 5, r = 1 }",
      "ellipsoid(1, 2, 3)",
      "ellipsoid { rx = 1 }",
      "square(2):translate(5, 0):rotate_extrude()",
      "square(2):offsetradius(1)",
    ] {
      let out = scad(&format!("settings.fn = 48; render({shape})"));
      assert!(out.contains("$fn = 48"), "{shape}: {out}");
      assert!(!out.contains("$fn = 32"), "{shape}: {out}");
    }
  }

  #[test]
  fn a_call_overrides_the_settings() {
    let out = scad("settings.fn = 48; render(sphere { r = 5, fn = 12 })");
    assert!(out.contains("$fn = 12"), "{out}");
    let out =
      scad("settings.fn = 48; render(square(2):offsetradius(1, nil, 9))");
    assert!(out.contains("$fn = 9"), "{out}");
  }

  #[test]
  fn settings_fa_and_fs_follow_the_radius() {
    // 360 / 1 degrees would be 360 segments, but none may be under 0.5 long.
    let out = scad("settings.fa = 1; settings.fs = 0.5; render(circle(5))");
    assert!(out.contains("$fn = 63"), "{out}");
  }

  #[test]
  fn settings_apply_to_what_comes_after_them() {
    let out = scad(
      "render(circle(5)); settings.fn = 48; render(circle(5))
       settings.fn = 0; render(circle(5))",
    );
    assert_eq!(out.matches("$fn = 32").count(), 2, "{out}");
    assert_eq!(out.matches("$fn = 48").count(), 1, "{out}");
  }

  #[test]
  fn settings_reach_bosl_shapes_and_their_export() {
    let count = |code: &str| {
      let node = execute_lua(code).unwrap()[0].scad.clone().unwrap();
      crate::export::materialize_scad_manifold(&node).volume()
    };
    let coarse = count("render(bosl.cyl { h = 10, r = 10 })");
    let fine = count("settings.fn = 200; render(bosl.cyl { h = 10, r = 10 })");
    assert!(fine > coarse * 1.005, "{coarse} {fine}");

    let out = scad("settings.fn = 200; render(bosl.cyl { h = 10, r = 10 })");
    assert!(out.contains("cyl(h = 10, r = 10, $fn = 200)"), "{out}");
    let out = scad("settings.fn = 200; render(bosl.cyl { h = 9, fn = 20 })");
    assert!(out.contains("cyl($fn = 20, h = 9)"), "{out}");
  }
}
