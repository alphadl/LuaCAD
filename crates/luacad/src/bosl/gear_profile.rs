//! The tooth outlines behind `gears.scad`.
//!
//! Everything here is plain geometry on points, kept apart from the Lua
//! bindings in [`super::gears`]. The tooth is a port of BOSL2's
//! `_gear_tooth_profile()`: an involute flank, cut back where a meshing rack
//! would have undercut it, running into a rounded clearance valley.

use std::f64::consts::PI;

use crate::bosl::vecmath::{V2, V3, cross, lerp3, norm, sub, vector_angle};

/// Millimetres per inch, for the diametral pitch conversion.
pub const INCH: f64 = 25.4;

const EPS: f64 = 1e-9;

/// The number of points a finished tooth is resampled to.
const TOOTH_POINTS: usize = 32;

// ---------------------------------------------------------------------------
// Angles in degrees, as OpenSCAD has them
// ---------------------------------------------------------------------------

pub fn sin(a: f64) -> f64 {
  a.to_radians().sin()
}

pub fn cos(a: f64) -> f64 {
  a.to_radians().cos()
}

pub fn tan(a: f64) -> f64 {
  a.to_radians().tan()
}

/// The point at radius `r` and angle `a`.
pub fn polar(r: f64, a: f64) -> V2 {
  [r * cos(a), r * sin(a)]
}

fn radius(p: V2) -> f64 {
  p[0].hypot(p[1])
}

/// The angle a point is seen at from the origin.
pub fn theta(p: V2) -> f64 {
  p[1].atan2(p[0]).to_degrees()
}

pub fn rotate(p: V2, a: f64) -> V2 {
  let (s, c) = a.to_radians().sin_cos();
  [p[0] * c - p[1] * s, p[0] * s + p[1] * c]
}

fn lerp(a: f64, b: f64, u: f64) -> f64 {
  a + (b - a) * u
}

/// OpenSCAD's `lookup()`: linear interpolation in a table of `[key, value]`
/// pairs in any order, holding the end values beyond the keys it covers.
pub fn lookup(key: f64, table: &[V2]) -> f64 {
  let (Some(mut low), Some(mut high)) =
    (table.first().copied(), table.first().copied())
  else {
    return 0.0;
  };
  for p in table {
    if p[0] <= key && (p[0] > low[0] || low[0] > key) {
      low = *p;
    }
    if p[0] >= key && (p[0] < high[0] || high[0] < key) {
      high = *p;
    }
  }
  if key <= low[0] {
    high[1]
  } else if key >= high[0] {
    low[1]
  } else {
    lerp(low[1], high[1], (key - low[0]) / (high[0] - low[0]))
  }
}

// ---------------------------------------------------------------------------
// Path helpers
// ---------------------------------------------------------------------------

pub fn lift(path: &[V2]) -> Vec<V3> {
  path.iter().map(|p| [p[0], p[1], 0.0]).collect()
}

fn flatten(path: &[V3]) -> Vec<V2> {
  path.iter().map(|p| [p[0], p[1]]).collect()
}

/// Drop points that repeat the one before them, leaving the ends alone.
fn dedup(path: Vec<V2>) -> Vec<V2> {
  let mut out: Vec<V2> = Vec::with_capacity(path.len());
  for p in path {
    if out
      .last()
      .is_none_or(|q| (q[0] - p[0]).hypot(q[1] - p[1]) > EPS)
    {
      out.push(p);
    }
  }
  out
}

/// Where the infinite lines through two pairs of points cross.
fn line_crossing(a: [V2; 2], b: [V2; 2]) -> Option<V2> {
  let d1 = [a[1][0] - a[0][0], a[1][1] - a[0][1]];
  let d2 = [b[1][0] - b[0][0], b[1][1] - b[0][1]];
  let det = d1[0] * d2[1] - d1[1] * d2[0];
  if det.abs() < EPS {
    return None;
  }
  let w = [b[0][0] - a[0][0], b[0][1] - a[0][1]];
  let t = (w[0] * d2[1] - w[1] * d2[0]) / det;
  Some([a[0][0] + t * d1[0], a[0][1] + t * d1[1]])
}

/// BOSL2's `arc(n, r, corner)`: `n` points along the circle of radius `r`
/// tangent to both legs of a corner. A corner that does not turn is left as
/// the single point it is.
fn corner_arc(n: usize, r: f64, corner: [V2; 3]) -> Vec<V2> {
  let [a, b, c] = corner.map(|p| [p[0], p[1], 0.0]);
  let (da, dc) = (sub(a, b), sub(c, b));
  let (la, lc) = (norm(da), norm(dc));
  if la < EPS || lc < EPS || norm(cross(da, dc)) / (la * lc) < EPS {
    return vec![corner[1]];
  }
  let (ua, uc) = (da.map(|v| v / la), dc.map(|v| v / lc));
  let half = vector_angle(da, dc) / 2.0;
  let mid = [ua[0] + uc[0], ua[1] + uc[1]];
  let reach = r / sin(half) / radius(mid);
  let centre = [b[0] + mid[0] * reach, b[1] + mid[1] * reach];
  let tangent = r / tan(half);
  let from = [
    b[0] + ua[0] * tangent - centre[0],
    b[1] + ua[1] * tangent - centre[1],
  ];
  let to = [
    b[0] + uc[0] * tangent - centre[0],
    b[1] + uc[1] * tangent - centre[1],
  ];
  // The fillet always takes the short way round.
  let sweep = wrap(theta(to) - theta(from));
  (0..n)
    .map(|i| {
      let p = rotate(from, sweep * i as f64 / (n - 1) as f64);
      [centre[0] + p[0], centre[1] + p[1]]
    })
    .collect()
}

/// An angle brought into the half-open range from -180 to 180 degrees.
pub fn wrap(a: f64) -> f64 {
  let a = a.rem_euclid(360.0);
  if a > 180.0 { a - 360.0 } else { a }
}

/// Round a list of numbers to whole ones that add up to the rounded total.
fn sum_preserving_round(mut data: Vec<f64>) -> Vec<usize> {
  for i in 0..data.len() {
    let rounded = data[i].round();
    let error = rounded - data[i];
    data[i] = rounded;
    if let Some(next) = data.get_mut(i + 1) {
      *next -= error;
    }
  }
  data.into_iter().map(|v| v.max(0.0) as usize).collect()
}

/// BOSL2's `resample_path()` for an open path: `n` evenly spaced points,
/// except that corners turning by at least `keep_corners` degrees stay put.
pub fn resample(path: &[V3], n: usize, keep_corners: f64) -> Vec<V3> {
  if path.len() < 2 {
    return path.to_vec();
  }
  let mut corners = vec![0];
  corners.extend((1..path.len() - 1).filter(|&i| {
    let turn =
      vector_angle(sub(path[i], path[i - 1]), sub(path[i + 1], path[i]));
    turn >= keep_corners
  }));
  corners.push(path.len() - 1);

  let length =
    |p: &[V3]| p.windows(2).map(|w| norm(sub(w[1], w[0]))).sum::<f64>();
  let total = length(path);
  let spans: Vec<&[V3]> =
    corners.windows(2).map(|c| &path[c[0]..=c[1]]).collect();
  let spare = n.saturating_sub(corners.len()) as f64;
  let counts = sum_preserving_round(
    spans.iter().map(|s| spare * length(s) / total).collect(),
  );

  let mut out = Vec::with_capacity(n);
  for (span, count) in spans.iter().zip(counts) {
    let step = length(span) / (count + 1) as f64;
    let mut walked = 0.0;
    let mut segment = 0;
    for k in 0..=count {
      let target = step * k as f64;
      let mut len = norm(sub(span[segment + 1], span[segment]));
      while walked + len < target && segment + 2 < span.len() {
        walked += len;
        segment += 1;
        len = norm(sub(span[segment + 1], span[segment]));
      }
      let u = if len > 0.0 {
        (target - walked) / len
      } else {
        0.0
      };
      out.push(lerp3(span[segment], span[segment + 1], u.min(1.0)));
    }
  }
  out.push(path[path.len() - 1]);
  out
}

/// Drop the points of an open path that sit on a straight line between their
/// neighbours.
fn merge_collinear(path: &[V2]) -> Vec<V2> {
  let mut out = Vec::with_capacity(path.len());
  for (i, p) in path.iter().enumerate() {
    if i > 0 && i + 1 < path.len() {
      let (a, b) = (path[i - 1], path[i + 1]);
      let u = [p[0] - a[0], p[1] - a[1]];
      let v = [b[0] - a[0], b[1] - a[1]];
      let area = (u[0] * v[1] - u[1] * v[0]).abs();
      if area <= EPS * radius(u) * radius(v) {
        continue;
      }
    }
    out.push(*p);
  }
  out
}

// ---------------------------------------------------------------------------
// Sizes
// ---------------------------------------------------------------------------

/// The module: millimetres of pitch diameter per tooth.
pub fn module_of(circ_pitch: f64) -> f64 {
  circ_pitch / PI
}

/// The radius of the circle the teeth roll on.
pub fn pitch_radius(circ_pitch: f64, teeth: f64, helical: f64) -> f64 {
  circ_pitch * teeth / PI / 2.0 / cos(helical)
}

/// How far the tooth reaches beyond the pitch circle.
pub fn addendum(circ_pitch: f64, profile_shift: f64, shorten: f64) -> f64 {
  module_of(circ_pitch) * (1.0 + profile_shift - shorten)
}

/// How far the root sits inside the pitch circle.
pub fn dedendum(
  circ_pitch: f64,
  clearance: Option<f64>,
  profile_shift: f64,
) -> f64 {
  let m = module_of(circ_pitch);
  m * (1.0 - profile_shift) + clearance.unwrap_or(0.25 * m)
}

/// The pressure angle seen in the plane the gear turns in, which a helix
/// makes steeper than the one across the teeth.
pub fn transverse_angle(pressure_angle: f64, helical: f64) -> f64 {
  (tan(pressure_angle) / cos(helical)).atan().to_degrees()
}

/// The shift applied to a small gear so its teeth do not undercut.
///
/// Below about 17 teeth an unshifted involute tooth is cut away at the root
/// by the tool that forms it; shifting the profile outward avoids that.
pub fn auto_profile_shift(
  teeth: f64,
  pressure_angle: f64,
  helical: f64,
  min_teeth: Option<f64>,
  get_min: bool,
) -> f64 {
  if teeth == 0.0 {
    return 0.0;
  }
  let min_teeth = min_teeth.unwrap_or_else(|| {
    2.0 / sin(transverse_angle(pressure_angle, helical)).powi(2)
  });
  if !get_min && teeth > min_teeth.floor() {
    0.0
  } else {
    (1.0 - teeth / min_teeth) / cos(helical)
  }
}

// ---------------------------------------------------------------------------
// The tooth
// ---------------------------------------------------------------------------

/// Everything that decides the shape of a gear's teeth.
#[derive(Clone, Debug)]
pub struct GearSpec {
  pub circ_pitch: f64,
  pub teeth: f64,
  pub pressure_angle: f64,
  pub clearance: Option<f64>,
  pub backlash: f64,
  pub helical: f64,
  pub profile_shift: f64,
  pub shorten: f64,
  /// Whether the teeth point inward, as a ring gear's do.
  pub internal: bool,
}

impl GearSpec {
  pub fn module(&self) -> f64 {
    module_of(self.circ_pitch)
  }

  pub fn pitch_radius(&self) -> f64 {
    pitch_radius(self.circ_pitch, self.teeth, self.helical)
  }

  /// The larger of the two circles the teeth lie between.
  pub fn outer_radius(&self) -> f64 {
    self.pitch_radius()
      + if self.internal {
        dedendum(self.circ_pitch, self.clearance, -self.profile_shift)
      } else {
        addendum(self.circ_pitch, self.profile_shift, self.shorten)
      }
  }

  /// The outer radius the teeth are actually cut to. BOSL2 gives a ring gear
  /// its usual clearance there, whatever was asked for.
  pub fn cut_radius(&self) -> f64 {
    GearSpec {
      clearance: None,
      ..self.clone()
    }
    .outer_radius()
  }

  /// The smaller of the two circles the teeth lie between.
  pub fn root_radius(&self) -> f64 {
    self.pitch_radius()
      - if self.internal {
        addendum(self.circ_pitch, -self.profile_shift, 0.0)
      } else {
        dedendum(self.circ_pitch, self.clearance, self.profile_shift)
      }
  }

  /// The circle the involute flanks unwind from.
  fn base_radius(&self) -> f64 {
    self.pitch_radius()
      * cos(transverse_angle(self.pressure_angle, self.helical))
  }

  /// What a meshing rack would carve out of the flank, as a table from radius
  /// to the angle of the cut, running outward from its innermost point.
  fn undercut(&self, outer: f64, root: f64) -> Vec<V2> {
    let pitch_r = self.pitch_radius();
    let m = self.module();
    let ax = self.circ_pitch / 4.0 - m * tan(self.pressure_angle);
    let y = pitch_r - m + self.profile_shift * m;
    let start = ax.atan2(root).to_degrees();
    let cut: Vec<V2> = (0..)
      .map(|i| start - i as f64)
      .take_while(|a| *a >= -90.0)
      .map(|a| {
        let p = [-a.to_radians() * pitch_r + ax, y];
        [radius(p), theta(p) - a + 180.0 / self.teeth]
      })
      .filter(|p| p[0] < outer * 1.05)
      .collect();
    let innermost = cut
      .iter()
      .enumerate()
      .min_by(|a, b| a.1[0].total_cmp(&b.1[0]))
      .map_or(0, |(i, _)| i);
    cut[innermost..].to_vec()
  }

  /// One tooth pointing along +Y, from the middle of the valley on its left
  /// to the middle of the one on its right.
  pub fn tooth(&self) -> Vec<V2> {
    let m = self.module();
    let teeth = self.teeth;
    let clear = self.clearance.unwrap_or(0.25 * m);
    let outer = self.cut_radius();
    let pitch_r = self.pitch_radius();
    let base = self.base_radius();
    let root = self.root_radius();

    // Half the angle the tooth spans at the pitch circle.
    let thickness = m / cos(self.helical)
      * (PI / 2.0 + 2.0 * self.profile_shift * tan(self.pressure_angle))
      + if self.internal {
        self.backlash
      } else {
        -self.backlash
      };
    let half_tooth = (thickness / pitch_r / 2.0).to_degrees();

    // The involute, as tables between its radius and its angle.
    let involute: Vec<V2> = (0..)
      .map(|i| 5.0 * i as f64)
      .take_while(|a| *a <= outer / PI / base * 360.0)
      .map(|a| {
        let b = a.to_radians();
        let p = [cos(a) + b * sin(a), sin(a) - b * cos(a)];
        [base * radius(p), 90.0 - theta(p)]
      })
      .filter(|p| p[0] <= outer * 1.1)
      .collect();
    let by_angle: Vec<V2> = involute.iter().map(|p| [p[1], p[0]]).collect();
    let turn =
      half_tooth + lookup(base, &involute) - lookup(pitch_r, &involute);

    // A tooth whose flanks meet before the tip circle stops short of it.
    let tip = outer.min(lookup(90.0 - turn + 0.05 * 180.0 / teeth, &by_angle));
    let tip_angle = lookup(tip, &involute) + turn;

    let undercut = if self.internal {
      Vec::new()
    } else {
      self.undercut(outer, root)
    };
    // The flank's angle at a radius, and whether the undercut decided it.
    let flank = |r: f64| -> (f64, bool) {
      let a = lookup(r, &involute) + turn;
      match undercut.first() {
        Some(first) if r >= first[0] => {
          let cut = lookup(r, &undercut);
          (a.min(cut), a > cut)
        }
        _ => (a, false),
      }
    };

    let valley_edge = 90.0 + 180.0 / teeth;
    let mut undercut_top: f64 = 0.0;
    let mut half: Vec<V2> = Vec::new();
    for i in 0..=TOOTH_POINTS {
      let r = lerp(root, tip, i as f64 / TOOTH_POINTS as f64);
      let (a, cut) = flank(r);
      if a >= valley_edge {
        continue;
      }
      if cut {
        undercut_top = undercut_top.max(r);
      }
      let in_valley = if self.internal {
        r >= tip - clear
      } else {
        r <= root + clear
      };
      if !in_valley {
        half.push(polar(r, a));
      }
    }
    if !self.internal {
      let steps = ((tip_angle - 90.0) / 5.0).ceil().max(0.0) as usize;
      let step = (tip_angle - 90.0) / steps as f64;
      half.extend((0..steps).map(|i| polar(tip, tip_angle - i as f64 * step)));
    }
    let half = self.round_valley(dedup(half), tip, root, clear, half_tooth);
    let half = if undercut_top > 0.0 {
      strip_jaggies(&half, undercut_top)
    } else {
      half
    };

    let mirrored: Vec<V2> = half.iter().rev().map(|p| [-p[0], p[1]]).collect();
    let full = dedup([half, mirrored].concat());
    merge_collinear(&flatten(&resample(&lift(&full), TOOTH_POINTS, 30.0)))
  }

  /// Join the flank to the valley floor with a fillet.
  fn round_valley(
    &self,
    half: Vec<V2>,
    tip: f64,
    root: f64,
    clear: f64,
    half_tooth: f64,
  ) -> Vec<V2> {
    if half.len() < 2 {
      return half;
    }
    let floor_r = if self.internal { tip } else { root };
    let valley = (180.0 / self.teeth - half_tooth).to_radians() * floor_r;
    let r = clear.min(valley);

    let (flank, floor, at) = if self.internal {
      let n = half.len();
      (
        [half[n - 2], half[n - 1]],
        [[0.0, tip], [-1.0, tip]],
        half[n - 1],
      )
    } else {
      let turn = 180.0 / self.teeth;
      (
        [half[0], half[1]],
        [[0.0, root], [1.0, root]].map(|p| rotate(p, turn)),
        half[0],
      )
    };
    let Some(corner) = line_crossing(flank, floor) else {
      return half;
    };
    let arc = |from: V2, to: V2| {
      if r > 0.0 {
        corner_arc(8, r, [from, corner, to])
      } else {
        vec![corner]
      }
    };
    dedup(if self.internal {
      [half, arc(at, floor[0])].concat()
    } else {
      [arc(floor[0], at), half].concat()
    })
  }

  /// The whole outline, one tooth repeated round the gear. With `hide` teeth
  /// left out the outline closes through the centre.
  pub fn outline(&self, hide: usize, spin: f64) -> Vec<V2> {
    let tooth = self.tooth();
    let shown = (self.teeth as usize).saturating_sub(hide);
    let mut out = Vec::with_capacity(tooth.len() * shown + 1);
    for i in 0..shown {
      let ang = spin - i as f64 * 360.0 / self.teeth;
      out.extend(tooth.iter().map(|p| rotate(*p, ang)));
    }
    if hide > 0 {
      out.push([0.0, 0.0]);
    }
    crate::bosl::vnf::ccw(crate::bosl::shapes2d::dedup_closed(out))
  }
}

/// Where an undercut flank folds back over the valley's fillet, keep only the
/// points on the side of the metal.
fn strip_jaggies(path: &[V2], below: f64) -> Vec<V2> {
  let mut out = Vec::with_capacity(path.len());
  let mut i = 0;
  while let Some(p) = path.get(i) {
    if radius(*p) >= below {
      out.extend_from_slice(&path[i..]);
      break;
    }
    out.push(*p);
    let next = path[i + 1..]
      .iter()
      .filter(|q| radius(**q) < below)
      .map(|q| theta([q[0] - p[0], q[1] - p[1]]))
      .enumerate()
      .min_by(|a, b| a.1.total_cmp(&b.1))
      .map_or(0, |(j, _)| j);
    i += next + 1;
  }
  out
}

// ---------------------------------------------------------------------------
// The rack
// ---------------------------------------------------------------------------

/// A rack: a gear of infinite radius, so its flanks are straight.
#[derive(Clone, Debug)]
pub struct RackSpec {
  pub circ_pitch: f64,
  pub teeth: usize,
  pub pressure_angle: f64,
  pub clearance: Option<f64>,
  pub backlash: f64,
  pub helical: f64,
  pub profile_shift: f64,
  pub rounding: bool,
}

impl RackSpec {
  /// The distance between teeth along the rack, which a helix stretches.
  pub fn transverse_pitch(&self) -> f64 {
    self.circ_pitch / cos(self.helical)
  }

  pub fn addendum(&self) -> f64 {
    addendum(self.circ_pitch, self.profile_shift, 0.0)
  }

  pub fn dedendum(&self) -> f64 {
    dedendum(self.circ_pitch, self.clearance, self.profile_shift)
  }

  pub fn length(&self) -> f64 {
    self.teeth as f64 * self.transverse_pitch()
  }

  /// One tooth about the Y axis, with the pitch line at Y = 0.
  pub fn tooth(&self) -> Vec<V2> {
    let pitch = self.transverse_pitch();
    let m = module_of(self.circ_pitch);
    let lean = tan(transverse_angle(self.pressure_angle, self.helical));
    let (add, ded) = (self.addendum(), self.dedendum());
    let half = (pitch / PI
      * (PI / 2.0 + 2.0 * self.profile_shift * tan(self.pressure_angle))
      - self.backlash)
      / 2.0;

    let corners = [
      [-pitch / 2.0, -ded],
      [-half - ded * lean, -ded],
      [-half + add * lean, add],
      [half - add * lean, add],
      [half + ded * lean, -ded],
      [pitch / 2.0, -ded],
    ];
    if !self.rounding {
      return corners.to_vec();
    }
    let clear = self.clearance.unwrap_or(0.25 * m);
    let mut out = vec![corners[0]];
    for (i, r) in [clear, pitch / 16.0, pitch / 16.0, clear]
      .iter()
      .enumerate()
    {
      let corner = [corners[i], corners[i + 1], corners[i + 2]];
      if *r > 0.0 {
        out.extend(corner_arc(4, *r, corner));
      } else {
        out.push(corner[1]);
      }
    }
    out.push(corners[5]);
    out
  }

  /// All the teeth side by side, centred on the Y axis and left open along
  /// the bottom.
  pub fn teeth_path(&self) -> Vec<V2> {
    let tooth = self.tooth();
    let pitch = self.transverse_pitch();
    (0..self.teeth)
      .flat_map(|i| {
        let x = (i as f64 - (self.teeth as f64 - 1.0) / 2.0) * pitch;
        tooth.iter().map(move |p| [p[0] + x, p[1]])
      })
      .collect()
  }

  /// The closed outline of the rack, its base `bottom` below the pitch line.
  pub fn outline(&self, bottom: f64) -> Vec<V2> {
    let half = self.length() / 2.0;
    let mut path = vec![[-half, -bottom]];
    path.extend(self.teeth_path());
    path.push([half, -bottom]);
    crate::bosl::vnf::ccw(crate::bosl::shapes2d::dedup_closed(path))
  }
}

// ---------------------------------------------------------------------------
// Meshing
// ---------------------------------------------------------------------------

/// The involute function, of an angle in degrees.
pub fn involute_function(a: f64) -> f64 {
  tan(a) - a.to_radians()
}

/// The angle between `low` and `high` degrees whose involute function is
/// `value`, or `None` when there is none.
pub fn inverse_involute(value: f64, low: f64, high: f64) -> Option<f64> {
  let (mut low, mut high) = (low, high);
  if involute_function(low) > value || involute_function(high) < value {
    return None;
  }
  // The function only ever rises, so bisection cannot miss.
  for _ in 0..80 {
    let mid = (low + high) / 2.0;
    if involute_function(mid) < value {
      low = mid;
    } else {
      high = mid;
    }
  }
  Some((low + high) / 2.0)
}

#[cfg(test)]
mod tests {
  use super::*;

  fn gear(teeth: f64) -> GearSpec {
    GearSpec {
      circ_pitch: 2.0 * PI,
      teeth,
      pressure_angle: 20.0,
      clearance: None,
      backlash: 0.0,
      helical: 0.0,
      profile_shift: auto_profile_shift(teeth, 20.0, 0.0, None, false),
      shorten: 0.0,
      internal: false,
    }
  }

  fn crosses_itself(path: &[V2]) -> bool {
    let n = path.len();
    let side = |a: V2, b: V2, c: V2| {
      (b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0])
    };
    (0..n).any(|i| {
      (i + 2..n).any(|j| {
        if i == 0 && j == n - 1 {
          return false;
        }
        let (a, b) = (path[i], path[(i + 1) % n]);
        let (c, d) = (path[j], path[(j + 1) % n]);
        side(a, b, c) * side(a, b, d) < 0.0
          && side(c, d, a) * side(c, d, b) < 0.0
      })
    })
  }

  #[test]
  fn no_gear_outline_crosses_itself() {
    for teeth in [5.0, 8.0, 12.0, 17.0, 18.0, 20.0, 41.0] {
      let shifted = gear(teeth);
      let plain = GearSpec {
        profile_shift: 0.0,
        ..shifted.clone()
      };
      let ring = GearSpec {
        internal: true,
        ..plain.clone()
      };
      for spec in [shifted, plain, ring] {
        assert!(!crosses_itself(&spec.outline(0, 0.0)), "{spec:?}");
      }
    }
  }

  #[test]
  fn a_tooth_is_symmetric_and_reaches_from_the_root_to_the_tip() {
    let spec = gear(20.0);
    let tooth = spec.tooth();
    for (a, b) in tooth.iter().zip(tooth.iter().rev()) {
      assert!((a[0] + b[0]).abs() < 1e-6 && (a[1] - b[1]).abs() < 1e-6);
    }
    let radii: Vec<f64> = tooth.iter().map(|p| radius(*p)).collect();
    let max = radii.iter().copied().fold(0.0, f64::max);
    let min = radii.iter().copied().fold(f64::MAX, f64::min);
    assert!((max - 22.0).abs() < 1e-6, "{max}");
    assert!((min - 17.5).abs() < 0.02, "{min}");
  }

  #[test]
  fn a_tooth_is_half_a_pitch_wide_at_the_pitch_circle() {
    let spec = gear(30.0);
    let tooth = spec.tooth();
    let crossing = tooth
      .windows(2)
      .find(|w| radius(w[0]) < 30.0 && radius(w[1]) >= 30.0)
      .unwrap();
    let u = (30.0 - radius(crossing[0]))
      / (radius(crossing[1]) - radius(crossing[0]));
    let width =
      2.0 * (theta(crossing[0]) * (1.0 - u) + theta(crossing[1]) * u) - 180.0;
    assert!((width - 6.0).abs() < 0.05, "{width}");
  }

  #[test]
  fn lookup_holds_its_ends_and_takes_unsorted_keys() {
    let table = [[2.0, 20.0], [0.0, 0.0], [1.0, 10.0]];
    assert_eq!(lookup(-1.0, &table), 0.0);
    assert_eq!(lookup(1.5, &table), 15.0);
    assert_eq!(lookup(9.0, &table), 20.0);
  }

  #[test]
  fn resampling_keeps_the_ends_and_the_sharp_corners() {
    let path = [[0.0, 0.0, 0.0], [10.0, 0.0, 0.0], [10.0, 5.0, 0.0]];
    let out = resample(&path, 7, 30.0);
    assert_eq!(out.len(), 7);
    assert_eq!(out[0], path[0]);
    assert!(out.contains(&path[1]), "{out:?}");
    assert_eq!(out[6], path[2]);
  }

  #[test]
  fn the_involute_function_inverts() {
    let a = inverse_involute(involute_function(23.0), 1.0, 75.0).unwrap();
    assert!((a - 23.0).abs() < 1e-9, "{a}");
  }
}
