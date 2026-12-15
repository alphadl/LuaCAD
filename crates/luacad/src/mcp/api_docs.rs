//! Lookup in the API definitions LuaCAD ships for editors.
//!
//! `types/luacad.lua` and `types/bosl.lua` describe every function LuaCAD
//! defines and are kept in step with the code by `cargo test`, which makes
//! them the reference to hand to a model that has never seen the API. At
//! more than a megabyte they cannot be handed over whole, so this splits
//! them into entries and finds the ones a query asks for.

use std::collections::BTreeSet;
use std::sync::LazyLock;

use crate::lua_types::{BOSL_TYPES, LUACAD_TYPES};

/// How many search hits are listed before asking for a narrower query.
const MAX_HITS: usize = 40;

/// Signatures longer than this are cut down to the name in lists.
const MAX_LISTED_SIGNATURE: usize = 60;

/// Up to this many search hits are shown in full instead of as a list.
const MAX_FULL_HITS: usize = 3;

/// A documented function, constant or type.
struct Entry {
  /// As written in a script: `cube`, `Solid:translate`, `bosl.cuboid`.
  name: String,
  /// The declaration without its `function` keyword: `cube(size)`.
  signature: String,
  /// The whole block, without the comment markers.
  text: String,
  /// A `---@class` or `---@alias` rather than something to call. These are
  /// shown along with the functions that take them, not listed themselves.
  is_type: bool,
}

impl Entry {
  fn parse(block: &str) -> Option<Entry> {
    let declaration =
      block.lines().rfind(|l| !l.starts_with("--")).unwrap_or("");
    let text = block
      .lines()
      .filter(|l| !l.starts_with("---@meta"))
      .map(|l| l.strip_prefix("---").unwrap_or(l).trim_end())
      .map(|l| l.strip_suffix(" end").unwrap_or(l))
      .collect::<Vec<_>>()
      .join("\n");

    if let Some(function) = declaration.strip_prefix("function ") {
      let signature = function.strip_suffix(" end").unwrap_or(function);
      let name = signature.split('(').next()?;
      return Some(Entry {
        name: name.to_string(),
        signature: signature.to_string(),
        text,
        is_type: false,
      });
    }

    // `local Solid = {}` only gives the methods something to hang on to; the
    // class in the comment above it is the entry.
    let type_name = block.lines().find_map(|l| {
      let rest = l
        .strip_prefix("---@class ")
        .or_else(|| l.strip_prefix("---@alias "))?;
      rest.split([' ', ':']).next()
    });
    if let Some((name, _)) = declaration.split_once(" = ")
      && !declaration.starts_with("local ")
    {
      return Some(Entry {
        name: name.to_string(),
        signature: name.to_string(),
        text,
        is_type: false,
      });
    }
    type_name.map(|name| Entry {
      name: name.to_string(),
      signature: name.to_string(),
      text,
      is_type: true,
    })
  }

  /// The name without the table or class it belongs to.
  fn short_name(&self) -> &str {
    self.name.rsplit(['.', ':']).next().unwrap_or(&self.name)
  }

  /// The first line of the description.
  fn summary(&self) -> &str {
    self
      .text
      .lines()
      .next()
      .filter(|l| !l.starts_with('@') && !l.starts_with("function "))
      .unwrap_or("")
  }

  /// One line for a list. Some BOSL2 functions take thirty parameters, which
  /// are left to the full documentation.
  fn list_item(&self) -> String {
    let signature = if self.signature.len() > MAX_LISTED_SIGNATURE {
      format!("{}(…)", self.name)
    } else {
      self.signature.clone()
    };
    match self.summary() {
      "" => signature,
      summary => format!("{signature} — {summary}"),
    }
  }
}

static CORE: LazyLock<Vec<Entry>> = LazyLock::new(|| parse(LUACAD_TYPES));
static BOSL: LazyLock<Vec<Entry>> = LazyLock::new(|| parse(BOSL_TYPES));

fn parse(source: &str) -> Vec<Entry> {
  // Git may have checked the definitions out with Windows line endings.
  source
    .replace("\r\n", "\n")
    .split("\n\n")
    .filter_map(Entry::parse)
    .collect()
}

fn entries() -> impl Iterator<Item = &'static Entry> {
  CORE.iter().chain(BOSL.iter())
}

/// Answer `query`: the full documentation of the function it names, or a
/// list of the entries that mention all of its words. Without a query, an
/// overview of everything outside of `bosl`.
pub fn lookup(query: Option<&str>) -> String {
  let query = query.unwrap_or("").trim().trim_end_matches("()");
  if query.is_empty() {
    return overview();
  }

  // `cube` is the global; `bosl.cube` takes the whole name. `translate` is
  // only ever a method, so there the part after the class has to do.
  let mut named: Vec<_> = entries()
    .filter(|e| e.name.eq_ignore_ascii_case(query))
    .collect();
  if named.is_empty() {
    named = entries()
      .filter(|e| !e.is_type && e.short_name().eq_ignore_ascii_case(query))
      .collect();
  }
  if !named.is_empty() {
    return full_docs(&named);
  }

  let terms: Vec<String> =
    query.split_whitespace().map(str::to_lowercase).collect();
  let contains_all = |text: &str| {
    let text = text.to_lowercase();
    terms.iter().all(|term| text.contains(term))
  };
  let (by_name, others): (Vec<_>, Vec<_>) = entries()
    .filter(|e| !e.is_type)
    .partition(|e| contains_all(&e.name));
  let hits: Vec<_> = by_name
    .into_iter()
    .chain(others.into_iter().filter(|e| contains_all(&e.text)))
    .collect();

  match hits.len() {
    0 => format!(
      "Nothing in the LuaCAD API matches '{query}'. Try a single, more \
       general word, or leave the query out for an overview."
    ),
    1..=MAX_FULL_HITS => full_docs(&hits),
    count => {
      let mut out = format!(
        "{count} entries match '{query}'. Query one by name for its full \
         documentation.\n\n"
      );
      for entry in hits.iter().take(MAX_HITS) {
        out += &format!("{}\n", entry.list_item());
      }
      if count > MAX_HITS {
        out += &format!("… and {} more\n", count - MAX_HITS);
      }
      out
    }
  }
}

fn overview() -> String {
  let mut out = String::from(
    "LuaCAD's globals and the methods of solids, sketches and vectors. \
     Query one by name for its full documentation.\n\n",
  );
  for entry in CORE.iter().filter(|e| !e.is_type) {
    out += &format!("{}\n", entry.list_item());
  }
  out += &format!(
    "\nThe `bosl` table adds {} more functions and constants: rounded and \
     chamfered shapes, gears, threads, screws, sweeps, attachments, … \
     Search them by keyword, e.g. 'gear' or 'rounding'.\n",
    BOSL.iter().filter(|e| !e.is_type).count()
  );
  out
}

/// The documentation of `found`, followed by the argument tables and other
/// types it refers to.
fn full_docs(found: &[&Entry]) -> String {
  let mut texts: Vec<&str> = found.iter().map(|e| e.text.as_str()).collect();
  let mut shown: BTreeSet<&str> =
    found.iter().map(|e| e.name.as_str()).collect();

  // `texts` grows while it is walked, as types refer to further types.
  let mut next = 0;
  while next < texts.len() {
    let text = texts[next];
    for entry in entries().filter(|e| e.is_type) {
      // What a solid or a sketch is belongs in the overview; repeating it
      // under every function that returns one would be noise.
      let is_shape = entry.text.contains("\nlocal ");
      if !is_shape
        && !shown.contains(entry.name.as_str())
        && mentions(text, &entry.name)
      {
        shown.insert(&entry.name);
        texts.push(&entry.text);
      }
    }
    next += 1;
  }
  texts.join("\n\n")
}

/// Whether `text` contains `name` as a whole, not as part of a longer name.
fn mentions(text: &str, name: &str) -> bool {
  let part_of_name = |c: char| c.is_ascii_alphanumeric() || c == '_';
  text.match_indices(name).any(|(start, _)| {
    let after = &text[start + name.len()..];
    let continues = after.starts_with(part_of_name)
      || after
        .strip_prefix('.')
        .is_some_and(|rest| rest.starts_with(part_of_name));
    !text[..start].ends_with(part_of_name) && !continues
  })
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn a_function_comes_with_its_argument_table() {
    let docs = lookup(Some("bosl.cuboid"));
    assert!(docs.contains("function bosl.cuboid(args)"), "{docs}");
    assert!(docs.contains("@class bosl.cuboid.args"), "{docs}");
    assert!(docs.contains("@field rounding?"), "{docs}");
    assert!(docs.contains("@class bosl.shape_args"), "{docs}");
  }

  #[test]
  fn types_are_followed_to_the_types_they_use() {
    let docs = lookup(Some("Solid:material"));
    assert!(docs.contains("@class luacad.MaterialOptions"), "{docs}");
    assert!(docs.contains("@alias luacad.MaterialName"), "{docs}");
    assert!(!docs.contains("local Solid"), "{docs}");
  }

  #[test]
  fn a_bare_method_name_finds_every_class_that_has_it() {
    let docs = lookup(Some("translate()"));
    assert!(docs.contains("function Solid:translate"), "{docs}");
    assert!(docs.contains("function Sketch:translate"), "{docs}");
  }

  #[test]
  fn a_whole_name_wins_over_a_partial_one() {
    let docs = lookup(Some("cube"));
    assert!(docs.contains("function cube(size)"), "{docs}");
    assert!(!docs.contains("bosl.cube"), "{docs}");
  }

  #[test]
  fn a_keyword_lists_name_matches_first() {
    let docs = lookup(Some("gear"));
    assert!(docs.contains("bosl.spur_gear(…) — "), "{docs}");
    let first = docs.lines().nth(2).unwrap();
    assert!(first.contains("gear"), "{first}");
  }

  #[test]
  fn no_query_gives_the_overview() {
    let docs = lookup(None);
    assert!(docs.contains("cube(size) — A box."), "{docs}");
    assert!(docs.contains("Solid:translate(x, y, z)"), "{docs}");
    assert!(!docs.contains("bosl.cuboid"), "{docs}");
  }

  #[test]
  fn a_miss_says_so() {
    assert!(lookup(Some("flux capacitor")).contains("Nothing"));
  }
}
