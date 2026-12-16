//! Copy the part of BOSL2 that LuaCAD evaluates into `crates/luacad/bosl2`,
//! and write `src/bosl/upstream_data.rs`, which embeds it.
//!
//! ```sh
//! cargo run --package luacad --example vendor_bosl2 -- path/to/BOSL2
//! ```
//!
//! (`make vendor-bosl2` runs this against the BOSL2 checkout OpenSCAD uses.)
//!
//! Which files are needed follows from the parts listed in
//! `luacad::bosl::upstream`. Comments, which are most of BOSL2, and
//! indentation are left out: the files are compiled into every binary.

use std::collections::BTreeMap;
use std::fmt::Write as _;
use std::path::{Path, PathBuf};

use luacad::bosl::upstream::{FUNCTIONS, PARTS};
use openrscad_syntax::ast::Stmt;

/// Drop comments, indentation and blank lines, leaving strings alone.
fn strip(source: &str) -> String {
  let mut out = String::with_capacity(source.len() / 3);
  let mut chars = source.chars().peekable();
  while let Some(c) = chars.next() {
    match c {
      '"' => {
        out.push(c);
        while let Some(c) = chars.next() {
          out.push(c);
          match c {
            '\\' => out.extend(chars.next()),
            '"' => break,
            _ => {}
          }
        }
      }
      '/' if chars.peek() == Some(&'/') => {
        while chars.next_if(|c| *c != '\n').is_some() {}
      }
      '/' if chars.peek() == Some(&'*') => {
        chars.next();
        let mut last = ' ';
        for c in chars.by_ref() {
          if last == '*' && c == '/' {
            break;
          }
          last = c;
        }
        // What the comment separated stays separate.
        out.push(' ');
      }
      _ => out.push(c),
    }
  }
  let mut lines: String = out
    .lines()
    .map(str::trim)
    .filter(|line| !line.is_empty())
    .collect::<Vec<_>>()
    .join("\n");
  lines.push('\n');
  lines
}

fn collect(dir: &Path, name: &str, files: &mut BTreeMap<String, String>) {
  if files.contains_key(name) {
    return;
  }
  let path = dir.join(name);
  let source = std::fs::read_to_string(&path)
    .unwrap_or_else(|e| panic!("reading {}: {e}", path.display()));
  let source = strip(&source);
  let program = openrscad_syntax::parse(&source)
    .unwrap_or_else(|e| panic!("parsing {name}: {}", e.message));
  files.insert(name.to_string(), source);
  for stmt in &program {
    if let Stmt::Include { path } | Stmt::Use { path } = &stmt.node {
      collect(dir, path.trim_start_matches("BOSL2/"), files);
    }
  }
}

/// Whether a file, or one it includes itself, reads `$slop`.
fn reads_slop(name: &str, files: &BTreeMap<String, String>) -> bool {
  let source = &files[name];
  source.contains("get_slop")
    || source.lines().any(|line| {
      line
        .strip_prefix("include")
        .and_then(|rest| rest.trim().strip_prefix('<'))
        .and_then(|rest| rest.split_once('>'))
        .is_some_and(|(file, _)| reads_slop(file, files))
    })
}

fn main() {
  let Some(bosl2) = std::env::args().nth(1).map(PathBuf::from) else {
    eprintln!("usage: vendor_bosl2 <BOSL2 checkout>");
    std::process::exit(2);
  };
  let root = Path::new(env!("CARGO_MANIFEST_DIR"));

  let mut files = BTreeMap::new();
  collect(&bosl2, "std.scad", &mut files);
  let listed = PARTS
    .iter()
    .flat_map(|(file, parts)| parts.iter().map(move |(name, _)| (*file, *name)))
    .chain(
      FUNCTIONS
        .iter()
        .flat_map(|(file, names)| names.iter().map(move |n| (*file, *n))),
    );
  for (file, _) in listed.clone() {
    collect(&bosl2, file, &mut files);
  }

  let target = root.join("bosl2");
  for entry in std::fs::read_dir(&target).into_iter().flatten().flatten() {
    if entry.path().extension().is_some_and(|e| e == "scad") {
      std::fs::remove_file(entry.path()).expect("removing an old file");
    }
  }
  std::fs::create_dir_all(&target).expect("creating the directory");
  for (name, source) in &files {
    std::fs::write(target.join(name), source).expect("writing a file");
  }
  std::fs::copy(bosl2.join("LICENSE"), target.join("LICENSE"))
    .expect("copying the license");

  let mut out = String::from(
    "//! Written by `make vendor-bosl2` from BOSL2's sources. Do not edit.\n\n\
     /// BOSL2's files, without their comments.\n\
     pub const FILES: &[(&str, &str)] = &[\n",
  );
  for name in files.keys() {
    let _ =
      writeln!(out, "  (\"{name}\", include_str!(\"../../bosl2/{name}\")),");
  }
  out.push_str(
    "];\n\n\
     /// The parameters of everything in [`super::PARTS`] and\n\
     /// [`super::FUNCTIONS`], in BOSL2's order.\n\
     /// `slop` is BOSL2's `$slop`, listed where the part's file reads it.\n\
     pub const PARAMS: &[(&str, &[&str])] = &[\n",
  );
  for (file, part) in listed {
    let program = openrscad_syntax::parse(&files[file]).expect("parsed before");
    let is_function = FUNCTIONS.iter().any(|(_, names)| names.contains(&part));
    let mut params: Vec<&str> = program
      .iter()
      .find_map(|stmt| match &stmt.node {
        Stmt::ModuleDef { name, params, .. } if !is_function => {
          (name == part).then_some(params)
        }
        Stmt::FunctionDef { name, params, .. } if is_function => {
          (name == part).then_some(params)
        }
        _ => None,
      })
      .unwrap_or_else(|| panic!("{file} does not define {part}()"))
      .iter()
      .map(|p| p.name.as_str())
      .filter(|name| !name.starts_with(['_', '$']))
      .collect();
    if !is_function && reads_slop(file, &files) && !params.contains(&"slop") {
      params.push("slop");
    }
    let _ = writeln!(out, "  (\"{part}\", &{params:?}),");
  }
  out.push_str("];\n");
  let data = root.join("src/bosl/upstream_data.rs");
  std::fs::write(&data, out).expect("writing upstream_data.rs");

  let bytes: usize = files.values().map(String::len).sum();
  println!("{} files, {} KB", files.len(), bytes / 1024);
}
