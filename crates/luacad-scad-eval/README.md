# luacad-scad-eval

Evaluator for the OpenSCAD language, used by `luacad` to open `.scad` files.

## Provenance

Vendored from [OpenRSCAD](https://github.com/matthova/openrscad), crate
`openrscad-eval`, at commit `a08461511ebd4c315be8b5cd83702187fbd0878e`. Upstream is a clean-room reimplementation
of the OpenSCAD language — its grammar was reconstructed from public
documentation and black-box observation of the OpenSCAD CLI, with no OpenSCAD
(GPL) source consulted.

The code is vendored rather than depended on because the upstream crates are not
published to crates.io, and a git dependency would make `luacad` itself
unpublishable. This mirrors what `luacad-manifold-sys` and `luacad-prime-core`
already do.

Dependent crates rename this package back to its upstream name:

```toml
openrscad-eval = { package = "luacad-scad-eval", path = "../luacad-scad-eval" }
```

so the vendored sources keep their `openrscad_eval::` paths and stay diffable
against upstream. **Fix bugs upstream first where you can**, then re-vendor.

## Divergence from upstream

- `src/text.rs` no longer bundles the twelve Liberation faces (4 MB of TTFs).
  LuaCAD's own `text()` is system-font-only, so both paths resolve fonts the
  same way. Upstream's byte-for-byte glyph match with OpenSCAD does not carry
  over.
- Fixes that BOSL2 needs, each checked against OpenSCAD 2026.03:
  - A module defined by the script or a library hides the builtin of that name.
  - A `use`d file starts from an empty scope, not from the using file's.
  - `sin`, `cos` and `tan` are exact at multiples of 30 and 45 degrees, and
    their inverses give whole degrees where OpenSCAD's do.
  - Vectors of unequal length add up to the shorter one, and a number can be
    divided by a vector.
  - `rotate_extrude` without an angle starts at 180 degrees.
- `eval_variable()` returns the value of a top-level variable.

## License

Apache-2.0 OR MIT, as upstream. See `LICENSE-APACHE` and `LICENSE-MIT`.
Note that `luacad` as a whole remains AGPL-3.0-or-later.
