---
name: coscad
description: Use this skill whenever the user wants to write, edit, or convert .coscad files, or mentions CoScad, CoScad glyphs, or the CoScad compiler. CoScad is a glyph-based Haskell DSL with its own native geometry (STL, print beds, build plans, stress; .scad only as an export), covering solid primitives, booleans, transforms, and a bounding-box-based attachment/joining system. Use this instead of writing raw OpenSCAD when the user's project already uses CoScad, when they ask for CoScad specifically, or when a .coscad file is present/referenced. Do NOT use this for plain OpenSCAD/BOSL2 requests with no CoScad mention — write .scad directly for those.
license: N/A — project-internal tool, not third-party licensed software.
---

# CoScad

## What this is

CoScad is a small glyph-syntax language, implemented as a Haskell compiler
(`src/Coscad/*.hs`, CLI in `app/Main.hs`), that parses `.coscad` and
`.assemble` files and meshes them itself (its own tessellation plus the
pinned Manifold kernel) into `.stl`, packed beds, manifests, plan images and
stress reports; `.scad` is only an export. One variable, `main`, is the
rendered shape. Every other
variable is a named sub-expression you can reuse.

The compiler is available as a release binary or a source build.
Treat the `src/Coscad/` modules as the source of truth over this document if they
ever disagree; this file can drift, the compiler cannot.

## Backend choice and current status

Use the native pipeline: CoScad tessellation plus pinned Manifold and Clipper2.
OpenSCAD/BOSL2 are only relevant to `.scad` export or the independent test oracle.
`--backend=occt` is not implemented; `--backend=openscad` is rejected.

Keep Manifold for the current printing workflow. For backend reviews, first
identify a concrete missing capability or reproduce a slow/failing model.
Post-boolean edge fillets and analytic STEP interchange justify an optional
OCCT experiment; smoother meshes alone call for tessellation work first.
Do not claim a speed, robustness or print-quality gain without measurements.
Read `docs/2026-11-09-BACKEND-REVIEW.md` in the checkout for the recommendation
and acceptance gates; the older OCCT proposal contains historical assumptions.

## Assembly analysis

Use `coscad instances model.assemble [-o instances.json]` for qualified physical
leaf IDs, part-to-assembly and explicitly declared print transforms. Print quantity
does not define physical multiplicity. `coscad stress model.assemble --bonded
analysis.json` accepts explicit material and bounded rectangular region declarations
for experimental bonded Hex20 analysis. Geometric `fixed`/`mate` never imply
mechanical supports or bonds. Use the exact schema for orthogonal solids or
`coscad.assembly-sampled/1` for partial-cell stiffness, pressure loads and optional
compliant planar patches. Either takes up to 100000 cells and 1500000 reduced DOF
(about 10 GB; 775000 DOF measured 5 GB and two minutes). Both require rigid
placements and accept up to 32 bodies. Add `--preview` to inspect selected faces. A sampled load may give
`water_level_mm` (hydrostatic pressure below that height) instead of a force or pressure, and
`gravity_g` with a `density_g_cm3` on every body adds self-weight. In a part, `water FACE LEVEL`
and `gravity` are load lines beside `load`. The solve
uses multigrid; `"solver": "ssor"` in the analysis file selects symmetric Gauss-Seidel.
In the sampled schema a body may give its own `cell_mm` (a whole multiple of the smallest
in the file; a joint between two sizes ties the finer nodes to the coarser faces), and
`"printed": {"shell_mm", "infill_density"}` for solid walls around infill (infill
stiffness is density squared unless `infill_stiffness_fraction` says otherwise; an
assumption until measured). A bond with `stiffness_n_mm` (total, per world axis) or
`stiffness_n_mm3: {"normal", "shear"}` (per area) is a linear spring joint. `"probes"`
name regions whose mean displacement is reported, and `"calibrate": {"bond", "probe",
"axis", "target_mm"}` fits a spring joint to a measured deflection. See
`docs/2026-11-30-ASSEMBLY-FEA-STEPS.md`.
Read `docs/2026-11-10-ASSEMBLY-ANALYSIS-INTEGRATION.md` and its runnable shelf fixtures
before creating a configuration. Never infer slicer bed placement from print orientation.

## Before writing any .coscad

1. Get a `coscad` binary: a release download, or `cabal install
   exe:coscad --install-method=copy --installdir=bin` from the repo (GHC
   9.8 via ghcup; the pinned kernel is vendored under `third-party/` and
   cabal compiles it, so no other build tools are needed; see the README's
   macOS linker note if linking fails with a tapi "unknown architecture"
   error). Run `coscad doctor`
   first: it reports the linked kernel and renders a test part. Since
   1.6.0.0 OpenSCAD and BOSL2 are not needed.
2. `coscad stl file.coscad` → `file.stl` plus volume and bounds (and a
   `.scad` export beside it); `coscad file.coscad` → `file.scad` only, for
   people who continue in OpenSCAD (it includes `<BOSL2/std.scad>`).
   Errors carry `file:line:col` and quote the line; a kernel failure or an
   unsupported operation is an error, never a fallback.

## Core syntax rules

- One definition per line: `name = expression`.
- `main` must be defined — it's the only thing rendered.
- Forward references are fine; variables resolve by dependency, not by
  order. Circular references fail with a clear error.
- `//` line comments only, no block comments.
- Prefer spaced glyph + numeric arguments, e.g. `● 15` (sphere,
  radius 15). `●(15)` and `●15` also parse.
- Parens group sub-expressions: `χ 5 (● 3 ⊕ ◎ 2 10)`.
- All shapes are 3D solids or (for the small 2D set) profiles meant to be
  extruded — there's no 2D-only pipeline beyond that.

## Full glyph reference

### Basic shapes (native; also exportable to OpenSCAD)
| Glyph | Args | Meaning |
|---|---|---|
| `■ s` | size | cube s×s×s |
| `▬ x y z` | dims | rectangular box |
| `● r` | radius | sphere |
| `◎ r h` | radius height | cylinder |
| `▻ r h` | radius height | cone (tapers to 0) |
| `⎏ n r h` | sides radius height | n-sided prism |

### 2D profiles (extrude with `⮕`)
| Glyph | Args | Meaning |
|---|---|---|
| `△ r` | radius | triangle profile |
| `⬠ r` | radius | pentagon profile |
| `⭘ r` | radius | circle profile |

### Extended primitives (native; anchoring varies by shape)
| Glyph | Args | Meaning |
|---|---|---|
| `▣ x y z c` | dims, chamfer | cuboid, chamfer 0 = none |
| `◙ x y z r` | dims, rounding | cuboid, rounding 0 = none |
| `⌭ r h c` | radius height chamfer | centered cyl, chamfered ends |
| `⌽ r h r2` | radius height rounding | centered cyl, rounded ends |
| `xcyl r l` | radius length | cylinder along X axis |
| `ycyl r l` | radius length | cylinder along Y axis |
| `zcyl r l` | radius length | cylinder along Z axis |
| `⊚ or ir h` | outer-r inner-r height | tube |
| `frustum r1 r2 h` | bottom-r top-r height | truncated cone on the XY plane; r2 = 0 is a cone, r1 = r2 a cylinder |
| `pillar r h` | radius height | cylinder on the XY plane, z 0..h (the ◎ glyph) |
| `spike r h` | radius height | cone on the XY plane, point up (the ▻ glyph) |
| `block x y z` | dims | box, corner at the origin (the ■ and ▬ glyphs) |
| `prism n r h` | sides radius height | n-sided prism on the XY plane (the ⎏ glyph) |
| `poly x0 y0 ...` | point pairs | plain closed polygon (holes have no word) |
| `⏢ x1 y1 x2 y2 h` | base dims, top dims, height | prismoid |
| `◉ rmaj rmin` | major-r minor-r | torus |
| `⊿ x y z` | dims | wedge — right-angle triangular prism. **Profile is in the YZ plane, right angle at (−Y,−Z)**; rotate/mirror to reorient (see Gotchas) |

`xcyl`/`ycyl`/`zcyl` are keyword-style (lowercase word, not a glyph) —
matched so `xcyl2` etc. still parses as an ordinary variable name.

### Booleans (all left-associative, same precedence, chain freely)
| Glyph | Alt | Meaning |
|---|---|---|
| `⊕` | `⊛` | union |
| `⊖` | `⊝` | difference (left minus right) |
| `∩` | — | intersection |
| `⇓` | — | convex hull |
| `⊞` | — | minkowski sum |
| `↯` | — | offset (offsets left by the right operand's characteristic radius — sphere/cylinder radius or 2D-profile radius) |

### Transforms (apply to the *next* primary expression only — wrap
multi-step chains in parens if precedence bites)
| Glyph | Args | Meaning |
|---|---|---|
| `χ d shape` | distance | translate X |
| `ψ d shape` | distance | translate Y |
| `ζ d shape` | distance | translate Z |
| `θ deg shape` | degrees | rotate about X |
| `ϕ deg shape` | degrees | rotate about Y |
| `ω deg shape` | degrees | rotate about Z |
| `⬈ sx sy sz shape` | scale factors | non-uniform scale |
| `⇋ nx ny nz shape` | plane normal | mirror across plane through origin |
| `⮕ h shape` | height | linear_extrude a 2D profile |
| `⚓ anchor shape` | anchor vector | re-origin shape at its own anchor point |

### Attachment / joining (see below for the model)
| Glyph | Form | Meaning |
|---|---|---|
| `⌖` | `parent ⌖ anchor child` | position: translate child so its opposite anchor meets parent's anchor point |
| `⋈` | `parent ⋈ anchor child` | attach: rotate child's +Z to point along anchor, then mate its bottom face there |

Anchor vectors: `top bot lft rt fwd bak ctr` (aliases `up`/`down`/
`left`/`right`/`front`/`back`/`center` also work), combinable with `+`,
e.g. `top+rt` for a top-right edge. `⌖`/`⋈` bind tighter than the
boolean ops, so `a ⌖ top b ⊕ c` parses as `(a ⌖ top b) ⊕ c`.

## The attachment model — how it actually works

BOSL2's real `attach()` only works on attachable modules, so a union or
difference can't be a parent or child. CoScad sidesteps this: anchors
are computed **in the Haskell compiler**, from the axis-aligned
bounding box of the *fully resolved* shape tree (unions merge boxes,
diffs keep the positive's box, hulls/minkowski propagate through,
rotations transform the 8 corners). `⌖`/`⋈`/`⚓` are desugared into
plain `translate`/`rotate` before native meshing or OpenSCAD export — so the
generated `.scad` never contains BOSL2 attachment calls, and *any*
CoScad expression, including composites you built with `⊕`/`⊖`, has
usable anchors and can be attached to again.

Practical consequence: anchors on a composite are **bounding-box**
anchors, not surface anchors. `(L_shaped_bracket) ⋈ bak stud` anchors
at the bbox's back face at bbox mid-height, which may be empty air on
an irregular shape. When that matters, attach to the sub-part *before*
unioning it into the composite, or nudge afterward with `χ`/`ψ`/`ζ`.

### Numbers and lofts
- `w = 20` is a numeric binding; arithmetic is `+ - * /` with parens.
  In argument position use one atom: `box w (w / 2) t`, `χ -r part`.
  Unary minus must touch its operand there: `-2`, not `- 2`. Use
  `(w - 2)` for subtraction. Non-finite bindings/arguments are errors.
- Active shape/prefix-transform keywords cannot be definition names;
  pipeline-only and anchor words (`x`, `top`) can still be bindings.
- Anchor combinations take at most one direction per axis. Repeated
  aliases (`top+up`), opposites (`lft+rt`), or `ctr+top` are errors;
  `ctr` alone is valid.
- `loft z0 p0 z1 p1 ...` / `p0 |> loft z1 p1` skins 2D profiles
  at finite, strictly increasing heights (no equal or descending Z values)
  with native tessellation matching BOSL2 `skin()` correspondence: `method="reindex"` when all profiles share a
  vertex count (fast), `method="distance"` otherwise (fine for a
  100-gon vs a triangle; ~30 s for two mismatched 100-gons — avoid).
  Profiles: single outlines only — `⭘ △ ⬠ ✎` and their in-plane
  transforms; native offsets inside loft profiles are unsupported, as are
  profile booleans, `ζ`, and `θ`/`ϕ`.
- Box dimensions, primitive heights, and non-tapered radii must be finite
  and positive. A frustum may have one zero-radius end. Tube inner
  radius may be zero, but must be smaller than its outer radius. Prismoids
  may taper to a zero-sized apex. Prism side counts must be whole numbers
  from 3 to 4096; fractional counts are errors, not rounded.
- Scale factors must be nonzero on the shape's axes; negative factors are
  valid reflections. Z scale may be zero for a 2D profile. Mirror normals
  must be nonzero. Overflowing geometry bounds are compile errors.

## Known gotchas (verified by hand, worth re-checking after any edit)

- **2D/3D mismatches are compile errors** (since the dimensionality
  pass): `⮕ h (● r)` (extruding a solid), `■ 10 ↯ ● 2` (offsetting a
  solid), `⭘ 3 ⊕ ■ 2` (profile unioned with a solid), or a 2D `main`
  all fail with `file:line:col: in '<name>': ...`. Use `⭘`/`△`/`⬠`/`✎`
  for anything you extrude or offset.

- **`⊿` wedge orientation**: profile is in the YZ plane, not XZ — a
  bare `⊿ x y z` has its right-angle edge along Y at -Y,-Z. Confirmed
  by rendering a solo wedge and checking its computed
  centroid offset before trusting an assumed orientation in a
  composite. Get this wrong and volumes silently come out ~5-10% off
  with no error — always sanity-check volume/bounds after using `⊿`.
- **Chamfer/rounding limits are compile checked**: values must be
  non-negative. On `▣`/`◙`, the maximum is half the smallest box
  dimension; on `⌭`/`⌽`, it is the smaller of the radius and half the
  height. Equality is allowed and zero disables the feature. A 2.5 mm
  panel with rounding 2 is rejected; use at most 1.25 mm.
- **`ζ` vs `ψ`**: easy to mistype/misremember since both are
  translate-family glyphs on nearby axes — `ψ` is Y, `ζ` is Z. (This
  was actually swapped once in an earlier version of Lib.hs and
  produced two Y-translates; if edits to Lib.hs are ever needed,
  re-verify `Tz`/`Ty` map to `ζ`/`ψ` correctly, not by naming
  convention alone.)
- **No per-edge chamfer/rounding.** `▣`/`◙` chamfer or round *all*
  edges uniformly; there's no way to chamfer just one edge in the
  current language. Model the feature explicitly or identify it as a reason
  for an optional OCCT experiment. Editing exported `.scad` does not change
  CoScad's native geometry or manufacturing outputs.
- **`↯` offset value** comes from the *right* operand's one
  characteristic radius: a sphere or cylinder's radius, a 2D profile's
  radius, also `cyl`/`zcyl`/`xcyl`/`ycyl`/`tube`/`cone`/`prism`.
  Anything else is a parse error naming the fix (there is no default) —
  so `shape ↯ (● 2)` offsets by 2, and `shape ↯ (■ 2)` is rejected
  instead of silently offsetting by 1. Use a radius carrier as the
  right operand of `↯`, never a cube/rectangle.

## Pipelines and topological modelling

`|>` pipelines with word stages (`x`, `rotz`, `extrude`, `add`, `cut`,
`at`, `on`, `cutat`, ...) coexist with the glyphs; a line starting with
`|>` continues the previous definition. Full table in
docs/2025-07-14-LANGEXTENSION.md; the topological methodology (anchors, offsets,
and why features must be anchored to stable corner datums, not
composite centers) is in docs/2026-07-24-TOPOLOGICAL.md — read it before writing
anchor-relative models.

Critical semantics: `at`/`on` mate the CHILD'S OPPOSITE anchor to the
parent anchor (stacking); `cutat` CENTERS the cutter at the anchor
point. Confusing the two shifts geometry by half the child's size.

New authoring helpers: `|> datum name ref [dx dy dz]` saves a named point;
`@name` selects it in `|> anchor` and
`child |> place parent target own [dx dy dz]`. `place` returns only the
translated child and takes explicit parent/child points, useful for cutters
against a separate construction datum. Named points follow transforms and
survive Boolean cuts; duplicated names after copies/unions are ambiguous.
They are points, not oriented mating frames. `|> grid n m pitch_x pitch_y`
unions a rectangular grid starting at the original, with whole positive
counts and a 10000 expanded-primitive budget (nested grids included).
`|> hull` hulls the complete group; binary `|> hull child` still works.
See `docs/2025-07-14-LANGEXTENSION.md` for complete semantics and
`examples/topological/datum-plate.coscad` for a mounting grid whose saved
datum is unaffected by an asymmetric ear.

## .assemble and coscad next

Oriented interfaces: `|> frame name ref normal up [dx dy dz]` saves an
outward +Z normal and projected in-plane +Y up direction on a 3D solid.
`child |> mate parent @target @own [roll gap]` returns only the rigidly
placed child; normals oppose, up agrees at zero roll, and positive gap moves
along the parent's outward normal. Roll and gap default to zero; supply both
when present. Frames share the datum namespace; a point datum has no axes.
Mirrored/skewed frames must be redefined after the geometry transform.

Rigid `.assemble` constraints: use `fixed root [x y z rx ry rz]` and
`mate child @own parent @target [roll=degrees gap=mm]` instead of `asm =`.
Each physical instance needs its own part alias with ×0 or ×1. Components
need fixed roots; consistent loops work, conflicting or floating graphs fail.
The checker and planner use the solved poses. Mates do not add hardware or
precedence; retain explicit fastener declarations and run `coscad check`.
See `docs/2025-07-14-LANGEXTENSION.md` and `examples/assemble/constraints/`.

`.assemble` = separate physical parts (recursive refs, `×N` counts,
`×0` assembly-only, `▽anchor` print orientation, key=value hints).
`coscad foo.assemble` = design outputs; `coscad next foo.assemble` =
per-bed STLs + slice-once/stamp-many manifest, with automatic FFF
orientation search for undeclared parts. Details and limitations in
docs/2026-07-24-MANUFACTURING.md. Bed layout: `plate … layout=NAME` or
`--layout=NAME` on either stage, one of `shelf` (default), `compact`,
`removable`, `elegant`; see docs/2026-11-30-BED-LAYOUTS.md. Everything runs headless; no display is
needed for meshes or images.

- **Anchoring class of traps.** BOSL2 defaults differ per shape:
  `prismoid` is bottom-anchored upstream (CoScad now forces
  `anchor=CENTER` in codegen so the bbox engine is honest — keep it
  that way if editing Codegen), and plain-OpenSCAD glyph shapes
  (`■ ◎`...) are corner/bottom-anchored while the BOSL2/word family is
  centered. When adding a shape, verify its real anchoring by
  rendering it solo and checking mesh bounds before trusting bbox math.
- **Rotations are about the origin.** `ω 15 (χ 7 cutter)` pulls the
  cutter toward the origin as it rotates — this once silently shaved
  off a part's retention lips. For rotated features near other
  geometry, verify with a section/occupancy probe, or restructure to
  axis-aligned cuts.
- **Stable datums for anchor-relative features.** A composite's center
  or far-face anchor moves when distant geometry changes; a 0.33 mm
  drift once consumed an entire M4 clearance. Anchor to the adjacent
  corner/edge (`lft+fwd`-style) of the geometry the feature belongs to.
- **Timid bezier concavities vanish.** Cubic segments interpolate only
  endpoints; a hook/notch needs the path to genuinely double back with
  its endpoints, not just interior control pulls. Design 2D outlines
  with an occupancy-grid raster loop (sample the curve in Python,
  print '#'/'.') before compiling.

## Workflow: verify, don't eyeball

Rendered preview images of small/thin features are frequently
ambiguous or fail to load in-session. The reliable verification loop:

```bash
coscad stl file.coscad -o file.stl         # native mesh; prints volume + bounds
python3 -c "
import trimesh
m = trimesh.load('file.stl')
print('watertight:', m.is_watertight)
print('volume:', m.volume, '| bounds:', m.bounds.round(2).tolist())
"
```

- If mesh validation fails, inspect topology, connected bodies, degenerate
  geometry and the kernel diagnostic. Do not assume coplanarity is the cause
  or apply a blanket dimensional nudge; any overlap must preserve design fit.
- Cross-check volume/bounds against hand-calculated expectations
  (stack heights should sum, symmetric parts should have zero
  centroid offset on the symmetry axes, etc.) — this is what catches
  wrong-axis mistakes like the wedge orientation issue above.
- For comparing two versions of "the same part" (e.g. hand-written
  BOSL2 vs. CoScad output), a boolean symmetric difference
  (`difference(){A;B;} `+`difference(){B;A;}`, with bounds and volume as additional checks) is a strong equivalence check — near-zero
  residual volume confirms they're the same solid, not just
  similar-looking.
- Use `coscad check` for assembly interference/clearance checks and native
  mesh booleans for custom probes. Distinguish a successful empty intersection
  from a kernel error or missing output; never reuse a stale result file.
- For fit/tolerance parts (jigs, channels, slots), render the part
  intersected with a nominal mating solid (expect ~0 interference
  volume) and again with that solid shifted by the tolerance amount
  (expect nonzero interference) — confirms the fit is neither too
  loose nor colliding, without needing to physically print it first.

## Style conventions worth following

- Give named intermediate variables real names (`plate`, `web`,
  `m5_hole`) rather than inlining everything into `main` — matches
  existing project files and keeps diffs/edits localized.
- Comment nonobvious dimensions inline, especially anything derived
  from a real-world constraint (rail slot centerlines, tolerance
  values, screw clearance diameters) so the reasoning survives edits.
- Prefer the BOSL2-shape glyphs (`▣`/`◙`/`⌭`/`⌽`/`xcyl` etc.) over the
  plain-OpenSCAD ones (`■`/`◎`) whenever chamfer, rounding, or
  axis-aligned cylinders are relevant — mixing both is fine, but
  use these native extended primitives for mechanical/printable parts since
  they carry more useful parameters.
