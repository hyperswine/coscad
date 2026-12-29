# CoScad reference

Kind: **living reference** for CoScad 2.0.0.0. It is kept current, never superseded.
It says *what* each command, construct and API is. The reasons behind the 2.0 shape are in
[2026-12-14-V2-INTENT](2026-12-14-V2-INTENT.md). What 2.0 promises to keep stable is in
[2026-12-14-V2-RELEASE-CRITERIA](2026-12-14-V2-RELEASE-CRITERIA.md). The longer living
pages hold the detail and are linked from each section.

Contents:

1. [Command line](#1-command-line)
2. [Language](#2-language)
3. [Public Haskell API](#3-public-haskell-api)
4. [External tools, directories and environment variables](#4-external-tools-directories-and-environment-variables)

## 1. Command line

`coscad <command> [arguments] [options]`. The full text of each command's options is in
`coscad <command> --help` and in `man coscad`. This section summarises them.

### Rules every command follows

- **Every invocation names a command.** A bare file (`coscad part.coscad`) is an error that
  names the command to use instead.
- **Options go anywhere.** They may come before, between or after the files.
- **Option values:** `--flag VALUE` and `--flag=VALUE` are the same. `--at X Y` also accepts
  `--at=X,Y`. `-o` is short for `--output`.
- **Strict options.** An option may be given once. An unknown option, a missing value, or a
  value given to a switch is an error on every command.
- `--` ends the options, so a file named `-x` can follow it. A negative number such as `-20`
  is an argument, not an option.
- **Help.** `-h` or `--help` anywhere, or `coscad help <command>`, prints that command's
  help and exits 0. `coscad --help` prints the overview and the language cheat sheet.
  `coscad --version` (also `-V` and `version`) prints the version.
- **Exit status:**
  - **0** ok.
  - **1** could not run: usage, a missing file, a syntax or geometry error, a kernel
    failure, an unknown instance or frame.
  - **2** the input was read but the design has a problem. Each command's "Exit 2" column
    below lists its cases. Every command that loads an assembly also exits 2 for
    constraint loops that do not close, parts that no fixed root reaches, and an instance
    fixed twice.
- **Diagnostics** go to stderr as `Error: file:line:col: reason`, optionally followed by an
  excerpt and `  note:` lines. Warnings use `Warning:`. Reports and JSON go to stdout or to
  `-o`.

### Commands

| Command | Input | Options | Writes | Exit 2 when |
|---|---|---|---|---|
| `validate` | `.coscad` or `.assemble` | `--json` (schema `coscad.validate/1`), `--stdin`, `--project-stdin` | nothing. Checks source, references and mating constraints only: it does **not** mesh (a part that cuts itself away is `Valid part` here and `Error: native: empty mesh` from `stl`) and does **not** test interference. Use `stl` to test meshing and `check` for placed parts | a design error |
| `stl` | `.coscad` | `-o FILE` | `part.stl` and its `part.scad` export; prints volume and bounds. The STL is the authoritative output; the `.scad` may be an `assert(false, …)` stub (see below) | — |
| `export --openscad` | `.coscad` | `--openscad` (required format), `-o FILE` | `part.scad` (OpenSCAD source; OpenSCAD itself is not needed); a construct with no OpenSCAD form becomes an `assert(false, …)` line, and the command still exits 0 | — |
| `export --dxf` | `.coscad` | `--dxf` (required format), `-o FILE`, `--tool MM`, `--stock MM`, `--no-arcs` | `part.dxf`: a flat plate seen from above for a CNC router, mm, DXF release 12. Layer `THROUGH` holds the outline and through holes, `POCKET_<depth>` each floor that far below the top; inscribed polygons become circles and arcs. `--tool` and `--stock` print notes and never fail. See [DXF-EXPORT](2026-12-26-DXF-EXPORT.md) | 2 when a face is neither horizontal nor vertical, or something is undercut from above |
| `words` | `.coscad` | `-o FILE` | the part in the word (`!simple`) spelling, to stdout | — |
| `design` | `.assemble` | `--layout NAME` | assembled view, packed plate PNGs, `<spec>_design.json`, per-variant `.scad` | a part does not fit the plate |
| `next` | `.assemble` | `--strict`, `--layout NAME`, `-o BASE` | `<base>_bedN.stl`, `<base>_next_*.stl`, `<base>_manifest.json` | a part does not fit; with `--strict`, any printability warning. The strict gate runs **after** the files are written, so beds and a manifest on disk do not mean it passed: read the exit status |
| `plan` | `.assemble` | `--png` | build steps, preload sheet, bill of materials, step scenes (and PNGs) | plan design errors |
| `site` | `<dir> <spec.assemble>...` | `--index` | a static, phone-first site of build plans | — |
| `calibrate` | `times.json` | — | fitted plan cost weights, to stdout | — |
| `instances` | `.assemble` | `-o FILE` | resolved physical leaves and transforms as JSON | — |
| [`motion`](2026-12-26-MOTION-COMMAND.md) | `.assemble` | `--view`, `-o FILE` | JSON with poses, clearances and effort, optional HTML playback | collision, travel limit or confirmed lock-up |
| `stress` | `.coscad` | [`--thermal REPORT --ref-temp C`](2026-12-26-THERMAL-COMMAND.md#thermal-expansion), `--full`, `--view`, `-o FILE` | JSON report; with `--view`, `REPORT.html`, `REPORT-field.json` and one PNG per load case | the requested safety factor is not met |
| `stress` | `.assemble` | `--bonded FILE` (required), `--preview`, `-o FILE` | experimental bonded assembly FEA report, optional [single-body modulus fit](2026-12-22-COUPON-CALIBRATION-INTENT.md) | — |
| `thermal` | `.coscad` | `--full`, `--view`, `-o FILE` | JSON report of temperatures from the part's `hold`/`heat`/`convect` lines, steady or transient; with `--view`, `REPORT.html`, `REPORT-field.json` (`coscad.thermal-field/1`) and `REPORT.png` | the hottest point is over the limit |
| `check` | `.assemble` | `--keep-temp` | interference and clearance verdicts, to stdout | parts overlap. A gap below `clearance` is a `WARN` line and still exits 0 |
| `doctor` | — | — | a report of the kernel, renderer and optional tools, plus a native round trip | never; exit 1 only if the round trip disagrees |
| `capabilities` | — | `--json` (optional; JSON is the only format) | features and materials as JSON, schema `coscad.capabilities/1` | — |
| `analyze <name>` | see below | `-o FILE` and the analysis's own options | a JSON report | see below |

`--layout` is one of `shelf`, `compact`, `removable` or `elegant`. Without it, the file's
`plate … layout=` applies, and failing that `shelf`.

Each variant in a `coscad.next/1` manifest reports the selected face's
`support_pocket_mm2` and `support_pocket_penalty`. The latter is already
deducted from `fff_score`. Both fields are absent in older manifests.
A declared face still wins. This [orientation cost](2026-12-23-POCKET-ORIENTATION-INTENT.md)
does not change the `--strict` warning list.

**Native STL and OpenSCAD export support differ.** The native kernel meshes some parts that have
no OpenSCAD form. Today that is a loft whose profiles contain booleans or holes: natively each
profile must be one connected piece and every profile must have the same number of holes,
checked when the part is meshed (`stl`, `check`, `next`), not by `validate`. The `.scad` written
beside the STL, and by `export --openscad`, then holds
`assert(false, "coscad: a loft between profiles with booleans or holes has no OpenSCAD export; use the STL");`.
Both commands still exit 0 and write the same paths; use the STL. Details:
[SECTIONS-FRAMES-CHAMFERS](2026-12-10-SECTIONS-FRAMES-CHAMFERS.md#lofts).

`stress` picks its analysis from the input's extension. The options of one kind are refused
for the other.

### Use snapshots on a build page

`coscad site` shows a build in use when a file `NAME.use.json` sits beside `NAME.assemble`.
It lists snapshots: assemblies of the same parts posed at moments of use, each with words.

```json
{"schema": "coscad.site-use/1", "title": "In use",
 "snapshots": [
  {"assembly": "use/1-clutch-in.assemble", "title": "Clutch in",
   "text": "The fork is down, so the collar drives the input gear.",
   "highlight": ["collar", "fork"], "view": [1, -1.5, 1.2]}]}
```

| Key | Meaning |
|---|---|
| `schema` | `coscad.site-use/1` |
| `title` | the section's heading; `In use` when left out |
| `snapshots` | one or more, shown in order under the build's steps |
| `assembly` | a `.assemble` file, its path taken from the use file's folder |
| `title`, `text` | the snapshot's heading and, optionally, a paragraph (plain text) |
| `highlight` | optional part names, as that assembly gives them, drawn in orange |
| `view` | optional direction from the model to the eye, +Z up; the build picture's view when left out |

Each snapshot is drawn like the build's finished picture and written to the build's folder as
`NAME_use1.png`, `NAME_use2.png`, and so on. A snapshot assembly only has to load (parts and
`fixed` or `mate` placements); it is not planned, and `coscad check` is the way to test its
pose. An unknown key, a missing assembly or a highlighted name that is not a part fails the
build (exit 1). The step navigation does not count snapshots. Example:
`models/clutch-gearbox/clutch-gearbox.use.json`.

### `coscad analyze`

Read-only domain analyses. Each one prints a JSON report, or writes it with `-o`.

| Analysis | Input | Extra options | Exit 2 when |
|---|---|---|---|
| `gears` | `mesh.json` | — | the verdict is not ok |
| `belt` | `drive.json` | — | there are warnings |
| `float` | `.coscad` or `float.json` | — | — |
| `flight` | `flight.json` | — | the verdict is not ok |
| `mass` | `.coscad` or `components.json` | `--density G_PER_CM3` (without it `mass_g` is null) | — |
| `printcheck` | `.coscad` or `.stl` | `--gcode FILE`, `--at X Y` (needs `--gcode`) | never; it reports flags, not a verdict |

`printcheck` also reports `support_pockets`. Each entry gives the body number,
a point inside the pocket (`centre_mm`), `width_mm`, `opening_mm`,
`depth_mm`, `roof_mm2` and `possible_exit_directions` in mesh axes.
A `trapped-support` suggestion means a plug could catch in the slot.
These are sampled geometric risks, independent of G-code support coverage.
See [support removal and sloped roofs](2026-12-23-POCKET-ORIENTATION-INTENT.md) for limits.

The man page sections GEAR MESH REPORTS through PRINT GEOMETRY CHECK describe each report's
fields.

### Migrating from 1.x

| 1.x | 2.0 |
|---|---|
| `coscad spec.assemble [--layout=N]` | `coscad design spec.assemble [--layout N]` |
| `coscad part.coscad [-o part.scad]` | `coscad export --openscad part.coscad [-o part.scad]` |
| `coscad gears\|belt\|float\|flight\|mass\|printcheck …` | `coscad analyze gears\|belt\|float\|flight\|mass\|printcheck …` |
| `--backend=native` (or `native-experimental`) on any command | drop it: an unknown option in 2.0 |
| `coscad stress model.assemble --bonded=FILE` (bonded file straight after the model) | `--bonded FILE` or `--bonded=FILE`, anywhere on the line |
| `capabilities --json` | unchanged; `--json` is now optional |

`capabilities` still reports `default_backend` and `backends`, always `native`, so 1.x editor
extensions keep working. New features name the 2.0 command line: `design-command`,
`export-openscad`, `analyze-group` and `command-help`.

## 2. Language

The full rules are in [LANGEXTENSION](2025-07-14-LANGEXTENSION.md) (shapes, numbers, lofts,
datums, frames, constraints) and [TOPOLOGICAL](2026-07-24-TOPOLOGICAL.md) (anchors and
pipelines). Syntax modes are in [SYNTAX](2026-08-17-SYNTAX.md). `.assemble` files are covered
by [MANUFACTURING](2026-07-24-MANUFACTURING.md) and [PLAN](2026-09-25-PLAN.md). Analysis
directives are in [STRESS-COMMAND](2026-10-27-STRESS-COMMAND.md).

### A file

- Each line is a definition, `name = expression`. `main` is the one rendered.
- Definitions resolve by dependency, not by order.
- `//` starts a comment. A line that begins with `|>` continues the definition above it.
- The first code line may choose a vocabulary:
  - `!glyph`: glyphs plus words.
  - `!simple`: ASCII words, the capitalised set below.
  - Neither: every spelling is accepted.
- The pragma line is blanked rather than removed, so line numbers stay right.
- Lowercase words, pipeline stages and anchors work in every mode.

**The two spellings are equal and both are kept in 2.0.** Neither one is deprecated.
`coscad words part.coscad` prints a part in the word spelling when every construct in it has
a word form. It refuses, naming the construct, a part that uses `▣`/`◙` with a nonzero edge,
`⌭`/`⌽` ends, a mating frame, an arbitrary-axis rotation, or a 2D profile other than
`Triangle`, `Pentagon` and `Circle`. Such a part stays valid in the glyph spelling.

### Numbers and functions

- A definition whose right-hand side is arithmetic is a numeric binding: `w = 20`,
  `t = w / 5 - 1`. It uses `+ - * /` and parentheses.
- Numbers may only depend on numbers.
- An argument position takes one atom: a literal, a name, `-name`, or a parenthesised
  expression. So write `box w (w / 2) t`.
- Built-in functions are applied by juxtaposition inside arithmetic. Angles are in degrees.
  - No argument: `pi`.
  - One argument: `sqrt`, `abs`, `sin`, `cos`, `tan`, `asin`, `acos`, `atan`, `floor`,
    `ceil`, `round`.
  - Two arguments: `atan2`, `hypot`, `min`, `max`, `pow`, `mod`.
- Non-finite results are compile errors.

### One construct, several spellings

The **glyph** column works in the default mode and with `!glyph`. The **word** column works in
every mode. The **`!simple`** column works in the default mode and with `!simple`. A
**pipeline stage** (`s |> stage …`) works in every mode. "—" means that spelling does not
exist. A row says "same" only when the spellings build the same shape.

**Shapes**

| Shape | Glyph | Word | `!simple` | Notes |
|---|---|---|---|---|
| cube, corner-anchored | `■ s` | `block s s s` | — | OpenSCAD's anchoring, x/y/z from 0 |
| box, corner-anchored | `▬ x y z` | `block x y z` | — | same |
| cube, centred | `▣ s s s 0` | `cube s` | `Cube s` | same; **not** the same as `■ s` |
| box, centred | `▣ x y z 0` | `box x y z` | `Box x y z` | same; **not** the same as `▬` |
| box with chamfered edges | `▣ x y z c` | `box x y z \|> chamfer EDGE c` (one edge) | — | the glyph chamfers every edge; the stage cuts along an edge of the **bounding box** (see below) |
| box with rounded edges | `◙ x y z r` | `box x y z \|> fillet EDGE r` (one edge) | — | the glyph rounds every edge; the stage cuts along an edge of the **bounding box** (see below) |
| sphere | `● r` | `sphere r` | `Sphere r` | same |
| cylinder, z from 0 to h | `◎ r h` | `pillar r h` | — | same |
| cylinder, centred | `⌭ r h 0` | `cyl r h` | `Cylinder r h` | same |
| cylinder with chamfered or rounded ends | `⌭ r h c`, `⌽ r h r2` | — | — | glyph only |
| axis-aligned cylinders | — | `xcyl r l`, `ycyl`, `zcyl` | (word) | |
| cone | `▻ r h` | `spike r h` | `Cone r h` | same |
| frustum | — | `frustum r1 r2 h` | (word) | sits on the XY plane |
| n-sided prism | `⎏ n r h` | `prism n r h` | (word) | same side-count rules |
| tube | `⊚ ro ri h` | `tube ro ri h` | `Tube ro ri h` | same |
| prismoid | `⏢ x1 y1 x2 y2 h` | — | `Prismoid x1 y1 x2 y2 h` | same |
| torus | `◉ R r` | `torus R r` | `Torus R r` | same |
| wedge | `⊿ x y z` | `wedge x y z` | `Wedge x y z` | same; profile in the YZ plane |
| 2D triangle, pentagon, circle | `△ r`, `⬠ r`, `⭘ r` | — | `Triangle r`, `Pentagon r`, `Circle r` | same |
| 2D polygon | — | `poly x y x y …` (with `each` and `let`) | (word) | holes come from 2D booleans |
| 2D Bézier outline | `✎ x y x y …` | — | `Bezier x y …` | same; 3k+1 control points |

**Transforms** (prefix forms apply to the next primary expression; `$ rest` may stand for it)

| Transform | Glyph | `!simple` | Pipeline stage |
|---|---|---|---|
| translate on one axis | `χ d`, `ψ d`, `ζ d` | `Translate.x d` (`.y`, `.z`) | `x d`, `y d`, `z d` |
| translate on three axes | nested `χ a (ψ b (ζ c s))` | `Translate (x, y, z)` | `move dx dy dz` |
| rotate about one axis (degrees, about the origin) | `θ a`, `ϕ a`, `ω a` | `Rotate.x a` (`.y`, `.z`) | `rotx a`, `roty a`, `rotz a` |
| rotate x then y then z | nested, innermost first: `ω z (ϕ y (θ x s))` | `Rotate (x, y, z)` | `rotx x \|> roty y \|> rotz z` |
| scale | `⬈ sx sy sz` | `Scale (x, y, z)`, `Scale.x n` | `scale sx sy sz` |
| mirror | `⇋ nx ny nz` | `Mirror (x, y, z)`, `Mirror.x` | `mirror nx ny nz` |
| extrude a 2D profile | `⮕ h` | `Extrude h` | `extrude h [rim]` |
| revolve a 2D profile about Y | `⟲ deg [segs]` | `Revolve deg [segs]` | `revolve deg [segs]` |
| loft 2D profiles | `⟰ z0 p0 z1 p1 …` | `Loft …` | `loft z p`; the word `loft z0 p0 …` works in every mode |
| re-origin at an anchor | `⚓ v` | `Anchor v` | `anchor v`, `anchor @name` |

A prefix transform takes exactly one primary, so several are nested, with parentheses or `$`:
`χ 1 (ψ 2 (ζ 3 (box 1 2 3)))` or `χ 1 $ ψ 2 $ ζ 3 $ box 1 2 3`. Written side by side,
`χ 1 ψ 2 ζ 3 (box 1 2 3)` is an error (`undefined variable 'ψ'`). The innermost transform
applies first: `ϕ 55 (θ 35 s)` is `Rotate (35, 55, 0) s` and `s |> rotx 35 |> roty 55`, while
`θ 35 (ϕ 55 s)` is a different part.

**Combining**

| Operation | Glyph infix | `!simple` | Pipeline stage |
|---|---|---|---|
| union | `a ⊕ b`, `a ⊛ b` | `a * b`, `Union a b` | `add b` |
| difference | `a ⊖ b`, `a ⊝ b` | `a - b` | `cut b` |
| intersection | `a ∩ b` | `Intersect a b` | `isect b` |
| hull | `a ⇓ b` | `Hull a b` | `hull b`; `hull` alone hulls the piped group |
| Minkowski sum | `a ⊞ b` | `Minkowski a b` | `mink b` |
| 2D offset | `p ↯ s` (the amount is the radius of `s`) | `Offset n p` (explicit amount) | — |
| place b on a's anchor, translate only | `a ⌖ v b` | — | `at v [dx dy dz] b` |
| attach b on a's anchor, rotated to face out | `a ⋈ v b` | — | `on v [dx dy dz] b` |
| cut with a cutter centred on an anchor | — | — | `cutat v [dx dy dz] b` |

The infix operators have one precedence level and associate to the left, so `a - b * c` is
`(a - b) * c`. `|>` binds loosest of all.

**Anchors.**
- The words are `top`, `bot`, `lft`, `rt`, `fwd`, `bak` and `ctr`.
- Their aliases are `up/dn/down`, `left/right`, `front/back` and `center`.
- They combine with `+`: `top+rt`.
- Use at most one direction per axis.

### Constructs with one spelling (every mode)

| Construct | Form | Detail |
|---|---|---|
| named point | `s \|> datum name ref [dx dy dz]` | [LANGEXTENSION](2025-07-14-LANGEXTENSION.md#named-datums-placement-and-grids) |
| oriented frame | `s \|> frame name ref normal up [dx dy dz]` | [LANGEXTENSION](2025-07-14-LANGEXTENSION.md#oriented-mating-frames) |
| mate a child to a parent frame | `child \|> mate parent @target @own [roll gap]` | same |
| place by points | `child \|> place parent target own [dx dy dz]` | same |
| grid of copies | `s \|> grid cols rows px py` | same |
| stages in a frame's coordinates | `s \|> in @frame (stages)` | [SECTIONS-FRAMES-CHAMFERS](2026-12-10-SECTIONS-FRAMES-CHAMFERS.md) |
| edge chamfer or fillet | `s \|> chamfer EDGE n`, `s \|> fillet EDGE n` | same. EDGE is an edge of the part's **bounding box**, not a selected edge of the solid: where the part's material does not reach that box edge (a cylinder, a part turned off-axis) the cut removes little or nothing. Use `in @frame (...)` for a turned part |
| repetition | `repeat i N shape`; in a polygon, `each i N { … }` | [FUNCTIONS-AND-REPEAT](2026-12-02-FUNCTIONS-AND-REPEAT.md) |
| local name | `let name value rest` | same; a shape too, see [SHAPE-DEFS-AND-SWEEP](2026-12-10-SHAPE-DEFS-AND-SWEEP.md) |
| shape definition | `rib = shape (span, h) …`, called as `rib 40 10` | [SHAPE-DEFS-AND-SWEEP](2026-12-10-SHAPE-DEFS-AND-SWEEP.md) |
| sweep a profile along a path | `sweep p x y z x y z …`, `p \|> sweep …` | Before the path, optional `{ closed taper k twist degrees }`. Each clause is optional, in order. Native sections can have holes. [Sweep controls](2026-12-22-SWEEP-CONTROLS-INTENT.md) |
| standard connections | `thread_male`, `thread_female`, `globe_stud`, `globe_socket`, `clearance_pin`, `clearance_bore`, `captive_bearing` | `Coscad.Stdlib`; README "Printable connection standard library" |
| analysis directives | `support …`, `load …`, `stress material=… safety=… cell=…`, `case NAME` | [STRESS-COMMAND](2026-10-27-STRESS-COMMAND.md), `coscad --help` |
| thermal directives | `hold …`, `heat …`, `convect …`, `thermal material=… cell=… limit=… time=… steps=… start=…` | [THERMAL-COMMAND](2026-12-26-THERMAL-COMMAND.md), `coscad --help` |

Keywords of the active mode are reserved as definition names. Pipeline-only stage words and
anchor words can still be names (`x = 2`).

### `.assemble` files

Parts are declared as `alias ← part.coscad ×N`. The view comes from either an
`asm = …` expression or the rigid constraints `fixed` and `mate`. Optional settings
are `clearance`, `tolerance`, `plate …`, fasteners and plan hints. A mechanism adds
moving joints and one drive, which `coscad motion` sweeps and every static command reads
at its first pose:

| Line | Form |
|---|---|
| hinge | `hinge name child @frame parent @frame [initial=deg] [min=deg] [max=deg]` |
| slide | `slide name child @frame parent @frame [initial=mm] [min=mm] [max=mm]` |
| drive | `drive joint start end steps=N` (one per file, 1 to 10000 steps) |
| applied force | `resist part @frame fx fy fz` (world newtons at the frame's origin) |
| expected contact | `allow-contact a b` |

The pages that cover them:

- [LANGEXTENSION, rigid assembly constraints](2025-07-14-LANGEXTENSION.md#rigid-assembly-constraints)
- [MANUFACTURING](2026-07-24-MANUFACTURING.md)
- [PLAN](2026-09-25-PLAN.md)
- [MOTION-COMMAND](2026-12-26-MOTION-COMMAND.md)
- `man coscad` ASSEMBLIES

## 3. Public Haskell API

The `coscad` library exposes exactly the modules below. Everything else is private:

- the CLI's own modules in `src-internal/` (library `coscad-internal`);
- `Coscad.Stress.Linear`;
- `Paths_coscad`.

`Lib` was removed in 2.0; import the `Coscad.*` modules directly. All 2.0 changes are in
[CHANGELOG](../CHANGELOG.md).

Main entry points:

- **Embedding the language in Haskell:**
  - `Coscad.Shape`: the `Shape` AST.
  - `Coscad.Dsl`: the glyph operators and words as Haskell functions.
  - `Coscad.Codegen`: `renderScad` and `writeScad` for the OpenSCAD export.
  - `examples/haskell/` is compiled by the `haskell-examples` suite.
    [`ExampleEmbed.hs`](../examples/haskell/ExampleEmbed.hs) is the starting point for
    embedding: it parses source text with `parseProgramNamed`, meshes it with `nativeCSGMesh`
    and reads the volume, writing and printing nothing. The suite checks its result.
- **Parsing:** `Coscad.Parser` (`parseProgram`, `parseProgramNamed`, `parseProgramFull`).
- **Diagnostics:** `Coscad.Diagnose` (`validateSource`, `validateProject`, the
  `coscad.validate/1` JSON).
- **Meshing:** `Coscad.Backend`, over `Coscad.Manifold`. Pick by what you need:
  - `nativeCSGMesh :: Shape -> IO (Either String [Tri])`: any part, booleans and attachments
    included, through the pinned kernel, in memory. An empty result is
    `Left "native: empty mesh"`; `nativeCSGMeshAllowEmpty` accepts it.
  - `renderShape :: FilePath -> FilePath -> Shape -> IO (Either String [Tri])`: the same mesh,
    and it also writes the `.scad` export and the STL to the two paths given. This is what
    `coscad stl` uses.
  - `nativeMesh :: Shape -> Either String [Tri]`: a pure tessellator for a small set of
    shapes (boxes, cylinders, cones, frusta, affine transforms, lofts). It has no booleans and
    refuses a general CSG tree; use `nativeCSGMesh` unless you need a pure function on those.
  - `Coscad.Mesh` reads the result: `meshVolume`, `meshBounds`, `stlAscii`.
- **Commands as functions:** each returns `IO (Either Failure ())` and takes an `Emit` for
  warnings.
  - `Coscad.Part.compilePart` / `renderPart`
  - `Coscad.Assemble.processAssemble`
  - `Coscad.Next.processNext` with `NextOptions`
  - `Coscad.Check.processCheck` with `CheckOptions`
  - `Coscad.Plan`
- **Errors and output:** `Coscad.Report` holds `Failure` and `Diag`. Library code never
  exits; only the executable does. Failures come back as `Left Failure`, and warnings go to
  the `Emit` callback you pass. The command functions above still print their progress and
  summaries (`Wrote part.stl: …`, `Wrote base_bed1.stl …`) to standard output, and an `Emit`
  does not redirect those lines. To embed without stdout output, use the parser and
  `Coscad.Backend` directly, as `ExampleEmbed.hs` does.

| Module | What it is |
|---|---|
| `Coscad.Assemble` | .assemble design stage |
| `Coscad.Instance` | shared instance numbering and affine transforms |
| `Coscad.Assembly.Instances` | recursive physical-instance export and source hashes |
| `Coscad.Backend` | STL/check/next backend boundary: build-time default, native meshing and CSG |
| `Coscad.Check` | assembly interference / clearance checker |
| `Coscad.Codegen` | .scad export (OpenSCAD source for people who continue in OpenSCAD) |
| `Coscad.Constraint` | mate/fixed constraint solver, conflicts, tolerance |
| `Coscad.Diagnose` | `coscad validate`, structured diagnostics, --json output |
| `Coscad.Directive` | support/load/stress and hold/heat/convect/thermal analysis directives (shared leaf) |
| `Coscad.Dim` | 2D/3D dimensionality check |
| `Coscad.Dsl` | Haskell-embedded glyph DSL |
| `Coscad.Flight` | wing and tail flight analysis |
| `Coscad.Format` | number formatting (showD) |
| `Coscad.Belt` | belt drive analysis |
| `Coscad.Gear` | gear mesh analysis |
| `Coscad.Geometry` | bboxes, anchors, attachment resolve (re-exports Linalg) |
| `Coscad.Hydro` | hydrostatic equilibrium |
| `Coscad.IO` | UTF-8 file IO, scratch directories |
| `Coscad.Image` | cached native scene meshing, CPU depth-buffer rendering and PNG encoding |
| `Coscad.Json` | minimal JSON encode/decode for manifests |
| `Coscad.Linalg` | vectors, 3x3 matrices, rotations, bed orientation |
| `Coscad.Loft` | lofts tessellated as BOSL2 skin() builds them (reindex/distance, min_edge, caps) |
| `Coscad.Mechanism` | named joints, closure, derivatives and virtual work |
| `Coscad.Thermal.Transfer` | voxel identity and conversion from temperature to expansion strain |
| `Coscad.Manifold` | optional pinned C++ geometry kernel bridge |
| `Coscad.Mass` | explicit component and hardware mass aggregation |
| `Coscad.Mesh` | ASCII STL in/out, stable volume/centroid moments, bounds |
| `Coscad.Mesh.Distance` | triangle/edge surface distance with bounding-volume pruning |
| `Coscad.Mesh.Indexed` | validated indexed mesh contract; connectivity independent of position |
| `Coscad.Next` | manufacturing stage (orientation, beds, manifest) |
| `Coscad.Parser` | .coscad parser facade (glyphs, words, pipelines), over: |
| `Coscad.Parser.Core` | lexer, numbers, contexts, anchor/frame references, reserved words |
| `Coscad.Parser.Grammar` | expression grammar: pipelines, booleans, transforms, shapes |
| `Coscad.Parser.Program` | definitions, variable resolution, program entry points |
| `Coscad.Part` | single-part compile / stl commands |
| `Coscad.Plan` | `coscad plan` CLI and summaries, over: |
| `Coscad.Plan.Model` | instances, fasteners and joints, requires-before relation, weights, settings |
| `Coscad.Plan.Options` | part/fastener/joint hint validators, plan weight and setting names |
| `Coscad.Plan.Geometry` | mesh mass, contacts, approach sweeps, joint alignment and turning, burial order |
| `Coscad.Plan.Render` | plan Markdown, JSON, per-step scenes |
| `Coscad.Plan.Search` | support/holding/access predicates, A*/beam search, steps |
| `Coscad.PrintCheck` | printcheck: per-body bed contact, feet, tip index, shallow starts, flags |
| `Coscad.PrintCheck.Gcode` | the sliced plate's brim, supports and first layer, for printcheck --gcode |
| `Coscad.Printability` | bed contact, overhang, slenderness, warnings |
| `Coscad.Profile` | 2D contours under in-plane transforms, shared by lofts, offsets and revolves |
| `Coscad.Report` | command failures (exit status + lines) and warning emitters |
| `Coscad.Shape` | AST + bezier evaluation (pure data) |
| `Coscad.Stdlib` | printable connection recipes (threads, globe joints, captive hardware) |
| `Coscad.Section` | a whole 2D expression (booleans, holes, offsets) as a program for the kernel's 2D evaluator |
| `Coscad.Sweep` | where a 2D profile sits at each point of a 3D path (frames, mitred corners) |
| `Coscad.Solid` | kernel solids kept alive across queries: posed gap and overlap |
| `Coscad.Stress.Bonded` | experimental matching-interface multi-body Hex20 solve |
| `Coscad.Stress.Assembly` | explicit assembly regions to bonded Hex20 bridge |
| `Coscad.Stress.Sparse` | CSR matrix and preconditioned solver |
| `Coscad.Stress.Timing` | solver timing |
| `Coscad.Stress.Multigrid` | smoothed-aggregation multigrid preconditioner |
| `Coscad.Stress.Voxel` | mesh voxelization and connectivity |
| `Coscad.Stress.Hex20` | quadratic hexahedra and stress recovery |
| `Coscad.Stress.Field` | surface field export and pictures (stress --view, thermal --view) |
| `Coscad.Stress.View` | the self-contained viewer page (stress --view, thermal --view) |
| `Coscad.Stress.Material` | material properties and strength assumptions |
| `Coscad.Stress.Part` | part regions, solve and safety report |
| `Coscad.Stress.Region` | faces a support, load or thermal line names |
| `Coscad.Thermal.Material` | thermal properties by material name |
| `Coscad.Thermal.Solve` | trilinear heat conduction, steady and transient |
| `Coscad.Thermal.Part` | thermal regions, solve and limit report |
| `Coscad.Validate` | shared numeric/quantity checks and suggestions |
| `Coscad.Variants` | print variants: names, instance ids, orientation, plate packing |
| `Coscad.Words` | `coscad words`: render a shape or part file as word syntax |

## 4. External tools, directories and environment variables

### The installed `coscad` binary

**Needs nothing outside itself.**
- The geometry kernel (Manifold 3.5.2 with Clipper2) is compiled in.
- Images come from a built-in CPU renderer.
- It links GMP. On Linux it also links zlib and the C/C++ runtime (checked with `ldd` on
  a Linux x86-64 build). The macOS link set is not recorded here.

**Directories.** coscad creates no configuration, cache or data directory.
- It writes only its outputs: beside the input, or where `-o` says.
- `coscad check` renders into a fresh folder under the system temporary directory
  (`TMPDIR`) and deletes it afterwards. With `--keep-temp` it keeps the folder and prints
  its path.

**Environment variables it reads.**

| Variable | Read by | Effect |
|---|---|---|
| `FEA_TIMINGS` | `stress` (any command that solves FEA) | when set and non-empty, prints solver phase timings to stderr; results are unchanged |
| `COSCAD_OPENSCAD` | `doctor` only | path to an OpenSCAD executable to report as found; `none` counts as unset |
| `TMPDIR` | `check` | where scratch renders go (the system default otherwise) |

**Optional: OpenSCAD.** It is only needed to *open* the `.scad` files that
`coscad export --openscad` (and `stl`) write. coscad never runs it.
- To install it on macOS: `brew install --cask openscad`.
- To install it on Linux: use your package manager or the AppImage from
  [openscad.org](https://openscad.org/downloads.html).
- `coscad doctor` reports it on an optional line. It looks at `COSCAD_OPENSCAD`, then PATH,
  then (on macOS) `/Applications/OpenSCAD.app`. It checks that the file is executable but
  does not launch it, and the line never fails doctor.
- Exported files that use BOSL2 shapes include `<BOSL2/std.scad>`. To open those, OpenSCAD
  needs [BOSL2](https://github.com/BelfrySCAD/BOSL2) on its library path.

**Not included** in the binary, the Homebrew formula or the release archives:
- the VS Code extension: a separate `.vsix` attached to each release;
- Sol;
- Bambu Studio;
- the repository's print automation.

### The test suite (a source checkout)

The [generated geometry runner](2026-12-22-GENERATED-GEOMETRY.md) accepts
`[--corpus v1|v2] [COUNT SEED [BASELINE-COSCAD]]`. Choose v1 to compare
with 2.0.0.0. The default v2 includes the newer sweep controls.

| Variable | Effect |
|---|---|
| `COSCAD_OPENSCAD` | the OpenSCAD used as an independent oracle; `none` skips the oracle checks, and the suite says so |
| `COSCAD_BOSL2` | the BOSL2 checkout for the oracle; otherwise the first `OPENSCADPATH` or library directory that holds `BOSL2/std.scad` |
| `OPENSCADPATH` | OpenSCAD's own library search path, used to find BOSL2 |
| `COSCAD_RENDER` | `0` skips the geometry tier |
| `COSCAD_UPDATE_GOLDEN` | `1` rewrites the snapshots from the current output |

### Repository scripts (Sol; not shipped)

The scripts under `scripts/` and `models/` run with the Sol runner from FP-RISC 0.24.0 (the
version CI pins). The runner is `sol` on PATH, or the `SOL` variable.

| Variable | Used by | Default |
|---|---|---|
| `SOL` | scripts that start other Sol scripts | `sol` on PATH |
| `BAMBU_STUDIO` | `scripts/lib/pins.sol`, `scripts/pipeline-lock.sol` (slicing) | `/Applications/BambuStudio.app/Contents/MacOS/BambuStudio` (macOS only) |
| `BAMBU_PROFILES` | `pins.sol`, `project3mf.sol`, `pipeline-lock.sol` | `~/Library/Application Support/BambuStudio/system/BBL` (macOS only) |
| `MANUAL_CACHE` | `scripts/build-manual.sol` | `<output dir>-cache` |
| `COSCAD_PIN_ROOT` | `scripts/pipeline-lock.sol` | `.` (the current directory) |
| `COSCAD_MASS_SCRIPTS` | `scripts/slice-mass.sol` | `scripts` |
| `COSCAD_ICON_ROOT` | `scripts/render-editor-icons.sol` | `.` |

`BAMBU_LAN_DIR` is set by `pipeline-lock.sol` for the tools it starts; it is not read from
your environment. The scripts create no directories of their own outside the output paths
you give them. Their ~/.config/bambu files are yours to create; the scripts only read them.

### What `brew uninstall coscad` leaves behind

The formula installs these things, and `brew uninstall` removes all of them:
- `coscad`;
- the man page;
- the docs under `share/doc/coscad`;
- the examples under `share/coscad/examples`.

coscad creates no configuration, cache or data directory, so nothing of its own is left
behind. What stays is what you made: the STL, `.scad`, PNG, JSON and manifest files written
beside your designs. A `check --keep-temp` folder also stays, in the temporary directory.
OpenSCAD, BOSL2, the VS Code extension, Sol and Bambu Studio are installed separately and are
not touched.


### Render a named print plate

`coscad stl model.coscad --plate plate_name` renders a top-level solid binding in its
declared coordinates and writes `plate_name.stl` beside the model. Use `-o PATH` to
choose the output. Without `--plate`, the command renders `main` as before. The
source must be a valid model with a solid `main`. The selector accepts a binding
name and reports an error for a number, a 2D profile, or an unknown name.
