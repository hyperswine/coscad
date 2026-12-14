---
name: coscad
description: Use this skill to write, edit, convert, debug, render, check, print-prepare or analyse CoScad models - any .coscad or .assemble file, any mention of CoScad, its glyph/word/pipeline syntax, or the `coscad` CLI (stl, next, plan, check, stress, gears, float, flight, mass, site). CoScad is a small CAD language with a Haskell compiler and its own native geometry kernel (parts to STL, assemblies to packed print beds and build plans, plus FEA, gear-mesh, hydrostatic, flight and mass analysis). Use it instead of raw OpenSCAD when the project already uses CoScad or the user asks for it. Do NOT use it for plain OpenSCAD/BOSL2 requests with no CoScad mention; write .scad directly for those.
license: N/A, project-internal tool, not third-party licensed software.
---

# CoScad

`.coscad` is one solid part; `.assemble` places separate physical parts. The
compiler tessellates everything itself and does booleans with the pinned
Manifold kernel. OpenSCAD, BOSL2, Python and a display are not needed by any
command. `.scad` files it writes are exports only; editing them changes nothing.

If this page and the compiler disagree, the compiler (`src/Coscad/`,
`coscad --help`) is right. All lengths are mm, angles degrees, z is up.

## 1. Get the right binary

**Stale-PATH trap.** A Homebrew or older `coscad` on PATH may predate most of
this page, and `--version` does not separate builds: unreleased checkouts still
say 1.6.0.0. Check the features, not the version:

```sh
coscad capabilities --json     # features must include gears, belt, float, flight, mass, plan-joints, calibrate, functions, repeat, let, shape-defs, sweep, sections, in-frame, edge-chamfer
coscad --help | grep layout    # must mention --layout=shelf|compact|removable|elegant
coscad doctor                  # linked kernel + a native round trip; ends "all good", exit 0
```

If any of these fails, build from the checkout (GHC 9.8 and cabal via ghcup; the
kernel is vendored; README has the macOS linker note):

```sh
cabal build exe:coscad
COSCAD="$(cabal list-bin exe:coscad)"     # then use "$COSCAD", never the bare name
```

## 2. A part

```coscad
// plate.coscad: 60 x 40 plate, two M5 clearance holes, a rib
w = 60
hole = 2.75          // M5 clearance radius
plate = box w 40 5
main = plate
  |> cutat lft+fwd 8 8 0 (zcyl hole 20)
  |> cutat rt+bak -8 -8 0 (zcyl hole 20)
  |> at top (box 10 40 15)
```

```sh
coscad validate plate.coscad            # no files written
coscad stl plate.coscad -o plate.stl    # also writes plate.scad; prints triangles, volume, bounds
coscad export --openscad plate.coscad -o plate.scad       # .scad export only
coscad words plate.coscad               # rewrite as !simple words (see limits in section 8)
```

- One `name = expression` per line; `main` is required and rendered. Order does
  not matter; cycles and duplicates are errors. `//` comments only.
- A line starting with `|>` continues the previous definition.
- A file cannot include another file. Share parts through `.assemble`.
- Numbers: `t = w / 5 - 1`, `+ - * /` and parentheses (no `^`; use `pow`). Arguments
  are single atoms: `box w (w / 2) t`, `x -w`. Unary minus touches its operand;
  `box (w - 2) 3 4`, not `box w - 2 3 4`.
- Functions, inside arithmetic only (so in parentheses when an argument):
  `sqrt abs floor ceil round`, `sin cos tan` and `asin acos atan` in degrees,
  two-argument `atan2 y x`, `hypot`, `min`, `max`, `pow`, `mod`, and `pi`.
  Applied by juxtaposition to atoms and binding tighter than `* /`:
  `d = r * sqrt 2`, `x (r * cos (i * 30))`. A file's own binding with one of
  these names (`floor = 3`) is that binding; `pi` cannot be redefined.
- Repetition: `repeat i n SHAPE` is the union of SHAPE with `i` = 0 .. n-1
  (`repeat i 12 (tooth |> rotz (i * 30))`; `$` for a whole expression; nests
  with different index names). In `poly`, `each i n { x y ... }` gives the
  braced numbers once per index, mixed freely with plain numbers; a line
  starting with `each`, and every line while a `{` is open, continues the
  polygon. Worked examples: `models/*/in-language/`. The count is a whole
  number, 1 or more; the index is a number only inside the body and must not
  be a name the file defines. `coscad words` writes both out expanded.
- Shape definitions: `rib = shape (span, h) box span 3 h |> z (h / 2)`, called
  as a built-in shape is: `rib 40 (w - 2)`, one atom for each parameter, the
  name alone for none. The body sees the file's numbers and shapes and its parameters,
  not the caller's `repeat` index or `let` names. A parameter must be a new
  name; a definition cannot call itself. `coscad words` expands calls.
- Sweep: `sweep PROFILE x y z x y z ...` or `PROFILE |> sweep ...` carries one
  closed 2D outline along a path of at least two points (`each i n { x y z }`
  works). Profile +Y starts as near world +Z as the path allows (+X on world
  +X when the path starts along Z); no twist; corners mitred. Refused: equal
  neighbouring points, a 180 degree turn, a turn tighter than the profile is
  wide. A self-crossing path is not detected. No closed paths.
- Local names: `let NAME VALUE SHAPE` (`repeat i 12 (let a (i * 30) (tooth |> rotz a))`),
  and inside `poly` or an `each` group `let NAME VALUE` names a number for the
  items after it up to the end of that group. The value is one atom, may use
  indices and earlier locals, and the name must be new, like an index.
- Shape keywords are reserved as names, for definitions and for `.assemble` part
  aliases (`block`, `box`, `prism`, `sweep`, `globe_socket`, ...). Stage and anchor words
  (`x`, `top`) are not.

Glyphs and words are the same language and mix freely. Prefer words in new
files ([why](2026-11-08-WORDS-OVER-GLYPHS.md)); keep a file's existing style. A
first line of `!simple` allows words only, `!glyph` glyphs and lowercase words.

## 3. Vocabulary

| word | glyph | args | anchoring |
|---|---|---|---|
| `cube` / `box` | | `s` / `x y z` | centred |
| | `▣` / `◙` | `x y z c` / `x y z r`: box, all edges chamfered / rounded | centred |
| `sphere` | `●` | `r` | centred |
| `cyl`, `zcyl`, `xcyl`, `ycyl` | | `r length` (radius, not diameter) | centred |
| | `⌭` / `⌽` | `r h c` / `r h r2`: cylinder, chamfered / rounded ends | centred |
| `tube` | `⊚` | `outer_r inner_r h` | centred |
| `torus` | `◉` | `R r` | centred |
| `wedge` | `⊿` | `x y z`: triangle in the YZ plane, right angle at (-Y,-Z) | centred |
| | `⏢` | `x1 y1 x2 y2 h`: prismoid (top may be 0 0) | centred |
| `block` | `■ s`, `▬ x y z` | box | corner at origin |
| `pillar` / `spike` | `◎` / `▻` | `r h`: cylinder / cone | z 0..h |
| `frustum` | | `r1 r2 h` (one may be 0) | z 0..h |
| `prism` | `⎏` | `n r h`, n whole, 3..4096 | z 0..h |
| `poly` | | `x y x y ...` and `each i n { ... }`, 2D polygon, no holes | as given |
| | `⭘` `△` `⬠` | `r`: 2D circle (100-gon), triangle, pentagon | centred |
| | `✎` | 2D cubic bezier outline, 3k+1 points | as given |

2D profiles must become solids: `p |> extrude h` (`⮕ h p`),
`p |> revolve deg [segs]` (`⟲`; profile y becomes z, keep it at x > 0),
`loft z0 p0 z1 p1 ...` (`⟰`) or `p |> loft z q`. Loft heights strictly increase;
a profile may hold booleans, holes and `↯`, but must come out as one piece with
the same number of holes at every height (checked at render, not by `validate`).
The same freedom holds under `↯`, `extrude` and `revolve`; no 2D `⊞`.

Booleans, one left-associative level: `⊕` union, `⊖` difference, `∩`
intersection, `⇓` hull, `⊞` minkowski, `↯` 2D offset by the right operand's
radius (`⭘ 4 ↯ ● 2`). Prefix transforms take one primary: `χ ψ ζ d` translate
x/y/z, `θ ϕ ω deg` rotate x/y/z, `⬈ sx sy sz` scale, `⇋ nx ny nz` mirror,
`⚓ anchor`. `a ⌖ top b` is `at`, `a ⋈ rt b` is `on`; both bind tighter than booleans.

`!simple` words: `Translate (x, y, z) s`, `Translate.x n s`, `Rotate.z n s`,
`Scale`, `Mirror.x s`, `Extrude h p`, `Revolve deg [segs] p`, `Loft`,
`Anchor top s`, `Hull a b`, `Union`, `Intersect`, `Minkowski`, `Offset n p`,
shapes `Sphere Cube Box Cylinder Cone Tube Torus Wedge Prismoid Circle Triangle
Pentagon Bezier`, operators `*` union and `-` difference. Example:
`main = Box 20 20 4 - Translate.x 5 $ Cylinder 2 10`.

Built-in connections (threads, globe joint, pin/bore, captive bearing), no
import: `thread_male thread_female globe_stud globe_socket clearance_pin
clearance_bore captive_bearing`. The female forms are **cutters**. Arguments
and proven fits: [stdlib/README.md](../stdlib/README.md).

```coscad
cutter = thread_female 4.05 5 3 8 2.2 0.2 24 0.35 0.18
main = (zcyl 8 10 |> anchor top) |> cut cutter
```

## 4. Pipelines, anchors, frames

`|>` binds loosest; a boolean operator cannot follow a pipeline without
parentheses: `(a |> x 5) ⊕ b`. Stages:

- `x y z d`, `move dx dy dz`, `rotx roty rotz deg`, `scale`, `mirror` (3 numbers), `extrude h [rim chamfer]`, `revolve`, `loft z p`, `anchor v`
- `add s`, `cut s`, `isect s`, `mink s`, `hull s`; bare `|> hull` hulls the whole group
- `in @frame (stages)`: run the stages with the frame at the origin (its up along Y,
  its normal along Z), then put the part back. Anchors inside are on the part's own
  box even if the whole part was turned after the frame was named.
- `grid nx ny pitch_x pitch_y`: union of copies, the first stays put
- `at v [dx dy dz] s`: union; s's **opposite** anchor meets anchor v (stacking)
- `on v [dx dy dz] s`: union; s's +Z turned to point along v, its bottom on the face
- `cutat v [dx dy dz] s`: difference; s **centred** on the anchor point (drilling)

Confusing `at` with `cutat` shifts geometry by half the child.

Anchors: `top bot lft rt fwd bak ctr` (aliases up down left right front back
center), one per axis joined with `+` (`top+rt`, `lft+fwd`). They are points on
the **axis-aligned bounding box** of the shape built so far, not on its surface.
A cut does not shrink the box. The compiler warns when an anchor is taken on a
part turned by a non-right angle, or on a face that was cut away.

**Stable-datum rule:** anchor a feature to the nearest corner of the geometry it
belongs to, never to a composite's centre or a far face that another edit moves.
Read [TOPOLOGICAL](2026-07-24-TOPOLOGICAL.md) before anchor-heavy work.

```coscad
// a named point survives later growth; place returns only the moved child
plate = box 40 30 4 |> datum hole top+lft 8 0 0
blank = plate |> at rt (box 20 10 4)
tool = zcyl 2 6 |> place blank @hole ctr 0 0 -2
main = blank |> cut tool
```

```coscad
// frame NAME ref normal up [dx dy dz]; mate parent @target @own [roll gap]
plate = box 40 30 4 |> frame socket top top bak
post = box 6 10 20 |> frame foot bot bot bak
peg = post |> mate plate @socket @foot 90 0.2
main = plate |> add peg
```

A mate opposes the two normals and aligns the ups. Copying a shape that carries
a datum or frame makes its name ambiguous (an error); name it after the copy, or
select before. Full semantics: [LANGEXTENSION](2025-07-14-LANGEXTENSION.md).

## 5. Assemblies

`←`, `×` and `▽` are required characters; `<-` and `x1` do not parse.

```coscad
// base.coscad
main = box 60 40 6
  |> cutat top+lft 10 0 -3 (zcyl 2.2 20)
  |> cutat top+rt -10 0 -3 (zcyl 2.2 20)
  |> frame left top+lft top bak 10 0 0
  |> frame right top+rt top bak -10 0 0
```

```coscad
// post.coscad
main = box 12 12 30
  |> cutat bot 0 0 5 (zcyl 1.8 30)
  |> frame foot bot bot bak
```

```coscad
// stand.assemble
plate 180 180 6 180 brim=auto layout=elegant
base ← base.coscad ×1 ▽bot material=pla
left_post ← post.coscad ×1
right_post ← post.coscad ×1
fixed base
mate left_post @foot base @left
mate right_post @foot base @right roll=90 gap=0
fastener M4x12 base left_post bot nut=none
fastener M4x12 base right_post bot nut=none
clearance 0.1
```

- `plate W D [margin [maxZ]] [brim=N|auto] [layout=NAME]`; without it the plate
  is 220 x 220, margin 6, height 250, which may not be your printer.
- `×N` prints N; `×0` is a bought part (placed, not printed). `▽bot` is the face
  on the bed; undeclared parts are oriented by `next`. `key=value` hints ride
  along (`material=`, `mass=`, `brim=`, `after=`, `profile=2020`, `flexible=yes` for a belt or cord in `plan`, ...).
- Placement is **either** `fixed`/`mate` (one alias with ×0 or ×1 per physical
  copy; every component needs a `fixed` root; `fixed a x y z rx ry rz` poses it)
  **or** an expression, `asm = base ⊕ (post |> z 18)`. Not both.
- A reference can be another `.assemble`; address a copy's frame as `@q.b`.
- `tolerance mm` loosens loop closure; `clearance mm` sets `check`'s minimum gap.
- Mates only place geometry. They do not add hardware, and `validate` and `plan`
  can pass parts that overlap. Only `coscad check` tests for it.

Hardware for `plan`: `fastener M4x16 clamped host face [×n at= nut=dropin|slidein|hex|loose|none
pocket= head= through= torque=]`; with frames, `fastener M4x16 lid body @hole
seat=@seat nut=hex pocket=@nut` (pocket normal points away from the head; screw
length must exceed seat-to-seat distance by 3 mm or more). No hardware:
`fastener peg pin host face`, or `joint push|drop|screw moving host [pitch=mm]
[axis=face]` (`screw` needs `pitch=`; needs a `mate` or `axis=`). Settings:
`plan beam=30 rest=bot,top steady=hand` (`steady=hand`: hold an assembly that would
tip). `nut=loose` is a nut held by hand against a flat face (framed form only);
`slide=bot:60` on a part brings it in 60 mm below its seat, then slides it home.
Reference: [PLAN](2026-09-25-PLAN.md).

## 6. Assembly stages

Run in this order; each reads the `.assemble` afresh.

| command | writes | notes |
|---|---|---|
| `coscad validate F.assemble` | nothing | sources, constraint solve, screw reach |
| `coscad check F.assemble` | nothing | `OVERLAP` (exit 2), `contact`, `WARN` gap below `clearance` (exit 0) |
| `coscad design F.assemble` (design) | `F_asm.png`, `F_plate.png`, `F_design.json`, `.scad` exports | look at the PNGs; plates are provisional (bounding boxes): the printed bed is `next`'s |
| `coscad next [--strict] [-o BASE] F.assemble` | `F_bedN.stl`, per-part STLs, `F_manifest.json` (`coscad.next/1`); with `-o`, `BASE_…` instead | orientation, packing, printability warnings |
| `coscad plan [--png] F.assemble` | `F_plan.md`, `F_plan.json`, `F_stepN.scad`/`.png`, `F_final.png` | ordered steps, preload sheet, BOM, torque |
| `coscad site DIR F.assemble...` | static site in `DIR` | `site --index DIR name...` reorders without replanning |
| `coscad calibrate times.json` | stdout | fits plan weights to `{"builds": [{"plan": "F_plan.json", "step_seconds": [40, null]}]}` |
| `coscad instances F.assemble [-o J]` | JSON | physical leaf ids (`s/p`), transforms |

`--layout=shelf|compact|removable|elegant` (design stage and `next`) overrides the
file; see [BED-LAYOUTS](2026-11-30-BED-LAYOUTS.md). `next --strict` still writes
its beds, then exits 2 on any warning. Details: [MANUFACTURING](2026-07-24-MANUFACTURING.md)
(its Python slicer/printer sections are historical). Slicing and sending are
outside the compiler: `sol models/print.sol` with a `print.json`
([PRINT-DRIVER](2026-11-30-PRINT-DRIVER.md)). A `print.json` with `"assembly"` instead of
`"model"` slices `next`'s bed as packed, one slicer object per placement, and checks the
package against the manifest ([ASSEMBLY-PRINT-JOBS](2026-12-06-ASSEMBLY-PRINT-JOBS.md)).
Never send a print unless the user asked for that print.

## 7. Analysis

JSON reports go to stdout, or atomically to `-o FILE` (`stress` always writes
`part_stress.json` or the `-o` file). Every spec rejects unknown keys.

**Stress (one part).** Lines beside the geometry; newtons, world axes, faces are
single anchors or a plane through a datum.

```coscad
// bracket.coscad
foot = block 60 40 6
upright = block 60 6 44 |> y 34
arm = block 60 36 6 |> move 0 4 44 |> datum tip ctr 0 -16 3
main = foot |> add upright |> add arm

support bot
load @tip top 0 0 -20
stress material=pla safety=2 cell=3
```

`coscad stress bracket.coscad` gives deflection, peak von Mises, across-layer
tension and safety factors; exit 2 if the requested `safety` is missed. Other
lines: `load rt 0 0 -5`, `water fwd 10` (liquid to z = 10), `gravity`, and
`case NAME` to start named load cases. Linear, isotropic, solid (no infill),
layers along z: run two cell sizes, keep at least two cells through a wall, and
read the cell-centre peak beside the Gauss one. A load at a bare datum (no face)
is a singular point load. `coscad capabilities --json` lists materials.
[STRESS-COMMAND](2026-10-27-STRESS-COMMAND.md), [STRESS-CORRECTIONS](2026-11-10-STRESS-CORRECTIONS.md). Add `--view` to also get `REPORT.html` (open it: stress colours, the deformed shape with a stated exaggeration, supports, loads, the peak), one `REPORT-CASE.png` per load case and `REPORT-field.json`; they are written even when the safety factor is missed. Smoothed colours are corner means and read lower than the report's cell peak ([STRESS-VIEW](2026-12-09-STRESS-VIEW.md)).

**Stress (assembly, experimental).** `coscad stress F.assemble --bonded A.json
[--preview] [-o R.json]`. Every material, support, load and bond is explicit
(mates never imply bonds); no strength verdict. Start from
`experiments/assembly-fea/shelf.assemble` with `shelf-analysis.json`, then read
[INTEGRATION](2026-11-10-ASSEMBLY-ANALYSIS-INTEGRATION.md) and
[FEA-STEPS](2026-11-30-ASSEMBLY-FEA-STEPS.md) (current caps, printed infill, spring joints).

**Print geometry.** `coscad analyze printcheck part.stl` (or `.coscad`; the mesh as it will sit on the bed)
lists each body weakest first: bed contact, height, footprint width, a tip index (contact x half
width / height, for ranking only) and flags for a foot that starts on little, a shallow underside
rising from the bed, a tip index under 40 mm2, or a body in the air, each with a `could:` line.
`--gcode plate.gcode --at X Y` adds the sliced brim and supports. No verdict, exit 0.
[PRINT-GEOMETRY-CHECK](2026-12-10-PRINT-GEOMETRY-CHECK.md).

**Mass.** `coscad analyze mass part.coscad --density 1.24` (g/cm3, solid; without it
`mass_g` is null), or explicit components in one frame:

```json
{"schema": "coscad.mass-components/1", "components": [
  {"name": "body", "kind": "measured", "mass_g": 100, "center_mm": [0, 0, 0]},
  {"name": "bolt", "kind": "hardware", "mass_g": 10, "center_mm": [110, 0, 0]}]}
```

**Gears.** `coscad analyze gears mesh.json`: both parts modelled in mesh position. This
is `models/sg90-rack/press-fit/gear-mesh.json` (22 teeth driving a rack):

```json
{"schema": "coscad.gear-mesh/1",
 "driver": {"part": "pinion.coscad", "rotate": {"axis": [0, 0, 1], "origin": [0, 0, 0]}},
 "driven": {"part": "rack.coscad", "translate": [-1, 0, 0]},
 "teeth": 22, "driven_teeth": 0, "module_mm": 1.5, "face_mm": 4,
 "torque_n_mm": 176, "material": "pla", "steps": 24}
```

For a gear pair give the driven part `rotate` and its `driven_teeth` (or
`ratio`). Verdicts other than `ok` exit 2: `interference` (often just a driven
direction with the wrong sign), `loses contact`, `backlash over limit`.
`pressure_deg` is 20 (default) or 14.5 for the Lewis check; others are refused.
`"backlash": false` checks interference only (a clearance sweep).

**Belt.** `coscad analyze belt drive.json`: a closed toothed belt from its layout, no meshes. Pulleys in
the order the belt meets them; mm, N, N mm.

```json
{"schema": "coscad.belt-drive/1", "belt": {"pitch_mm": 2, "teeth": 70}, "tension_n": 5,
 "pulleys": [
  {"name": "motor", "at": [0, 0], "teeth": 20, "drive": {"torque_n_mm": 180}},
  {"name": "load", "at": [50, 0], "teeth": 20, "drag_n_mm": 20,
   "bearing": {"radius_mm": 5, "friction": 0.3, "clearance_mm": 0.15}}]}
```

Other pulley keys: `pitch_radius_mm` (smooth), `side` (`right` for a back-side idler), `tensioner`
(`along`, `from`, `to`), `screw` (`lead_mm`, `radius_mm`, `friction`, `axial_n`, `raises`:
`forward`/`reverse`/`both`). Tooth counts are whole numbers. A layout no belt can follow
(overlapping pulleys, a span through a pulley, a wrong-side idler the belt would cross itself
round) is an input error. It prints `Note:` and `Warning:` lines on stderr (teeth in mesh under 6,
a belt longer or shorter than its path, a span going slack, tensions that do not settle, a stalled
drive, the drag at each pulley that makes the belt jump); any warning exits 2. The tooth hold
figure is an uncalibrated estimate and friction is an input: [BELT-DRIVE](2026-12-11-BELT-DRIVE.md).

**Float.** `coscad analyze float hull.coscad` (solid PLA, fresh water) or a spec. Hull
length along x. Without a `displacer`, an **open** hull displaces only its walls
and reads as sinking; give the closed envelope and the opening.

```json
{"schema": "coscad.float/1", "body": "hull.coscad", "displacer": "envelope.coscad",
 "opening": "opening.coscad", "material": "petg", "water": "sea",
 "payload": [{"name": "cargo", "mass_g": 80, "center_mm": [0, 0, 10]}],
 "heel_deg": [0, 10, 20, 30]}
```

`float` has no verdict and exits 0 even when the part sinks: read
`upright.floats`, `reserve_buoyancy_g`, `stability.downflooding_heel_deg`.

**Flight.** `coscad analyze flight flight.json`: x aft, y right, z up, mm. The first
surface is the reference.

```json
{"schema": "coscad.flight/1", "mass_g": 200, "cg_mm": [35, 0, 0], "surfaces": [
  {"name": "wing", "mirror": true, "zero_lift_deg": -2, "cm0": -0.03, "cd0": 0.02, "cl_max": 1.0, "sections": [
    {"le": [0, 0, 0], "chord": 100, "incidence_deg": 2},
    {"le": [0, 300, 20], "chord": 100, "incidence_deg": 2}]},
  {"name": "tail", "mirror": true, "cd0": 0.02, "cl_max": 0.8, "sections": [
    {"le": [350, 0, 0], "chord": 60, "incidence_deg": -0.5},
    {"le": [350, 100, 0], "chord": 60, "incidence_deg": -0.5}]}]}
```

Verdict `ok` (static margin 0.19 here), else exit 2: `no lift`, `unstable` (CG
behind the neutral point), `no positive trim`, `stalls at trim` (here, with a
-2 degree tail). Methods and limits: [GEARS-AND-FLOAT](2026-11-21-GEARS-AND-FLOAT.md),
[FLIGHT-MODEL](2026-11-22-FLIGHT-MODEL.md), [MASS](2026-11-10-MASS-ANALYSIS.md).

## 8. Exit codes and gotchas

- **0** ran. **1** could not run: usage, missing file, syntax or geometry error,
  kernel failure, unknown instance or frame. **2** the design has a problem:
  `check` overlap, `next --strict` warning, part too big for the plate, hardware
  errors, loops that do not close, parts no `fixed` reaches, missed safety
  factor, gears/flight verdict, `belt` warnings. Other warnings alone stay 0.
- Diagnostics are on stderr as `Error: file:line:col: reason`; a design error
  can still leave partial outputs. For tools: `coscad validate --json F`, with
  `--stdin` for unsaved text, or `--project-stdin` for a `coscad.project/1`
  snapshot (`{"schema": ..., "files": [{"path": absolute, "text": ...}]}`).
- `stl` is for `.coscad`; `next`, `plan`, `check` need `.assemble`.
  There is no `--backend` since 2.0 (an unknown option); every command has `--help`.
- **Disconnected pieces are not reported by `stl`.** Wrap the part in a one-line
  `.assemble` and run `check`: the part then lists as `p#1, p#2`.
- **Rotations are about the origin**, not the part. `box |> x 10 |> rotz 90`
  swings it to y = 10. Rotate first, then move.
- `$` takes everything to its right, later stages included:
  `a |> cutat top $ cyl 2 10 |> rotz 45` rotates the cutter. Use parentheses.
- `a - b * c` and `a ⊖ b ⊕ c` are `(a op b) op c`: the last term is added back.
- Sphere and cylinder words use 50 facets, inscribed: a radius-50 cylinder is
  0.1 mm flat mid-facet. For a smoother one use `⮕ h (⭘ r)` (100).
- `Warning: N mm^2 of the surface lies exactly on a face pointing the other way`:
  the mesh has a zero-thickness sheet (two cuts meeting on one plane) or two
  bodies with no gap. The volume is still right; move one face a little or
  make the cuts one cut.
- Chamfer/rounding: at most half the smallest box side, or min(radius, h/2) on
  cylinders; checked. They apply to **all** edges. For one edge use
  `|> chamfer top+rt 2` or `|> fillet top+rt 2`: an edge of the bounding box
  (two faces), cut along its whole length; exact only where the part's own edge
  lies on its box. `|> extrude h c` chamfers an extrusion's rims by `c`.
- 2D/3D mismatches (extruding a solid, a 2D `main`, 2D ⊕ 3D) are errors.
- `wedge`: triangle in YZ, easy to get backwards. Check bounds and volume.
- `coscad words` refuses what has no word spelling (`▣ ◙`, frames) and inlines
  definitions; review the result before replacing a source with it.
- Bezier segments only touch their end points; small interior pulls vanish.
- `×N` that differs from the placements in `asm` warns; it prints N regardless.

## 9. Verify, do not eyeball

1. `coscad validate`, then `coscad stl`. Compare printed volume and bounds with
   numbers worked out by hand.
2. Probe with the kernel in a scratch `.coscad`. `main = a ∩ b` gives the
   interference volume; `(a ⊖ b) ⊕ (b ⊖ a)` tests equivalence. Empty is
   `Error: native: empty mesh`, exit 1: that is the zero result here, and any
   other message is a real failure. Never read a stale STL after an error.
3. For fits, intersect with the nominal mate (expect empty), then with the mate
   shifted by the tolerance (expect a volume).
4. `coscad check` for assemblies; every `contact` should be one you intended.
5. Look at a picture: `coscad design F.assemble` renders `F_asm.png` headlessly. A single
   part: `p ← part.coscad ×1` and `asm = p`.
6. `coscad next --strict` before slicing. Print a coupon for new fits; nothing
   here proves a printed fit or strength.

Never claim a command passed without its exit code.

## 10. Where things are

- [docs/README.md](README.md) indexes dated pages; the later date wins, except the
  living references listed there. Older pages mention OpenSCAD, `.py` scripts and
  trimesh: retired ([OPENSCAD-RETIRED](2026-10-29-OPENSCAD-RETIRED.md),
  [SOL-ONLY](2026-11-13-SOL-ONLY.md)).
- [2026-08-17-SYNTAX](2026-08-17-SYNTAX.md) modes, [2025-08-11-EXAMPLES](2025-08-11-EXAMPLES.md)
  index; start from `examples/topological/`, `examples/assemble/`, `examples/stress/`.
- [BACKEND-REVIEW](2026-11-09-BACKEND-REVIEW.md) before proposing another kernel.
- `src/Coscad/Parser/Grammar.hs` is the grammar; `test/Spec.hs` and `test/Tier/` the tests.
