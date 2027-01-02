# Changelog for `coscad`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## 2.1.1.0 - unreleased

Additions only.

- Add the source-only [printed track fit coupon](models/track-fit/README.md):
  nine 12 mm-pitch links, one sprocket and printed pins for unpowered fit
  checks ([#87](https://github.com/hyperswine/coscad/issues/87)). No API change.

- `stress --thermal REPORT --ref-temp C` applies an explicit saved temperature
  field to the part, including thermal-only free expansion, which keeps the
  multigrid solver ([#81](https://github.com/hyperswine/coscad/issues/81)).
- `coscad motion model.assemble --view` sweeps a named hinge or slide and
  reports sampled clearance, collisions, joint limits and effort with HTML
  playback. `.assemble` files gain the lines `hinge`, `slide`, `drive`,
  `resist` and `allow-contact`; static commands use the first driven pose, and
  `coscad site` links the playback ([#80](https://github.com/hyperswine/coscad/issues/80)).
- `capabilities` lists `motion` and `stress-thermal`.

- `coscad thermal part.coscad --view` also writes `REPORT.html` (a page that
  shows the surface coloured by temperature, with the hold, heat and
  convection faces, a section clip and a probe), `REPORT-field.json`
  (`coscad.thermal-field/1`) and `REPORT.png`. The picture shows the part
  turned over when the hottest point is in its lower half. A stepped run
  shows its final instant and states the hottest instant of the run, which
  is what the verdict judges
  ([#79](https://github.com/hyperswine/coscad/issues/79)). New in the
  library: `ThermalSurface` and `analyseThermalSurface` in
  `Coscad.Thermal.Part`, and `ScalarField`, `scalarPicture`,
  `thermalFieldJson` and `thermalPicture` in `Coscad.Stress.Field`.
  `ThermalReport`, `LineReport` and `analyseThermal` are unchanged.

## 2.1.0.1 - 2026-12-26

No change to the compiler's behaviour or its Haskell API.

- The VS Code extension is 2.0.3: it parses the thermal lines of 2.1 (`hold`,
  `heat`, `convect`, `thermal`), which 2.0.2 marked as errors
  ([#72](https://github.com/hyperswine/coscad/issues/72),
  [#78](https://github.com/hyperswine/coscad/issues/78)).

## 2.1.0.0 - 2026-12-26

Additions only: every 2.0 file, command and Haskell call behaves as before.

- `coscad export --dxf plate.coscad` writes a flat plate as a DXF for a CNC
  router: the outline and through holes on layer `THROUGH`, each pocket floor
  on a layer named by its depth. The kernel's inscribed polygons are written
  as circles and arcs, corners cut by a boolean are carried to the true
  circle, and hulled slots take their tangent lines. `--tool` and `--stock`
  print what a bit cannot cut and a thickness that differs; `--no-arcs` keeps
  the facets. A part with a sloped face or an undercut is refused with exit 2
  ([DXF-EXPORT](docs/2026-12-26-DXF-EXPORT.md)).
- `coscad thermal`: heat conduction in one part from `hold`, `heat`,
  `convect` and `thermal` lines, steady or stepped in time, with a verdict
  against the material's softening temperature
  ([THERMAL-COMMAND](docs/2026-12-26-THERMAL-COMMAND.md)). Additions
  only: `Thermal`, `Heat` and `emptyThermal` in `Coscad.Directive`,
  `parseProgramThermal`, and the modules `Coscad.Stress.Region` and
  `Coscad.Thermal.*`. `Analysis` and `parseProgramFull` are unchanged.

## 2.0.2.0 - 2026-12-26

First release on Hackage. Packaging only since the changes below were
written: synopsis, category, dependency bounds and doc files in
`coscad.cabal`; `cabal check` is clean and the test suites pass from the
source tarball.

- Detect narrow openings under sloped roofs and reject spurious pockets
  inside solid material. Prune section searches when choosing a print face.
  The `next` manifest includes `support_pocket_mm2` and `support_pocket_penalty`
  ([#53](https://github.com/hyperswine/coscad/issues/53)).
- Preserve the original generated geometry corpus as `--corpus v1`. The
  default v2 checks twist direction at an intermediate section
  ([#63](https://github.com/hyperswine/coscad/issues/63)).
- Check sampled assembly stiffness, cell sizes and reactions under gravity
  ([#65](https://github.com/hyperswine/coscad/issues/65)).

## 2.0.1.0 - 2026-12-22

Additions only: nothing in the 2.0.0.0 API, command line or exit statuses
changed (checked by `scripts/release-check.sol` against
`release/api/v2.0.0.0.txt`).

- Fit the effective modulus of a solid coupon from probe motion and report
  measurement bounds ([#65](https://github.com/hyperswine/coscad/issues/65)).
- Support closed, hollow, tapered and twisted sweeps with a symmetric
  face split for either twist direction ([#64](https://github.com/hyperswine/coscad/issues/64)).
- **Geometry regression tests.** Replay a seed, shrink failing programs and
  compare an older compiler ([#63](https://github.com/hyperswine/coscad/issues/63)).
- **Support removal.** `coscad analyze printcheck` locates narrow pockets
  under flat overhangs and suggests possible escape directions. The warning
  is advisory ([#53](https://github.com/hyperswine/coscad/issues/53)).
- **Editor support for current syntax.** VS Code recognises parametric shapes,
  shape-valued local bindings, sweeps, connected loft sections, frame-local
  stages and edge treatments. The editor resolves local names within their
  scopes ([#62](https://github.com/hyperswine/coscad/issues/62)).
- **Step pictures show hidden work from a second side.** When the usual view
  of a `coscad plan --png` step shows less than half of the step's new parts
  and screw heads, the picture puts the usual view on the left and, on the
  right, the view (of 16 tried, never from below) that shows them best. Such
  pictures are 2406 px wide; other steps are unchanged. The light now follows
  the camera, so a view from behind is lit as well as the usual one
  ([#52](https://github.com/hyperswine/coscad/issues/52)).
- **Build pages can show the build in use.** `coscad site` reads an optional
  `NAME.use.json` beside `NAME.assemble` (schema `coscad.site-use/1`): a list of
  snapshot assemblies, each with a title, text, parts to highlight and a view.
  They are rendered as `NAME_useN.png` and shown under the steps. A build
  without the file is unchanged. See REFERENCE, "Use snapshots on a build page"
  ([#57](https://github.com/hyperswine/coscad/issues/57)).
- **Haskell API additions.** `Coscad.Image.renderFocusedScenes` renders
  scenes with, per object, whether the picture is about it;
  `Coscad.Image.bestView` and `viewCandidates` choose the second view;
  `Coscad.Plan.Render.stepSceneFocused` gives a step's scene with those flags.
  `SceneObject`, `Scene`, `renderScenes` and `stepScene` are unchanged.
- **Embedding example.** `examples/haskell/ExampleEmbed.hs` parses and meshes a
  part in memory, and the `haskell-examples` suite checks its volume
  ([#50](https://github.com/hyperswine/coscad/issues/50)).
- **Reference corrections**, documentation only:
  - nested glyph transforms and their order, what `words` refuses, and that
    edge chamfers follow the bounding box
    ([#47](https://github.com/hyperswine/coscad/issues/47));
  - which lofts have no OpenSCAD export
    ([#48](https://github.com/hyperswine/coscad/issues/48));
  - what `validate`, `check` and `next --strict` guarantee; the man page said
    `check` exits 1 on an overlap, and it exits 2
    ([#49](https://github.com/hyperswine/coscad/issues/49));
  - the Haskell meshing entry points and what the command functions print
    ([#50](https://github.com/hyperswine/coscad/issues/50)).

## 2.0.0.0 - 2026-12-14

2.0 freezes the language, the command line and the public Haskell API (see
[docs/2026-12-14-V2-RELEASE-CRITERIA.md](docs/2026-12-14-V2-RELEASE-CRITERIA.md));
after it, changes start as GitHub issues. The licence is now MIT. The reasons
for each breaking change below are in
[docs/2026-12-14-V2-INTENT.md](docs/2026-12-14-V2-INTENT.md); the full surface
is in [docs/REFERENCE.md](docs/REFERENCE.md).

**The print driver left the repository.** `models/print.sol`, its libraries
(`models/lib/bambu.sol`, `bed.sol`, `filament.sol`, `sanity.sol`), the printer
certificates and `models/presets/` are gone, with the twelve per-job scripts
that used them. Slicing and sending are now a separate tool, `cofab`, which
reads the same `print.json` files. `coscad` itself is unchanged. See
[docs/2026-12-14-PRINT-TOOL-SPLIT.md](docs/2026-12-14-PRINT-TOOL-SPLIT.md).

Migrating from 1.x:

| 1.x | 2.0 |
|---|---|
| `coscad spec.assemble` | `coscad design spec.assemble` |
| `coscad part.coscad -o part.scad` | `coscad export --openscad part.coscad -o part.scad` |
| `coscad gears …` (also belt, float, flight, mass, printcheck) | `coscad analyze gears …` |
| `--backend=native` | remove it |
| `import Lib` | import `Coscad.Shape`, `Coscad.Dsl`, `Coscad.Codegen`, `Coscad.Geometry`, `Coscad.Stdlib` |
| `processNextTo e l s o f` | `processNext e defaultNextOptions {nextLayout = l, nextStrict = s, nextOutput = o} f` |
| `processCheckWith e k f` | `processCheck e defaultCheckOptions {checkKeepTemp = k} f` |

### Release, install and process

- **Licence: MIT** (was GPL-3.0-only), `Copyright (c) 2026 Jasen Qin (hyperswine)`.
- Release archives are named `coscad-<version>-<os>-<arch>.tar.gz` and listed in one
  `SHA256SUMS`. Linux binaries are built on Debian 12 and need glibc 2.36 or newer
  (1.6.0.0's Linux x86-64 archive needed 2.43); `release.json` records `minimum_glibc`.
- The Homebrew formula lives only in hyperswine/homebrew-tap; the in-repo
  `Formula/coscad.rb` and `scripts/update-formula.sol` are gone. The formula depends only
  on GMP. OpenSCAD is an optional, separate install.
- Changes after 2.0 start as GitHub issues (templates and CONTRIBUTING.md).

### Breaking: the 2.0 command line

- **Every invocation names a command.** `coscad spec.assemble` is now
  **`coscad design spec.assemble`** (`--layout NAME` unchanged), and the
  OpenSCAD source export `coscad part.coscad [-o part.scad]` is now
  **`coscad export --openscad part.coscad [-o part.scad]`**. A bare file
  argument is an error (exit 1) that names the new command. `export` takes a
  format flag so that other formats can be added later; writing `.scad` never
  needed OpenSCAD and still does not.
- **`--backend` is gone.** `--backend=native`, `--backend=native-experimental`
  and `--backend=openscad` are unknown options (exit 1). Drop the flag; geometry
  has been native-only since 1.6.0.0. `capabilities` keeps its constant
  `default_backend`/`backends` fields (`native`) for older tools.
- **Analyses moved under `coscad analyze`:** `gears`, `belt`, `float`,
  `flight`, `mass` and `printcheck` are `coscad analyze gears ...` and so on.
  The old top-level names are errors that name the new form.
- **One `stress` grammar.** The input's type chooses the analysis: a `.coscad`
  part takes `--full`, `--view` and `-o`; a `.assemble` model needs
  `--bonded FILE` (anywhere on the line, no longer only straight after the
  file) and takes `--preview` and `-o`. Mixing the two sets is an error.
- **One argument parser for every command.** Options may come before or after
  the files, every value option takes `--flag VALUE` or `--flag=VALUE`
  (`--at X Y` also takes `--at=X,Y`), `-o` is short for `--output`, an option
  may be given once, and an unknown option is an error on every command (in
  1.x only `validate` checked). `coscad <command> --help` and
  `coscad help <command>` print each command's options (exit 0).
  `capabilities` no longer needs `--json` (still accepted).
- Exit status is unchanged: 0 ok, 1 could not run, 2 design problem.
- `coscad doctor` reports OpenSCAD as an optional tool (found via
  `COSCAD_OPENSCAD`, PATH or the macOS app bundle, or not found); it is only
  needed to open `export --openscad` output and never fails doctor.
- `Coscad.Backend.parseBackend` and `Coscad.Mass.Command.massArgs` are removed
  from the library; the CLI parses its own arguments.
- VS Code extension 0.8.0: **Export OpenSCAD Source** and the new **Design
  Stage** command use the 2.0 words; the `coscad.backend` setting and
  **Select Geometry Backend** are removed.

### Breaking: the public Haskell API

- **`Lib` is removed.** It re-exported `Coscad.Shape`, `Coscad.Geometry`,
  `Coscad.Codegen`, `Coscad.Stdlib` and `Coscad.Dsl`; import those modules
  directly (examples/haskell/ shows how).
- **CLI internals are no longer library API.** `Coscad.Doctor`, `Coscad.Site`,
  `Coscad.Plan.Calibrate`, `Coscad.Mass.Command`, `Coscad.Stress.Command` and
  the trial solvers `Coscad.Stress.Experiment`, `Coscad.Stress.Cad`,
  `Coscad.Stress.Tetra` (with their solver `Coscad.Stress.Linear`) moved to
  the private sublibrary `coscad-internal` under `src-internal/`. The
  `coscad` executable, `coscad-experiments` and the test suite use it;
  packages that depend on `coscad` cannot. The public library goes from 72
  exposed modules to 63.
- **One entry point per command, no positional-argument chains.**
  `Coscad.Next.processNextWith`, `processNextLayout` and `processNextTo` are
  gone: call `processNext emit opts file` with
  `defaultNextOptions { nextLayout, nextStrict, nextOutput }`.
  `Coscad.Check.processCheckWith` and `processCheckIn` are gone: call
  `processCheck emit opts file` with
  `defaultCheckOptions { checkKeepTemp, checkScratch }`.
  `Coscad.Assemble.processAssembleLayout` is gone: `processAssemble` takes the
  `Maybe Layout` itself (`Nothing` keeps the file's).
- `Coscad.Codegen` no longer re-exports `showD`; import it from
  `Coscad.Format`.

### Other changes since 1.6.0.0

- **Belts in build plans.** `flexible=yes` on a part tells `coscad plan` it
  bends (a belt, cord or cable): its own way in is not checked, the parts it
  would shut in are planned before it, and it gets a step of its own with a
  note naming what it cannot slide straight past. The plans of the GT2 linear
  slide and both tall lifts now include their belt.

- **More of what a build plan can say.** `nut=loose` is a hex nut held against
  a flat face by hand, not preloaded into a pocket. `slide=FACE:MM` on a part
  brings it in beside its seat and then slides it home. `plan steady=hand`
  accepts an assembly that has to be held while it would tip over. A peg or
  sleeve with clearance is no longer brought up through the bench: it has to
  come off the end of what it fits. Seventeen more models have build plans in
  the manual, the belt propeller drive, one-cylinder engine, bow launcher and
  both bolted gliders among them.

- **Belt and gear analysis fixes.** `coscad belt` refuses layouts no belt can
  follow: overlapping or touching pulleys (not only neighbours), a span
  through a pulley it does not join, and a wrong-side pulley the belt would
  wrap some 360 degrees and cross itself round (an honest wrap over 180
  degrees on the larger pulley of an open drive, and crossed drives, still
  pass). A belt shorter than its path with no tensioner now warns. A screw
  lowers its load in the direction that does not raise it (`screw.raises`,
  default `forward`), so a thread that is not self-locking drives the belt
  that way instead of being charged its raising torque both ways. The span
  tensions are iterated until they settle and say so when they cannot,
  instead of reporting runaway figures. Pull and hold are compared within each
  direction (`by_direction`, `hold_margin`), span tensions below zero are
  flagged `goes_slack`, and tooth counts must be whole numbers.
  `coscad gears` uses `pressure_deg` for the Lewis factor (20 degrees from
  Shigley table 14-2, now to 400 teeth; 14.5 degrees from the classic table;
  others refused), caps the free play search's step at 1/16 of a tooth so a
  loose mesh is not stepped over a tooth, counts a step with no contact as 0
  pairs, reports `contact_checked`, `overlap_threshold_mm3` (settable as
  `overlap_eps_mm3`) and `notices` (backlash not judged without a limit;
  contact not checked with `"backlash": false`), printed as `Note:` lines.

- **Belt drive analysis:** `coscad belt drive.json` works a closed toothed
  belt out from its layout: path length against the belt, wrap and teeth in
  mesh at each pulley, the tensioner's range and where it fits, span tensions
  for both directions, the belt pull across each pulley against a first-order
  estimate of what its teeth hold, the least static tension that holds, the
  tension at which a drive of known torque stalls on bearing friction, and
  the drag at each pulley that makes the belt jump. Loads are lead screws
  (lead, radius, friction, flank), bearings under the belt's side load and
  plain drag torques. Warnings and notices go to stderr; warnings exit 2.
  `capabilities` lists `belt`.
- **Plan and site: a picture of the finished assembly.** `coscad plan --png`
  and `coscad site` also render `NAME_final.png`: every part and screw head in
  the assembly's own frame. The site's index shows it for each build, where it
  used to show step 1.
- **Plan: a screw with `through=` is drawn at its hole.** The head of a face
  fastener was placed at the far side of the clamped part's bounding box, so a
  screw through a thin flange of a deep part (the spiral launcher's base, step
  12) floated in front of it. The head now sits `through=` above the clamped
  part's near face; without `through=` nothing changes. The driver path and
  the shank check use the same point.
- **2D sections, stages in a frame, edge chamfers.** A profile under an
  offset, a revolve or a loft may hold booleans, holes, hulls and other
  offsets: the whole 2D expression is evaluated in the kernel. A loft
  profile must come out as one piece, with the same number of holes at
  every height. `|> in @frame (stages)` runs stages in a frame's own
  coordinates, with anchors on the part's own box though it was turned.
  `|> chamfer EDGE size` and `|> fillet EDGE radius` cut one edge of the
  bounding box (`top+rt`); `|> extrude h c` chamfers an extrusion's rims.
  Revolving a 2D hull and lofting an offset or boolean profile are no
  longer refused. `capabilities` lists `sections`, `in-frame` and
  `edge-chamfer`. See `docs/2026-12-10-SECTIONS-FRAMES-CHAMFERS.md`.

- **Shape definitions and `sweep`.** `NAME = shape (a, b) BODY` defines a shape
  with numeric parameters, called like a built-in shape, `NAME 1 (w - 2)`; the body sees the
  file's numbers and shapes and its parameters. `sweep PROFILE x y z ...`
  (or `PROFILE |> sweep ...`) carries a 2D outline along a path of points,
  mitred at corners and without twist; a path too tight for its profile is
  refused. `sweep` is now a reserved name. `capabilities` lists `shape-defs`
  and `sweep`. See `docs/2026-12-10-SHAPE-DEFS-AND-SWEEP.md`.

- **One captive-spring checker.** `models/lib/spring-check.sol` takes the
  spiral scale and the model directory. The two `check-spring.sol` files
  only pass their numbers. The v1.6.0.0 ARM64 backfill workflow is gone;
  it called the removed Python packager.

- **Shared `fmin`/`fmax`.** The copies in the Sol scripts now call
  `models/lib/num.sol`. A tie (NaN, or +0 against -0) still keeps whichever
  argument the old line kept. `ps` that prints four decimal places is
  `N.psFixed`. The Debian compiler packages for CI and release live in
  one action; the suite still runs once with the OpenSCAD oracle off
  before the oracle tiers.

- **Filament-cutter corner.** On the X1C and P1S, `models/print.sol` refuses a
  part or prime tower that enters the profile's `bed_exclude_area`: the
  rectangle from (0, 0) to (18, 28) mm. The A1 and X2D profiles list no
  such area, and none is added. A job can clear the field in its own
  machine settings. The edge of the rectangle is still printable.

- **Print beds match the four printers.** `models/print.sol` reads each
  machine preset's height as well as its area, and a two-filament X2D job
  must stay in the area both nozzles can reach. The default `plate` height
  stays 250 mm, which is the stock X1C and P1S printable height (the
  machines are 256 mm; Studio keeps 6 mm for Z hop). An A1 is 256 mm and an
  X2D main nozzle is 260 mm. The measured profiles are in
  `models/presets/README.md`.

- **Every Sol script runs.** The last six pieces that stopped for a missing
  Python helper are ported (docs/2026-12-06-SOL-PORTS-FINISHED.md): the
  balanced glider's verifier, the globe builds' mesh checks, slice
  preparation and toolpath checks, `fea-reference`'s independent solver
  (`scripts/lib/fea.sol`), and the project exporter and package reader
  behind `prepare-projects` and `verify-prepared`. Each reproduces the
  outputs its Python version left, within explained tolerances. Mesh
  booleans are CoScad's own kernel. Small helpers that many scripts had
  copied now live once, in `models/lib/tools.sol` and `models/lib/num.sol`.
  The test suite gains `--oracle-only`, and CI runs the full suite once
  without OpenSCAD, then only the oracle tiers with it.

- **One profile evaluator.** Lofts, 2D offsets and revolves now evaluate
  their 2D profile through one shared walk (`Coscad.Profile.contour`), with
  each keeping its own vertex order, limits and diagnostics
  (docs/2026-12-06-SHARED-PROFILES.md). Offsets and revolves now accept a
  profile mirrored along Z (the identity on an XY outline) and a `RotAxis`
  turn about Z, as lofts already did; revolves of profiles turned by
  multiples of 90 degrees use exact quarter turns (coordinates move by at
  most 3.6e-15 mm). Loft and offset output is unchanged. `coscad mass -o`
  shares the other reports' output path (same refusal to overwrite the
  input).

- **`coscad next -o BASE`** writes `BASE_manifest.json`, `BASE_bed<N>.stl` and
  `BASE_next_*` instead of writing beside the assembly, creating BASE's folder
  (`-o` before or after the file). `models/print.sol` uses it for assembly
  print jobs, which slice `next`'s bed as packed
  (docs/2026-12-06-ASSEMBLY-PRINT-JOBS.md). The design stage's
  `_plate.png` line now says the plate is provisional (packed from bounding
  boxes; the printed bed is `next`'s).

- **Library: the one-value `Backend` type is removed.** Manifold with
  CoScad's tessellation is the only geometry backend for good
  (docs/2026-12-05-MANIFOLD-ONLY.md). `renderShape`, `processStress` and
  `processNextLayout` lose the backend argument; the `...WithBackend` and
  `...InBackend` functions and `renderPartWith` are gone in favour of the
  shorter names. The command line is unchanged: `--backend=native` is still
  accepted and `--backend=openscad` is still an error.

- **Doubled surface warning:** `coscad stl`, the design stage and `coscad
  next` warn when part of a finished mesh lies exactly on a face pointing the
  other way (a zero-thickness sheet, or two bodies with no gap), with the
  area and a point on it.

- **Fixed: a part refused at an exact tangency.** An operand carrying a
  zero-thickness folded sheet with real area (two cuts meeting exactly on one
  plane) came back from the kernel's importer with a different volume and was
  refused as "near-coincident operand is unresolved". Such an operand is now
  imported a second time with folds left alone and accepted when its volume
  is kept. The refusal that remains states the size of the change.

- **Numeric functions and repetition:** arithmetic gains `sqrt abs sin cos tan
  asin acos atan atan2 hypot min max pow mod floor ceil round` and `pi`
  (angles in degrees), applied by juxtaposition: `r * cos (i * 30)`.
  `repeat i n SHAPE` is the union of SHAPE for `i` = 0 to n-1, and inside
  `poly`, `each i n { x y ... }` gives the braced points once per index, so a
  curve or a ring of teeth is written in the file instead of generated.
  `let NAME VALUE` names a number for the shape after it, or for the rest of
  a group of polygon points. `pi`, `repeat` and `let` are now reserved names.

- **Bed layout presets:** `plate … layout=NAME` in an `.assemble` file, or
  `--layout=NAME` on the design stage and `coscad next`, arranges the plates:
  `shelf` (the default, unchanged), `compact` (fewest plates, then least plate
  used), `removable` (a clearance per part from its bed contact and shape) and
  `elegant` (copies of a part side by side in centred rows). The tesseract
  example goes from two plates to one under each new layout.

- **Flight model:** `coscad flight flight.json` solves a vortex lattice over
  every lifting surface and reports lift slope, neutral point, static margin,
  trim speed, induced drag, glide ratio, sink rate and the most loaded section.
  Exit 2 when unstable, untrimmable or stalling at trim. It agrees with AR 6
  wing theory; on the balanced glider it puts the neutral point at 101.1 mm
  (hand estimate 105.1).

- **Gear mesh analysis:** `coscad gears mesh.json` sweeps a driver through one
  tooth (or a given span) with the driven part linked by a ratio, on the real
  meshes: interference, gap, backlash each way, tooth pairs in contact and an
  optional Lewis root stress. Exit 2 on interference, lost contact or backlash
  over a limit. The SG90 rack and pinion measures 0.37 mm of backlash, as designed.

- **Hydrostatics:** `coscad float part.coscad|float.json` brings back the
  boat checks the Sol cutover removed with the Python verifiers: draft, trim,
  reserve buoyancy, the righting-arm curve and downflooding, in Haskell with no
  external libraries. It reproduces the recorded beach-outrigger and twin-boat
  numbers.

- **Faster manual builds:** `coscad site` writes `<name>/build.json` for each
  build, and `coscad site --index DIR name ...` rewrites the index from those
  without planning. `scripts/build-manual.sol` caches each build's pages under a
  hash of its inputs and the `coscad` binary (`OUTDIR-cache`, or `MANUAL_CACHE`),
  so an update replans only the builds that changed: 409 s cold, 5 s unchanged.

- **Assembly analysis:** `coscad instances` exports recursive physical identities,
  transforms, print frames and source hashes. `coscad stress model.assemble
  --bonded analysis.json` connects explicit rectangular supports, loads and bonds
  to experimental Hex20 FEA for grid-aligned orthogonal solids. Placement constraints
  retain geometric meaning; no implicit mechanical joints or strength verdict.

- **Mass and balance:** `coscad mass` reports native solid properties or combines
  explicit component/hardware masses. Shared mesh moments improve translation
  stability and remove the planner's duplicate centroid calculation. The optional
  `scripts/slice-mass.py` reader estimates Bambu deposited-filament mass in an
  explicit assembly frame, with measured-mass overrides and source hashes.
  See docs/2026-11-10-MASS-ANALYSIS.md for supported modes and limitations.

- **Stress boundary selection and output consistency:** plane selectors now
  choose one nearest exterior voxel plane and reject equally close alternatives,
  rather than clamping/loading multiple steps. Across-layer tensile demand is
  nonnegative under compression. A completed report is published atomically
  and references immutable source/STL/SCAD files with SHA-256 hashes through
  `artifacts`; readers must use these paths instead of assuming flat companion
  filenames. Failed runs preserve the prior report and its artifacts.
- **Bonded shelf validation:** symmetric/asymmetric three-body fixtures,
  independent scikit-fem/SciPy comparison and three mesh levels. Displacement
  and interface-resultant refinement passes; peak stress and physical printed
  strength remain unqualified. See docs/2026-11-10-BONDED-SHELF-VALIDATION.md.

- **`coscad words` renders a file back as the word vocabulary**, and the
  bed-anchored family gets its words: `block x y z` (■ ▬), `pillar r h` (◎),
  `spike r h` (▻), `prism n r h` (⎏) and `poly x0 y0 ...` join `frustum` in
  every mode, reserved like their siblings. The renderer keeps each
  definition on its line, turns transforms into pipeline stages, and
  refuses, naming the construct, what words cannot spell yet (chamfered
  or rounded ▣ ◙ ⌭ ⌽, arbitrary-axis rotations and matrix transforms,
  mating frames, tags, profiles beyond Triangle/Pentagon/Circle); the
  round-trip suite reparses and meshes every case. First step of the
  words-over-glyphs pivot (docs/2026-11-08-WORDS-OVER-GLYPHS.md).
- **Found by that suite, fix pending:** a partial revolve (under 360°) of
  a profile with an edge lying on the axis — the half-plane cut of a
  circle centred on the axis, as in `⭘ 4 |> revolve 90` — fails with
  `indexed mesh has invalid triangle indices`. The same profile revolves
  fully, single-point axis contact revolves partially, and offset
  profiles revolve partially; only the on-axis chord under a partial
  angle breaks the kernel bridge's mesh.
- **`frustum r1 r2 h` joins the language.** The truncated cone is now a
  word shape in every mode, sitting on the XY plane like `◎` and `▻`
  (`r2 = 0` is a cone, `r1 = r2` a cylinder, `r1 = 0` an inverted cone).
  It replaces the cone-intersect-cylinder idiom the orbit-tower models
  hand-roll four times, and the constructor was realigned to the family's
  radii-first-height-last order (`tube ro ri h` precedent), so the
  Haskell DSL's `Frustum` now takes `r1 r2 h` too. Documented in the man
  page, SKILL.md, README, the syntax doc and the editor; the architecture
  review's promote-or-drop question is resolved in favour of promotion.
- **Loft validation speaks the kernel's truth.** An offset inside a loft
  profile is refused at parse time (`in loft profile: ... offset the solid
  or the profile outside the loft instead`) instead of validating,
  exporting a `.scad` that uses it, and failing natively at render time.
  Loft profile checking (`loftErrors`, `loftMethod`, `profileVerts`) moved
  from the `.scad` emitter into `Coscad.Loft`, so the parser no longer
  depends on the emitter, and what the front end accepts is exactly what
  the kernel accepts. See docs/2026-11-08-ARCHITECTURE-REVIEW.md.
- **`↯` offsets have no silent default.** The offset amount is the right
  operand's one characteristic radius. Radius carriers now include
  cyl/zcyl/xcyl/ycyl/tube/cone/prism, so `↯ (cyl 4 2)` offsets by 4
  instead of silently by 1 (the frontend-review finding); any other right
  operand, such as a cube, is a parse error naming the fix.
- **The planner no longer treats difference cutters as placed parts.**
  `instancesOf` walked both sides of a difference, so a tagged cutter
  could become a step in the build plan; only the positive side keeps
  physical instances (the other open frontend-review finding).
- Internal layering from the architecture review: the analysis directives
  (`support`/`load`/`stress`) moved from `Coscad.Stress.Spec` to the
  neutral leaf `Coscad.Directive`, so the parser no longer depends on the
  stress feature; the part, fastener and joint hint validators and the
  plan weight and setting names moved to `Coscad.Plan.Options`, one home
  shared by the `.assemble` grammar and the planner; `roundTo3` lives in
  `Coscad.Format` and `Json.jnum3` uses it.
- **`cabal build` is the whole build.** The pinned geometry kernel
  (Manifold 3.5.2 and its CrossSection dependency Clipper2 2.0.1,
  `native-kernel.lock.json`) is now vendored under `third-party/` and
  compiled into the `coscad` library by `cxx-sources`, so `scripts/build-manifold.py`,
  CMake, pkg-config, `PKG_CONFIG_PATH` and the `.native/` prefix are gone
  and nothing is downloaded during a build. The `-D` flags in `coscad.cabal`
  mirror the lock's old CMake configuration (`MANIFOLD_CROSS_SECTION`,
  `MANIFOLD_PAR=-1`, `CLIPPER2_MAX_DECIMAL_PRECISION=8`),
  `third-party/manifold/include/manifold/version.h` is the generated header
  checked in instead, and `cabal-version` rises to 2.4 so the vendored trees
  can be described with file globs (older glob syntax silently dropped dotted
  names such as `clipper.core.h` from `sdist`). Upgrading needs GHC 9.8 and a
  C++17 compiler.
- **Surfaces of revolution.** `⟲ angle profile` (pipeline `|> revolve angle`,
  `Revolve` in `!simple`) revolves a 2D profile about the Y axis through the
  pinned Manifold kernel; profile y becomes height and only the +X half is
  kept, matching OpenSCAD's `rotate_extrude`. An optional second number sets
  the segment count (`⟲ 360 64 p`, `|> revolve 90 64`); without it the kernel
  default applies. Union, difference and intersection distribute over the
  revolve; hull and minkowski under a revolve are refused with a fix. The
  `.scad` export emits `rotate_extrude`, intersecting crossing profiles
  with their +X square first (OpenSCAD refuses crossing profiles).
- **`coscad plan` works on the meshes.** Mass and centre of mass, bench
  footprints and part-on-part contact patches come from the native meshes,
  not bounding boxes. Every part's ways in (a 26-direction lattice plus its
  joint, mate-frame and own axes) are swept against every other part, so a
  path that is blocked, too tight for fingers, or comes up through the
  bench is refused, and a part that would bury another's last way in is
  ordered after it (cap `after=` hints are no longer needed). See
  docs/2026-10-29-PLAN-EASE.md.
- **`joint push|drop|screw moving host [pitch=] [axis=]`** declares how a
  printed joint is made, its axis taken from the mate. Screw joints count
  turns (engaged length over pitch) and must spin clear of placed parts and
  leave room to grip; drop joints hold only by gravity or capture.
- **Ease of assembly.** Joint alignment costs its Fitts index (engaged
  length over play); the planner counts the hands each move and each flip
  needs (a part is held by a made joint, a stable rest or capture; anything
  else needs a hand) and charges per hand beyond two; finger room is
  costed. New weights `insert turn hand finger part fastener nut`; the
  thresholds behind the old weights are plan settings (`driver_angle`,
  `standing_angle`, `slender`, `driver_length`, `driver_margin`,
  `phase_tau`, `step_parts`, `finger_size`, `contact`, `settle`,
  `sweep_step`, `shell`, `infill`).
- **`coscad calibrate times.json`** fits the weights to timed builds
  (non-negative least squares on each step's cost terms) and prints a
  `plan` line in seconds. Plan JSON records each step's terms and cost, the
  direction each part goes in, part masses, and joint kinds and turns.
- Tesseract III's build instructions are generated with `joint` lines and
  no ordering hints. The old bolted tesseract is now reported as
  unbuildable from rigid parts (its box-based plan ended by placing the
  inner cube inside the closed frame).
- `capabilities --json` adds `plan-geometry`, `plan-joints` and `calibrate`.

## 1.6.0.0 - 2026-10-29

1.5.0.0 was recorded here but never tagged or published, so this is the first
release to carry its changes (native planner and site images, mandatory print
preflight, VS Code 0.6.0) as well as the ones below.

- **OpenSCAD retired.** Geometry is always native: CoScad's tessellation plus
  the pinned Manifold kernel, which every build now links (the Cabal
  `manifold` flag and the OpenSCAD-only `-f-manifold` build are gone).
  `--backend=openscad` is an error that points at the `.scad` export;
  `--backend=native` and `--backend=native-experimental` are accepted as
  no-ops. Manifests and stress reports record the backend as `native`
  (previously `native-experimental`). `capabilities --json` lists only
  `native` and adds the `openscad-retired` feature. See
  docs/2026-10-29-OPENSCAD-RETIRED.md.
- `coscad doctor` reports the linked kernel and the image renderer and runs a
  native round trip; it no longer probes OpenSCAD or BOSL2. The compiler reads
  no `COSCAD_OPENSCAD`, `COSCAD_BOSL2` or `COSCAD_OPENSCAD_TIMEOUT`.
- The design stage (`coscad spec.assemble`) renders `spec_asm.png` and
  `spec_plate.png` (or `spec_plateN.png`) natively, so its output is viewable
  without OpenSCAD. The `.scad` files it writes remain as exports.
- `check` intersects close pairs with the kernel only; the OpenSCAD polyhedron
  export, far-away marker and CGAL operand-order retry are removed.
- **OpenSCAD is the test suite's oracle only.** The runner moved to
  `test/Oracle/OpenScad.hs`. The geometry tier renders every example natively
  against `test/golden/geometry.txt` (goldens are now recorded from native
  renders) and, when OpenSCAD 2025.05+ is installed, also checks OpenSCAD's
  renders and the independent probes. Without OpenSCAD, or with
  `COSCAD_OPENSCAD=none`, those checks are skipped and say so.
  `test/golden/native-supported.txt` is removed: every golden must render
  natively.
- CI replaces the OpenSCAD-only job with a no-OpenSCAD job that runs the whole
  suite with the oracle off; the release workflow runs every tier, geometry
  included. `pipeline.lock.json` moves the OpenSCAD and BOSL2 pins to the
  `test` scope with unchanged hashes.
- Model build, render and verify scripts, the manual build and the pipeline
  comparison script no longer call OpenSCAD.
- VS Code 0.7.0: refuses an `openscad` backend setting on a 1.6 compiler with
  the reason, maps `native-experimental` to `native`, renames "Compile to
  OpenSCAD" to "Export OpenSCAD Source", and fixes an intermittent `EPIPE` in
  its language-server test that turned CI red.

## 1.5.0.0 - 2026-10-28

- **Native planner and site images.** Kernel builds now render `plan --png`
  and `site` through native meshes and a built-in CPU renderer, without
  launching OpenSCAD or requiring a GPU/display. Cache meshes across steps;
  retain highlights, rest orientation, screw-head markers and bench geometry.
  Add orthographic framing, depth testing, lighting, antialiasing and PNG output.
  `--backend=openscad` remains an explicit alternative. Failed image generation
  fails the command instead of silently publishing missing images.
- **Mandatory print preflight.** Check the actual sliced plate type and
  bed/nozzle commands against intended presets before every Bambu dispatch.
  Validate first/subsequent-layer temperatures and uploaded content hashes;
  refuse mismatches, missing or ambiguous data and stale validation reports.
- Add threaded tesseract and printed 2020 shelf prototypes, fit-test layouts,
  revised brim/adhesion trials and owner-reported physical outcomes. Preserve
  evidence of the incorrect 35°C slices and corrected 55°C P1S retry.
- **VS Code 0.6.0.** Honor image backend selection and refuse unsupported
  selection on older compilers. Avoid false analysis-directive errors from
  stale compilers and explain how to update them.
- Pin PNG dependencies and add renderer/CLI/site regression coverage. Validate
  67 PNGs across six existing builds with OpenSCAD forbidden, including the
  cube and bolted tesseract.

## 1.4.0.0 - 2026-10-28

- Release the native geometry and stress workflows as prebuilt macOS ARM64
  and Linux x86_64 archives. Include pinned native-kernel license notices,
  build provenance and checksums. The shared Homebrew tap installs the
  macOS archive without GHC, Cabal or a source checkout.

- **`coscad stress part.coscad [-o part_stress.json] [--full]`.** A part file
  may now carry `support`, `load` and `stress` lines; the command renders the
  part with the selected geometry backend, voxelizes it, solves small-strain
  elasticity with 20-node hexahedra in Haskell and reports deflection, peak
  stress, across-layer tension and safety factors against a material table.
  Exit 2 when the requested safety factor is not met. No Python or Gmsh is
  needed; `scripts/mesh-fea-tetra.py` is removed and `coscad-experiments
  voxel-mesh` writes tetrahedral meshes for the earlier Tet10 experiments. See
  docs/2026-10-27-STRESS-COMMAND.md.

- **The native geometry backend is the default.** In a build with the
  pinned kernel (the Cabal flag `manifold`, now on by default), `coscad
  stl`, `coscad check` and `coscad next` render through the Haskell
  tessellation and Manifold 3.5.2 without launching OpenSCAD;
  `--backend=openscad` opts out per command, and `--backend=native` is
  accepted as an alias of `native-experimental`. `Coscad.Backend` exports
  `defaultBackend` (native with the kernel, OpenSCAD without); `--help`
  and `coscad doctor` name the default of the binary at hand, and doctor
  reports the linked kernel version and renders its test part through
  every available backend. A build made with `-f-manifold` is the
  OpenSCAD-only build of before and refuses `--backend=native`. OpenSCAD
  remains required for the opt-out, for `plan --png` and `site` step
  images, and for the test suite's geometry tier.

- **Native coverage: 2D offsets and lofts.** The `↯` operator renders
  natively through Manifold's CrossSection (Clipper2, the library OpenSCAD
  itself uses; `native-kernel.lock.json` now pins Clipper2 at Manifold's
  own revision and `scripts/build-manifold.py` builds it in tree with
  `MANIFOLD_CROSS_SECTION=ON`, still without downloading during the kernel
  build). Lofts are tessellated by the new `Coscad.Loft` exactly as BOSL2's
  `skin()` builds them: the same profile vertex order, the same `reindex`
  and `distance` correspondences, the `min_edge` quad split and the
  orientation rule; `examples/loft.coscad` matches OpenSCAD's volume to
  the third decimal. Every tracked example (75) now renders natively and
  is listed in `test/golden/native-supported.txt`. An offset inside a loft
  profile, an offset of a composite 2D shape and nested offsets are still
  explicit errors, never a fallback.

- **OpenSCAD STL renders use OpenSCAD's Manifold backend** when the
  installed OpenSCAD understands `--backend` (2025.05 or newer), as the
  planner images already did. This removes the CGAL assertion on
  `models/beach-outrigger/beach-outrigger.coscad` and makes the opt-out
  path 15 to 25 times faster on boolean-heavy parts. `openscadStlArgs`
  takes the flag; `openscadStlArgsIO` probes once per call;
  `renderStlFileWith` lets a caller pick CGAL explicitly, which the test
  suite's exact symmetric-difference probes do (OpenSCAD's multithreaded
  Manifold backend is not run-to-run stable on exactly coincident faces).

- **Build and CI.** `ci.yml` and `release.yml` build and cache the pinned
  kernel with `scripts/build-manifold.py` before `cabal build`; one CI job
  keeps building with `-f-manifold`. The Homebrew formula is unchanged and
  will need the kernel build step (`python3 scripts/build-manifold.py`
  plus `PKG_CONFIG_PATH`) or `-f-manifold` before the next release.


## 1.3.0.0 - 2026-10-21

- **`coscad validate --json` and `--stdin`.** `--json` prints one JSON
  document (`coscad.validate/1`: `valid`, `exit`, and `diagnostics` with
  severity, file, line, column, message and excerpt) instead of stderr
  text; the exit status is unchanged. `--stdin` validates the file's text
  from standard input (an unsaved editor buffer); references still resolve
  from the file's directory. The structuring lives in `Coscad.Diagnose`,
  so tools stop re-parsing compiler output. `loadAssemblyText` loads an
  assembly from supplied text.

- **Library commands return their failures.** No module under `src/`
  exits the process or prints diagnostics any more. Commands
  (`processAssemble`, `processNextWith`, `processPlan`, `processCheck*`,
  `processSite`, `compilePart`, `renderPart`, `runDoctor`) return
  `IO (Either Failure ...)`, where a `Failure` carries the exit status
  and the exact lines to print, and take an `Emit` callback for warnings
  and notes (`Coscad.Report`: `stderrEmit`, `silent`, `collecting`).
  `loadAssembly` takes the emitter too. `app/Main.hs` prints and exits.
  CLI messages and exit statuses are unchanged, except that `plan`'s
  `note:` / `warning:` lines are now `Note:` / `Warning:` like every
  other command, and `plan` design errors print after its progress lines.
  A test forbids exits, and stderr writes outside `Coscad.Report`, in
  library code.

- **Anchor warnings point at the call and reach the editor.** Attachment
  nodes now carry the line and column of their keyword or glyph, so a
  floating anchor is reported as `Warning: file:line:col: 'at top' ...`,
  also inside other definitions, on continuation lines and in an
  assembly's `asm`. `coscad validate` prints these warnings for parts too
  (exit status stays 0), which is what the editor runs on save.

- **Silent cases now reported.**
  - A printed part whose `×n` differs from its placements in `asm` warns
    at its declaration: `next` prints n copies while `plan` and `check`
    see the placements. It is a warning, since printing spares while
    showing one copy is deliberate in some assemblies. `×0` parts and
    subassembly placements are unaffected.
  - An anchor that does not sit on its geometry warns when the part is
    compiled: `at` or `on` on a face a cut removed entirely, and any
    anchor on a part turned by a non-right angle (see docs/2026-07-24-TOPOLOGICAL.md).
  - `k = 2 ^ 3` (and `**`) now says `^` is not an arithmetic operator
    instead of "expecting a shape". A boolean operator after a pipeline
    (`a |> move 1 2 3 ⊕ b`) now asks for parentheses instead of
    "expecting |> or end of input".

- **Print photos in Git LFS.** Camera photos under `models/` (27 files,
  2.8 MB) are now stored in Git LFS (`.gitattributes`); renders and
  diagrams stay in git. History is not rewritten: earlier commits still
  hold the original images. Run `git lfs install` (or `git lfs pull`
  after cloning) to get the photos rather than pointer files.

- **Repo hygiene: generated files are no longer committed.**
  - 191 generated files were removed from git (they stay on disk). These are
    example scenes (`_asm`, `_plate`, `_part_`, `_next_`, `_step*`
    `.scad`/`.png`), `_design.json`, `_plan.json`/`_plan.md`, and the
    example manifests, including the 9 that had drifted from what the
    current compiler writes. `.gitignore` now covers them, and the
    tesseract `.gitignore` that re-included its step scenes is gone.
  - Still committed: every print record under `models/` (the `next`
    manifest, the `_next_` part scenes, `print-run.json`,
    `validation.json`), the orbit-tower manifest, the tesseract
    adhesion-retry `verification.json`, the greaser reference manifest,
    and the hero/photo images.
  - The plan tests for the ball and the bolted tesseract now generate
    `_plan.md` in a scratch copy instead of reading a committed one.
  - The design PDF moved to `docs/design/assembly-instruction-generator.pdf`.
  - `openscad-stl.sh` moved to `scripts/openscad-stl.sh`.
  - Removed `zip-project.sh` (use `git archive`), the unused default
    `Setup.hs`, and `examples/archive/debug*`/`test_*` scratch files.
  - New `haskell-examples` test-suite keeps `examples/haskell/` compiling.
  - `examples/assemble/tesseract/requirements.txt` pins exact versions.
  - New `.gitattributes` keeps macOS `._*` files out of `git archive`.
  - The README says a bare `pipeline-lock.py --check` also SSHes to the
    print host. In a plain checkout, use `--scope source --scope render`.

- **Docs.**
  - `docs/2026-08-17-SYNTAX.md` said `coscad check` exits 1 on an overlap; it exits 2.
  - Dropped the stale "`.assemble` files always resolve in legacy mode".
  - The README and `--help` exit-status text now lists every exit-2 case
    the man page lists: `next --strict`, and a part that does not fit the
    plate.
  - The README module map lists every module.
  - CI runs `scripts/check-docs.py`, which fails when the README, man
    page and `--help` disagree on the command list or the exit-2 cases,
    when known stale text comes back, or when a module is missing from
    the map.

- **Faster name resolution.** Definitions still resolve in rounds,
  dependencies first, but a pending definition is parsed again only when
  a name in its text was resolved in the previous round. Before, every
  pending definition was re-parsed each round. A 1200-definition chain
  now validates in about 0.2 s instead of 6.5 s; a 400-definition chain
  takes 0.04 s instead of 0.7 s. That helps validate-on-save in VS Code.
  Results and error messages are the same, including which error is
  reported when several apply.

- **Internal: the test suite is split by tier.** `test/Spec.hs` (2284
  lines) is now the entry point. The tiers live in `test/Tier/*.hs`, and
  `test/Harness.hs` holds the shared helpers. The tests themselves are
  unchanged.

- **Internal: export lists and a split planner.** Every module now has an
  explicit export list. `Coscad.Plan` keeps its API and sits over
  `Coscad.Plan.Model`, `Coscad.Plan.Search` and `Coscad.Plan.Render`. The
  embedded-DSL surface (`Lib`) is unchanged. No behaviour change.

- **Internal: zero GHC warnings, `-Werror` in CI.** The library, CLI and
  test suite build without warnings under the package's `-Wall` set. The
  fixes: signatures for the embedded DSL and Codegen helpers, `_ <-` for
  discarded parser results, renamed shadowing bindings, and total code
  instead of `head`/`tail` in `coscad plan`. CI writes
  `cabal.project.local` with `-Werror`, so new warnings fail CI. A user's
  `cabal build` is unaffected, so a newer GHC that adds warnings will not
  break it. No behaviour change.

- **Internal: `Coscad.Variants`.** Variant naming, instance ids, bed
  orientation and plate packing moved out of `Coscad.Assemble` into
  `Coscad.Variants`, shared by the design stage and `coscad next`. Both
  stages now look variants up in a `Map` keyed by (source, orientation)
  instead of with `head` over lists; an impossible miss is reported as an
  internal error (exit 1) instead of crashing. No behaviour change: every
  generated file is byte-identical.

- **Frames through nested subassemblies (additive).** A constraint-solved
  assembly now tags each placed instance with its alias, so a parent can
  pick one copy of a frame with a dotted path: `mate l @a s @q.b`, or
  `@s.q.b` one level further up. An unqualified frame present in several
  instances is still ambiguous, and the error now lists the qualified
  choices (`@p.b, @q.b`); an unknown frame lists the instance aliases. The
  generated `.scad` is unchanged (tags emit nothing).

- **Numeric expressions and a tolerance for assembly constraints (additive).**
  - `fixed` poses and the `roll=` / `gap=` options of `mate` now take a
    numeric atom, as `.coscad` arguments do: a literal, a numeric binding
    of the `.assemble` file (defined anywhere in it), `-atom`, or
    parenthesized arithmetic, e.g. `fixed l2 w (w / 2) 0 0 0 -45` or
    `roll=(a / 2)`. Existing files parse as before.
  - `tolerance <mm> [<rotation>]` sets how far a mating loop may miss and
    still close; the defaults stay 1e-6 mm and 1e-8. A loop that does not
    close now reports the tolerance next to its residuals.
  - Errors in these values are input errors (exit 1) at their token: an
    undefined name, a part name used as a number, a non-finite result,
    arithmetic outside parentheses. `roll=abc` used to say "expected a
    finite angle in degrees"; it now says `undefined variable 'abc'`.

- **Internal: one linear-algebra module.** `Coscad.Linalg` now holds the
  vector and matrix helpers, the rotations and the bed-orientation helpers
  (`downRot`, `downMat`) that were copied across `Geometry`, `Next`,
  `Plan`, `Assemble` and `Check`. The design stage's variants and
  `coscad next`'s chosen orientation are records instead of tuples. There
  is no behaviour change: generated `.scad`, STL files and manifests are
  byte-identical.

- **Bed height and packing (bed layouts change).**
  - `plate W D margin maxZ`: an optional 4th argument gives the printer's
    build height in mm. It defaults to 250, the value `coscad next` always
    used, so existing assemblies are unchanged; an A1 mini is
    `plate 180 180 6 180`. Both manifests record it (`bed.max_z` in
    `coscad.next/1`; the design manifest's `plate` gains `max_z`).
  - `coscad next` refuses a part that is taller than `maxZ` in its
    declared `▽`, or on every face, with **exit 2** (a design problem) and
    a message naming the part, its height, the limit and the faces it
    would fit on. It used to exit 1 with "declared ▽… exceeds bed
    height". An undeclared part still lies on the best face that fits.
  - The design stage warns (exit 0) when a part's bounding box is taller
    than `maxZ`, since it doesn't render meshes.
  - A footprint bigger than the plate either way round is now a design
    error too: **exit 2** instead of 1, from both stages, and the message
    starts with the `.assemble` path.
  - The packer is now first-fit decreasing over shelves. A bed stays open
    until every remaining part has been tried, so smaller, later parts
    fill the gaps, and a part is turned 90° about Z when that fits it on
    an existing shelf or a new one. A part that fits the plate only
    turned is turned instead of refused. Layouts the old packer filled
    without gaps are unchanged. Every placement in `coscad.next/1`
    records `rot_z` (0 or 90) with `w`/`d` as placed, and the bed STL
    carries the turned part. Design placements carry `rot_z` only when
    it is 90. Readers that ignore `rot_z` still get correct bounding
    boxes from `x`, `y`, `w`, `d`.
  - `examples-next/enclosure2x2` now packs on 4 beds instead of 5 (the
    brackets fill the two panel beds). The committed example manifest is
    regenerated; it was also stale from before `schema` and
    `printability`.
  - `bambu-slice.py` warns when the manifest's `bed.max_z`, or a part on
    the selected beds, is taller than the printer's `printable_height`.

- **Printability you can act on.**
  - `coscad next --strict` exits 2 when any part has a printability
    warning. It still writes the beds and manifest so you can inspect them.
    Without `--strict`, `next` behaves as before.
  - Each manifest variant's `printability` gains `warning_codes`, one per
    warning: `small_contact`, `tall_narrow`, `flat_overhang` or
    `elevated_start`.
  - `scripts/bambu-slice.py` prints the warnings for each bed and records
    them in `<base>_print.json` (`printability`, and
    `printability_warnings` per bed).
  - `bambu-slice.py` refuses to slice (exit 2) when a warning isn't
    addressed by the process. Small contact and tall/narrow need an
    explicit brim (`brim_type` outer/inner and `brim_width` > 0; auto brim
    doesn't count). Flat overhang and elevated starts need
    `enable_support`. `--accept-printability` slices anyway and records it.
  - `bambu-slice.py --bed N` with no such bed is now an error instead of
    an empty `_print.json`.
- **Brim reservation (packing positions change when a brim is reserved).**
  - A part hint `brim=N` makes the packer grow that part's footprint by
    N mm on every side, so the margin is kept outside the brim.
  - `plate W D [margin] brim=N` (or `brim=auto` for 5 mm) does the same in
    `coscad next` for parts whose printability recommends a brim. A part's
    own `brim=N` wins, and `brim=0` opts out. The design stage applies the
    hints only.
  - Each `coscad next` placement records `brim_mm`, and `bed.brim_mm`
    records the plate setting. Design placements carry `brim_mm` only when
    it is non-zero.
  - Without any brim settings, packing is unchanged.
  - `bambu-slice.py` prints the reserved width as an outer brim when the
    process overrides don't set one, and warns when the brim it prints is
    wider than a part's reservation plus half the margin.
- The tesseract adhesion retry declares `brim=8` on its parts instead of a
  hand-raised 12 mm plate margin and a brim in `process-overrides.json`.
  Its supports, speeds and cooling stay explicit overrides.
- `bambu-slice.py` removes its temporary preset and slice directories on
  every failure path. `scripts/test-bambu-slice.py` now runs in CI.

- `coscad next` printability warnings: a new **flat overhang** warning for
  down faces that are neither bridged nor within 2 mm of a supporting wall
  (a mushroom cap, a hook arm; an upside-down cup's ceiling is a bridge and
  does not warn). **Tall and narrow** now uses the narrowest footprint width
  (rotating calipers) instead of the bounding box, with a limit of
  2.5 + 10/h, so a 2 mm wall turned 45° warns and the 7×7×18.8 fit-test bar
  no longer does. **Small contact** looks at the first layer (down faces
  within 0.3 mm of the bed, projected) against max(25 mm², 0.05·h²), so
  lying rods no longer warn. The manifest's `printability` gains
  `overhang_mm2`, `first_layer_mm2` and `min_width_mm`; thresholds are in
  `PrintabilityConfig`.

- `coscad next`: bed contact has one definition, shared by the orientation
  score and the manifest's `printability.bed_contact_mm2` (down-facing
  triangles with every vertex within 0.01 mm of the bed, or 1e-5 of the
  part size above a metre). The score used to count faces up to 0.3 mm
  above the bed as contact and the manifest used an exact 1e-5 mm plane,
  which missed quantised vertices on rotated faces. Contact areas and
  `fff_score` values can shift slightly (the tesseract corner's contact goes
  from 102.55 to 103.27 mm², matching an independent trimesh measurement);
  no example changes orientation or placement. Printability is analysed
  once per variant.

- **Manifest contract change.** The design stage (`coscad foo.assemble`)
  now writes `foo_design.json` (`"schema": "coscad.design/1"`) instead of
  `foo_manifest.json`, which is now written only by `coscad next`
  (`"schema": "coscad.next/1"`). Previously the design stage overwrote the
  print manifest with a differently shaped file. A design manifest left
  under the old name gets a stderr note and is not deleted.
  `bambu-slice.py` checks `schema`, still accepts pre-schema `coscad next`
  manifests, and refuses design manifests with the command to run.

- **Constraint errors report the whole loop and exit 2.** A mating loop
  that does not close (or two fixed roots that disagree) is reported on the
  constraint declared last on it, followed by a `  note: file:line:col:`
  line for every constraint on the loop; previously one joint was named,
  wherever the breadth-first walk happened to meet, often not the closing
  mate. Floating parts are reported at their declaration instead of the
  first constraint, and a duplicate `fixed` points back at the first one.
  Constraint conflicts, floating parts and duplicate `fixed` now exit 2
  (design problem) from `validate`, the design stage, `next`, `plan`,
  `check` and `site`; unknown instances or frames and syntax errors stay
  exit 1. Scripts that treated these failures as exit 1 will see 2.

- Windows is no longer supported: CI and release builds are macOS/Linux
  only (no `coscad-windows-x86_64` archive), and the Windows OpenSCAD and
  library search paths, lock branch and extension quoting are removed.

- `plan --png` and `site` render step images fully with OpenSCAD's Manifold
  backend when available (2025.05 or newer): no z-fighting on mated faces,
  at preview speed. Older OpenSCAD builds keep the preview with a note. The
  bench is a solid slab stopped just short of the rest face, so it survives a
  full render and cannot flicker in a preview.

## 1.2.0.0 - 2026-10-13

- CLI contract for editors and pipelines: every diagnostic goes to stderr
  and starts with `Error: file:line:col: reason` on one line (the source
  excerpt follows); assembly loader and fastener errors name the file and
  line; `plan` design errors go to stderr as `file: design: reason`.
  Exit 2 now means "the design has a problem" (`validate`/`plan` design
  errors, `check` overlaps) and exit 1 "could not run". Bare `coscad`
  prints usage to stderr. `validate` on a missing part file says so.
- JSON: manifests, plan JSON and the site's build index are emitted through
  a real encoder (`Coscad.Json`, also a decoder for tests and tools), so
  quotes, control characters and `</script>` in names, paths or hints can no
  longer corrupt them. Plan JSON `nut` values are the `nut=` words
  (`dropin`, `slidein`, `hex`, `none`) instead of Haskell constructor names.
- Rendering: each OpenSCAD run is killed after `COSCAD_OPENSCAD_TIMEOUT`
  seconds (default 600) and reported, instead of hanging `stl`/`next`/
  `check`/`plan --png` forever. A binary or truncated STL, a non-finite
  vertex, and an empty mesh are diagnosed instead of crashing with a UTF-8
  or `Prelude.read` error. `check` and `doctor` use fresh per-run scratch
  directories (`--keep-temp` names it), so concurrent runs no longer delete
  each other's renders. `/opt/homebrew/bin/openscad` is a search candidate.
  `next` refuses an assembly with nothing to print instead of writing an
  empty manifest.
- VS Code extension: moved into this repository under `vscode/` (0.4.0; see
  its CHANGELOG): probes `coscad --version` before relying on `validate`,
  reads the new diagnostic layout and exit codes, `coscad.workingDirectory`
  replaces the misnamed `coscad.executablePath`, terminal commands no longer
  depend on the shell, VS Code 1.82, GPL-3.0, a tenth of the package size.
  CI tests and packages it; releases attach the `.vsix`.
- Scripts: `scripts/requirements.txt` lists the Python dependency of the
  Bambu LAN printing path (paho-mqtt).
- Tests: a `cli` tier spawns the built binary and checks exit codes, the
  stdout/stderr split, `validate`, and that manifests and plan JSON parse.

- Build: the project builds with cabal-install and GHC 9.8 (`cabal build`,
  `cabal test`, `cabal install exe:coscad`); Stack files, hpack and
  `package.yaml` are gone and `coscad.cabal` is the source of truth.
  Hackage dependencies are pinned in `cabal.project.freeze`. CI, the release
  workflow, the Homebrew formula and the manual host's update script use
  cabal.

- Planner: locate screws with host `@frame`, clamped `seat=@frame` and hex
  nut `pocket=@frame` bearing seats. Derive transformed axes, head positions,
  thread reach and access from those declarations. Add `preload=hand` for
  independent nut preparation, and validate hardware without artifacts via
  `coscad validate`. Keep existing face/distance declarations supported.
- Examples: repair the old corner's reversed outer bracket, constrain both
  bores of each outer bracket, and describe all six M5 screws. Complete the
  toy bow's hardware metadata with four M4x12 screws and captive nuts.
  Generate both instruction guides from the planner; include the repaired
  corner in the manual site build.

- Examples: migrate fourteen remaining assembly and packing examples to
  `fixed` / `mate` authoring, with independent coordinate fixtures and
  per-instance orientation probes. Preserve print quantities and instruction
  joints, including the tesseract's closed loops and Orbit Tower capture order.
- Manual: responsive content and cards, contained tables/code, and persistent
  navigation shared across documentation, build indexes and instruction pages.
  Keyboard step navigation ignores typing in search fields.
- CLI: `coscad validate file.coscad|file.assemble` validates source and solves
  constraints without producing artifacts, for editor diagnostics.

- Examples/planner: convert the 200 mm 2020 cube to named mating frames and
  rigid assembly constraints. Verify all 16 bracket poses and 32 bores against
  the coordinate reference, and regenerate its 28-step instructions. Replace
  the panel's mismatched four-hole pattern with six rail-aligned bores. Keep
  side-face screws on 2020 slot centres when a panel only partly covers the
  rail face; reject clamps that miss the slot. Plan JSON now includes each
  fastener's assembled host-face `position_mm`.

- Language/assembly: oriented construction frames (`|> frame`) and child-only
  rigid mating (`|> mate`) with explicit normal, up, roll and gap. Declarative
  `.assemble` `fixed` / `mate` constraints propagate poses in both directions,
  validate closed loops and diagnose floating/conflicting assemblies. Design,
  manufacturing, interference checking and planning share the generated poses.
  Existing manual assembly expressions remain supported. Moving joints and
  collision solving are outside this first increment.

- Language: named construction datums (`|> datum name ref`, `@name`),
  child-only placement against a separate shape (`|> place parent target own`),
  bounded rectangular feature grids (`|> grid n m pitch_x pitch_y`), and unary
  pipeline hull (`|> hull`). Datums follow transforms; unknown, duplicate and
  ambiguous references have explicit errors. Existing attachment and binary
  hull semantics are preserved. See `docs/2026-07-24-TOPOLOGICAL.md`.

- CI: temporarily remove the macOS test job because Homebrew's OpenSCAD
  cask is disabled by Gatekeeper. Refresh the bow3 limb geometry goldens
  after the paddle-tip/string-groove redesign and record missing ball
  and tesseract baselines; Linux and Windows retain the full rendering tests.

- Language: reject spaced unary minus in numeric argument positions with
  a subtraction/negation hint; reject non-finite numeric bindings and
  arguments before geometry evaluation. Reject opposing/repeated anchor
  directions and combinations with the center anchor. Active shape and
  prefix-transform keywords cannot be definition names; stage-only words
  such as `x` remain usable. Clarify compact glyph argument syntax.

- Plan: `pocket=clamped.face` for a hex nut pocket in the clamped part;
  a driver that would come up through the bench is a hard block (flip),
  not a cost. The tesseract example's second cut: 19 mm corner blocks,
  M3x16 + hex nut per bar end, D-profile struts that print on their flat.
- Plan: `nut=none` (screw threads into the host) and `fastener peg ...`
  (friction joints: no screw, driver or torque). Driver clearance is
  tested against each part's oriented box, a part can be placed held
  against anything it will be joined to, slender parts stood on end are
  penalised like rails, and a clamped part resting on the bench no longer
  counts as loose. `examples/assemble/tesseract/`: a 100 mm wire-frame
  cube with a 30 mm cube hung on eight diagonal pegs, 29 parts on one bed.
- `fastener ... nut=hex pocket=face`: captive hex nuts in a pocket of a
  non-rail host. Preload, BOM and step wording follow (no T-slot
  positions), the pocket face may not be on the bench or covered while
  the nuts go in. Driver access now requires the driver to really enter
  another part's box, not merely touch it. When the beam search runs out
  of states the error lists what the last states could not do.
  `examples/assemble/ball/`: a bolted 40 mm ball (two hemisphere shells,
  core disc) that runs the full chain to a sliced bed.
- `scripts/bambu-slice.py manifest.json [--print N]`: slice the beds from
  `coscad next` with Bambu Studio's CLI (system presets flattened and the
  printer's template gcode files merged so filament settings and the real
  start/end sequences apply), write `_bedN.gcode.3mf` and `_print.json`,
  optionally upload and start a bed on a LAN-mode Bambu printer.
- `scripts/bambu-print-run.py foo.assemble [--dry-run]`: unattended run:
  camera photo, coscad → next → plan → slice → print, watch to the end,
  photo, `foo_run.json` with a verdict.
- `coscad plan foo.assemble [--png]`: assembly instruction generator.
  `fastener spec clamped host face [×n at= nut= head= through= torque=]`
  lines and part hints (`profile=2020`, `material=`, `ends=`, `mass=`,
  `torque=`) describe the joints; the planner derives the requires-before
  graph (nut-first, slot-end sealing, host and clamp before screw), checks
  support, balance, driver access, and nut entry on every step, searches
  rest-face phases with a cost table (flip, rail not flat, driver off
  vertical, shrinking support, sibling screw, loose parts), and writes
  `_plan.md` (BOM, T-nut preload sheet, numbered steps with torque),
  `_plan.json`, and `_stepN.scad` scenes (`--png` renders them). Design
  errors: colliding screws, too little thread reach, a clamp that does
  not sit on its host face. Fixtures under `examples/assemble/plan/`.
- `coscad site DIR spec.assemble ...`: static phone-first companion site
  from the build plans (per-build step pages with images and torque, an
  index with search across builds).
- Assembly and part files: expression continuation lines may start with a
  boolean glyph (`⊕ ...`), and comment-only lines may sit between
  continuation lines.

- Assembly checks retain hidden parts as anchor references, preserving
  relational placements during isolation, including chained attachments.
- Loft profiles reject vector Z translations and oblique or zero mirror
  normals instead of silently dropping components; Z-normal reflection
  correctly leaves an XY profile unchanged.

- Examples: migrate fourteen remaining assembly and packing examples to
  `fixed` / `mate` authoring, with independent coordinate fixtures and
  per-instance orientation probes. Preserve print quantities and instruction
  joints, including the tesseract's closed loops and Orbit Tower capture order.
- Manual: responsive content and cards, contained tables/code, and persistent
  navigation shared across documentation, build indexes and instruction pages.
  Keyboard step navigation ignores typing in search fields.
- CLI: `coscad validate file.coscad|file.assemble` validates source and solves
  constraints without producing artifacts, for editor diagnostics.

- `man coscad`: full manual page (commands, environment, language cheat
  sheet, assemblies, examples), shipped in release tarballs.
- Homebrew formula in `Formula/` (tap this repository; builds with Stack
  and Homebrew's ghc@9.8; installs the man page, docs, and examples) and
  `scripts/update-formula.sh` to pin it to a tagged release.

## 1.1.0.0 - 2026-09-10

- CLI: `--help` (with a language cheat sheet), `--version`, `-o` for
  `coscad part.coscad` and the new `coscad stl part.coscad` (compile +
  render + volume/bounds), `coscad doctor` (finds OpenSCAD and BOSL2,
  reports versions, renders a test part), `coscad check --keep-temp`.
- `coscad check` renders into the system temp directory and cleans up;
  no more `_chk_*` files next to the assembly.
- Design stage (`coscad foo.assemble`) packs across as many plates as
  needed (`foo_plate1.scad`, ...; manifest placements carry `plate`)
  instead of failing on overflow, matching `coscad next`.
- OpenSCAD is located via `COSCAD_OPENSCAD`, PATH, then the usual
  install paths; BOSL2 via `COSCAD_BOSL2` or the OpenSCAD library
  folders (its parent is added to OPENSCADPATH when running OpenSCAD).
  OpenSCAD WARNING/ERROR output fails a render instead of being ignored.
- Emitted .scad: numbers print as `10` not `10.0`, rotation noise like
  `3.06e-16` prints as `0`, identity translates/rotates from attachment
  desugaring are elided.
- Source files are read and written as UTF-8 regardless of locale.
- Embedded-DSL sample modules moved from `src/` to `examples/haskell/`.
- CI on Linux/macOS/Windows with Stack (build, `coscad doctor`, full
  test suite with OpenSCAD + BOSL2) and tagged releases with prebuilt
  binaries.
- License id corrected to `GPL-3.0-only`.

- Numeric bindings: `w = 20`, `r = w / 2 - 1` (arithmetic with parens,
  numbers may reference numbers); usable in any numeric argument
  position as a name or a parenthesized expression. Using a number as a
  shape or a shape as a number is a compile error naming the binding.
- Lofts: `loft z0 p0 z1 p1 ...` (glyph `⟰`, `Loft` in !simple, and the
  pipeline stage `|> loft z p`) skin 2D profiles into a solid through
  BOSL2 `skin()` (`method="reindex"` when vertex counts match,
  `"distance"` otherwise); profiles are emitted as path expressions. Invalid profiles (solids, booleans, out-of-plane
  rotations) are rejected at compile time. `examples/loft.coscad`.
- Diagnostics: errors carry `file:line:col` and quote the offending
  line. Syntax errors, undefined names, circular dependencies (only the
  cycle is listed), and duplicate definitions are distinguished; the
  old catch-all "Cannot resolve variables (possible circular
  dependency)" is gone. `.assemble` part-option errors point at the
  real position too.
- Dimensionality check: extruding a 3D solid, offsetting a solid,
  combining a 2D profile with a solid, or a 2D `main` are compile
  errors instead of silently wrong OpenSCAD output.
- Multi-line pipelines keep their newlines, so a trailing `//` comment on
  the first line no longer swallows the `|>` continuation lines.
- OpenSCAD is located via `COSCAD_OPENSCAD`, PATH, then the macOS app
  bundle, and STL export explicitly requests ASCII.
- Regression suite (`stack test`): diagnostics, example compilation,
  `.scad` snapshots, and an OpenSCAD geometry tier with golden
  volume/bounds per example plus cross-checks (tbracket == bracket,
  `next` conserves volume, `check` passes on bow3).
- Examples: tbracket resynced with bracket (tunnel d10); the zigzag
  springs extrude a circle instead of a sphere (holes now cut);
  `corner`/`frame`/`autotest`/`example_check` assemblies reference
  files that exist.

## 0.1.0.0 - YYYY-MM-DD

A lot of stuff

## 1.0.0.0 - 2026-07-24

First edition of Coscad with Next.
