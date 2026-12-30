# coscad

[<img src="assets/brand/coscad-toolpath-lockup.svg" width="280" alt="CoSCAD Toolpath blueprint logo">](assets/brand/README.md)

[![licence: MIT](https://img.shields.io/badge/licence-MIT-blue.svg)](LICENSE)

[Release notes and upgrades](RELEASE.md) · [Full changelog](CHANGELOG.md)

A concise glyph/pipeline CAD language in Haskell with its own geometry: parts
are tessellated by the compiler and combined by the pinned Manifold kernel, with
an assembly layer, a manufacturing stage that emits print-ready per-bed STLs,
build plans with rendered step images, and stress analysis. Intelligence lives
in the compiler — anchors, beziers, attachments, fit, orientation, packing,
meshing and images are all computed here, so nothing else is needed between a
`.coscad` file and the slicer. OpenSCAD and BOSL2 are not used (since 1.6.0.0);
a part can still be exported as `.scad` for people who continue in OpenSCAD.

```
.coscad  ──coscad stl──▶ .stl                          (one part)
.assemble ─coscad design▶ asm + plate PNGs + _design.json (design stage)
.assemble ─coscad next▶ bedN.stl + _manifest.json       (manufacturing)
bed STL   → external slicer → printer
```

## Install

Choose the installation for your workflow.

| Workflow | What to install |
| --- | --- |
| Design a part, export STL, check an assembly, pack beds, render instructions | The CoScad CLI. Run `coscad doctor` after installation. The archive includes examples, the standard library and a man page. |
| Edit in VS Code | Install the release’s separate VSIX with **Extensions → Install from VSIX**. Put the CLI on PATH for compiler-backed features. |
| Analyse a design | Run `coscad --help` to see the analysis commands in your installed version. Development examples under `models/` and `experiments/` require the matching checkout. Assembly FEA is experimental. |
| Slice and print | Open the bed STL in your slicer. For the repository’s automated Bambu workflow, use a matching source checkout, Sol, Bambu Studio and a supported model with `print.json`. Sending a job also requires configured LAN printer access. See the [print driver guide](docs/2026-11-30-PRINT-DRIVER.md). |

The examples below describe this checkout. For a released binary, use the README packaged with that version.

On macOS 15 or newer (Apple Silicon), or Linux x86-64 or arm64 with glibc 2.36 or newer
(Debian 12, Ubuntu 23.04 and later), install the prebuilt release from the shared
[Homebrew tap](https://github.com/hyperswine/homebrew-tap):

```sh
brew install hyperswine/tap/coscad
coscad --version
```

This downloads a checksum-verified binary; GHC, Cabal and a source checkout
are not required. It installs `coscad`, `man coscad`, the docs under
`$(brew --prefix)/share/doc/coscad`, and the examples under
`$(brew --prefix)/share/coscad/examples`. It depends only on GMP. OpenSCAD is
**not** needed or installed: `coscad export --openscad` writes `.scad` text, and
if you want to open those files, install OpenSCAD separately (`brew install
--cask openscad` on macOS, your package manager or
[openscad.org](https://openscad.org/downloads.html) on Linux). `coscad doctor`
says whether it finds one. coscad creates no configuration, cache or data
directory, so `brew uninstall coscad` leaves only the files you wrote.

Prebuilt binaries for macOS and Linux are attached to each GitHub
release (`coscad-<version>-<os>-<arch>.tar.gz`, listed in `SHA256SUMS`) with the man page
and examples; put `coscad` on your PATH and, if you want `man coscad`,
copy `man/coscad.1` into a `man1` directory on your MANPATH. Or build
from source with [cabal](https://www.haskell.org/cabal/) and GHC 9.8
(both installable with [ghcup](https://www.haskell.org/ghcup/); the
dependency set is pinned in `cabal.project.freeze`). That is the whole
toolchain: the pinned native geometry kernel (Manifold 3.5.2 plus
Clipper2, `native-kernel.lock.json`) is vendored under `third-party/`
and compiled into the `coscad` library, so `cabal build` needs no CMake,
pkg-config or download:

```sh
cabal update
cabal install exe:coscad --install-method=copy --installdir=bin   # binary lands in bin/
```

The kernel is required: there is no build without it, and no other renderer.

macOS note: ghcup's GHC links against the Command Line Tools SDK. If a
CLT update leaves that SDK newer than Xcode's linker, linking fails with
`tapi error ... unknown architecture arm64e.x1-macos`. Until Xcode and
the CLT match again, tell GHC to link with the CLT toolchain by adding
to `cabal.project.local` (git-ignored):

```
package coscad
  ghc-options: -pgml /Library/Developer/CommandLineTools/usr/bin/clang
```

Every command renders natively: `stl`, `check`, `next` and `stress` mesh parts
with the compiler and the kernel, and `plan --png`, `site` and the design stage
draw images with a built-in CPU renderer, without a display server or a GPU.
The renderer caches meshes across steps, fits an orthographic view, highlights
new parts and uses a depth buffer with antialiasing. Nothing external is
needed. (1.x's `--backend` flag is gone in 2.0; see the [CHANGELOG](CHANGELOG.md).) Check the binary with:

```sh
coscad doctor
```

which reports the linked kernel and renderer and renders a boolean test part
against its known volume.

## Quickstart

Install (see above), then check the binary and make a first part:

```sh
coscad doctor                       # kernel, renderer, a native round trip
cat > bracket.coscad <<'EOF'
// a plate with a post on top and a hole through both
plate = box 40 30 4
post  = zcyl 5 20
main  = plate |> at top post |> cutat top 0 0 -10 (zcyl 2 60)
EOF
coscad validate bracket.coscad      # checks only, writes nothing
coscad stl bracket.coscad           # -> bracket.stl (and its bracket.scad export), prints volume and bounds
coscad words bracket.coscad         # the same part in the word spelling
```

The same part in glyphs, an equal spelling (mix them freely):

```
main = (▣ 40 30 4 0 ⌖ top zcyl 5 20) ⊖ zcyl 2 60
```

From parts to a print:

- put parts in an `.assemble` file (`examples/assemble/` has many);
- `coscad design frame.assemble` shows the assembled view and packed plates;
- `coscad next frame.assemble` writes print-ready `bedN.stl` files for your slicer;
- `coscad plan frame.assemble` writes the build instructions.

`coscad <command> --help` shows any command's options, `coscad --help` prints the language
cheat sheet, and [docs/REFERENCE.md](docs/REFERENCE.md) has everything.

## Commands

The main branch now uses repository-owned Sol scripts only. The prior Python/Bash
pipeline, print automation and reference harnesses are preserved in the
[final legacy source release](https://github.com/hyperswine/coscad/releases/tag/legacy-scripts-final-2026-11-13).
See the [cutover record](docs/2026-11-13-SOL-ONLY.md) for supported commands and
functionality still to restore. `coscad doctor` checks the linked native kernel.

```sh
coscad validate part.coscad # source checks, no output files
coscad validate model.assemble # source + rigid constraint checks
coscad validate --json --stdin part.coscad < buffer  # JSON diagnostics for unsaved text
coscad validate --json --project-stdin model.assemble < snapshot.json # recursive editor buffers
coscad capabilities --json # build features and materials, for tools
coscad stl part.coscad       # -> part.stl (+ part.scad export), prints volume + bounds
coscad export --openscad part.coscad # -> part.scad (an export for OpenSCAD users; OpenSCAD itself is not needed)
coscad words part.coscad     # -> render a part back as the word (!simple) vocabulary
coscad design frame.assemble # -> _asm.png view, packed _plate(N).png, frame_design.json (+ .scad exports)
coscad next frame.assemble   # -> frame_bed1.stl ... + frame_manifest.json
coscad run models/compound-microscope/travel.analysis --view # coupled rack and pinion
coscad motion examples/motion/pump/pump.assemble --view # animate and check the driven cycle
coscad check frame.assemble  # interference / clearance check on real meshes
coscad instances model.assemble -o instances.json # qualified physical leaves and transforms
coscad stress bracket.coscad # deflection, peak stress and safety factor from the part's support/load lines; JSON references exact mesh
coscad thermal examples/thermal/heat-sink.coscad # temperatures from the part's hold/heat/convect lines; exit 2 when the hottest point is over the limit
coscad stress bracket.coscad --view # also a page that shows the stress and the deformed shape, a picture per load case, and the surface field
coscad stress experiments/assembly-fea/shelf.assemble --bonded experiments/assembly-fea/shelf-analysis.json # experimental bonded assembly FEA
coscad analyze gears models/sg90-rack/press-fit/gear-mesh.json # gear mesh sweep: interference, backlash, contact pairs, Lewis stress
coscad analyze belt models/gt2-screw-lift/belt-crank.json # belt drive: path, teeth in mesh, tensions, tooth hold, drag that makes it jump
coscad analyze float models/beach-outrigger/float.json # hydrostatics: draft, trim, righting-arm curve, downflooding
coscad analyze flight models/bolted-glider-balanced/flight.json # vortex lattice: neutral point, trim speed, glide ratio, stall check
coscad analyze mass part.coscad --density 1.24 # uniform-solid mass and centre (or explicit components from JSON)
coscad export --dxf plate.coscad --tool 3.175  # a flat plate for a CNC router: DXF with a layer per depth, true circles and arcs
coscad analyze printcheck part.stl # a mesh in print position: what each body stands on (contact, tip index, shallow starts); no verdict
coscad plan frame.assemble   # numbered build steps, preload sheet, BOM, step scenes
coscad calibrate times.json  # fit the plan's cost weights to timed builds (seconds per term)
coscad site out/ *.assemble  # phone-first static site: step images, search across builds
coscad doctor                # linked kernel, renderer, optional tools, native round trip
coscad stl --help            # every command has its own --help (also: coscad help stl)
coscad --help                # command + language cheat sheet
```

The VS Code extension lives in `vscode/` (`npm ci && npm test && npm run package`,
or take the `.vsix` attached to a release). Slicing and sending prints is not part of this repository: see
[docs/2026-12-14-PRINT-TOOL-SPLIT.md](docs/2026-12-14-PRINT-TOOL-SPLIT.md).

Errors carry `file:line:col` and quote the offending line — an unknown
name, a stray glyph, a circular definition, a duplicate, or a 2D/3D
mismatch (extruding a solid, offsetting a cube, unioning a profile with
a box) all fail at compile time instead of rendering silently wrong.
A kernel failure or an unsupported operation is an error, never a silent
fallback. Every diagnostic goes to stderr as
`Error: file:line:col: reason`, optionally followed by an excerpt; exit 1
means the command could not run, exit 2 means the input was fine but the
design has a problem (`validate`/`plan` design errors, `check` overlaps,
`next --strict` printability warnings, a part that does not fit the plate
in the design stage or `next`, and, from every command that loads an assembly, mating constraints that
contradict each other, parts no fixed root reaches, or an instance fixed
twice). A constraint conflict is reported on the line that closed the loop,
followed by one `  note: file:line:col: …` line per constraint on the loop.
Each kernel operation has a cooperative 60-second deadline.

## Two syntaxes, one language

Glyph style and pipeline style are interchangeable and mix freely:

```
// glyphs
bracket = (plate ⊕ flange) ⊖ χ 10 (zcyl 2.75 12)

// pipelines + word aliases
bracket = plate
  |> add flange
  |> cutat top 2.5 0 -4 (zcyl 2.75 12)
```

A line starting with `|>` continues the previous definition.

## Feature map

- **Shapes**: corner-anchored primitives with OpenSCAD's conventions (`■ ● ◎ ▻ ▬ ⎏`), centred primitives with BOSL2's conventions
  (`▣ ◙ ⌭ ⌽ ⊚ ⏢ ◉ ⊿`, `xcyl/ycyl/zcyl`), centered word shapes
  (`cube box sphere cyl tube torus wedge`), the bed-anchored words
  `frustum r1 r2 h`, `pillar r h`, `spike r h`, `block x y z`, `prism n r h`
  (the `◎ ▻ ■ ▬ ⎏` family) and `poly x0 y0 ...`, 2D profiles + `⮕`/`extrude`,
  and `✎` — compiler-evaluated piecewise cubic bezier outlines.
- **Numbers**: `w = 20`, `t = w / 5 - 1`; use anywhere a number goes
  (`box w (w / 2) t`). Resolved before shapes, mistakes name the binding.
- **Lofts**: `loft 0 (⭘ 10) 30 (△ 5)` / `p |> loft h q` skins 2D
  profiles (any vertex counts) into a solid, triangulated the way BOSL2's `skin()` does it.
- **Booleans**: `⊕ ⊖ ∩ ⇓ ⊞ ↯` and pipeline stages `add cut isect hull mink`.
- **Topological modelling**: bbox anchors (`top bot lft rt fwd bak ctr`,
  combos like `lft+fwd`), relational ops `⌖`/`at`, `⋈`/`on`, `cutat`
  with offsets, and `⚓`/`anchor` re-origining. See docs/2026-07-24-TOPOLOGICAL.md.
- **Assemblies**: `.assemble` files declare physically separate parts
  (recursive references, counts, print orientation `▽`, free hints).
  Union = one solid; separate reference = separate object.
- **Build plans**: `coscad plan` orders an assembly for a human — nuts
  before the slot they need is covered, every screw driven with the
  driver clear, each step on a stable rest face, torque per host
  material — from `fastener` lines and a few part hints. Emits the
  step list, preload sheet, BOM, and per-step renders; `coscad site`
  turns the plans of several assemblies into a static companion site
  you can read on a phone. See docs/2026-09-25-PLAN.md.
- **Manufacturing**: `coscad next` compiles each unique
  (part, orientation) variant once, searches FFF print orientation
  where undeclared within the bed height (`plate W D margin maxZ`,
  default 250 mm, the stock X1C and P1S printable height; an A1 is 256 and
  an X2D main nozzle is 260, so set the 4th argument; 180 for an A1 mini),
  packs beds first-fit decreasing
  (gaps filled by later parts, 90° turns when they save a bed), and emits
  per-bed STLs plus a variants+placements manifest (`foo_manifest.json`,
  schema `coscad.next/1`) for slice-once /
  stamp-many slicing; `coscad check` verifies fits on the real meshes.
- **Assembly analysis**: `coscad instances` exports qualified leaf identities and
  composed transforms; `coscad stress model.assemble --bonded analysis.json` connects
  explicit regions to experimental Hex20 FEA. Exact-grid and sampled geometry
  support separate material definitions. The sampled schema adds pressure loads,
  compliant patches and a face preview. See [assembly analysis](docs/2026-11-10-ASSEMBLY-ANALYSIS-INTEGRATION.md).
- **Mass and balance**: `coscad analyze mass part.coscad --density 1.24` reports uniform-solid
  mass and centre; `coscad analyze mass components.json` combines explicit part/hardware masses.
  The checkout includes `scripts/slice-mass.sol` for sliced-filament mass analysis.
  See [mass analysis](docs/2026-11-10-MASS-ANALYSIS.md) for schemas and limitations.
- **Print geometry**: `coscad analyze printcheck part.stl` reports, for each body of a mesh in print
  position, its bed contact, how its feet grow in the first millimetre, a tip index (contact x half
  width / height) and shallow undersides that rise from the bed; `--gcode plate.gcode --at X Y` adds
  the sliced brim and supports. Numbers, flags and what could be done about each; no verdict.
- **Gear mesh**: `coscad analyze gears mesh.json` sweeps a driver through one tooth with the
  driven part linked by a ratio, on the real meshes, and reports interference, gap,
  backlash, tooth pairs in contact and an optional Lewis root stress.
- **Belt drive**: `coscad analyze belt drive.json` takes pulley centres, tooth counts, the belt's length and
  the loads (lead screws, bearings, a drag torque) and reports the path, teeth in mesh, what the
  tensioner's travel covers, span tensions, what each pulley's teeth hold against the pull on them,
  the least tension that holds and the drag at each pulley that makes the belt jump. Arithmetic on
  the layout, with friction as an input; warnings exit 2.
- **Hydrostatics**: `coscad analyze float part.coscad` (or a coscad.float/1 spec with an
  envelope, opening and payload) reports draft, trim, reserve buoyancy and the
  righting-arm curve over heel with the downflooding angle.
- **Flight**: `coscad analyze flight flight.json` solves a vortex lattice over the wing,
  tail and fin and reports neutral point, static margin, trim speed, glide ratio
  and which part of the span stalls first.
- **Stress**: `coscad stress` solves a part's `support`/`load` lines with
  20-node hexahedra in Haskell and reports deflection, peak stress and
  safety factors (docs/2026-10-27-STRESS-COMMAND.md). `case NAME` lines split
  the loads into named cases solved in one run on one mesh. The solver is
  conjugate gradients with a multigrid preconditioner; `stress solver=ssor`
  selects the older symmetric Gauss-Seidel one
  (docs/2026-11-29-FEA-SOLVER-PROPOSAL.md).
- [**Motion**](docs/2026-12-26-MOTION-COMMAND.md) sweeps a named hinge or slide,
  checks sampled clearances and joint travel, and reports driving torque or force.
- [**Thermal expansion**](docs/2026-12-26-THERMAL-COMMAND.md#thermal-expansion)
  transfers the final temperature field with `stress --thermal REPORT --ref-temp C`.
- **Temperature**: `coscad thermal` solves a part's `hold`/`heat`/`convect`
  lines for heat conduction on the same voxel grid, steady or stepped in time
  (`thermal time=600`), and reports the hottest point against the material's
  softening temperature (docs/2026-12-26-THERMAL-COMMAND.md).
  See docs/2026-07-24-MANUFACTURING.md.

See [the shelf bracket integration workflow](docs/2026-10-27-EDITOR-WORKFLOW.md)
for editor diagnostics, backend selection and a reproducible stress-to-slice example.

## Sol batch scripts

Use FP-RISC 0.24.0's Sol runner, or set `SOL` to its executable. From this checkout:

```sh
sol scripts/sol-only-check.sol
sol scripts/check-docs.sol
sol scripts/bonded-shelf.sol --output-dir /tmp/shelf --refinement 1
sol scripts/render-boats.sol models/beach-monohull --out /tmp/monohull
sol scripts/package-release.sol --binary /path/to/coscad --output /tmp/coscad-release
```

The [cutover record](docs/2026-11-13-SOL-ONLY.md) lists the supported Sol ports.
Drivers that still depend on Python are not shipped on main. Native Haskell/C++
tests and the JavaScript editor tests remain; the retired Python tests do not.

## Module map

Modules under `src/` are the public `coscad` library. The ones under
`src-internal/` belong to the command line and to `coscad-experiments`; they are
built as a private sublibrary so the tests can reach them, but they are not
API and may change in any release.

```
src/Coscad/Shape.hs     AST + bezier evaluation (pure data)
src/Coscad/Linalg.hs    vectors, 3x3 matrices, rotations, bed orientation
src/Coscad/Directive.hs support/load/stress and hold/heat/convect/thermal analysis directives (shared leaf)
src/Coscad/Geometry.hs  bboxes, anchors, attachment resolve (re-exports Linalg)
src/Coscad/Codegen.hs   .scad export (OpenSCAD source for people who continue in OpenSCAD)
src/Coscad/ThreeMF.hs   native 3MF export for parts and assemblies with filament assignments
src/Coscad/Dxf.hs       DXF export of a flat plate for a CNC router: layers by depth, circles and arcs recovered
src/Coscad/Words.hs     `coscad words`: render a shape or part file as word syntax
src/Coscad/Dsl.hs       Haskell-embedded glyph DSL
src/Coscad/Parser.hs    .coscad parser facade (glyphs, words, pipelines), over:
  Parser/Core.hs        lexer, numbers, contexts, anchor/frame references, reserved words
  Parser/Grammar.hs     expression grammar: pipelines, booleans, transforms, shapes
  Parser/Program.hs     definitions, variable resolution, program entry points
src/Coscad/Dim.hs       2D/3D dimensionality check
src/Coscad/Validate.hs  shared numeric/quantity checks and suggestions
src/Coscad/Constraint.hs  mate/fixed constraint solver, conflicts, tolerance
src/Coscad/Assemble.hs  .assemble design stage
src/Coscad/Variants.hs  print variants: names, instance ids, orientation, plate packing
src/Coscad/Next.hs      manufacturing stage (orientation, beds, manifest)
src/Coscad/Printability.hs  bed contact, overhang, slenderness, warnings
src/Coscad/PrintCheck.hs    printcheck: per-body bed contact, feet, tip index, shallow starts, flags
src/Coscad/PrintCheck/Removal.hs  narrow support pockets and possible straight exits
src/Coscad/PrintCheck/Gcode.hs  the sliced plate's brim, supports and first layer, for printcheck --gcode
src/Coscad/Check.hs     assembly interference / clearance checker
src/Coscad/Plan.hs      `coscad plan` CLI and summaries, over:
  Plan/Model.hs         instances, fasteners and joints, requires-before relation, weights, settings
  Plan/Options.hs       part/fastener/joint hint validators, plan weight and setting names
  Plan/Geometry.hs      mesh mass, contacts, approach sweeps, joint alignment and turning, burial order
  Plan/Search.hs        support/holding/access predicates, A*/beam search, steps
  Plan/Render.hs        plan Markdown, JSON, per-step scenes
src/Coscad/Solid.hs     kernel solids kept alive across queries: posed gap and overlap
src/Coscad/Image.hs     cached native scene meshing, CPU depth-buffer rendering and PNG encoding
src/Coscad/Mesh.hs      ASCII STL in/out, stable volume/centroid moments, bounds
src/Coscad/Instance.hs  shared instance numbering and affine transforms
src/Coscad/Assembly/Instances.hs recursive physical-instance export and source hashes
src/Coscad/Stress/Assembly.hs explicit assembly regions to bonded Hex20 bridge
src/Coscad/Mass.hs      explicit component and hardware mass aggregation
src/Coscad/Json.hs      minimal JSON encode/decode for manifests
src/Coscad/IO.hs        UTF-8 file IO, scratch directories
src/Coscad/Report.hs    command failures (exit status + lines) and warning emitters
src/Coscad/Format.hs    number formatting (showD)
src/Coscad/Mesh/Distance.hs triangle/edge surface distance with bounding-volume pruning
src/Coscad/Mesh/Tree.hs shared spatial index for mesh distances and support sections
src/Coscad/Mesh/Indexed.hs  validated indexed mesh contract; connectivity independent of position
src/Coscad/Backend.hs   STL/check/next backend boundary: build-time default, native meshing and CSG
src/Coscad/Loft.hs      lofts tessellated as BOSL2 skin() builds them (reindex/distance, min_edge, caps)
src/Coscad/Profile.hs   2D contours under in-plane transforms, shared by lofts, offsets and revolves
src/Coscad/Section.hs   a whole 2D expression (booleans, holes, offsets) as a program for the kernel's 2D evaluator
src/Coscad/Sweep.hs     where a 2D profile sits at each point of a 3D path (frames, mitred corners)
src/Coscad/Mechanism.hs  named joints, pose propagation, virtual work
src/Coscad/Mechanism/Closure.hs  loop closure and velocity ratios
src/Coscad/Thermal/Transfer.hs  thermal grid identity and expansion strain
src-internal/Coscad/Mechanism/Command.hs  motion checks and reporting
src-internal/Coscad/Mechanism/Friction.hs  friction ranges, drag from declared loads, binding and play
src-internal/Coscad/Mechanism/View.hs  self-contained motion playback
src/Coscad/Manifold.hs  optional pinned C++ geometry kernel bridge
src/Coscad/Stress/Material.hs material properties and strength assumptions
src/Coscad/Stress/Bonded.hs  experimental matching-interface multi-body Hex20 solve
src/Coscad/Stress/Hex20.hs   quadratic hexahedra and stress recovery
src/Coscad/Stress/Sparse.hs  CSR matrix and preconditioned solver
src/Coscad/Stress/Multigrid.hs smoothed-aggregation multigrid preconditioner
src/Coscad/Stress/Voxel.hs   mesh voxelization and connectivity
src/Coscad/Flight.hs         wing and tail flight analysis
src/Coscad/Belt.hs           belt drive analysis
src/Coscad/Gear.hs           gear mesh analysis
src/Coscad/Hydro.hs          hydrostatic equilibrium
src/Coscad/Stress/Timing.hs  solver timing
src/Coscad/Stress/Part.hs    part regions, solve and safety report
src/Coscad/Stress/Field.hs   surface field export and pictures (stress --view, thermal --view)
src/Coscad/Stress/View.hs    the self-contained viewer page (stress --view, thermal --view)
src/Coscad/Stress/Region.hs  faces a support, load or thermal line names
src/Coscad/Thermal/Material.hs thermal properties by material name
src/Coscad/Thermal/Solve.hs  trilinear heat conduction, steady and transient
src/Coscad/Thermal/Part.hs   thermal regions, solve and limit report
src/Coscad/Part.hs      single-part compile / stl commands
src/Coscad/Stdlib.hs    printable connection recipes (threads, globe joints, captive hardware)
src/Coscad/Diagnose.hs  `coscad validate`, structured diagnostics, --json output

Private to the executables (library coscad-internal, not public API):
src-internal/Coscad/Doctor.hs    `coscad doctor`
src-internal/Coscad/Site.hs      `coscad site` static build-instruction pages
src-internal/Coscad/Plan/Calibrate.hs  `coscad calibrate`: fit cost weights to timed builds
src-internal/Coscad/Mass/Command.hs solid/component mass command and source provenance
src-internal/Coscad/Stress/Command.hs stress CLI and report output
src-internal/Coscad/Thermal/Command.hs thermal CLI and report output
src-internal/Coscad/Stress/Experiment.hs  bounded isotropic Hex8 solver and beam validation
src-internal/Coscad/Stress/Cad.hs  exact rectilinear CAD grid, supports and surface loads
src-internal/Coscad/Stress/Tetra.hs  experimental conforming Tet4/Tet10 solver for curved parts
src-internal/Coscad/Stress/Linear.hs  shared sparse solver and residual checks

app/Main.hs             CLI dispatch only
experiments/Main.hs     coscad-experiments numerical trial CLI (JSON results)
examples/haskell/       embedded-DSL samples (compile-checked by the haskell-examples suite)
```

## Manual

`man coscad` (source: `man/coscad.1`) covers every command, the
environment variables, a language cheat sheet, the assembly format, and
worked examples. `coscad --help` is the short form.

## Manual site

The [generated Orbit Tower instructions](https://manual.cswine.cloud/builds/orbit-tower/index.html)
walk through building the 20-piece spinning desktop kit, with a render for
each step. A separate [hand-written guide](https://manual.cswine.cloud/orbit-tower.html)
includes handling and print notes.

The previous automatic manual publisher and its launchd job are archived. This
cleanup does not deploy changes to the existing hosted manual. A safe Sol-only
publisher remains to be implemented.

## Releasing

Read [RELEASE.md](RELEASE.md) before changing anything in the public API and before
tagging a release. In short:

- Versions follow the Haskell PVP, `A.B.C.D`. Removing, renaming or changing an export is a
  major bump (`A.B`), even adding a field to an exported record; additions alone are a minor
  bump (`C`); changes that leave the API alone need at most `D`. Prefer an addition beside an
  exported type to a change of it.
- CI runs `scripts/release-check.sol` on every push. It compares the API with the last
  release's snapshot in `release/api/` and fails when the version in `coscad.cabal` does not
  carry the bump the change needs, so bump it with the change.
- Each change starts as an issue and lands as its own commit naming that issue; fixes found
  along the way are separate commits.
- Create the issues before making a release: one for each change that goes into it and one
  for the release itself. Do not tag a version while a change in it has no issue.
- A release commit sets the version and the CHANGELOG date and records the new API snapshot;
  pushing the `v<version>` tag builds, tests and publishes the archives.

## Showcase

Models that were printed and work as intended:

- [Two-cylinder engine](models/two-cylinder-engine): a hand-cranked 90 degree V-twin, all printed,
  no supports and no tools. Two plates; it turns well on its crank (2026-12-15).

## Print photos

Camera photos from print runs (`models/**/*.jpg`, `.jpeg`, `.heic`, such as
`photos-before/` and `*-bed-photos/`) are stored in [Git LFS](https://git-lfs.com).
Install it once with `git lfs install` before cloning, or run `git lfs pull`
afterwards. Without LFS those files check out as small pointer files.
Nothing in the build or the test suite reads them. Renders and diagrams
(`*.png`) stay as ordinary files.

## Docs

[docs/README.md](docs/README.md) indexes every page by date. The ones to start with:

- [Reference](docs/REFERENCE.md): every command, both spellings of every construct, the public Haskell API, external tools and paths
- [2.0 intent](docs/2026-12-14-V2-INTENT.md) and [2.0 release criteria](docs/2026-12-14-V2-RELEASE-CRITERIA.md): why 2.0 looks as it does, and what it freezes
- [Language reference](docs/2025-07-14-LANGEXTENSION.md)
- [Topological modelling](docs/2026-07-24-TOPOLOGICAL.md): anchors, pipelines, and the stable-datum rule
- [Manufacturing](docs/2026-07-24-MANUFACTURING.md): .assemble and coscad next
- [Build plans](docs/2026-09-25-PLAN.md): fasteners, material hints, and coscad plan
- [Examples index](docs/2025-08-11-EXAMPLES.md)
- [Agent skill file](docs/SKILL.md): gotchas and the verification workflow
- [Stress analysis and a native backend](docs/2026-10-17-FEA-AND-BACKEND.md): intent for `coscad stress` and a native geometry backend
- [Mechanical studies](docs/MECHANICAL-STUDIES.md) covers named parts, dimensional fits, coupled motion, and friction, binding and play on estimated ranges.
- [FEA/backend experiments](docs/2026-10-26-FEA-BACKEND-EXPERIMENTS.md): runnable CAD/beam FEA and pinned native CSG, validation results and promotion gates
- [Native backend by default](docs/2026-10-27-NATIVE-DEFAULT.md): the native kernel becomes the default for `stl`, `check` and `next`; offsets and lofts; timings and affected goldens
- [OpenSCAD retired](docs/2026-10-29-OPENSCAD-RETIRED.md): the native backend becomes the only one; OpenSCAD stays only as the test suite's oracle
- [Backend review](docs/2026-11-09-BACKEND-REVIEW.md): keep Manifold; when optional OCCT would be worthwhile
- [Try FEA and native geometry](docs/2026-10-26-FEA-NATIVE-QUICKSTART.md): build, mesh and analyze the existing bracket and strut examples

## Tests

```sh
cabal test                          # all tiers; OpenSCAD oracle checks run if OpenSCAD is installed
COSCAD_OPENSCAD=none cabal test     # as on a machine without OpenSCAD (oracle checks skipped, loudly)
COSCAD_RENDER=0 cabal test          # skip the geometry tier
COSCAD_UPDATE_GOLDEN=1 cabal test   # accept changed .scad / geometry snapshots (goldens come from native renders)
```

The suite's entry point is `test/Spec.hs`; the tiers live in `test/Tier/*.hs` and share `test/Harness.hs`. The main tiers: diagnostics (error messages carry
position and cause), examples (every example compiles, every
`.assemble` loads, emitted `.scad` matches `test/golden/scad/`), and
geometry (every example renders natively and its mesh volume + bounds
match `test/golden/geometry.txt`, plus cross-checks: the
topological bracket equals the coordinate bracket, `coscad next`
conserves volume across bed packing, `coscad check` passes on bow3), and cli (the built binary is spawned:
exit codes, stdout/stderr split, `validate`, and the manifests parse as
JSON).
When a snapshot fails, the message shows golden vs current; accept
deliberate changes with `COSCAD_UPDATE_GOLDEN=1` and review the diff.
Geometry entries still within tolerance keep their recorded values, so
an update only rewrites the lines that drifted or were missing.
OpenSCAD is used only as an independent oracle: with OpenSCAD 2025.05 or newer
installed (found via `COSCAD_OPENSCAD`, then PATH, then the usual install
locations, with BOSL2 via `COSCAD_BOSL2`), the suite also compares every example
and a set of primitives, lofts and offsets against OpenSCAD's renders of the
emitted `.scad`. Without it those checks are skipped and the skip is printed.
A second, small suite, `haskell-examples`, compiles
`examples/haskell/` and renders one shape from each sample; for
`ExampleEmbed.hs` it also checks the in-memory mesh's volume.

Tests generate everything they read. Build output (scenes, manifests,
plans, step images) is gitignored; only the print records under `models/`
and the tesseract `verification.json` are committed. See
[Examples](docs/2025-08-11-EXAMPLES.md) for the list.

## Verification culture

Every nontrivial part in the examples was validated numerically, not
visually: trimesh watertightness + volume/bounds cross-checks, boolean
interference tests for fits and fastener paths (expect 0 mm³), and
ASCII occupancy rasters for 2D outlines. docs/SKILL.md describes the
loop; copy it for new parts.

## Printable connection standard library

Parameterized thread pairs, globe stand/socket joints, pin/bore fits and captive
axle bearings are built into the native compiler and available in every syntax
mode, with no runtime library lookup. See [stdlib/README.md](stdlib/README.md)
for parameter units, coordinate conventions, tolerances and runnable coupons.
Haskell users can import `Coscad.Stdlib`.

## Scripting

Scripts around this project (build, test, release and other tooling) are written in [Sol](https://github.com/hyperswine/fprisc), the scripting language of the FP-RISC toolchain, and run with `sol script.sol`. Write new scripts in Sol only: no new Bash or Python scripts.

## Licence

MIT, Copyright (c) 2026 Jasen Qin (hyperswine); see [LICENSE](LICENSE).
CoScad 2.0.0.0 is the first MIT release; 1.6.0.0 and earlier were
GPL-3.0-only. The vendored kernel and libraries under `third-party/`
(Manifold, Clipper2, BOSL2) keep their own licences in each directory's
`LICENSE` file, and the release archive ships those notices.
