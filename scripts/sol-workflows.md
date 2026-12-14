# Running CoScad batch jobs with Sol

Every repository script is a Sol script, and they all run on one release:
FP-RISC 0.18.0, whose `sol` runner is installed at `~/.fpr/0.18.0/bin/sol`
by `fprmeta`. CI installs the same release through
`.github/actions/setup-sol`, which checks the archive's SHA-256 before it
unpacks it. Run the commands from the repository root.

```sh
export SOL="$HOME/.fpr/0.18.0/bin/sol"
"$SOL" --check scripts/slice-mass.sol        # type and safety check only
"$SOL" scripts/bonded-shelf.sol --output-dir /tmp/shelf --refinement 2
"$SOL" scripts/assembly-region-preview.sol /tmp/regions.json /tmp/regions.svg
"$SOL" scripts/render-boats.sol models/beach-outrigger --out /tmp/outrigger
"$SOL" scripts/render-editor-icons.sol --coscad /path/to/coscad
"$SOL" scripts/center-coupons.sol rail models/two-tier-2020-shelf/vertical-retry
"$SOL" scripts/slice-prepared.sol models/two-hand-top a1-top
"$SOL" scripts/slice-mass.sol examples/mass/slice.json -o /tmp/mass.json
"$SOL" scripts/shelf-bracket-workflow.sol --coscad /path/to/coscad --output /tmp/new-shelf --images
"$SOL" scripts/pipeline-lock.sol --scope slice --check
"$SOL" scripts/check-docs.sol
"$SOL" scripts/sol-only-check.sol
"$SOL" scripts/build-manual.sol /tmp/manual
"$SOL" scripts/package-release.sol --binary /path/to/coscad --output /tmp/release
```

There are no Python or shell helpers behind these scripts; `sol-only-check.sol`
refuses repository-owned Python and shell files, extensionless launchers
included. Scripts call ordinary host tools (`realpath`, `find`, `stat`,
`shasum`, `git`, `unzip`, `jq`, `pandoc`) as processes with structured
arguments; the few fixed `sh -c` fragments take paths as positional
arguments.

## Shared libraries

| Library | What it holds |
| --- | --- |
| `models/lib/num.sol` | Float text that matches the earlier reports (`repr`, fixed digits, `ps` for CoScad source numbers), trigonometry and small numeric helpers. |
| `models/lib/tools.sol` | The one-liners scripts used to copy: JSON numbers and fields (`realOf`, `real`, `field`), child processes (`query`, `command`) and environment variables (`env`). |
| `models/lib/mesh-check.sol` | Mesh measurements as trimesh made them (merged vertices, watertightness, winding, pieces, volume, bounds), binary STL output, and batches of `coscad mass` intersection probes where an empty result is zero. |
| `scripts/lib/stl.sol` | STL meshes: reads ASCII or binary STL, facet normals, bounds, volume, watertightness, connected parts, translation and binary output. Vertices are merged at eight decimals and the first 20 facets decide whether stored normals are kept, as the earlier mesh library did. |
| `scripts/lib/mass.sol` | The sliced-mass integrator: Bambu relative-extrusion G-code, G2/G3 arcs, per-object moments, rigid transforms into the assembly frame and explicit hardware. |
| `scripts/lib/pins.sol` | What the pipeline lock measures: dependency paths, file and tree digests, repository revisions, tool versions, installed packages and the CI references. |
| `scripts/lib/project3mf.sol` | The project exporter: Bambu system presets flattened along their `inherits` chains (with the printer's G-code templates), JSON text as Python's `json` module wrote it, meshes merged and measured as trimesh did (pairwise sum, divided by 6), and the 3MF project archive (model, model settings, project settings). |
| `scripts/lib/package.sol` | The package reader: streams `plate_1.gcode` in 256 KiB chunks into toolpath facts (settings, features, layers, extrusion and hull bounds, excluded corners, supports, bridges), checks the slice receipts and the 3MF package, stamps the printer model ID and keeps `packages.json`. |
| `scripts/lib/fea.sol` | The independent FEA reference: Hex8 and Hex20 elements on a lattice, consistent face tractions, clamped supports, reactions from element forces, and a Jacobi-preconditioned CG solve that fails rather than return an unconverged answer. |

## Meshes, previews and coupons

`bonded-shelf.sol` writes the symmetric and soft-right explicit-grid shelf
problems; the refinement is 1 (default), 2 or 3. `assembly-region-preview.sol`
draws the JSON region report from `coscad stress ... --bonded analysis.json
--preview -o regions.json` as an SVG.

`render-boats.sol` meshes `beach-monohull`, `beach-outrigger` or
`twin-boat-trials`. It takes the compiler from `--coscad`, then `COSCAD`, then
`cabal list-bin exe:coscad`. Each part produces an STL and a compiler log;
the three models run one, two and three compiler processes at once.

`render-editor-icons.sol` compiles every shape in `vscode/shape-icons.json`
to STL and draws the bundled SVG symbols in `vscode/assets/shapes` from one
camera, scale and light. All 16 symbols it draws are byte-identical to the
shipped ones. `--catalog` and `--output` move the input and output.

`center-coupons.sol rail DIR` recentres one upright shelf rail and
`center-coupons.sol thread DIR` a pair of Tesseract thread coupons: the bed
mesh's footprint is centred at (128, 128) and it rests on z = 0. Running it
on an already centred rail changes nothing. A recentred thread coupon can
move by a few millionths of a millimetre because binary STL stores single
precision coordinates.

## Prepared print projects

`slice-prepared.sol` slices model directories that share the prepared-project
layout, in the order given. With no jobs it uses the model's defaults. Each
job runs Bambu Studio locally and writes its output to the job's
`slice/slicer.log`; a failing job ends the batch and keeps its log, and
earlier jobs keep their published output. `--slicer PROGRAM`, before the
model directory, overrides the macOS executable.

| Model directory | Default jobs in order |
| --- | --- |
| beach-monohull | p1s-pla, a1-pla, x1c-pla |
| beach-outrigger | p1s-pla, p1s-petg, a1-pla, a1-petg |
| bolted-glider | a1-wing-right, p1s-wing-left, x1c-fuselage, a1-tail |
| twin-boat-trials | monohull, outrigger |
| tt-propellers | x1c-props |
| two-hand-top | a1-top |
| tank-model-2020 | x1c-bed1, x1c-bed2 |

`prepare-projects.sol [--coscad PATH] MODEL-DIR [JOB ...]` writes each job's
Bambu project, the four flattened presets in `presets/` and, for multi-part
plates, `layout.json`. It knows the jobs of tt-propellers, two-hand-top,
tank-model-2020, the three boat models and both bolted gliders; with no jobs
it prepares all of them. orbit-tower-v2 has no job table here: its project was
prepared by a model-local script that is not in the repository, so only its
`slice.sol` and `verify-prepared.sol` run. The script reads Bambu Studio's
installed system profiles and never slices or contacts a printer. Fixed
layouts use the tables the models' old `prepare_slice.py` held; the boats put
one hull on each plate. The gliders join every part to its brim-ear pads with
`coscad stl` (`--coscad`, default `coscad` on `PATH`) and turn it to the angle
that fits the plate best. The earlier exporter joined them with manifold3d, so
a glider mesh can differ from the projects it wrote where an ear pad meets the
part (one or two vertices, up to 0.7 mm apart, on the fuselage and the tail),
the other vertices staying within 2e-5 mm, and by less than 1e-7 of the
volume; plate positions, angles, transforms and presets are the same. For the balanced glider it first checks `meshes.json` with the model's
`provenance.sol`, refuses to finish if any input changed meanwhile, and writes
`prepared-inputs.json`: the hashes of the meshes, the project, the layout, the
presets, `prepare-projects.sol` and `provenance.sol`. Its optional
`p1s-wing-right` and `p1s-tail` beds are refused once their `print-run.json`
exists.

`verify-prepared.sol MODEL-DIR [JOB ...]` checks a sliced job against its
model's criteria and then stamps it. It checks the slice receipts where the
model keeps them (orbit-tower-v2 and the balanced glider). It streams
`slice/plate_1.gcode` in 256 KiB chunks: the 76 MB tank bed takes about three
minutes in under 1 GB, and a 23 MB outrigger hull bed about three and a half
minutes and up to 1.8 GB. It reads the exported settings and checks the
extrusion bounds, the excluded front-left corner, support and brim segments, and the
filament weight against the parts' solid mass. For the boats it checks every
extrusion against the hull bounds, sampling G2/G3 arcs. A job that passes gets
the printer's model ID in `Metadata/slice_info.config` (the G-code is not
changed), a `package-validation.json` and an entry in the model's
`packages.json`. A boat model run with no jobs rebuilds the index; otherwise
the jobs are merged into it.

## Analysis

`slice-mass.sol MANIFEST [-o REPORT] [--components-out COMPONENTS]` reads the
manifest once, resolves every G-code path, refuses outputs that coincide or
that would overwrite an input, and writes both reports in one transaction.
The report records `source_sha256` (the manifest bytes) and `reader_sha256`
(`scripts/lib/mass.sol`, or `$COSCAD_MASS_SCRIPTS/lib/mass.sol`). Totals are
summed with compensated summation. The earlier reader used the platform's
math library and matrix routines, so arc centroids and transformed moments can
differ in the last digits from reports it wrote; component masses agree
exactly.

`fea-reference.sol beam|cad|hex20 --exe PATH [HEX20-CELLS ...]` runs each
case through `coscad-experiments`, solves it again with `scripts/lib/fea.sol`,
and compares the two. `lib/fea.sol` replaces the scikit-fem kernels: its own
Hex8 and Hex20 shape functions, Gauss quadrature, element stiffness, face
traction, support selection and assembly, and Jacobi-preconditioned conjugate
gradients to a 1e-12 relative residual on a dense matrix (`Vec.mmul` runs the
products natively; an interpreted sparse product is several times slower).
It reuses nothing from the Haskell solver. The comparisons and tolerances are
the old drivers': hex20 compares the end displacement vector and the energy
(worst at most 1e-6); beam the tip, energy, reaction and moment (1e-7, 1e-7,
1e-6 N, 1e-5 N mm); cad the occupancy against the fixture geometry, the volume,
every nodal displacement and cell-centre stress, the energy, reaction and
moment (1e-6, except 1e-5 N mm for the moment). Axial cases must also give
PL/(EA) to 1e-9; bending cases print their difference from PL^3/(3EI) without
judging it. Hex20 prints a line per case and the worst difference; beam and cad
print a line per case and a JSON report. A batch exits 1 when any case fails.
All three default batches take three to five minutes together, the finest CAD
grid one to one and a half minutes and 0.5 GB.

## Shelf bracket workflow and pipeline lock

`shelf-bracket-workflow.sol --output NEW-DIR [--coscad PATH] [--images]
[--slice]` needs a new output directory. It records each stage in
`workflow.json` before the stage starts, captures its log, enforces the stage
deadline and records a failure before exiting. `--slice` first checks the
slice pins with `pipeline-lock.sol --scope slice --check`, then writes an A1
`print.json` and slices through `cofab slice` (never `send`; `cofab` is the separate print tool,
named by `COFAB` or found on PATH), and
checks the exported settings and support toolpaths. It refuses to start when
`pipeline.lock.json` is missing. `SOL` selects the runner for the child
scripts.

`pipeline-lock.sol` pins, checks and runs the tool dependencies:

```sh
"$SOL" scripts/pipeline-lock.sol --pin                       # all nine scopes, twice
"$SOL" scripts/pipeline-lock.sol --scope build --check
"$SOL" scripts/pipeline-lock.sol --check-ci
"$SOL" scripts/pipeline-lock.sol --scope editor --run npm test
```

The scopes are source, build, render, slice, editor, printer, manual, test
and infrastructure. `--pin` measures every scope twice, refuses if anything
changed in between, checks the CI references, and replaces
`pipeline.lock.json` by writing a new file beside it and renaming it over the
old one. `--check` compares only the selected scopes and reports each drifted
pin by name. `--run TOOL ARGS` checks first and then runs the pinned tool with
its pinned `PATH`; everything after `--run` belongs to the tool.
`pipeline.paths.local.json` may move a known dependency; `COSCAD_PIN_ROOT`
moves the checkout. The printer scope reads the printer runtime files and the
infrastructure scope connects to the web host over SSH, so leave them out of
offline checks.

## Manual, documentation and release

`build-manual.sol OUTDIR` builds the documentation pages, the man page and the
rendered assembly guides, and `finish-manual.sol SITE-DIR` adds the shared
navigation, rewrites links and checks the rendered pages of an existing tree.
`manual-update.sol [--force]` rebuilds the compiler and the manual when
`origin/main` moved; it is meant for the dedicated deployment checkout and
resets it to `origin/main` first.

`check-docs.sol` checks the README, man page, CLI help and module map against
`app/Main.hs`. `package-release.sol --binary PATH [--output DIR]` packages a
tested executable with its documentation and native kernel notices, checks the
macOS library dependencies and writes the tarball and its SHA-256.
`update-formula.sol VERSION` downloads the tagged source archive and rewrites
the Homebrew formula; it changes a tracked file, so run it only when
releasing. CI runs `sol-only-check.sol` and `check-docs.sol` on every push and
`package-release.sol` on release.

## Writing scripts for Sol 0.18

- `Int` and `F64` are separate types. Give float helpers a signature, convert
  with `F64.ofInt`, `Num.floor` or `Num.round`, and parse with `Try.parseF64`.
  In `std/jsondoc`, `J.JNum` holds an `Int` and a real is `J.JReal "text"`.
- A `>` statement is a transaction: reads are checked and writes land together
  at commit. Use `>!` for immediate work such as `Proc.streamNow`,
  `Proc.inheritNow` or `writeNow`.
- Recursion, and anything that calls an unsafe function, needs an explicit
  `name : unsafe ...` signature. The root statement counts as `main`, so put
  unsafe work in a named function and call it from the statement.
- Neither a script nor a library may define a prelude name such as `exists`,
  `isDir`, `isFile`, `print` or `require`.
- Plain process captures stop at 1 MiB per stream; `P.captureBytesNow` takes
  an explicit budget of up to 16 MiB. `List.concat` is slow on long lists, so
  flatten with a fold instead.
