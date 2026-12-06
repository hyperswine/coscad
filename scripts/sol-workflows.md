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
| `models/lib/num.sol` | Float text that matches the earlier reports (`repr`, fixed digits), trigonometry and small numeric helpers. |
| `scripts/lib/stl.sol` | STL meshes: reads ASCII or binary STL, facet normals, bounds, volume, watertightness, connected parts, translation and binary output. Vertices are merged at eight decimals and the first 20 facets decide whether stored normals are kept, as the earlier mesh library did. |
| `scripts/lib/mass.sol` | The sliced-mass integrator: Bambu relative-extrusion G-code, G2/G3 arcs, per-object moments, rigid transforms into the assembly frame and explicit hardware. |
| `scripts/lib/pins.sol` | What the pipeline lock measures: dependency paths, file and tree digests, repository revisions, tool versions, installed packages and the CI references. |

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

`prepare-projects.sol MODEL-DIR [JOB ...]` and `verify-prepared.sol MODEL-DIR
[JOB ...]` are unfinished ports. Their own checks run in Sol: argument and
path validation, the balanced glider's provenance (`design.sol`,
`design.json` and every source and mesh must match `meshes.json`), part
separation, brim and plate clearance, and the per-model acceptance criteria.
Each then stops with a message naming the part that has no Sol
implementation yet:

- `prepare-projects.sol` needs the project exporter: the per-model job tables,
  the Bambu 3MF project writer, vendor profile flattening and mesh placement.
- `verify-prepared.sol` needs the package reader: G-code and settings
  measurement, hull arc sampling, mesh volumes and 3MF stamping with the
  batch index.

`scripts/lib/stl.sol` already covers the mesh loading, centring and volumes
these need.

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

`fea-reference.sol beam|cad|hex20 --exe PATH [HEX20-CELLS ...]` selects the
cases and runs `coscad-experiments`, then stops: the independent reference
solutions (scikit-fem element assembly and a sparse solve) have no Sol
implementation, so no comparison is made and the exit status is 1.

## Shelf bracket workflow and pipeline lock

`shelf-bracket-workflow.sol --output NEW-DIR [--coscad PATH] [--images]
[--slice]` needs a new output directory. It records each stage in
`workflow.json` before the stage starts, captures its log, enforces the stage
deadline and records a failure before exiting. `--slice` first checks the
slice pins with `pipeline-lock.sol --scope slice --check`, then writes an A1
`print.json` and slices through `models/print.sol slice` (never `send`), and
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
