# The last Python helpers ported to Sol (2026-12-06)

On 2026-12-05 the owner decided to keep the unfinished Sol scripts and finish them
([cleanup survey](2026-12-05-CLEANUP-SURVEY.md), item 1). Every script was already on
Sol 0.18.0. Six pieces still stopped with a message, because the Python helper they
called was gone. All six now run in Sol. This page records what replaced each helper,
how each port was checked against the outputs the Python versions left in the
repository, and what is still open. It also covers survey items 5 (CI) and 7 (Sol
helpers copied from file to file), which were done on the same day.

Python with numpy, trimesh, manifold3d, matplotlib or scikit-fem is not installed here
and was not used, so no port is checked against its old program run side by side. Each
is checked against tracked outputs: files the Python versions wrote, which the ports
must reproduce.

## What replaced the libraries

The ports do not translate numpy and trimesh call by call. They use what the repository
already has:

- **Mesh boolean volumes** (trimesh, manifold3d) are CoScad's own kernel. A scratch
  `.coscad` holds the two placed solids with `main = a ∩ b`, and `coscad mass` measures
  it. An empty result (exit 1, last line `Error: native: empty mesh`) counts as zero
  volume, and so does a zero-volume contact sheet (`geometry has no finite volume
  centre`). Any other error fails the run.
- **Mesh statistics** (watertight, winding, pieces, volume, bounds) are
  `scripts/lib/stl.sol` and the new `models/lib/mesh-check.sol`, which computes them
  the way trimesh did (merged vertices; volume as a pairwise sum divided by 6).
- **G-code** is read from the `.gcode.3mf` with `unzip -p` and parsed in Sol: `;
  FEATURE:`, `; Z_HEIGHT:`, settings comments, and G0-G3 moves, arcs included.
- **Previews** are CoScad renders (`.assemble` files, `_asm.png`).
- **JSON text** is written the way Python's `json.dumps` wrote it where tracked files
  must match byte for byte (`models/print-in-place-globe/pyjson.sol`,
  `scripts/lib/project3mf.sol`).

## The six ports

| piece | was | now | checked against tracked outputs |
|---|---|---|---|
| balanced glider verifier | `verify.py` (trimesh, manifold3d, matplotlib) | `models/bolted-glider-balanced/verify.sol` and `assembly.sol` | every verdict the same; geometry byte-identical; see below |
| globe mesh checks | two `verify.py` | `models/print-in-place-globe/verify.sol` | identical stats and verdicts; 4 probe values differ, explained below |
| globe slice preparation | three `prepare_*.py` | `models/print-in-place-globe/prepare.sol` | presets, override files and every entry of the three project 3MFs byte-identical |
| globe toolpath checks | three `verify_toolpaths.py`, `support_roots.py` | `models/print-in-place-globe/toolpaths.sol` | the three `toolpath-validation.json` byte-identical (57098 / 57212 / 36736 segments; 606 support layers, 3320 components) |
| FEA reference | `fea_reference_host.py` (scikit-fem; never committed, only a CPython 3.12 `.pyc` remained) | `scripts/lib/fea.sol` | hex20 6 of 6, beam 4 of 4, CAD 4 of 4 within tolerance; agrees with the recorded scikit-fem results to about 1e-11 |
| project exporter and package reader | `prepare_project_host.py`, `prepared_package_host.py` (never committed; ported from their CPython 3.15 `.pyc`) | `scripts/lib/project3mf.sol`, `scripts/lib/package.sol` | `verify-prepared` byte-identical on 22 jobs in 8 models; `prepare-projects` identical except as below |

### Balanced glider

`build.sol` now designs, meshes, verifies and publishes; a build takes about 40 s. The
verifier runs 118 kernel intersections:

- all 10 part pairs;
- 4 seats, where a seated part lowered 0.05 mm must overlap its mount;
- 6 screw paths;
- 18 fastener envelopes.

It also repeats the hand aerodynamic estimates and renders the preview. A negative test
(platform lowered 2 mm on a scratch copy) failed the build with the overlaps named, and
nothing was published.

The numbers changed only where the old verifier cast vertices to float32 before
manifold3d:

- **Touching faces:** float32 rounding had made them into slivers of 1e-5 to 5e-4 mm³.
  They now measure about 1e-13 mm³ or exactly zero.
- **Tail nut envelope:** now 0.12792699 mm³. The analytic value is 0.12792698665; the old
  number was 0.1279275.
- **Aerodynamics:** 17 of 19 values are bit-identical. Two differ by 1 ulp.

Unchanged: the meshes are byte-identical to the ones in `meshes.json`, and `meshes.json`
now names `design.sol` as its driver. The preview is one CoScad view, not the three-view
matplotlib figure.

### Globe

Both builds run end to end: render, verify, prepare, slice, toolpaths, finalize.

On the recorded meshes and G-code the new steps reproduce the tracked files, except for
four probe numbers. The probes now come from the native 50-segment geometry, where the
tracked numbers came from 96-segment STL files:

- `conservative_faceted_radial_mm`: 0.59388 against 0.59834;
- v2 wrong-phase screw probe: 225.850 against 224.826 mm³ (the README already gave
  225.85 for a native build);
- lateral probe: 148.765 against 149.063 mm³;
- symmetric difference: 1.9e-9 against 0.0024 mm³.

The tracked JSON was left as it was, rather than mixing native probe values into a file
of 96-segment stats.

Full rebuilds from fresh scratch copies:

- **Threaded (P1S) build:** passes every check (936 s).
- **A1 build:** stops at the toolpath check (573 s). The native rebuild's slice puts
  support within 5.35 mm of the axis on six layers, Z 85.80-86.60, inside the moving top
  bearing. The tracked A1 package comes from the older slice and is not affected. A
  native rebuild needs a design or support-blocker change before it is printed. This is
  a finding about the model, not the port.

`toolpath-check.png` (A1, P1S, v2) and the v2 `preview.png` were matplotlib figures with
no reasonable Sol replacement. The tracked images stay, and the READMEs say so.

`v2-threaded/generate.sol` used to overwrite `design.json`'s `physical_fit` (the owner's
report that the thread coupon worked, 2026-10-24) with "Unprinted revision". It now keeps
the recorded text, and a scratch rebuild leaves `design.json` byte-identical.

### FEA reference

`scripts/lib/fea.sol` is a solver of its own, sharing nothing with the Haskell code:

- Hex8 (2x2x2 Gauss points) and Hex20 serendipity (3x3x3) elements.
- Consistent face tractions; clamped supports.
- Reactions from the element forces.
- Jacobi-preconditioned CG to 1e-12, with one restart from the true residual. The solve
  fails, never returning a number, above a true residual of 1e-10.

Batch times are 45-60 s for hex20, 55-95 s for beam and 85-115 s for CAD. The stiffness
matrix is stored dense, because native `Vec.mmul` beats interpreted sparse loops at
these sizes. That limits the reference to about 5,000 unknowns. A sensitivity run on a
scratch copy, with E 1 ppm high, failed the CAD comparison, so the tolerances catch real
differences. Not ported: the tetra, tetra2 and bonded comparisons, which were never this
script's families, and the tetra cases also need Gmsh.

### Project exporter and package reader

`verify-prepared.sol` reproduces `package-validation.json`, `packages.json` and the
stamped packages byte for byte on two-hand-top, tt-propellers, tank-model-2020, the three
boat models, bolted-glider and orbit-tower-v2. tt-propellers was re-run independently
after the port and again after item 7 below.

`prepare-projects.sol` reproduces the projects of the fixed and boat jobs, with two
exceptions:

- **Four beach-outrigger jobs** (p1s/a1, PLA and PETG) differ only in
  `printer_settings_id`. The tracked files have `""`, and the later x1c jobs carry the
  printer name, so the tracked four look like an older exporter's output. They were left
  alone because their slices were made from them.
- **Glider meshes** come out a vertex or two different, because CoScad now does the
  ear-pad union where manifold3d did. Wing vertices are within 1.3e-5 mm; there is one
  vertex less or more at an ear-pad junction. Presets, transforms and plate positions are
  identical.

The balanced glider's per-job receipts were not regenerated:

- **Why they are stale:** they hash retired Python helpers and the `meshes.json` from
  before this rebuild.
- **Why not simply regenerate them:** an honest receipt must hash a project the Sol
  exporter wrote. That means re-preparing the project, which makes its slice and
  `mass-report.json` stale in turn.
- **Printed plates:** four of the six have `print-run.json` records tied to their current
  packages.

On a scratch copy the whole chain ran end to end: prepare, `slice.sol`, then
`verify-prepared`. The model README says what to run before the next print of an
unprinted plate.

## Survey item 5: CI

- **Shared setup:** `.github/actions/setup-haskell` holds the GHC and cabal setup and the
  cache, which `ci.yml` (twice) and `release.yml` had each copied. The cache keys are
  unchanged.
- **One job:** `ci.yml` is now one Linux job with no matrix and no redundant `if`. It
  builds once and runs the full suite with no OpenSCAD installed, checking that the skip
  is announced. Then it installs OpenSCAD and BOSL2 and runs only the oracle tiers with
  the new `coscad-test --oracle-only`, which fails if no OpenSCAD is found. Locally that
  mode ran 396 checks in 2 min 35 s.
- **What it saves:** on the last CI run the cached build took 5 s and the suite about
  8 min in each of the two jobs. The saving is the second full suite run, not a build.
- **Removed 2026-12-07:** the v1.6.0.0 ARM64 one-shot workflow. It called the
  Python packager that this cutover removed, and it could not use the shared
  setup action because that tag does not contain it.
- **Found:** Debian's OpenSCAD is 2021.01, so "native backend compared with OpenSCAD",
  which needs 2025.05, has always been skipped in CI. It runs locally.

## Survey item 7: one copy of each small helper

The helpers that several files had copied now have one definition each:

- **`N.ps`** in `models/lib/num.sol`: a number as CoScad source text, used by 7
  generators and by `mesh-check.sol`'s `coscadNumber`.
- **`models/lib/tools.sol`:**
  - `realOf` (9 files, `Bambu.realOf` among them), `real` (3) and `field` (5) for JSON;
  - `query` (4), `command` (3) and `env` (4) for processes and the environment.

The 30 files that had a copy keep the short name as a one-line alias, such as `field name
obj = T.field name obj.`, so no call site changed. Copies whose behaviour differed were
left as they were: `belt-prop-drive`'s `ps` rounds to 4 places, and the trimmed
`query`s and the spec-taking `command`s differ too.

Checks:

- All 112 `.sol` files pass `sol --check`.
- A unit script checks each shared helper and the `Bambu.realOf` and `coscadNumber`
  aliases.
- The 7 `ps` generators rewrote all their tracked sources with no change.
- `verify-prepared` (tt-propellers), the globe's `finalize.sol` and `check-docs.sol`
  reproduce their outputs.
- `fea-reference` hex20 gives the same numbers.
- `build-manual.sol`, which the Mac mini's update agent runs, built all 12 builds.

## Open

- The A1 globe's native rebuild puts support in the top bearing (above).
- The balanced glider's unprinted plates need re-preparing before they are printed
  (above and in its README).
- `N.fixed` drops the sign of -0.0, where Python's `f"{x:.nf}"` keeps it.
  `prepare.sol` works round it with its own `fixed7`.
- `provenance.sol`'s `scriptKey` accepts only `../../scripts/NAME`, so receipts cannot
  pin `scripts/lib/*.sol`.
- `build-manual.sol` runs whatever `coscad` is first on PATH. Here that is Homebrew's
  1.6.0.0, which cannot parse the current `.assemble` syntax; put the repository's build
  first.
- `v2-threaded/project-geometry-validation.json` has no generator, and the old
  `build.py` did not write it either.
- orbit-tower-v2's project preparation was never in the shared exporter, and its
  model-local `prepare_print.py` is not in the repository or its history. Its slices and
  packages are verified.
