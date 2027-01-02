# docs/: a chronological record

Kind: index. Every document in this directory is named
`YYYY-MM-DD-NAME.md`, dated by the day it was first written, so a listing of
the directory is the timeline of the project's thinking. A page says what was
true or intended when it was written; a later page may supersede it without
the earlier one being rewritten. When two pages disagree, the later date wins
unless the earlier page is one of the living references below.

`SKILL.md` is the one exception to the naming: it is the agent skill file
(gotchas and the verification workflow), and agent tools expect that name.
Raw data a page cites lives under `evidence/`, named after the page's date and
topic. `design/` holds reference PDFs.

## Adding a page

Name it with today's date and add one line to the end of the table below. Do
not rename a page when it changes: its date is when it began, and later
changes go in dated sections inside it. Pages here before 2026-10-24 keep the
date of their first commit; the reviews keep the date already in their name.

## Living references

These are kept current rather than superseded. The compiler's `--help` points
at the first three.

| page | what it holds |
|---|---|
| [2025-07-14-LANGEXTENSION](2025-07-14-LANGEXTENSION.md) | the full CoScad language reference |
| [2026-07-24-TOPOLOGICAL](2026-07-24-TOPOLOGICAL.md) | anchors, pipelines and the stable-datum rule |
| [2026-07-24-MANUFACTURING](2026-07-24-MANUFACTURING.md) | `.assemble` files and `coscad next` |
| [2025-08-11-EXAMPLES](2025-08-11-EXAMPLES.md) | index of the examples tree |
| [2026-08-17-SYNTAX](2026-08-17-SYNTAX.md) | the glyph and simple syntax modes |
| [2026-09-25-PLAN](2026-09-25-PLAN.md) | fasteners, material hints and `coscad plan` |
| [2026-10-15-PIPELINE-LOCK](2026-10-15-PIPELINE-LOCK.md) | pipeline pins, deliberate upgrades and recovery |
| [SKILL](SKILL.md) | the agent skill file |
| [REFERENCE](REFERENCE.md) | every command, both spellings of every construct, the public Haskell API, external tools and paths (2.0) |
| [MECHANICAL-STUDIES](MECHANICAL-STUDIES.md) | `coscad run`: parts by name, declared fits, `.kinematics` and `.analysis` files, coupled joints, friction from declared loads, binding and play |

## The record, oldest first

| date | page | what it is |
|---|---|---|
| 2026-10-01 | [FRONTEND-REVIEW](2026-10-01-FRONTEND-REVIEW.md) | review of the front end: parser, docs and diagnostics disagreements |
| 2026-10-01 | [LESSONS](2026-10-01-LESSONS.md) | lessons from the first prints |
| 2026-10-11 | [DIAGNOSTIC-AUDIT](2026-10-11-DIAGNOSTIC-AUDIT.md) | diagnostic audit: every error input and its response; data in `evidence/2026-10-11-diagnostic-data/` |
| 2026-10-11 | [ORBIT-TOWER](2026-10-11-ORBIT-TOWER.md) | hand-written assembly, handling and print guide for the Orbit Tower |
| 2026-10-12 | [DIAGNOSTIC-FIXES](2026-10-12-DIAGNOSTIC-FIXES.md) | the diagnostic fixes and the 443-probe CLI run; data in `evidence/2026-10-12-diagnostic-data/` |
| 2026-10-12 | [TOPOLOGICAL-FEATURES](2026-10-12-TOPOLOGICAL-FEATURES.md) | the first topological language features |
| 2026-10-12 | [TOPOLOGICAL-MIGRATION](2026-10-12-TOPOLOGICAL-MIGRATION.md) | migrating the examples to topological placement: initial findings |
| 2026-10-12 | [CUBE-CONSTRAINTS](2026-10-12-CUBE-CONSTRAINTS.md) | converting the 2020 cube to constraints |
| 2026-10-12 | [MATING-FRAMES](2026-10-12-MATING-FRAMES.md) | oriented mating frames and rigid assembly constraints |
| 2026-10-12 | [ASSEMBLY-MIGRATIONS](2026-10-12-ASSEMBLY-MIGRATIONS.md) | verifying the assembly frame migrations |
| 2026-10-12 | [FRAMED-FASTENERS](2026-10-12-FRAMED-FASTENERS.md) | frame-based fasteners and instruction repairs |
| 2026-10-13 | [TESSERACT](2026-10-13-TESSERACT.md) | the tesseract with captured joints |
| 2026-10-13 | [TESSERACT-INTERLOCK](2026-10-13-TESSERACT-INTERLOCK.md) | a slimmer, fastener-free tesseract |
| 2026-10-17 | [FEA-AND-BACKEND](2026-10-17-FEA-AND-BACKEND.md) | intent: `coscad stress` and a native geometry backend |
| 2026-10-26 | [FEA-BACKEND-EXPERIMENTS](2026-10-26-FEA-BACKEND-EXPERIMENTS.md) | independently checked CAD/beam FEA, pinned native CSG, acceptance evidence and remaining promotion gates |
| 2026-10-26 | [FEA-NATIVE-QUICKSTART](2026-10-26-FEA-NATIVE-QUICKSTART.md) | build and try native geometry and FEA on existing brackets and struts |
| 2026-10-26 | [OCCT-BACKEND](2026-10-26-OCCT-BACKEND.md) | intent (unimplemented): an opt-in OCCT backend alongside native/Manifold; extends FEA-AND-BACKEND |
| 2026-10-27 | [STRESS-COMMAND](2026-10-27-STRESS-COMMAND.md) | `coscad stress`: support/load/stress lines, Haskell voxel Hex20 solver, material table, checks |
| 2026-10-27 | [NATIVE-DEFAULT](2026-10-27-NATIVE-DEFAULT.md) | the native kernel becomes the default backend for `stl`, `check` and `next`; offsets and lofts natively; timings, goldens and open items |
| 2026-10-27 | [EDITOR-WORKFLOW](2026-10-27-EDITOR-WORKFLOW.md) | editor integration: shared capability discovery, open-buffer reads; shelf bracket workflow |
| 2026-10-29 | [OPENSCAD-RETIRED](2026-10-29-OPENSCAD-RETIRED.md) | 1.6.0.0: native is the only geometry backend; OpenSCAD stays only as the test suite's oracle; design-stage PNGs; tooling migrated |
| 2026-10-29 | [PLAN-REVIEW](2026-10-29-PLAN-REVIEW.md) | review of `coscad plan`: what it checks, where its idea of "easy" falls short, and five proposed steps |
| 2026-10-29 | [PLAN-EASE](2026-10-29-PLAN-EASE.md) | `coscad plan` on the meshes: joint lines, approach sweeps, burial order, hands, settings, `coscad calibrate`; results and limits |
| 2026-11-08 | [ARCHITECTURE-REVIEW](2026-11-08-ARCHITECTURE-REVIEW.md) | module architecture review: spine clean, leaves accreted; first fixes landed same day, `frustum` promoted |
| 2026-11-08 | [WORDS-OVER-GLYPHS](2026-11-08-WORDS-OVER-GLYPHS.md) | whitepaper: the word vocabulary becomes the primary written form; glyph lists freeze; bed-anchored words, `coscad words` renderer, docs order |
| 2026-11-09 | [BACKEND-REVIEW](2026-11-09-BACKEND-REVIEW.md) | keep native Manifold; triggers and acceptance gates for optional OCCT |
| 2026-11-09 | [ASSEMBLY-FEA-PROPOSAL](2026-11-09-ASSEMBLY-FEA-PROPOSAL.md) | proposed bonded assembly stress, compliant joints, contact and validation gates |
| 2026-11-09 | [BONDED-FEA-EXPERIMENT](2026-11-09-BONDED-FEA-EXPERIMENT.md) | first coupled Hex20 experiment: matching planar ties, interface resultants and regression fixtures |
| 2026-11-10 | [BONDED-SHELF-VALIDATION](2026-11-10-BONDED-SHELF-VALIDATION.md) | three-body shelf load sharing, independent scikit-fem comparison and mesh-refinement evidence |
| 2026-11-10 | [STRESS-CORRECTIONS](2026-11-10-STRESS-CORRECTIONS.md) | nearest-plane selection, nonnegative tension and atomic report publication with artifact provenance |
| 2026-11-10 | [MASS-ANALYSIS](2026-11-10-MASS-ANALYSIS.md) | shared mesh moments, solid/component mass reports and sliced filament balance |
| 2026-11-10 | [ASSEMBLY-ANALYSIS-INTEGRATION](2026-11-10-ASSEMBLY-ANALYSIS-INTEGRATION.md) | shared physical instances, transforms and explicit bonded FEA regions |
| 2026-11-12 | [FEA-ENHANCEMENT-PROPOSAL](2026-11-12-FEA-ENHANCEMENT-PROPOSAL.md) | proposed next steps for assembly FEA after the glider rejection: bench calibration, curved bodies with flat interfaces, size and speed, printed-material model, joints, declarations |
| 2026-11-13 | [SOL-ONLY](2026-11-13-SOL-ONLY.md) | main becomes Sol-only: all tracked Python and shell files removed, the legacy source release that preserves them, and what replaced each |
| 2026-11-21 | [GEARS-AND-FLOAT](2026-11-21-GEARS-AND-FLOAT.md) | `coscad gears` mesh sweep (interference, backlash, contact pairs, Lewis) and `coscad float` hydrostatics restored from the deleted Python verifiers |
| 2026-11-22 | [FLIGHT-MODEL](2026-11-22-FLIGHT-MODEL.md) | `coscad flight` vortex lattice: neutral point, trim, glide and stall check; AR 6 wing checks and the balanced glider |
| 2026-11-24 | [ASSEMBLY-PLANNER-PROPOSAL](2026-11-24-ASSEMBLY-PLANNER-PROPOSAL.md) | temporary bench supports, one-person handling, gearbox replay and generalization tests |
| 2026-11-28 | [COLOUR-TAGS](2026-11-28-COLOUR-TAGS.md) | Parts tagged with filaments; assemble-list slicing, live spool matching and dispatch in Sol (models/lib/bambu.sol) |
| 2026-11-29 | [FEA-SOLVER-PROPOSAL](2026-11-29-FEA-SOLVER-PROPOSAL.md) | proposed faster `coscad stress` solve: timings, cheaper iterations and multi-case runs, smoothed-aggregation AMG, optional direct solver |
| 2026-11-28 | [X2D operations](X2D-OPERATIONS.md) | Local credentials, dashboard, plate selection, AMS mapping and verified LAN dispatch |
| 2026-11-25 | [X2D-AMS2-INTEGRATION](2026-11-25-X2D-AMS2-INTEGRATION.md) | X2D material routing, AMS 2 Pro telemetry, dispatch and dashboard arrival checks |
| 2026-11-30 | [PRINT-DRIVER](2026-11-30-PRINT-DRIVER.md) | one `models/print.sol` for slicing and sending any model from its `print.json`; shared presets in `models/presets/` |
| 2026-11-30 | [ASSEMBLY-FEA-STEPS](2026-11-30-ASSEMBLY-FEA-STEPS.md) | assembly FEA after multigrid: caps raised to 100,000 cells on a measured basis, `water` and `gravity` loads for parts and assemblies, what items 3 to 7 need |
| 2026-11-30 | [BED-LAYOUTS](2026-11-30-BED-LAYOUTS.md) | bed layout presets for the design stage and `coscad next`: `shelf`, `compact`, `removable`, `elegant`; `plate … layout=` and `--layout=` |
| 2026-12-01 | [RELEASE-JOURNEY](RELEASE-JOURNEY.md) | installed editor-to-slicer release test: VSIX and CLI archive from one candidate, fresh sources, slicer import; the M1 Mac mini result |
| 2026-12-02 | [FUNCTIONS-AND-REPEAT](2026-12-02-FUNCTIONS-AND-REPEAT.md) | numeric functions (`sqrt`, `sin`, `cos`, ... in degrees, `pi`), `repeat i n SHAPE`, `each i n { ... }` in `poly` and `let NAME VALUE`; in-language versions of four models; what is not done |
| 2026-12-02 | [SHAPE-DEFS-AND-IMPORTS](2026-12-02-SHAPE-DEFS-AND-IMPORTS.md) | proposal for numeric-parameter shape definitions, local libraries and a Tesseract III fit regression; amended 2026-12-10: `name = shape (a) ...`, bare calls, no `export`, no `.coscadlib` |
| 2026-12-04 | [FEATURE-ACCRETION-REVIEW](2026-12-04-FEATURE-ACCRETION-REVIEW.md) | review of feature accretion: one description per object and per print layout; four proposals with acceptance gates |
| 2026-12-05 | [CLEANUP-SURVEY](2026-12-05-CLEANUP-SURVEY.md) | what the accretion review leaves out: unrunnable scripts, a one-value type, tracked generated files, three Sol versions |
| 2026-12-05 | [MANIFOLD-ONLY](2026-12-05-MANIFOLD-ONLY.md) | decision: no OCCT backend; the pinned Manifold kernel is the only geometry backend for good; the one-value `Backend` type is removed, `--backend=native` still accepted |
| 2026-12-06 | [ASSEMBLY-PRINT-JOBS](2026-12-06-ASSEMBLY-PRINT-JOBS.md) | review step 2: print.json `"assembly"` slices `next`'s bed as packed, one object per placement, checked against the package; Orbit Tower pilot (20 objects within 0.0011 mm, no dispatch); the saved-project round trip keeps geometry and identity but loses one setting |
| 2026-12-06 | [SHARED-PROFILES](2026-12-06-SHARED-PROFILES.md) | review step 3, first part: one contour evaluator (`Coscad.Profile`) for lofts, offsets and revolves; 216 renders + 65 refusals compared with the old binary: lofts and offsets byte-identical, revolves within 3.6e-15 mm, Z-mirrored profiles now accepted |
| 2026-12-06 | [SOL-PORTS-FINISHED](2026-12-06-SOL-PORTS-FINISHED.md) | the last six Python helpers ported to Sol (glider verifier, globe checks and slice preparation, FEA reference, project exporter and package reader), each checked against tracked outputs; CI in one job with `--oracle-only`; one copy of each small Sol helper |
| 2026-12-07 | [STYLE-AUDIT](2026-12-07-STYLE-AUDIT.md) | catalogue of pre-v1 style, safety and staleness findings in this tree; no code was changed |
| 2026-12-09 | [PRINT-DETECT](2026-12-09-PRINT-DETECT.md) | `print.sol detect`: one camera frame, or a saved picture, judged for spaghetti by Obico's open model on the Mac mini; reports only |
| 2026-12-09 | [PETG-BASIC-OBSERVATIONS](2026-12-09-PETG-BASIC-OBSERVATIONS.md) | Owner's reports: melted-looking surfaces on P1S holder bases, pitted deck on the X1C boat (printed with the HF preset); causes not known |
| 2026-12-09 | [PRINT-SANITY-MODEL](2026-12-09-PRINT-SANITY-MODEL.md) | Proposal: six pre-print checks (preset match, bed hold, first-layer footing, layer time, unsupported overhang, thin fins) from the mesh and G-code; nothing built |
| 2026-12-09 | [STRESS-VIEW](2026-12-09-STRESS-VIEW.md) | `coscad stress --view`: a self-contained page (stress colours, deformed shape, supports and loads), a picture per load case, and the surface field as JSON |
| 2026-12-10 | [PRINT-CHECKS](2026-12-10-PRINT-CHECKS.md) | First step of the sanity model: `send` refuses a preset made for another filament than the spool's, `slice` reports layers too short to cool, `print.sol outcome` records how a print went; what the past jobs say |
| 2026-12-10 | [PRINT-GEOMETRY-CHECK](2026-12-10-PRINT-GEOMETRY-CHECK.md) | `coscad printcheck`: what each body of a mesh stands on (contact, feet, tip index, shallow starts, overhang bands); run at slice; reads the sliced brim and supports, suggests a fix with each flag, shown on the printer dashboard with outcome buttons; all three recorded failures are flagged |
| 2026-12-10 | [SHAPE-DEFS-AND-SWEEP](2026-12-10-SHAPE-DEFS-AND-SWEEP.md) | `shape NAME(a, b) = ...` definitions with numeric parameters, and `sweep` of a 2D profile along a 3D path (mitred, no twist); imports and local shape names looked into, not built |
| 2026-12-10 | [SECTIONS-FRAMES-CHAMFERS](2026-12-10-SECTIONS-FRAMES-CHAMFERS.md) | booleans, holes and offsets inside offset, revolve and loft profiles (kernel 2D sections); `in @frame (stages)`; `chamfer` / `fillet` on one box edge; `extrude h c` rim chamfer |
| 2026-12-11 | [BELT-DRIVE](2026-12-11-BELT-DRIVE.md) | `coscad belt`: a toothed belt drive from its layout: path, teeth in mesh, tensioner range, span tensions, tooth hold, least holding tension, the drag at each pulley that makes the belt jump; the tooth hold estimate is not calibrated |
| 2026-12-14 | [V2-INTENT](2026-12-14-V2-INTENT.md) | why 2.0 looks as it does: commands instead of file modes, `export --openscad`, no `--backend`, `analyze`, one parser, equal glyph and word spellings, the private `coscad-internal` library, one entry point per command, MIT |
| 2026-12-14 | [V2-RELEASE-CRITERIA](2026-12-14-V2-RELEASE-CRITERIA.md) | what 2.0 freezes (files that compile, the CLI, the public API), the exit criteria for the tag, and the rule that changes after 2.0 start as GitHub issues (proposed) |
| 2026-12-14 | [PRINT-TOOL-SPLIT](2026-12-14-PRINT-TOOL-SPLIT.md) | `models/print.sol`, its libraries and the slicer presets left this repository for a separate tool, `cofab`; what was removed, what stays, and how old pages read now |
| 2026-12-17 | [RELEASE-CHECK](2026-12-17-RELEASE-CHECK.md) | the release check: extension major version, the vsix on a release, and the API compared with the last release snapshot under the PVP |
| 2026-12-22 | [SUPPORT-REMOVAL-INTENT](2026-12-22-SUPPORT-REMOVAL-INTENT.md) | Pocket geometry and straight exit probes for trapped supports |
| 2026-12-22 | [GENERATED-GEOMETRY](2026-12-22-GENERATED-GEOMETRY.md) | Seeded geometry checks, reduction and revision comparisons |
| 2026-12-22 | [SWEEP-CONTROLS-INTENT](2026-12-22-SWEEP-CONTROLS-INTENT.md) | Closed paths, hollow sections and variation by distance |
| 2026-12-22 | [COUPON-CALIBRATION-INTENT](2026-12-22-COUPON-CALIBRATION-INTENT.md) | Fitting a solid coupon modulus with measurement bounds |
| 2026-12-23 | [POCKET-ORIENTATION-INTENT](2026-12-23-POCKET-ORIENTATION-INTENT.md) | Sloped roofs, slot measurements, automatic orientation score and manifest fields |
| 2026-12-25 | [Parametric subassemblies and repeated mates](2026-12-25-SUBASSEMBLY-PATTERNS-INTENT.md) | Reuse a constrained corner while retaining part identities and loop checks. |
| 2026-12-26 | [DXF-EXPORT](2026-12-26-DXF-EXPORT.md) | `export --dxf`: flat plates for a CNC router, layers by depth, circles and arcs recovered from the mesh |
| 2026-12-26 | [MOTION-COMMAND](2026-12-26-MOTION-COMMAND.md) | named joints, sampled motion and clearance, effort and playback |
| 2026-12-26 | [SIMULATION-PROPOSAL](2026-12-26-SIMULATION-PROPOSAL.md) | proposed simulations: temperature (built), mechanism motion with quasi-static forces, a flow network and a lattice Boltzmann field solver; what each reuses and its check cases |
| 2026-12-26 | [THERMAL-COMMAND](2026-12-26-THERMAL-COMMAND.md) | `coscad thermal`: hold/heat/convect/thermal lines, steady and transient conduction on the voxel grid, material values, checks against known answers |
| 2026-12-26 | [KINEMATICS-ANALYSIS-FILES-PROPOSAL](2026-12-26-KINEMATICS-ANALYSIS-FILES-PROPOSAL.md) | proposed `.kinematics` and `.analysis` files: joints apart from the assembly, one file per study, and inverse kinematics as targets in a study |
| 2026-12-27 | [MODEL-AUTHORING](2026-12-27-MODEL-AUTHORING.md) | how models are written now: one source, print pose, assembled pose and print bed; the awkward edges of that style |
| 2026-12-27 | [Correctness audit](2026-12-27-CORRECTNESS-AUDIT.md) | Review and fixes for sliced arcs, stress reporting, mesh input and solid containment. |
| 2026-12-29 | [ANALYSIS-AND-DESIGN-SUGGESTIONS](2026-12-29-ANALYSIS-AND-DESIGN-SUGGESTIONS.md) | suggestions from four models: a ratio joint in `motion`, a tolerance check on fits, preload and friction, printed mass, a ray trace; parts by name, shared files, built-in gears, thread mates |
| 2026-12-30 | [JOINT-AND-FRICTION-ANALYSIS](2026-12-30-JOINT-AND-FRICTION-ANALYSIS.md) | proposed: surface texture from print orientation, friction and stick, jam and back-drive verdicts in `motion`, fits as bands per printer, preload from interference, play through a chain, and coupons to measure the numbers |
| 2027-01-03 | [ANALYSIS-LIMITS](2027-01-03-ANALYSIS-LIMITS.md) | what the analysis commands cannot do yet, from the rail quick lock study: no contact in `stress`, whole-face loads, no preload; ranked by cost, with links to the existing proposals |
