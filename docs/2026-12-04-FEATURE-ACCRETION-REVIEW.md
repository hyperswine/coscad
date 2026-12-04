# CoScad feature accretion review

**Status:** Review and proposal, 2026-12-04. No implementation changes.  
**Baseline:** [`14e5632`](https://github.com/hyperswine/coscad/commit/14e56327d030bf17928b58636c4ecdba1c28686e), source and history review with a targeted sweep of 110 model and example files. This is not a fresh geometry, solver, slicer, or print validation.

## Verdict

Keep CoScad's focus: author a part, fit it into a real assembly, and turn the printable objects into a repeatable slicer job. The geometry language mostly earns its size. The largest simplification is to stop describing the same physical object or print layout in more than one place. Prefer a shared representation with distinct outputs over one command that pretends every task is the same.

| Keep distinct | Why |
| --- | --- |
| Solid vs. assembly instance | A Boolean union produces one solid; an assembly retains separate parts and their identities. |
| Mating pose vs. print pose | The [monitor mount](../models/monitor-phone-mount/on-monitor.assemble) places the screen and phone alongside the mount for fit checking, but only the mount is printable. This distinction should survive into the print manifest. |
| Pose vs. mechanical bond | A mate positions geometry. It does not imply a bonded, pinned, or load-bearing connection for analysis. |
| Shape repetition vs. assembly quantity | [The egg box](../models/egg-box/in-language/egg-box.coscad) uses `repeat` to build one parametric solid; assembly quantities count actual copies. `each` and `let` likewise avoid generated polygon coordinate dumps without adding a kernel primitive. |

## 1. Merge duplicate load cases first

**Observation.** The v2 tweezers' [close](../models/long-tweezers/v2/fea-close.coscad), [tip](../models/long-tweezers/v2/fea-tip.coscad), and [side](../models/long-tweezers/v2/fea-side.coscad) inputs are identical after stripping comments, blank lines, and `load` lines. The [spring](../models/long-tweezers/v2/fea-spring.coscad) has different geometry, support, and mesh resolution. The first-generation [FEA source](../models/long-tweezers/fea.coscad) already uses named cases.

**Proposed change.** Replace the three same-geometry inputs with one named-case source. Update the [print driver's report references](../models/long-tweezers/v2/print.json) to consume the combined report while preserving visibility of each case. Keep the spring separate; preserve the old sources and reports wherever a historical print record links to them.

**Acceptance.** Compare all three cases against the existing separate runs on the same build and mesh settings. Check the mesh identity, applied loads and supports, probe displacements and peak stress using explicit tolerances. Confirm the slicer preflight still detects missing or stale analysis and that the spring remains independently checked. No general solver or schema rewrite is needed for this PR.

## 2. Use one authoritative manufacturing plan

**Observation.** The design stage packs a quick preview using approximations; `coscad next` lays out the real, print-oriented meshes. Under the `removable` policy they can differ because only `next` measures actual bed contact. The [Sol print driver](../models/print.sol#L219-L256) currently places one object or multi-material group without consuming `next`'s bed plan. See [the layout comparison](2026-11-30-BED-LAYOUTS.md) and [the print driver contract](2026-11-30-PRINT-DRIVER.md).

**Proposed change.** Keep the cheap design preview, but label it provisional. Render the final bed preview from the same manifest that feeds the slicer. Let the manifest own variant identity, print pose, bed index and placement. Add named material groups to that contract only when converting a real multi-material model; do not infer them from color or coincident geometry. Keep printer-specific presets, slicer invocation, spool selection, and explicit dispatch in the driver. Keep the current direct single-object path until the new route demonstrates parity.

**Acceptance.** Start with a multi-part, one-material assembly, such as Orbit Tower. From fresh sources, run `next`, generate the final preview, and create a slicer project without dispatching it. Compare preview and slicer instance counts, orientations, bed indices and coordinates to the manifest; include a non-printable reference and repeated variants in regression fixtures. Save and reopen the slicer project. Then exercise one tagged multi-material object, checking that color groups remain co-located and material assignments survive import. Do not claim the saved-project round trip already works: the [earlier installed journey](RELEASE-JOURNEY.md) proved the STL handoff, not that round trip.

**Policy.** Teach `compact` for new jobs where bed count matters, but keep `shelf` as the compatibility default for existing jobs. Keep `removable` and `elegant` optional until their ergonomics are tested with physical prints. Pin the selected layout in reproducible jobs rather than silently changing old placements.

## 3. Normalize geometry and vocabulary without rewriting old scores

- **One profile evaluator, operation-specific constraints.** [Loft](../src/Coscad/Loft.hs#L28-L67) and [offset/revolve](../src/Coscad/Backend.hs#L250-L283) still traverse the same source shapes independently, with different handling of transforms and paths. Share the evaluation of contours and in-plane transforms first. Keep explicit checks at each consumer: a loft may require one closed contour while extrusion can support holes. Test origin, winding and vertex correspondence as well as bounds, manifoldness and volume; loft correspondence can change even when the bounds do not. Preserve useful native diagnostics for unsupported cases.
- **One recommended authoring style.** Teach word pipelines first and keep glyphs and existing mode pragmas readable. Don't mechanically translate an anchored primitive to a centered one with a different origin. Keep compiler diagnostics authoritative where the editor has a compatible CLI; use shared fixtures to keep the editor's highlighting, hover and fallback parser in sync. See [Words over glyphs](2026-11-08-WORDS-OVER-GLYPHS.md).
- **OpenSCAD as export, not a routine by-product.** The [native STL renderer](../src/Coscad/Backend.hs#L48-L58) still writes a `.scad` sidecar. Audit consumers and provide a compatibility route before making it opt-in. Retain explicit export and the independent oracle tests; neither requires a second production kernel.

## 4. Add local reuse before adding more primitives

Proceed with the existing [shape constructors and local imports proposal](2026-12-02-SHAPE-DEFS-AND-IMPORTS.md), starting with numeric parameters and a shape result. Defining the Tesseract fitting once replaces repeated dimensions and generator plumbing. Keep imports relative and qualified, reject cycles, and put a single expansion budget across nested constructors and repetitions. Track imported sources in editor snapshots and output provenance. Do not add remote packages, shape parameters, or assembly generators to the first increment.

**Acceptance.** Compare the original and shared Tesseract coupons at two engagement depths. Verify mating-frame origin and axes, screw phase, bounds, and symmetric-difference volume within existing tolerances. Check that an unsaved library edit changes dependent diagnostics and a saved edit invalidates warm output. Exercise a second user-defined shape built entirely from ordinary primitives, so the feature is not just a wrapper around the built-in thread constructors.

## Scope and sequence

1. Pilot the named-case tweezers merge. Keep the analysis and print history intact.
2. Prove the manifest-to-slicer handoff on a real multi-part model before adding another packing mode.
3. Consolidate profile evaluation in small steps with geometry-equivalence tests. Pilot local constructors on the fittings before migrating the rest of the corpus.

Keep illustrated build plans as an optional assembly output. Keep stress, hydrostatics and mass as separate tools consuming shared geometry and instance identities. Defer a second geometry kernel and further solver options until a real design demonstrates the need.

**Baseline check:** [CI for the reviewed commit](https://github.com/hyperswine/coscad/actions/runs/47328031690) passed the VS Code job. Both Linux builds stopped before geometry tests on the existing Megaparsec `label` shadowing warning promoted to an error. Re-establish a green implementation baseline before using new test results to judge a migration.
