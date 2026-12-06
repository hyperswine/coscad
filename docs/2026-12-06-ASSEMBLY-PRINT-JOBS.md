# Assembly print jobs: slicing `coscad next`'s bed

**Status:** Record, 2026-12-06. This is step 2 of the [accretion review](2026-12-04-FEATURE-ACCRETION-REVIEW.md#2-use-one-authoritative-manufacturing-plan)
("one authoritative manufacturing plan"), piloted on Orbit Tower. Nothing was sent to a printer.
The one-material part of the acceptance is done. The multi-material part is not: see "Not done".

## What changed

- `models/print.sol` takes a `print.json` with `"assembly": "X.assemble"` in place of `"model"`.
  `slice` runs `coscad next -o <job>/next/<name>` and slices the manifest's bed as it stands.
  Each placement becomes its own slicer object, made from its variant's STL. The STL is turned if
  the placement says `rot_z` 90 (`x, y -> -y, x`, the turn `next` makes, done by flipping sign
  tokens so no digit changes). It is then moved so that its measured box is the placement's
  rectangle. `"layout"` pins the bed layout (the review's policy for reproducible jobs). `--bed N`
  chooses among several beds.
- The driver refuses:
  - an object whose turned STL does not measure the placement's w x d x h;
  - placements past the printer's bed;
  - a placement that reserves a brim, because per-object brims are not passed to the slicer yet;
  - `"position"` together with `"assembly"`;
  - a `print.json` with both `"model"` and `"assembly"`, or neither.
- After slicing, the driver reads the package's own account of the plate.
  `Metadata/plate_1.json` `bbox_objects` must hold one object per placement, each within 0.01 mm
  of its rectangle. In `model_settings.config`, each `assemble_<index>` must have been made from
  its placement's `<instance>.stl`. The slicer's picture of the plate,
  `Metadata/plate_1.png`, becomes `<job>/bed.png`, the final bed preview: it is drawn from the
  same objects that were sliced.
- `job.json` records the assembly, the layout used and whether it was pinned, the bed, every object
  (instance, variant, filament, x, y, turn) and the check. Its `sources` hold `print.json`, the
  assembly and every part source, so `send` refuses when any of them has changed.
- `models/lib/bambu.sol`: `slice` is now `assembleListOf` (any list of objects, each with its own
  `assemble_index`) plus `sliceList`. `slice job` itself is unchanged for its two callers.
- `coscad next -o BASE` writes `BASE_manifest.json`, `BASE_bed<N>.stl` and `BASE_next_*` instead of
  writing beside the assembly, and creates BASE's folder.
- The design stage's `<name>_plate.png` is labelled provisional, in its output line, the man page
  and SKILL.md. It is packed from bounding boxes; the bed that is printed is `next`'s.
- New regression test: a `×2` part is two placements of one variant, and a `×0` reference is listed
  as assembly-only, with no variant and no placement. Another test covers `-o` into a folder that
  does not exist yet.

## Orbit Tower pilot

`models/orbit-tower/print.json` (A1, PLA, layout pinned to `shelf`). It was sliced from a scratch
copy of the model folder with
`sol models/print.sol slice <copy> --printer a1 --job pilot`.

| Check | Result |
|---|---|
| `next` | 1 bed, 20 placements of 5 variants (rotor x6, axle x6, satellite x6 share variants); `rot_z` 0 and 90 both present |
| slicer objects | 20, `assemble_1..20`, each from its `<instance>.stl` |
| placement | every slicer box within 0.0011 mm of its manifest rectangle (largest: the turned `rotor3_1`) |
| orientation | every one of the 42,108 placed vertices within 0.00044 mm of a vertex of `next`'s own `orbit-tower_bed1.stl` (the manifest's 3-decimal rounding). A one-off check for the pilot: a box check alone cannot tell +90 from -90 when the centres agree |
| estimate | 1.3 h, 27.7 g, no slicer warning |
| pinned vs unpinned layout | identical objects |
| refusals | `--bed 2`, `"position"`, `"model"` with `"assembly"`, `brim=5` on one instance: each refused with its message |

The first attempt assumed that `next` writes variant meshes starting at 0, 0, 0. It does not. The
STL keeps the part's own origin (Orbit Tower's base is centred on 0, 0), while `next` packs from an
in-memory copy moved to the origin. Bambu Studio refused the plate ("objects ... over the boundary
of the heated bed"). Placing each object by its measured box fixed it, and the measurement also
checks the turn.

### Direct path unchanged

Resliced from a scratch copy, `bin-grabber` on the X1C gives an `assemble-list.json` byte-identical
to the committed one, once the job folder path and the plate name are normalised. `job.json` has the
same keys in the same order. The only other differences come from the inputs: the committed job was
sliced with `--cooldown` and `--colour`.

### Saved-project round trip

The saved package was reopened in Bambu Studio's command line as a project and sliced again, with
no settings given:
`BambuStudio --slice 1 --export-3mf reopened.gcode.3mf <package>`.

- Kept: 20 objects, the same `assemble_N` to STL and extruder mapping, identical part matrices,
  slicer boxes within 0.00001 mm, the bed type, and every project setting but one.
- Changed: `filament_prime_volume`, 30 -> 45. The installed profile chain says 30 ("Bambu PLA Basic
  @base"), and our preset copy agrees. On reopening a project, the CLI took `fdm_filament_common`'s
  45 instead. The project marks no setting as different from the system preset, so this override is
  not protected. The estimate moved by 3 s and the filament by 0.4 mm of 9.1 m.
- Changed: the order of objects in the saved project. Identity is kept, but the G-code visits the
  objects in a different order, so it is not byte-identical.

So the round trip holds for geometry, placement, identity and material assignment. It does not hold
exactly for settings, through the CLI at least; the GUI was not tried. The review said not to claim
the round trip works, and this page does not claim it either.

## Not done

- **A tagged multi-material object through the manifest.** The review says to add named material
  groups to the manifest only when converting a real multi-material model. `next` has none, so
  multi-material jobs keep using `"model"` (the direct path, whose parts share one
  `assemble_index` and stay registered). The driver says so in its header.
- **Per-object brims.** The manifest carries `brim_mm` per placement. The assemble list has a
  per-object `print_params` that may carry it, but this is untested; until it is tested, the driver
  refuses.
- **The `filament_prime_volume` round-trip loss.** One way to protect it would be to mark changed
  settings in `different_settings_to_system`. That is untested.
- **A printed assembly job.** Dispatch is unchanged and was not exercised. A first real print needs
  the owner's bed-clear confirmation as always.
