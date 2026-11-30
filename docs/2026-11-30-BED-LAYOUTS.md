# Bed layout presets

2026-11-30. Follows the packing section of [2026-07-24-MANUFACTURING](2026-07-24-MANUFACTURING.md).

## Before

One packer placed parts on plates for both stages (`coscad spec.assemble` and `coscad next`):
`packBedsBrim` in [src/Coscad/Variants.hs](../src/Coscad/Variants.hs). It takes parts largest
area first and fills shelves, turning a part 90° or opening another plate when it must. There was
no way to ask for anything else, and it leaves room unused: the tesseract example's 38 parts took
two 256 mm plates.

`models/print.sol` and `models/lib/bambu.sol` do not arrange parts. Every part of a `print.json`
goes to one plate position (a multi-colour object), and they do not read `coscad next` beds. They
are unchanged.

## Now

A layout is chosen per assembly or per run:

```
plate 256 256 6 layout=elegant          # in the .assemble file, after brim= when both are given
coscad --layout=compact spec.assemble   # design stage: plate images and spec_design.json
coscad next --layout=removable spec.assemble
```

`--layout=` overrides the file. With neither, the layout is `shelf`: the packer as it was, with
the same placements and the same manifests. The manifests name the layout (`plate.layout` in
`_design.json`, `bed.layout` in `_manifest.json`) only when it is not `shelf`.

Every layout takes the same parts, keeps the plate margin around the plate and between parts
(outside any reserved brim), turns parts only by 90°, is deterministic, and refuses the same
inputs with the same messages.

| layout | what it does |
|---|---|
| `shelf` | The default. Largest area first onto shelves; later parts fill gaps at the end of earlier shelves. |
| `compact` | Fewest plates, then least plate used. |
| `removable` | Room to take parts off: a clearance per part from its bed contact and shape. |
| `elegant` | Orderly rows: copies of a part side by side, rows centred on the plate. |

### compact

Five packers lay the parts out and the best layout is kept: the shelf packer taking parts largest
area first (the default) and deepest first, and a skyline packer (each part goes where its top
edge ends lowest, then furthest left, as declared or turned) taking them largest area first,
longest side first and deepest first. Best means fewest plates; among those, the smallest boxes
around each plate's parts, summed. On a tie the earlier packer wins, so the shelf layout stands
unless another is strictly better. `compact` never uses more plates than `shelf`.

### removable

Each part gets a clearance, and two neighbours stand apart by the larger of theirs (never less
than the plate margin):

| kind | when | clearance | why |
|---|---|---|---|
| `fragile` | small first layer, or tall and narrow | 12 mm | room for fingers, so it is lifted and not knocked over |
| `large_contact` | 2500 mm² or more on the bed | 15 mm | room for a scraper under an edge |
| `ordinary` | everything else | 8 mm | |

Parts lie with their long side across the plate, in rows of one kind. Large-contact rows are
first, at the front edge (y = 0), where a scraper reaches them from outside the plate. Ordinary
rows follow. Fragile rows are last, at the back, together and never between taller parts.

`coscad next` uses what it measures on the mesh: the bed contact area, and fragile when the
printability check gives `small_contact` or `tall_narrow`. The design stage has no mesh, so it
takes the whole footprint as contact and calls a part fragile past the same height-to-width limit;
its plates can differ from the ones `next` writes. Each placement in the manifest carries
`clearance_mm` and `removal` (the kind).

The three widths and the 2500 mm² threshold are defaults I chose, not measurements. They are in
`removalClearance`.

### elegant

- Instances of one variant (same source, orientation, footprint and brim) form a group and stay
  side by side, all turned the same way. A group of two or more is turned when that takes fewer
  rows; a single part only when it does not fit as declared.
- Groups go deepest first into rows, like words on a line. A group too long for a row starts its
  own rows as a grid with aligned columns.
- A group is not split over two plates unless it is larger than one.
- Each row is centred across the plate, each part in the depth of its row, and the rows together
  on the plate.

## Compared

256 × 256 mm plate, 6 mm margin, design stage. Parts per plate:

| model | parts | `shelf` | `compact` | `removable` | `elegant` |
|---|---|---|---|---|---|
| [tesseract example](../examples/assemble/tesseract/tesseract.assemble) | 38 | 31 + 7 | 38 | 38 | 38 |
| [belt drive, crank](../models/belt-prop-drive/belt-drive-crank.assemble) | 36 | 7 + 29 | 12 + 24 | 11 + 25 | 1 + 35 |

The belt drive's base takes most of a plate by itself, so no layout gets under two plates; its
36 parts are all different, so `elegant` gives it rows without groups.

Tesseract:

| `shelf` (plate 1 of 2) | `compact` |
|---|---|
| ![shelf](evidence/2026-11-30-bed-layouts/tesseract-shelf-plate1.png) | ![compact](evidence/2026-11-30-bed-layouts/tesseract-compact.png) |

| `removable` | `elegant` |
|---|---|
| ![removable](evidence/2026-11-30-bed-layouts/tesseract-removable.png) | ![elegant](evidence/2026-11-30-bed-layouts/tesseract-elegant.png) |

Belt drive, second plate:

| `shelf` | `compact` |
|---|---|
| ![shelf](evidence/2026-11-30-bed-layouts/belt-shelf-plate2.png) | ![compact](evidence/2026-11-30-bed-layouts/belt-compact-plate2.png) |

| `removable` | `elegant` |
|---|---|
| ![removable](evidence/2026-11-30-bed-layouts/belt-removable-plate2.png) | ![elegant](evidence/2026-11-30-bed-layouts/belt-elegant-plate2.png) |

The images look at the plate from the front left; the front edge (y = 0) is at the bottom.

## Checked

Tests are in the bed height and packing section of
[test/Tier/Manufacturing.hs](../test/Tier/Manufacturing.hs): each layout's placements on small
plates, margins and brims over a sweep of generated parts, `compact` against `shelf` plate counts,
the clearance table, and `plate … layout=` parsing. The suite passes with `COSCAD_RENDER=0`
(geometry tier skipped).

No print was sliced or sent with these layouts.

## Not done

- **Grouping other than by identical part.** A `group=NAME` hint on a part, or the subassembly a
  part belongs to, would let `elegant` set an assembly's parts together.
- **A plate image from `coscad next`.** Only the design stage writes `_plate.png`.
- **`print.json`.** `print.sol` has no mode that prints `coscad next` beds; when it does, a
  `"layout"` field there should pass through as `--layout`.
- **The clearances are not calibrated** against parts taken off a plate.
- **Small parts are not gathered** in `removable`, and it does not look at what stands behind a
  part from the printer door.
