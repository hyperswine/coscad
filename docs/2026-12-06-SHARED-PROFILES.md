# One profile evaluator for lofts, offsets and revolves

**Status:** Record, 2026-12-06. This is the first part of step 3 of the
[accretion review](2026-12-04-FEATURE-ACCRETION-REVIEW.md#3-normalize-geometry-and-vocabulary-without-rewriting-old-scores)
("one profile evaluator, operation-specific constraints"). The other two parts of step 3, one
authoring style and OpenSCAD as export only, are not started.

## What changed

- New module `src/Coscad/Profile.hs`. `contour` walks a 2D shape once: a primitive outline
  (a regular n-gon or a polygon) under in-plane transforms. Every consumer gets the same
  transforms:
  - degree trigonometry with exact quarter turns (`cosD`, `sinD`, moved from `Loft`);
  - a mirror through a line by the origin;
  - a mirror along Z as the identity, since the outline lies in the XY plane;
  - `Rz`, and `RotAxis` about ±Z, as turns;
  - `Tx`, `Ty`, `Translate` with z = 0, `Scale`;
  - metadata wrappers (`Tag`, `Datum`, `Frame`) as transparent, and anchoring forms resolved.
- Each consumer still owns what is really its own: turning a primitive into points (vertex
  order and starting point, the side limit, whether holes are allowed), and wording each
  refusal. `contour` says why a shape is not a single outline (`Refusal`: moved in Z, leaves
  the plane, zero mirror normal, nested offset, a boolean, empty, or not a contour at all).
  - `Loft.profilePath`: BOSL2's clockwise circle and `ccw_polygon`, as before. Every old
    diagnostic is reproduced word for word.
  - `Backend.outlineFor` (offset and revolve): the counter-clockwise circle (at most 4096
    sides) and an unclosed polygon, as before. Diagnostics name the constructor as before.
- Before this change, the two walks used different arithmetic. The loft used degree
  trigonometry and a vector mirror. Offset and revolve used radian rotation matrices
  (`rodMat`, `mirrorMat`), so a quarter turn left values like 6e-17 where 0 belongs.
- Three regression tests in `test/Tier/Experiments.hs`:
  - a turned loft profile's exact points;
  - an offset of a turned square, which matches the same square given already turned;
  - a revolve of a Z-mirrored profile, which matches the unmirrored one.

## Behaviour changes

| Case | Before | After |
|---|---|---|
| Offset or revolve of a profile mirrored along Z (`mirror 0 0 1`) | refused ("composite or non-2D shape (Mirror)") | accepted as the identity, the way lofts already did; output byte-identical to the unmirrored profile |
| Offset or revolve of a profile turned with `RotAxis` about Z (library shapes only; the language has no spelling for it) | refused | accepted, the way lofts already did |
| Revolve of a profile turned by a multiple of 90 degrees, or mirrored through a diagonal | radian matrices: rounding dust | exact quarter turns; coordinates move by at most 3.6e-15 mm (same triangles) |

No other output changed.

## Equivalence corpus

The corpus covers three consumers: loft (against a fixed circle), offset then extrude, and a
revolve after a move. Each was rendered once with a frozen copy of the old binary and once with
the new one.

- **Renders, 216 cases:** 6 profiles (circle, hexagon, pentagon, square, triangle, an irregular
  polygon) x 12 transforms (identity, turns of 30, 90, 180, 270, 450 and -90 degrees, an X
  mirror, a diagonal mirror, a move, a scale, and a combination) x the three consumers.
  - All 72 lofts are byte-identical STLs. Loft vertex correspondence (reindexing) depends on
    the exact points, so the loft numerics were kept bit for bit.
  - All 72 offsets are byte-identical.
  - 32 of the 72 revolves are byte-identical. The other 40 are the 90-degree-multiple turns,
    the diagonal mirrors and the combinations. They have the same triangles in the same order,
    and coordinates move by at most 3.55e-15 mm.
- **Refusals, 65 cases:** 13 awkward profiles x 5 consumers (loft, offset, revolve, revolve
  after a turn, revolve of an offset). The profiles include: moved in Z by 0 and by 1, turned
  about X or Y, a tilted mirror, a zero mirror normal, a Z mirror, a nested offset, a union,
  and an anchor.
  - 62 messages and exit codes are unchanged.
  - 3 cases change from refused to accepted: offset, revolve, and turned revolve of a
    Z-mirrored circle. Each output is byte-identical to the same case without the mirror.
  - The revolve of a Z-mirrored offset is still refused, for its own unrelated reason: an
    offset under a move cannot be revolved.

## Not done

- **Holes.** The evaluator passes polygon paths to the consumer. Lofts and offsets refuse them,
  and extrusion takes holes by another route. Sharing the extrusion route is a separate change.
- **2D booleans** under an offset or a loft are still refused, by name.
- **The rest of step 3:** words-first teaching, and making the `.scad` sidecar opt-in.
