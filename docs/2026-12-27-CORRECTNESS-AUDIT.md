# CoScad Correctness Audit

**Date:** 2026-12-27
**Scope:** Read-only correctness, soundness, memory-safety, numerical, and geometric audit across `src/` and `cbits/`.
**Source files modified:** None.

## Summary

| # | Severity | Area | Location |
|---|---|---|---|
| 1 | Medium | G-code `G2`/`G3` arc length and sampling break for arcs > 180° | `src/Coscad/PrintCheck/Gcode.hs:76-85` |
| 2 | Low | `showN` calls `round` on `Infinity`/`NaN` before checking `"Infinity"` | `src/Coscad/Stress/Part.hs:211-212,329` |
| 3 | Low | `coscad_solid_new` omits input vertex finiteness check | `cbits/coscad_manifold.cpp:310-322` |
| 4 | Low | `tree_gap` reports surface distance rather than `0` for fully enclosed solids | `cbits/coscad_manifold.cpp:525-593` |

Overall the codebase is remarkably solid—no High or Critical bugs were found. The Hex20/bonded/thermal FEA formulations, linear solvers, Manifold C++ ABI, 3MF writer, constraint solver, and hydrostatics all checked out cleanly.

---

## Verified Findings

### 1. [Medium] G-code `G2`/`G3` arc length and sampling break for arcs > 180°

**Location:** `src/Coscad/PrintCheck/Gcode.hs:76-85`

```haskell
chord = sqrt ((x - stX st) ^ (2 :: Int) + (y - stY st) ^ (2 :: Int))
radius = sqrt (field 'I' 0 ^ (2 :: Int) + field 'J' 0 ^ (2 :: Int))
len
  | g `elem` ("23" :: String) && radius > 1e-9 = if chord < 1e-9 then 2 * pi * radius else radius * 2 * asin (min 1 (chord / (2 * radius)))
  | otherwise = chord
...
along spacing = [ (stX st + s * (x - stX st), stY st + s * (y - stY st))
                | let n = max 1 (ceiling (chord / spacing)) :: Int, i <- [0 .. n], let s = fromIntegral i / fromIntegral n ]
```

**Trigger & impact:** For any `G2`/`G3` arc sweeping more than 180°, `2 * asin (chord / (2 * radius))` returns the minor angle (< π) instead of the major angle, undercounting brim contact area (`len * stW st`). `along` also samples linearly along the chord rather than along the circular arc, misplacing support and first-layer coverage points on large arcs.

**Fix:** Compute the signed sweep angle from the start and end vectors relative to the arc centre `(stX + I, stY + J)` using `atan2` (respecting `G2` CW vs. `G3` CCW), and sample `along` by angle along that arc.

---

### 2. [Low] `showN` calls `round` on `Infinity`/`NaN` before checking `"Infinity"`

**Location:** `src/Coscad/Stress/Part.hs:211-212,329`

```haskell
safetyIn = if peak > 0 then matStrengthMPa material / peak else 1/0
safetyAcross = if across > 0 then matAcrossLayersMPa material / across else 1/0
...
showN x = let s = show (fromIntegral (round (x * 1000) :: Integer) / 1000 :: Double) in if s == "Infinity" then "inf" else s
```

**Trigger & impact:** `srSafetyInPlane` and `srSafetyAcross` explicitly produce `1/0` when peak stress or across-layer tension is zero (common in pure compression). `showN` calls `round (x * 1000) :: Integer` *before* checking `s == "Infinity"`, relying on GHC's `decodeFloat`-to-`Integer`-to-`Double` round-trip rather than guarding non-finite inputs up front.

**Fix:** Guard `isInfinite x` and `isNaN x` before calling `round`.

---

### 3. [Low] `coscad_solid_new` omits input vertex finiteness check

**Location:** `cbits/coscad_manifold.cpp:310-322`

`read_indexed` explicitly rejects non-finite vertices with `if (!std::isfinite(v))`, whereas `coscad_solid_new` copies `v` into `mesh.vertProperties` without checking, relying solely on Manifold's constructor to catch `NonFiniteVertex`.

**Fix:** Add the same `std::isfinite` loop in `coscad_solid_new` for consistency.

---

### 4. [Low] `tree_gap` reports surface distance rather than `0` for fully enclosed solids

**Location:** `cbits/coscad_manifold.cpp:525-593`

`triangle_distance2` only checks triangle-edge crossings (`segment_hits_triangle`). If one closed solid sits entirely inside another with no crossing triangles, `coscad_solid_gap` returns the positive distance between their surfaces rather than `0`. (Harmless for outside-in approach sweeps; relevant only if used for standalone containment checks.)

---

## Checked & Confirmed Clean

- **Manifold FFI (`cbits/coscad_manifold.cpp`, `src/Coscad/Manifold.hs`):** Ownership (`delete[]` / `c_free` / `c_free_indices`), `mask`/`finally` exception safety, `OperationDeadline` thread join, volume-drift rejection on import, and 2D section stack bounds checks.
- **FEA & Linear Solvers (`src/Coscad/Stress/Hex20.hs`, `Bonded.hs`, `Sparse.hs`, `Multigrid.hs`, `Voxel.hs`, `Region.hs`, `src/Coscad/Thermal/Solve.hs`):** Serendipity Hex20 shape gradients, `elementStiffness` ($B^T D B$), `thermalElement` ($B^T D \varepsilon_0$ and constant energy), `recoverWithStrain`, `vonMises`, `condensed` ($T^T K T$), `springMatrix`, `overlaps` floor-division ranges, CSR ascending-column checks, Cholesky/PCG curvature checks, and `Region.selectFaces` single-plane guarantee (so `Water` always shares one normal).
- **Geometry & I/O (`src/Coscad/Linalg.hs`, `Mass.hs`, `Mesh.hs`, `Mesh/Indexed.hs`, `Mesh/Distance.hs`, `Sweep.hs`, `Loft.hs`, `Constraint.hs`, `Mechanism/Closure.hs`, `PrintCheck/Removal.hs`, `Gear.hs`, `Hydro.hs`, `ThreeMF.hs`, `Json.hs`):** Rodrigues/mirror matrices, signed tetrahedral volume/centroid shifting, segment-segment and point-triangle distance math, `clockwise`/ear-clipping, loop closure BFS and Gaussian elimination with partial pivoting, IEEE CRC-32 / PKZIP 2.0 writer/reader, 3MF row-vector transform transpose, and `Json.hs` handling of non-finite numbers (`null`).

## Review comments, 29 December 2026

1. The full-circle case is worse than the length formula alone suggests. The zero-chord guard discards the entire extrusion. Check length, brim location, model coverage and support coverage for both sweep directions.
2. Zero stress intentionally yields an infinite safety factor. Format that value before decimal rounding and cover the human-readable report.
3. Verify the public constructor's rejection of a non-finite vertex. The existing Manifold status check matters when assessing whether malformed geometry can escape.
4. Establish the contract at the caller. A surface-distance query can legitimately return a positive gap for nested shells. A planner that promises to detect overlap needs a separate volume test for complete containment.

The fixes trace I/J arcs in their commanded direction and distribute the brim area along the arc. The stress summary formats non-finite factors before rounding. The Haskell indexed mesh API already checks vertex finiteness. A direct C ABI probe on the mini confirmed that the new entry check rejects both NaN and infinity with a null output handle.

The planner uses the solid gap for contact as well as for clearance. The gap query now checks a point from every connected shell in both directions. Tests cover an enclosed mover, an enclosed obstacle, an enclosed component of a disconnected part, an inset mover and a part with positive clearance inside a hollow shell.

## Mechanical study review at `13439ff`

The following cases are covered by the motion tier in `test/Tier/Motion.hs`.

1. **Pascal press travel (P1).** The redesigned ledge moved from 9 to 11 mm. The study left both crowns 2 mm inside the body, producing 635.88 and 238.59 mm³ of overlap. Start both at 11 mm and check both fits over the real 11-pose sweep.
2. **Available effort (P1).** A drive supplying 3.1 N passed with 2–3 N breakaway and 1.5–4.5 N sliding demand. The drive must satisfy both. Taking the larger demand at each endpoint gives 2–4.5 N and an indeterminate verdict. Check insufficient, uncertain and sufficient supplies.
3. **Play (P2).** Swapping 9 and 12 mm declarations for the same pair changed a 10 mm limit from pass to fail. Reject an ambiguous link in either order, including reversed part names. Separate fit checks can still refer to the same pair.
4. **Calibration (P2).** For a 10 mm guide with both directions measured at 0.10, the built-in estimates widened the binding threshold from 50 mm to 7.69–50 mm. Resolve each direction before combining them for `any`. Keep the estimate for a direction that has no measurement.
