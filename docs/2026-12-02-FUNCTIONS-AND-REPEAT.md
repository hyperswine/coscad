# Numeric functions, `repeat`, `each` and `let` (2026-12-02)

## Why

A survey of the models found three things the language could not say, each
worked around outside it:

- no square root or trigonometry, so files carried typed constants
  (`r2 = 1.41421356` in the bin grabber, 13 such in the tesseract files);
- no repetition, so rings, grids and rows were expanded by hand or by a Sol
  script (756 unions in the water tank cutaway);
- no curve from a formula, so gear teeth, the spiral spring, wing sections and
  screw profiles were written point by point by Sol scripts, giving `.coscad`
  lines of 40,000 to 220,000 characters that are output, not source.

## What was added

**Functions** in arithmetic: `sqrt abs floor ceil round`, `sin cos tan` and
`asin acos atan` in degrees (rotations are in degrees too), `atan2 y x`,
`hypot a b`, `min a b`, `max a b`, `pow a b`, `mod a b`, and the constant `pi`.
A function is applied by juxtaposition to one atom per argument and binds
tighter than `* /`:

```coscad
r2 = sqrt 2
hx = hy + hr * sqrt 2
tip = r * cos (i * 30)
```

In an argument position arithmetic already needs parentheses, and so does a
call: `x (r * cos a)`. `round` rounds halves up. `mod` takes the sign of its
second argument.

**`repeat i n SHAPE`**: the union of SHAPE for `i` = 0, 1, .. n-1.

```coscad
ring = repeat i 12 (tooth |> rotz (i * 30))
grid = repeat a 3 (repeat b 2 (peg |> move (a * 5) (b * 5) 0))
row  = repeat i 4 $ peg |> x (i * 10)
```

**`each i n { x y ... }`** inside `poly`: the braced numbers once per index.
Groups mix with plain numbers and nest; a line that starts with `each`
continues the polygon above it, and so does every line while a `{` is open.

```coscad
disc  = poly each k 360 { (r * cos k) (r * sin k) } |> extrude 5

// a spiral strip: the outer edge out, then the inner edge back
strip = poly each k n { ((a + b * k) * cos (k * 6)) ((a + b * k) * sin (k * 6)) }
             each k n { ((a - w + b * (n - 1 - k)) * cos ((n - 1 - k) * 6)) ((a - w + b * (n - 1 - k)) * sin ((n - 1 - k) * 6)) }
  |> extrude 4
```

**`let NAME VALUE`**: a local name for a number (before a shape, a shape too: see
[shape definitions](2026-12-10-SHAPE-DEFS-AND-SWEEP.md)). Before a shape it holds
inside that shape; among polygon points it holds for the items after it, to
the end of that group. The value is one atom and may use indices and earlier
locals.

```coscad
ring = repeat i 12 (let a (i * 30) (tooth |> rotz a))
disc = poly each k 360 { let a k (r * cos a) (r * sin a) } |> extrude 5
tooth_flank = poly ... each j 7 {
    let r (base_r + span * j)
    let a (acos (min 1 (base_r / r)))
    let inv (tan a * todeg - a)
    (r * cos (mid - half + inv)) (r * sin (mid - half + inv))
  }
```

## Rules

- The count is a whole number, 1 or more; anything else is an error at the
  count. There is no upper limit.
- An index or a `let` name is a number inside its body or group only. It must
  not be a name the file defines, nor one already in scope from an enclosing
  `repeat`, `each` or `let`. Two sibling groups may use the same local name.
- A file's own definition named like a function (`floor = 3`, which two
  existing models have) is that definition everywhere in the file, whatever
  the order of definitions. `pi`, `repeat` and `let` are reserved names.
- A call with a result that is not finite (`sqrt -4`, `acos 2`), or with a
  missing argument, is an error naming the function.

## How it works

Numbers are evaluated as they are parsed, so a shape tree never holds a
variable. Repetition is therefore the same source text parsed again with the
index bound to the next value (`indexed` in `Coscad.Parser.Core`): no new
node in `Shape`, nothing for the kernel, the planner or the analyses to
learn. `repeat` yields one flat `Union`. The parser context gained `cOwn`,
the set of names the file defines, so that whether `floor` is the file's
binding or the function does not depend on resolution order.

## Editor

The VS Code extension's own parser (`vscode/coscad-parser.js`) reads the
functions, `repeat` and `each`, evaluates the functions for hover values and
highlights the words; 22 new checks in `vscode/test-parser.js`.

## Checked

- 39 new cases in the diagnostics tier (`test/Tier/Diagnostics.hs`); the
  suite is otherwise unchanged (`glider-mk3-light` had no geometry baseline
  before this change and still has none).
- A 360-point `each` disc of radius 20, height 5: 6282.87 mm^3 against
  6283.19 for the true cylinder.
- An Archimedean spiral strip written with two `each` groups: 2356 mm^3
  against about 2380 by hand.

## The same models, written in the language

Each sits in an `in-language/` folder beside the original, which is untouched
(printed parts and their stress reports stay with the original source).

| model | feature | original | in the language | mesh |
|---|---|---|---|---|
| `models/egg-box` | `repeat` for the cell grid and the corner posts | 1,473 bytes for 2 x 2, from `generate.sol` | 1,136 bytes for any size | identical: 190,500.152 mm^3, 1,036 triangles |
| `models/spiral-launcher` spring | `each`, `let`, `cos`, `sin`, `hypot`, `pi` for the spiral strip | one 45,537-character line from `build.sol` | 2,252 bytes, longest line 95 | 58,204.605 against 58,204.582 mm^3, same 11,398 triangles |
| `models/spiral-launcher` pinion | nested `each` and `let` with `acos`, `tan`, `min` for 44 involute teeth; `repeat` for the spokes | one 12,002-character line | 2,316 bytes, longest line 107 | 3,734.898 against 3,734.976 mm^3 |
| `models/bin-grabber` | `sqrt 2`, `cos 45`, `-name` | typed `1.41421356` | no typed constant | same volume, 127,784.575 mm^3 (after the kernel fix below) |

The originals round their points to four decimals, which is the whole of the
spring and pinion differences.

What the rewrites showed:

- **An exact tangency the kernel refused.** With the true `cos 45` the bin
  grabber's back circle touches both bed edges exactly and the part was
  refused ("near-coincident operand is unresolved"). Found and fixed; see
  the next section.
- **Local names were needed.** Without them a point that uses its radius
  four times repeated the expression four times, and the spring and pinion
  had lines of 300 to 400 characters. `let` was added for that; the longest
  line in either file is now 107 characters.
- **Long groups need lines.** While a `{` is open, following lines belong to
  the polygon, so a tooth can be laid out one point or flank per line. This
  was added while writing the pinion.

## The kernel fault at an exact tangency

**What happened.** Every Boolean result crosses the bridge as an indexed
mesh and is imported again for the next operation. In the grabber's claw the
slot cut and the trim cut meet exactly on one plane (local x = `wall`). With
the exact `cos 45` the result of the second cut keeps a zero-thickness sheet
there: 9 triangles facing one way and 5 the other, about 147 mm^2 a side.
On import, Manifold 3.5.2's `SetNormalsAndCoplanar` joins triangles to a
face by distance from its plane alone, so the folded-back triangles took
the face's normal; `RecursiveEdgeSwap` then read them as clockwise and
swapped an edge with a neighbour off the plane. Same vertices, same 386
triangles, 136.747 mm^3 more volume (the tetrahedron the swap added). The
bridge's volume check caught it and refused the operand. The original file
passed only because its typed constant, 2.4e-9 short of the square root of
two, kept that sheet from forming.

**What did not work.** Keeping folded-back triangles out of the face
unconditionally fixed the grabber but broke four thread tests
(`globe_stud`, `globe_socket`): that same path is how thin folded slivers
are removed, and without it they reach the degenerate-triangle check.

**The fix.** The import is unchanged. Only when it changes the volume does
the bridge import the operand a second time with folded-back triangles left
alone (a flag in the vendored `src/impl.cpp`, off by default), and it takes
that result only if it is valid and keeps the volume; otherwise the refusal
stands, now with the size of the change in the message. Recorded in
`third-party/manifold/README.md` and `native-kernel.lock.json`. Upstream's
current source no longer reassigns normals this way, so moving the pin may
retire the patch. Regression test: `foldedSheet` in
`test/Tier/Geometry.hs`.

**What remains.** The grabber now builds with the original's volume, but
its mesh still carries that zero-thickness sheet (zero volume). It is now
reported; see the next section. Whether slicers mind was not tested.

## Doubled surface is reported

`coscad stl` and the design stage (`coscad file.assemble`, `coscad next`)
warn when part of a finished mesh lies exactly on a face pointing the other
way: a zero-thickness sheet, or two bodies with no gap. A closed mesh can
carry either with the right volume, so nothing else notices.

```
Warning: 149.0 mm^2 of the surface lies exactly on a face pointing the other
way, near [295.20 -35.73 17.64]: a zero-thickness sheet (two cuts meeting on
one plane) or two bodies with no gap; move one face a little or join the cuts
```

`doubledSheets` in `Coscad.Mesh` buckets triangles by plane and intersects
every pair facing opposite ways exactly (convex clipping in the plane), so
the area is the true overlap, counted on one side; planes with under
0.01 mm^2 are not reported. It is a warning: the exit status is unchanged.

Across the 331 tracked models under `models/` (137 s for all of them,
rendering included): four carry doubled surface. Three are the bin
grabber's plate as sliced for the X2D, X1C and P1S (15.4 mm^2, in the claw;
the P1S one is the part that was printed), and one is
`twin-boat-trials/agvn/sail/boat.coscad` (several patches under 5 mm^2).
`water-tank-2020/tank-cutaway.coscad` did not build ("indexed output
exceeds mesh limits"); that limit is not touched by this work, but whether
it built before was not checked.

## Not done

- The originals were not replaced: changing a printed model's source changes
  its hash and its stress report no longer matches. `build.sol` and
  `generate.sol` still write the files the launcher and egg box are built
  from; the wings and SG90 screws have no in-language version.
- `coscad words` writes `repeat` and `each` out expanded; there is no
  round trip.
- A `let` value in a polygon or path group is a number only. Before a shape it may also be a
  shape (see [shape definitions](2026-12-10-SHAPE-DEFS-AND-SWEEP.md)); there is no user-defined
  function beyond shape definitions.
- No hull-chain (`sweep`-like) form for 3D curves, no per-edge chamfer, no
  local frames, no `include`: the other gaps from the survey.
