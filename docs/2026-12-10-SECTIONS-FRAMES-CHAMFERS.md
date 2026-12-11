# 2D sections, stages in a frame, edge chamfers (2026-12-10)

Four gaps from the list in [FUNCTIONS-AND-REPEAT](2026-12-02-FUNCTIONS-AND-REPEAT.md) and the
refusals around 2D profiles, built in the order the owner asked for:

1. booleans, holes and offsets inside a profile that is offset, extruded, revolved or lofted;
2. stages run in a named frame's own coordinates;
3. a chamfer or fillet on one named edge, and a chamfer on the rims of an extrusion.

## 1. 2D sections

Before, anything under an offset, and every loft profile, had to be one outline. A boolean
between outlines, a polygon with a hole, or an offset of an offset was refused. Now the whole 2D
expression is handed to the kernel, which evaluates it in 2D (Manifold's CrossSection, which is
Clipper2) and extrudes or revolves the result.

```coscad
plate = poly -10 -10 10 -10 10 10 -10 10
main = (plate ⊖ ⭘ 4) ↯ ● 1 |> extrude 2     // outside grows round by 1, the hole shrinks by 1
```

- Under an offset: union, difference, intersection, hull, another offset, and moves, turns,
  scales and mirrors in the plane, in any nesting.
- An offset grows what is solid. Outside corners are rounded; a hole gets smaller and keeps its
  corners. A negative offset is the reverse. Outlines that an offset makes touch are joined.
- A revolve takes the same, including a 2D hull and an offset under a transform, both refused
  before.
- One outline still goes the way it always did, so existing parts come out as they did.
- A 2D minkowski sum is still refused. Use an offset for the round one.
- A result with nothing left (a difference, intersection or negative offset that removes all of
  it) is an error, not an empty solid.

### Lofts

A loft profile may now be a section too. Each profile is evaluated on its own, and then:

- it must be **one piece**: a union of two outlines that overlap is fine, two separate ones are
  refused with the height named;
- every profile must have the **same number of holes**.

The solid is the loft of the outer outlines, less the loft of each hole from the bottom profile
to the top. Holes are followed from one height to the next by nearest centre: the closest pair
is matched first, then the closest of what is left.

```coscad
sq = poly -10 -10 10 -10 10 10 -10 10
main = loft 0 (sq ⊖ ⭘ 4) 10 ((sq |> scale 0.5 0.5 1) ⊖ ⭘ 2)   // a tapered block with a tapered bore
```

Whether a profile is a 2D section at all is checked when the file is read, and reported at the
definition. How many pieces and holes it has is known only when the kernel has run, so those two
refusals come at render (`coscad stl`, `check`, `next`), not from `coscad validate`.

The `.scad` export of such a loft is an `assert(false, ...)` line that says it has no OpenSCAD
form: BOSL2's `skin()` takes single outlines.

A sweep profile is still one outline.

## 2. Stages in a frame

```coscad
p = box 20 10 6 |> frame f top top bak
main = p |> rotz 30 |> x 7 |> in @f (chamfer top+rt 2 |> cutat top+lft 3 -2 0 (zcyl 1 20))
```

`|> in @NAME (STAGES)` runs the stages with the part moved so that the frame sits at the origin:
the frame's up direction along Y and its normal along Z, so its face is the top. Then the part
is put back where it was.

- A turn is about the frame, not the world origin. A move is along the frame's axes.
- **Anchors are on the part's own box.** Outside, a part turned by 30 degrees has a bounding box
  larger than itself, and `top+rt` is a point in the air. Inside `in`, the moves and turns
  already on top of the part are merged with the move into the frame, so the box is the one the
  part had before it was turned.
- That holds for moves and turns applied to the whole part after the frame was named. A part
  that is a union of pieces turned separately has the loose box it always had.
- A frame on a side face makes that face the top: `frame f rt rt top`, then
  `in @f (at top (zcyl 2 5))` stands a cylinder on the right face.
- Any stage works inside, with `|>` between them. The parentheses are required.

## 3. Chamfers

### One edge

```coscad
main = box 20 10 6 |> chamfer top+rt 2 |> fillet bot+fwd 3
```

`|> chamfer EDGE size` and `|> fillet EDGE radius`. The edge is named by the two faces that meet
at it, as an anchor with two parts. It is cut along its whole length: a triangle for a chamfer, a
square corner less a quarter disc (13 flats) for a fillet.

- The edge is an edge of the **bounding box** of the part built so far, as an anchor is a point
  on it. The cut is exact where the part's own edge lies on its box: any box, a plate with holes
  in it, an L whose outer edge is asked for. On a cylinder or a part whose edge is inside its
  box it cuts along the box edge and may take nothing.
- For an edge of a turned part, use it inside `in @frame (...)`.
- The size may not exceed the part's extent across the edge. A face or a corner is refused.
- The kernel holds triangles, not faces and edges, so there is no "this edge of the solid" to
  select. That is why this is the box's edge, and why there is no chamfer of an arbitrary edge.
  `▣` and `◙` still chamfer or round every edge of a box.

### The rims of an extrusion

```coscad
main = ((poly -10 -10 10 -10 10 10 -10 10) ⊖ ⭘ 4) |> extrude 10 1
```

`|> extrude h c` chamfers the bottom and top rims by `c`: outside edges are cut back, holes are
countersunk. It is a loft from the profile shrunk by `c`, to the profile at `c`, to the profile
at `h - c`, to the shrunk profile at `h`, so the rules of a loft apply (one piece, the same holes
after shrinking). `h` must be more than `2c`. With one number `extrude` is what it was.

## Code

- `cbits/coscad_manifold.cpp`: `run_section` (a postfix program of doubles: push outline, union,
  difference, intersection, hull, offset, transform), `coscad_section_polygons`,
  `coscad_section_solid`.
- `src/Coscad/Manifold.hs`: `SectionOp`, `sectionPolygons`, `sectionExtrude`, `sectionRevolve`.
- `src/Coscad/Section.hs` (new): `sectionProgram`, a 2D shape as that program. Pure.
- `src/Coscad/Backend.hs`: the extrude and revolve cases fall to a section when the profile is
  not one outline; `sectionLoft`.
- `src/Coscad/Loft.hs`: `loftErrors` accepts a profile that is one outline or a section.
- `src/Coscad/Parser/Grammar.hs`: `inStage`, `edgeStage`, `extrudeStage`. These build existing
  nodes (`Transform3`, `Diff`, `Extrude`, `Loft`, `Offset`); the shape tree has no new node.

## Checked

- `test/Tier/Language.hs`: 18 checks of sections and 19 of chamfers and frames; three older
  tests that pinned the refusals now pin the acceptance. The suite is 2041 passing.
- Offsets against closed forms: a frame grown by 1 (round outside, square hole), a frame shrunk
  by 1.5, an offset of an offset, two squares joined by an offset, a section under a turn and a
  move, a polygon given with a hole path.
- Revolves: an offset frame, a 2D hull (bounds).
- Lofts: a straight hole (exact), a tapered block with a tapered bore against the frustum
  formulas, two holes that move apart (pairing), a union that leaves one outline, an offset
  profile; refusals for a hole missing at one height and a profile in two pieces.
- Chamfer and fillet: volumes for three edges; the removed corner is empty where asked; an edge
  of a part built with `at`; refusals for a face, a corner, a size too large, a 2D shape.
- Rim chamfer: a square against two frustums and a prism; a holed plate against the same with
  cones; too little height refused; one number unchanged.
- `in`: a turn undone about the frame gives the original box; a chamfer and a hole placed by
  anchors on a part turned 30 degrees and moved (volume); a side-face frame; a move along the
  frame's axis; an unknown frame; missing parentheses.
- A lofted part with two holes read by `coscad check` as one body.

## Not known / not done

- Nothing made with these has been printed.
- **An unexplained fault while building this.** The first version of `coscad_section_polygons`
  wrote its output with a range-for loop into a `new double[]`, and for a profile with a hole
  it wrote two doubles too many (heap damage, a crash under the guard allocator). The sizes it
  printed were right, and adding prints made it go away. It was rewritten to collect into a
  `std::vector` by index and copy, which cannot overrun, and the reader refuses a buffer that
  does not parse exactly. I did not find the cause. The other kernel calls were not changed.
- Hole pairing by nearest centre can pair wrongly when holes cross over between heights or move
  further than they are apart. It was tested on two holes moving 1 mm.
- A loft from a profile with a hole to one without (a blind hole) is refused, not built.
- A sweep profile with holes: not built.
- The edge chamfer does not know the part's real edges. On a part whose edge is not on its box
  it silently cuts less than asked, or nothing. There is no warning for that.
- A chamfer of part of an edge, or of an edge between two faces that are not box faces: not
  built, and not possible in this form.
- `in` gives a tight box only for whole-part moves and turns (see above).
- `coscad words` refuses `in`, `chamfer` and `fillet`, as it refuses `mate`: they produce a
  matrix transform, which has no word spelling.
- The `.scad` exports of the new forms were not opened in OpenSCAD. An offset of a composite
  exports as OpenSCAD's own `offset()` of the same booleans, which should agree; a rim chamfer
  of one outline exports through BOSL2's path `offset`, which was not compared.
- Revolved sections are not snapped to the axis as single outlines are; a section that touches
  the axis was not tried.
- The VS Code extension was not changed.
