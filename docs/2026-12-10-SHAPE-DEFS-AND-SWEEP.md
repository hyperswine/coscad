# Shape definitions and `sweep` (2026-12-10)

Two of the gaps listed at the end of [FUNCTIONS-AND-REPEAT](2026-12-02-FUNCTIONS-AND-REPEAT.md)
are closed: a file can define a shape with numeric parameters, and a 2D profile can be carried
along a path in space. The first is stage 1 of the
[shape definitions and imports proposal](2026-12-02-SHAPE-DEFS-AND-IMPORTS.md), with the word
`shape` moved to the right of the `=` and calls written without parentheses, at the owner's request
the same day. The second had no
proposal. Sharing between files was looked into and is not built; see the section on it. A local
name for a shape in `let` was built two days later; see the last section.

## Shape definitions

```coscad
t = 3
plate = box 60 40 t
rib = shape (span, h) box span t h |> z (h / 2 + t / 2)
post = shape (r) zcyl r 20 |> at top (rib (r * 2) 4)
main = plate |> add rib 40 10 |> add (post 3 |> x 20)
```

- `NAME = shape (a, b) BODY` defines it, in the same `name = word arguments` form as every other
  line. The parameters are numbers, in parentheses with commas. The body is everything after the
  closing parenthesis, an ordinary shape expression: pipelines, booleans, `repeat`, `let`, datums and frames all work, and it continues
  over lines as any definition does. No parameters is `NAME = shape () ...`.
- `NAME 1 (w - 2)` calls it, exactly as a built-in shape is written: the name, then one argument
  for each parameter. An argument is a single atom: a number, a name, a negative of either
  touching its sign, or arithmetic in parentheses. A definition with no parameters is called by
  its name alone. A call is a shape like any other: it can be piped, cut, anchored or mated.
- A call takes exactly as many arguments as the definition has parameters, so in
  `|> add rib 40 10 |> x 3` the 40 and 10 are the rib's. One number too many, one missing, and
  the parenthesis-and-comma form of other languages each have their own message.
- The body sees the file's numbers and shapes and its own parameters, wherever in the file they
  are defined. It does not see the caller's `repeat` index or `let` names; pass them as arguments.
- A parameter may not reuse a name the file defines, and may not be listed twice.
- A definition may call another. It cannot call itself, directly or through another: there is no
  condition to stop it, so this is refused (at 64 calls deep).
- `shape` is a word only straight after the `=` and before a parenthesis. A binding named `shape`
  still works.
- Two calls of a body that names a datum or frame give two of that name, which is ambiguous to
  use, as it is for any copied shape.

How it works: numbers are evaluated while a file is parsed, so a call is the body's text read
again with the parameters bound, the way `repeat` reads its body once per index. An error inside
a body is reported at the call, with the body's own position in the message:

```
t.coscad:2:8: undefined variable 'nope' in shape 'rib' (t.coscad:1:17)
```

`coscad words` writes calls out expanded, as it does `repeat`.

## Sweep

```coscad
r = 8
wire = 0.8
coil = shape (turns, pitch) ⭘ wire |> sweep each i (turns * 24 + 1) { (r * cos (i * 15)) (r * sin (i * 15)) (i * pitch / 24) }
main = coil 5 4
```

- `sweep PROFILE x y z x y z ...`, or `PROFILE |> sweep x y z ...`. The path is a list of points,
  at least two. Like polygon points it may use `each NAME COUNT { x y z }` and `let`.
- The profile is one closed 2D outline: a circle, a regular polygon, `poly`, a bezier, under
  in-plane moves, turns, scales and mirrors. The same rule as a loft profile; an outline with
  holes, an offset or a 2D boolean is refused.
- **Where the profile sits.** Its origin runs along the path. At the start its +Y points as near
  to world +Z as the path allows; if the path starts straight up or down, its +X is world +X, so
  a sweep straight up is the extrusion. After that the profile is carried without twisting about
  the path: at each corner it turns by the smallest rotation that takes one direction to the next.
- **Corners are mitred.** The section at a corner lies in the plane that bisects it, so the
  profile keeps its true cross-section on both legs. A square of side 4 round a right angle with
  legs 30 and 40 has volume 16 x 70 exactly.
- **Refused:** two equal points in a row; a corner that turns back by 180 degrees; a path that
  turns more tightly than the profile is wide, so that the mitres at the two ends of a segment
  cross inside the profile (the message names the segment). These are reported at the definition.
- The bounding box, for anchors, is the profile's box carried to every path point. A profile's
  datum sits on the section at the start of the path.
- The `.scad` export is a `polyhedron` of the same triangles.
- `sweep` is now a reserved name.

A curve is as smooth as its points: the spring above uses 24 points a turn.

## Code

- `src/Coscad/Sweep.hs`: where the profile sits at each path point, and the path checks.
- `src/Coscad/Loft.hs`: `sweepTriangles` (rings, sides, caps, the fold check), beside the loft.
- `src/Coscad/Parser/Core.hs`: `ShapeFun`, and the context's `cFile`, `cFuns`, `cDepth`.
- `src/Coscad/Parser/Program.hs`: `shapeDefinition`, `resolveProgram`.
- `src/Coscad/Parser/Grammar.hs`: `shapeCall`, `sweepPath`.
- `Sweep` is a new node of the shape tree, handled in `Geometry`, `Dim`, `Validate`, `Backend`,
  `Codegen` and `Words`.

## Checked

- `test/Tier/Language.hs`, 45 checks; the whole suite is 2004 passing.
- Shape definitions: volume and bounds of a call; arithmetic arguments; independent calls under
  pipes and booleans; one definition calling another in either order; a body reading a number and
  a shape defined after it; calls inside `repeat` and `let`; no parameters; a binding named
  `shape`; a datum through a call. Errors: one argument too many, one missing, a call with parentheses and commas, reading the
  caller's index, an undefined name and a syntax error in a body, self-call, parameter clashes,
  a duplicate name, a reserved name, a dimension error.
- Sweep: straight up equals the extrusion (volume and bounds); the mitred right angle; a square
  round a 36-sided ring against the closed form; a circle, whose outline runs clockwise; a sweep
  cut and moved like any solid; the frame along Z and along a level path; no twist after two
  turns; bounding box; datum; export; a `words` round trip. Errors: one point, loose numbers, a
  repeated point, doubling back, a solid as profile, a profile of two outlines, the reserved
  name, a fold (refused) and a wide turn (accepted).
- By hand: a 5-turn coil from a shape definition, with end plates, rendered (23,322 triangles) and
  read by `coscad printcheck` as one body.

## Not known / not done

- Nothing made this way has been printed.
- A path that crosses itself, or passes close enough to itself that the swept solid overlaps (a
  coil with pitch under the wire width), is not detected. The kernel is given the surface as is.
- No closed path. A path whose last point is its first is two caps face to face, not a ring.
- No twist, taper or change of profile along the path.
- Corners are mitred only. There is no rounded corner; put more points on the turn.
- The swept `.scad` was not opened in OpenSCAD.
- The VS Code extension was not changed. It has its own parser for some checks; whether it marks
  `shape` lines or `sweep` as errors without a current `coscad` was not tested.
- No budget on how much a chain of calls can expand, beyond the existing `grid` limit.
- Shape-valued parameters, default or named arguments and user-defined numeric functions: not
  built (deferred by the proposal).

## Looked into: sharing between files

Not built. What the code now gives, and what is still missing:

- **Reusable.** A shape definition is already kept as text with its position and read at each
  call. An imported definition is the same thing with one addition: it must be read against its
  own file's numbers, shapes and syntax mode, not the caller's. Today the body's context is made
  from the caller's (`shapeCall`), which is right only within one file. `ShapeFun` would carry
  its file's tables.
- **Order.** A library's own bindings must be resolved before any call into it. `resolveProgram`
  does that for a file; a library is the same run without the `main` requirement.
- **Loading.** The parser is pure and takes one file's text. Twelve places call it with text
  they read themselves: `Part`, `Assemble`, `Words`, `Diagnose` (two), `Hydro`, `PrintCheck`,
  `Gear`, `Mass`, `Stress`, `Doctor`. Imports need one loader above the parser that all of them
  use, which reads the imported files, detects cycles and passes the modules in.
- **Unsaved buffers.** `validate --project-stdin` already takes a `coscad.project/1` snapshot of
  several files, for assemblies. The loader should look there first, then on disk.
- **Hashes.** Mass, stress and assembly instance records hash the source to tell whether a
  report is stale. With imports the hash must cover the imported text too, or editing a library
  leaves stale reports looking current. This is the part most likely to be got wrong.
- **Syntax.** `joint.stud 8` needs a dotted name. Names do not contain dots, and `!simple` uses
  `Translate.x`, which is a fixed word followed by a dot, so the two do not collide.
- **Size.** The language part is small (a day). The loader, the hash change and the editor
  (completion after an alias, go to definition, refreshing dependents) are most of the work, as
  the proposal's stages 2 and 3 say.

Decided by the owner on 2026-12-10: no `export` word and no `.coscadlib` file type. Any `.coscad`
file can be imported and everything it defines is public. The
[proposal](2026-12-02-SHAPE-DEFS-AND-IMPORTS.md) is amended to say so.

## A local name for a shape

Built 2026-12-12. `let NAME VALUE BODY` now takes a shape as its value as well as a number, so a
shape built from an index can be named once and used more than once:

```coscad
main = repeat i 6 (let s (box (i + 1) 2 2) (s |> add (s |> y 5)))
```

- **Number or shape.** The value is read as a number first, and only if that fails as a shape.
  They cannot be confused: a shape does not begin with a digit, a sign or a numeric name, and a
  parenthesis holding a shape (`(box 1 2 3)`) is not a number. Every `let` that worked before reads
  the same. The value is one atom, as a number's is: a name of a shape, a parenthesised shape
  expression, or a primitive with its own arguments (`let s box 1 2 3 BODY`, `let s rib 40 10 BODY`).
- **Scope.** The name is a shape inside the body only. It follows the rules of a local number: it
  may not be a name the file defines or one already in scope from an enclosing `repeat`, `each` or
  `let`, and using it as a number says it is a shape.
- **Definitions do not see it.** A shape definition called from the body reads the file's shapes
  and its own parameters, never the caller's local shapes, as it never sees the caller's local
  numbers (`undefined variable 's' in shape 'bad'`). The context keeps the file's shapes apart from
  locals (`cFileVars`, as `cFile` does for numbers) for this. A local shape that a definition needs
  is passed as numbers, or the definition is written to build it.
- **Not in `each` groups.** Among polygon points or sweep path points `let` is still a number only.
- A datum or frame in a local shape is copied wherever the name is used, so two uses give two
  of that name, which is ambiguous to use, as for any copied shape.
- `coscad words` writes it out expanded, as it does `repeat`: there is no `let` in its output.

It is the first form the shape-definition proposal's stage 1 left out, and it does not need the
import work. A definition can still do the same job when the shape needs no index:

```coscad
pair = shape (w) box w 2 2 |> add (box w 2 2 |> y 5)
main = repeat i 6 (pair (i + 1))
```
