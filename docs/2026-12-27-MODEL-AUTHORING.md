# How models are written now

**Status:** Report, 27 December 2026. No model, compiler or script was changed.  
**Baseline:** [`29af5a0`](https://github.com/hyperswine/coscad/commit/29af5a07675a421864f0b042da453d27e0228308) (`origin/main`). Every claim below was checked against that tree. CI on that commit succeeded; the suite without OpenSCAD reported 2524 passed, 0 failed ([run 52071606009](https://github.com/hyperswine/coscad/actions/runs/52071606009)).

This page describes the way new printable models are written in this repository, then the awkward edges of that style. It is a record of what the files do. Language rules stay in the living references: [SKILL](SKILL.md), [LANGEXTENSION](2025-07-14-LANGEXTENSION.md), [TOPOLOGICAL](2026-07-24-TOPOLOGICAL.md), [MANUFACTURING](2026-07-24-MANUFACTURING.md), [PLAN](2026-09-25-PLAN.md).

## What was read

The newest model sources on this commit, and the files that sit beside them:

| model | source | build plan | added |
|---|---|---|---|
| [cam demonstrations](../models/cam-demos/README.md) | [cams.coscad](../models/cam-demos/cams.coscad) | [cam-timing.assemble](../models/cam-demos/cam-timing.assemble), [cam-leverage.assemble](../models/cam-demos/cam-leverage.assemble) | 2026-12-27 |
| [vacuum test chamber](../models/vacuum-test-chamber/README.md) | [chamber.coscad](../models/vacuum-test-chamber/chamber.coscad) | [vacuum-test-chamber.assemble](../models/vacuum-test-chamber/vacuum-test-chamber.assemble) | 2026-12-27 |
| [piston vacuum pump](../models/piston-vacuum-pump/README.md) | [pump.coscad](../models/piston-vacuum-pump/pump.coscad) | [piston-vacuum-pump.assemble](../models/piston-vacuum-pump/piston-vacuum-pump.assemble) | plan 2026-12-26 |
| [two-cylinder engine](../models/two-cylinder-engine/README.md) | [engine.coscad](../models/two-cylinder-engine/engine.coscad) | [two-cylinder-engine.assemble](../models/two-cylinder-engine/two-cylinder-engine.assemble) | 2026-12-14 |

The same one-file pattern is older than those four. [one-cylinder-engine.assemble](../models/one-cylinder-engine/one-cylinder-engine.assemble) already says the part files are written from `engine.coscad`. Older models still keep separate part files, for example [models/one-wheel-suspension/parts/](../models/one-wheel-suspension/parts/). Glyph files remain common: 363 `.coscad` files under `models/` still contain `⊕` or `⊖`.

Also read: [scripts/manual-parts.sol](../scripts/manual-parts.sol), [scripts/build-manual.sol](../scripts/build-manual.sol), the printer-folder copies listed below, [FEATURE-ACCRETION-REVIEW](2026-12-04-FEATURE-ACCRETION-REVIEW.md), [SHAPE-DEFS-AND-IMPORTS](2026-12-02-SHAPE-DEFS-AND-IMPORTS.md), [SHAPE-DEFS-AND-SWEEP](2026-12-10-SHAPE-DEFS-AND-SWEEP.md), [SUBASSEMBLY-PATTERNS-INTENT](2026-12-25-SUBASSEMBLY-PATTERNS-INTENT.md), [WORDS-OVER-GLYPHS](2026-11-08-WORDS-OVER-GLYPHS.md), [V2-INTENT](2026-12-14-V2-INTENT.md), [MOTION-COMMAND](2026-12-26-MOTION-COMMAND.md).

## The typical current way

A new mechanism is usually one `.coscad` file that holds every printed part, with one or more `.assemble` files beside it for the build plan. The four sources above follow that pattern. Print jobs point at the same source: [timing/print.json](../models/cam-demos/timing/print.json) names `../cams.coscad` and `plate_timing`; [rigid/print.json](../models/vacuum-test-chamber/rigid/print.json) names `../chamber.coscad` and `plate_rigid`.

The file opens with named numbers and comments for fits and intent. In `cams.coscad`, `bore_r = 4.2 / cos 30` is commented as 0.2 mm a flat, and `hex_r = 4 / cos 30` as a hexagon 8 mm across flats. Each printed part is a named definition, drawn as it prints, with `z` up from the bed. Construction uses lowercase word pipelines: `box`, `pillar`, `prism`, `block`, `tube`, `|> add`, `|> cut`, `|> move`, `|> rotx` and the rest. `repeat` appears for flutes and ticks. `poly each` with `let` draws the cam outlines. `engine.coscad` also defines `shape` helpers (`bolt_of`, `ridge_at`); `cams.coscad` and `chamber.coscad` do not.

Other bindings pose those parts together for checks and pictures (`shaftOn`, `fitTiming`, `bonnetOn`, `thumbOpen`) and lay them out on print beds (`plate_timing`, `plate_rigid`, `plate_tpu`). `main` is the view the compiler renders. What `main` names is not uniform: `cams.coscad` renders the timing assembly (`fitTiming`), `engine.coscad` the assembled engine, `pump.coscad` the pump with the hand crank, and `chamber.coscad` the body alone.

[SKILL.md](SKILL.md) says glyphs and words are the same language, to prefer words in new files, and to keep an older file's existing style. [V2-INTENT](2026-12-14-V2-INTENT.md) keeps both spellings equal in 2.x. `cams.coscad`, `chamber.coscad` and `engine.coscad` are word-only. `pump.coscad` is almost word-only and still writes intersection with the glyph, in three places, including `pin = (ycyl pin_r pin_l ∩ (box 10 30 5.4 |> z 0.3)) |> z 2.4`.

`|> add` is union (glyph `⊕`). `|> cut` is difference (glyph `⊖`). Neither stage moves the second shape; the cutter or the added solid has to be posed first. `|> at` unions a child onto an anchor. `|> cutat` subtracts a shape centred on an anchor. Those topological stages, named datums and mating frames still work. The suite on this commit includes named datums, oriented mating frames and rigid assembly constraints, the 2020 cube interfaces, and frame-based hardware ([test/Tier/Assembly.hs](../test/Tier/Assembly.hs), [test/Tier/Plan.hs](../test/Tier/Plan.hs)). Worked files live in [examples/topological/](../examples/topological/) and [examples/assemble/plan/cube.assemble](../examples/assemble/plan/cube.assemble).

The newest model sources draw parts with coordinates and `move`. They do not declare `datum`, `frame` or `mate` themselves, and they do not use `|> at` or `|> cutat`. [SKILL.md](SKILL.md) still teaches a plate with `cutat` and `at`, and a topological page still asks for anchors over absolute coordinates. The new models follow the print-pose, then assemble-pose style instead.

The `.assemble` file lists physical parts, print orientation, materials, mates and joints for `coscad plan`. Separate part files are often not checked in. The assemble comments say so, and the folders confirm it: `models/cam-demos/` has `cams.coscad` and no `stand.coscad`; `models/vacuum-test-chamber/` has `chamber.coscad` and no `body.coscad`. [scripts/build-manual.sol](../scripts/build-manual.sol) writes each planned part from the one source, using the table in [scripts/manual-parts.sol](../scripts/manual-parts.sol), each part drawn in its assembled place. Those generated files are gitignored outputs of the manual build.

Mating frames for the plans are added when those part files are written. Assemblies still use `mate` for the screwed parts: the chamber bonnet to the body at `@seat` and `@valve`, the thumb screw to the bonnet at `@under` and `@roof`, the timing nut to the shaft at `@seat` and `@end`, the leverage nut to the plate at `@seat` and `@post`.

## Awkward edges

### Three poses of the same part

Each part is drawn as it prints, then posed again for the assembled view, then laid out a third time on a print bed. The timing shaft is the printed solid `shaft`. In place it is:

```coscad
shaftOn = shaft |> rotx 90 |> rotz 90 |> move (0 - hex_z) 0 ax_h
```

The timing bed then places the printed `shaft` again at `move -35 25 0`. The chamber does the same with `thumb`, `thumbOpen` and `thumbShut`, and with `plate_rigid` / `plate_tpu`. [FEATURE-ACCRETION-REVIEW](2026-12-04-FEATURE-ACCRETION-REVIEW.md) already asked for one description per object and per print layout, and for mating pose to stay distinct from print pose. The current files keep those poses distinct, and they write each pose by hand in the same source.

A negative coordinate is often written `0 - x`, because a unary minus in an argument must touch its operand ([LANGEXTENSION](2025-07-14-LANGEXTENSION.md)): `move (0 - hex_z) 0 ax_h`, `x (0 - cx)`. A minus that already touches is accepted: `x -4`, `p_lo = -7`, `x (-2 * foot_x)`.

### Printer folders keep copies of the whole model

The job records already hash the canonical source. [timing/a1/job.json](../models/cam-demos/timing/a1/job.json) names `../cams.coscad`; [main/a1/job.json](../models/two-cylinder-engine/main/a1/job.json) names `../engine.coscad`. Beside those records, the printer folders still check in a full copy of the model.

| copy | compared with the source |
|---|---|
| [timing/a1/timing.coscad](https://github.com/hyperswine/coscad/blob/8a5a005a/models/cam-demos/timing/a1/timing.coscad) | differs from `cams.coscad` only in `main` (`plate_timing`) |
| [lever/x2d/lever.coscad](https://github.com/hyperswine/coscad/blob/8a5a005a/models/cam-demos/lever/x2d/lever.coscad) | differs only in `main` (`plate_lever`) |
| [two-cylinder-engine/main/a1/engine.coscad](../models/two-cylinder-engine/main/a1/engine.coscad) and the other three engine copies | differ only in `main` (`plate_main` or `plate_bolts`) |
| [piston-vacuum-pump/main/a1/main.coscad](../models/piston-vacuum-pump/main/a1/main.coscad) and [tpu/x1c/tpu.coscad](../models/piston-vacuum-pump/tpu/x1c/tpu.coscad) | differ only in `main` |
| [rigid/x2d/rigid.coscad](../models/vacuum-test-chamber/rigid/x2d/rigid.coscad) and [tpu/x1c/tpu.coscad](../models/vacuum-test-chamber/tpu/x1c/tpu.coscad) | drifted from `chamber.coscad` |

The timing and lever jobs now render the two named bindings directly. The links above preserve the copies examined in this review.

The chamber copies still say "Nothing here is printed yet", while `chamber.coscad` says both beds were sent to print on 2026-12-26. They turn `thumbOpen` to 90 degrees; the source uses 330. The comment on the thread-clearance turns differs with that change. `main` is `plate_rigid` or `plate_tpu`. The recorded chamber jobs hashed a `../chamber.coscad` (`326b588b…`) that is neither the current source (`1b4dfe6c…`) nor either copy. The copies are extra descriptions of the same object, and they have already diverged.

### Plans name part files that are not in the folder

`cam-timing.assemble` starts `stand ← stand.coscad`. That file is not in `models/cam-demos/`. The same is true of the chamber, the pump and the two-cylinder engine. The manual build writes the missing files into a scratch folder, each as the model's definitions with `main` replaced by the posed part.

Those `manual-parts.sol` rows repeat poses already in the model. `shaftOn` in `cams.coscad` is `shaft |> rotx 90 |> rotz 90 |> move (0 - hex_z) 0 ax_h`. The timing table writes `"shaftOn"` and then adds the nut-axis mark. The spacer rows rebuild the same `rotx 90 |> rotz 90 |> move` that `spOn` already applies. `chamberParts` uses `diaphragmOn`, `bonnetOn` and `thumbOpen`, which are the source names, and still restates the washer pose and the hose pose.

The header of `manual-parts.sol` says a model is often one file of named solids with a single print plate as its `main`. That does not match these sources: `cams.coscad` has `main = fitTiming`, `engine.coscad` has `main = engine`, `chamber.coscad` has `main = body`. The chamber assemble comment says `chamber.coscad` holds every part under one `main`; `main` is the body, and the other parts are other bindings.

### Mating frames added by cutting a speck

Many generated frames are attached by cutting a speck:

```
mark name normal up x y z = " |> cut (box 0.1 0.1 0.1 |> frame {name} ctr {normal} {up} |> move ({x}) ({y}) ({z}))".
```

The script comment says the solid is unchanged only when the speck is where the part is already hollow. `|> frame` can attach a frame directly, as [SKILL.md](SKILL.md) shows (`plate = box 40 30 4 |> frame socket top top bak`). Some table rows already do that: the linear-slide `stop` and caps, the clamp thumbscrew, the engine and pump bolts (`bolt |> frame shoulder bot top bak 0 0 (head_h + bolt_sh)`). The chamber, the cam nuts, the engine holes and several other rows use the speck.

### Most planned parts are fixed at the origin

Because the generated files are already drawn in place, the plans ground almost every part with `fixed … 0 0 0 0 0 0`. `mate` is kept for screwed parts. The assemble comments give the reason: a screw joint turns about its mate's frame. The chamber mates the bonnet and the thumb screw; the timing plan mates the nut; the engine mates the five bolts. Push, drop and remaining screws are `joint` lines on parts that were already posed by the generator.

The 2020 cube plan is the other style still in the tree: one `fixed` rail, and every other pose from `mate` on named interfaces.

### Some real fits are stand-ins

The planner cannot stretch, spring or follow every real path, so the plans draw a substitute and say so.

- The chamber hose is drawn straight up from the barb, and its end is bored out past the barb. The real hose is a soft tube that bends to the pump; the real end is 0.7 mm under the barb's ridges and stretches on ([vacuum-test-chamber.assemble](../models/vacuum-test-chamber/vacuum-test-chamber.assemble), [manual-parts.sol](../scripts/manual-parts.sol) `chamberParts`).
- The two-cylinder engine pistons are drawn without the side ridges, because a real piston slides up grooves that lean 45 degrees and `slide=` takes a world face only. The base has plain bores for the foot bolts, which arrive sideways under a cylinder, so those bolts are push joints. The clip's mouth is widened, because the real clip springs open ([two-cylinder-engine.assemble](../models/two-cylinder-engine/two-cylinder-engine.assemble)).

The same kind of stand-in appears on older plans: the pump seal that just fits the bore, the TPU bumper with a plain loose bore.

### A file cannot import another

[SKILL.md](SKILL.md) says a file cannot include another file, and to share parts through `.assemble`. Imports were proposed in [SHAPE-DEFS-AND-IMPORTS](2026-12-02-SHAPE-DEFS-AND-IMPORTS.md) and looked into again when shape definitions landed ([SHAPE-DEFS-AND-SWEEP](2026-12-10-SHAPE-DEFS-AND-SWEEP.md)); they are not built. The cam nut is written once in `cams.coscad` and used by both mechanisms. The chamber and the pump each carry their own copy of the proven pitch-3 thread numbers. Repeated assembly patterns are an intent note, [SUBASSEMBLY-PATTERNS-INTENT](2026-12-25-SUBASSEMBLY-PATTERNS-INTENT.md), not a built feature.

### Cam contact is a check limit

[models/cam-demos/README.md](../models/cam-demos/README.md) notes that `coscad motion` has hinges and slides and no cam contact, so the check poses were placed by hand. [MOTION-COMMAND](2026-12-26-MOTION-COMMAND.md) declares `hinge` and `slide` on named frames. That is a limit on checking a cam, more than on writing the model: the hand-placed `camOn*` and `follOn*` bindings are ordinary assembled poses.

## What this page does not do

It does not propose a new syntax, and it does not change any model. The earlier pages already name the reuse and the single-description problems. This page records how the newest models actually sit against those pages on 27 December 2026.
