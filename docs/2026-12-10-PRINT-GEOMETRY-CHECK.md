# Print geometry check: `coscad printcheck` (2026-12-10)

The second step of the [sanity model](2026-12-09-PRINT-SANITY-MODEL.md), after the
[G-code checks](2026-12-10-PRINT-CHECKS.md). It looks at the mesh that is about to be printed and
says what each piece of it stands on. It reports numbers and flags. It gives no verdict, because the
limits are not known.

```sh
coscad printcheck part.stl                 # or part.coscad; ASCII or binary STL
coscad printcheck part.stl -o report.json  # coscad.printcheck/1
coscad printcheck part.stl --gcode job/slice/plate_1.gcode --at 128 128   # also the brim and the supports
```

```
body 1: 37.11 mm tall on 112.8 mm2 in 1 foot, footprint 11.98 mm wide, tip index 18.2 mm2, overhang 8.12 mm2 of which 0 supported
body 2: 47.51 mm tall on 254.15 mm2 in 1 foot, footprint 11.5 mm wide, tip index 30.76 mm2
...
flag: body 1 at (50, 52) holds weakly: 37.11 mm tall on 112.8 mm2, 11.98 mm wide (tip index 18.2 mm2, watch level 40)
  could: put a mouse ear under it (a disc 20 mm across would give about 84.67 mm2), or print it as its own job so that it cannot spoil the rest
```

The mesh is taken as placed: its lowest point is the bed. `print.sol slice` runs the command on
each mesh it slices, with the plate's G-code and the mesh's position, prints the weakest body, the
flags and what could be done, and keeps them in `job.json` under `checks.geometry`.
`print.sol outcomes` shows them beside each outcome.

## What it measures

A **body** is a separate solid (a plate of twelve parts is twelve bodies). Bodies are listed weakest
hold first.

| number | meaning |
|---|---|
| `contact_mm2` | area of the body's section 0.1 mm above the bed (the middle of the first layer) |
| `footprint_min_width_mm` | narrowest width of the convex hull of that section |
| `height_mm` | top of the body above the bed |
| `tip_index_mm2` | contact x half the width / height. With a bed adhesion in N/mm2 this is the sideways force at the top that tips the body. Adhesion is not known, so it only ranks. |
| `feet` | pieces of the body that are separate within the first millimetre (the two legs of an arch), each with its contact, its section 1 mm higher and the ratio of the two |
| `shallow_start_mm2` | area of undersides flatter than 30 degrees that begin on the bed and rise off it, counted above the first 0.3 mm. The body touches along a line and the rest is printed over air. |
| `overhang_mm2` | down-facing area above the first layer at 0-15, 15-30 and 30-45 degrees from flat, whether or not the slicer supports it |
| `starts_at_mm` | for a body that does not touch the bed, how far up it starts |

With `--gcode` (Bambu Studio or Orca G-code of the plate, `--at X Y` the mesh origin's position on
it, which is the object's position in the slicer):

| number | meaning |
|---|---|
| `brim_mm2` | first-layer brim printed next to the body (length x line width of each brim line, given to the nearest body within 15 mm) |
| `tip_index_with_brim_mm2` | the tip index with the brim's area added to the contact and its extent to the footprint |
| `overhang_supported_mm2` | the part of each overhang band with support printed under it: within 2 to 4 mm sideways and from 1.2 mm below up to the face |
| `shallow_start_supported_mm2` | the same for the shallow start |
| `gcode.lined_up_share` | share of the mesh's first section that has the model's first layer printed within a millimetre. Under 0.5 the G-code is not used and the report says so (a wrong position gives a share near zero). It can be well under 1 at the right position, because the slicer leaves out contact too thin to print: 0.57 on the turbofan without feet. |

**Flags**, each with what could be done about it (`suggestions` in the report, `could:` lines):

| kind | when | suggestion |
|---|---|---|
| `weak-hold` | tip index (with brim) under 40 mm2 | a mouse ear under the body, with the index a 20 mm disc would give, or print it as its own job |
| `shallow-start` | shallow start over half the contact | a flat foot under those faces, or a flat face down |
| `small-start` | a foot under a third of its section a millimetre up | widen the foot, or a mouse ear |
| `off-bed` | a body that does not touch the bed | supports from the bed, or another orientation |

All four limits are guesses. The watch level of 40 is placed just above the jobs that the survey
below cannot yet tell apart; it marks what to look at.

Method: sections are cut from the triangles and their area summed from the cut segments, each
directed by its triangle's outward normal, so holes subtract and no outline is assembled. Feet are
found by joining triangles across edges that reach into the first millimetre. Code:
`src/Coscad/PrintCheck.hs`.

## What the past jobs say

36 of the 133 sent jobs still have the mesh they were sliced from on this machine. Outcomes are
recorded for 9 of the 36: four failures, one poor surface and four that printed well.

**Flags against outcomes.** Eight jobs are flagged:

| job | flag | value | outcome |
|---|---|---|---|
| lift cranks, X2D | weak hold | 18.2 mm2 (37 mm tall on 113 mm2, 12 mm wide) | **failed: a tall standing part toppled** |
| turbofan, X2D | shallow start | 190 mm2 against 370 mm2 of contact (0.51) | **failed: a fan blade on the bed came loose** |
| turbofan, X1C (same mesh) | shallow start | 0.51 | **failed** (how was not said) |
| TPU jaw-clamp liner, X2D | weak hold | 18.8 mm2 | printed well |
| lift rest plate, PETG, X1C | weak hold | 30.8 mm2 | not recorded |
| tall lift, X1C | weak hold | 37.1 mm2 (two bodies) | not recorded |
| tilted globe, two jobs | off bed | a body starts 25 mm up, by design, on supports | not recorded |

Three of the four failures are flagged. **The fourth is a miss:** the turbofan with flat feet under its
blades (X2D, `x2d-foot`) failed in its first few millimetres with no flag: the feet take its shallow start to
0 and its contact to 794 mm2. Either the cause is not bed hold (the blade's overhanging edge, a nozzle
strike), or contact area is the wrong measure for a thin blade. The owner's photo shows strands on three or
four blades and does not settle which. Of the four jobs known to have printed well, one is flagged: the
TPU liner, whose tip index is as low as the plate that toppled. It is TPU on a different plate
surface, which is the adhesion this check does not know. The poor surface (the boat deck, wrong
preset) is not a geometry matter and is not flagged.

On the failed lift plate the two weakest of its twelve bodies are the two small standing parts
(18.2 and 30.8); the owner's photo shows one of those two on its side. The next body is at 65.

**Shallow start.** Zero for every job except the turbofan without feet. With the flat feet added
afterwards it is 0 and the contact is 794 mm2. The G-code shows support under all 190 mm2 of the
shallow faces, and both prints failed all the same: support under a face that starts on the bed
does not make it hold.

**Brims.** Only the two globe jobs were sliced with a brim (202 mm2 goes to the weakest body, tip
index 154 to 184). Every other job has `brim_type = no_brim`: where ears were wanted they were
modelled into the part, so they are already in the contact. The brim reading therefore changes
nothing in this survey.

**Supports.** 11 of the 36 jobs have support in their G-code. For example the PETG threads plate has
109 mm2 of flat overhang, 71 mm2 of it with support under it.

**Foot growth.** No sent job has a foot under the limit.

Four failures (three of one design) and four passes do not place a limit. The measures point at
three of the failures; the footed turbofan shows that clearing a flag is not the same as fixing the print,
and that the suggestion "give those faces a flat foot" is not proven.

## The dashboard

When a job is sent, `print.sol` writes what the checks said into `models/printer-checks.json` (one
entry per printer: the job last sent to it) and copies it beside the filament ledger on the
dashboard host. The dashboard (fprisc `examples/printer-dashboard/jobchecks.fpr`) shows it under a
printer's Details, with three buttons: Printed well, Poor, Failed. An answer is appended to a file
on the host. `sol models/print.sol outcomes --pull` reads that file and writes each answer into the
job's `print-run.json`, when the folder still holds the run the dashboard named. An outcome typed
with `print.sol outcome` is never replaced; an earlier dashboard answer is replaced by a later one.
A dashboard answer of poor or failed has no cause; add one with `print.sol outcome`.

## Checked

- `test/Tier/PrintCheck.hs` (29 checks), on shapes worked out by hand: a 10 x 10 x 20 post (contact
  100, tip index 25, flagged as a weak hold with a mouse ear suggested); an arch (two feet of
  16 mm2, 48 mm2 of flat overhang); a cone on its small end (foot ratio from the radii) and one on a
  point (flagged); a bar tilted 15 degrees (shallow start, flat foot suggested); three bodies with
  one in the air (order and flags); the command on a part and on a binary STL; a wrong file type
  (exit 1). With G-code written by the test: a brim of four 14 mm lines gives 28 mm2 and a tip index
  of 41.6, which clears the flag; the same G-code 40 mm out of place is not used and the report
  says so; a support line 0.2 mm under the arch's beam makes all 48 mm2 supported; one 5 mm lower
  makes none. Every mesh is lifted 3 mm first, so the bed is found.
- The whole suite: 1959 checks pass. `models/lib/sanity-check.sol` passes.
- Real slices of the lift crank plate and the turbofan into scratch job folders printed the lines
  and wrote `checks.geometry`. On five past jobs the G-code lined up at the recorded position
  (shares 0.57 to 1).
- The checks file was written for two printers in a scratch folder; `outcomes --pull` ran against
  the dashboard host and found no answers. The dashboard side: `tests/printer_jobchecks.fpr` in
  fprisc passes and the host type-checks.

## Not known / not done

- Bed adhesion per material and plate, and the nozzle's sideways force: without them the tip index
  cannot say pass or fail.
- Why the footed turbofan failed. Until that is known the shallow-start suggestion should be read as a guess.
- Outcomes for 27 of the 36 surveyed jobs. Passes are needed as much as failures.
- A brim is counted as if it held like the part's own first layer. No surveyed job tests that.
- The dashboard's new rows and buttons have not been seen in a browser, and no answer has yet made
  the round trip from a button to a run record.
- No send has run since this was built. The checks file was written and copied by hand for the last job on the
  X2D, X1C and P1S, and the deployed dashboard host logged reading it.
- A part that is one of several registered meshes (a multi-colour model) is checked alone, with its
  own lowest point as the bed.
- Thin tall features above the bed (the proposal's sixth check) are not built.
- Speed: under a second for these meshes with a 22 MB G-code file; not measured on a mesh over a few
  hundred thousand triangles.
