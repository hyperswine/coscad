# A simple sanity model for prints (proposal, 2026-12-09)

A proposal only. Nothing here is built, and no number in it has been fitted to a print.

**2026-12-10:** the first step (checks 1 and 4 and the outcome record) is built: [PRINT-CHECKS](2026-12-10-PRINT-CHECKS.md). The geometry checks (2, 3 and the overhang bands of 5) are built as `coscad printcheck`: [PRINT-GEOMETRY-CHECK](2026-12-10-PRINT-GEOMETRY-CHECK.md).

## Why

Four failures or bad results this fortnight had causes that were visible before the print started, in
files we already had:

| print | what went wrong | where it was visible beforehand |
|---|---|---|
| lift crank plate, X2D | a tall threaded pinion toppled at 44 % | part height against its footprint on the bed |
| turbofan, X2D | failed early at the fan on the bed | 6 mm2 of bed contact per blade, a 22 degree underside, 150 mm/s walls beside it |
| AGVN boat and lift rest plate, X1C | PETG Basic spool printed with the PETG HF preset | filament id in the G-code (GFG02) against the spool's (GFG00) |
| coupon holder bases, P1S | surfaces look melted | not known; small parts at 255 C are the first thing to check (layer time) |

Stress analysis says whether a part survives use. Nothing says whether it survives being printed.

## What "simple" should mean

- A handful of numbers per job, each with a physical meaning, each compared with a limit.
- Computed from what `print.sol slice` already has: the mesh, the sliced G-code, the filament and
  machine presets, the spool report. No simulation of the melt, no thermal finite elements.
- Each number is a ratio where 1 is the edge: below 1 is flagged. Limits start as guesses and are
  then set from our own print records, the way `coscad calibrate` fits plan weights.
- It reports. It does not refuse a slice at first, because the limits are not yet trustworthy.

## The factors

Six checks, in the order they would have caught things.

**1. Right preset for the spool (exact, no physics).** The G-code's `filament_ids` and
`filament_settings_id` against the spool the printer reports. A mismatch is a plain error. This one
can refuse.

**2. Holding on to the bed.** For each separate piece touching the bed (each island of the first
layer):

    hold = (adhesion x contact area x half the footprint width) / (nozzle force x piece height)

The nozzle pushes sideways on the top of the piece; the bed holds the bottom. A tall piece on a small
or narrow footprint tips. Needs: contact area and footprint width per island (from the first layer),
the island's height (from the mesh), an adhesion figure per material and plate, and a nozzle force.
The last two are not known; they are what calibration would set. The toppled pinion and the
turbofan blades are the first two data points, and the parts that stood beside them are the passes.

**3. Starting on almost nothing.** Per island: area in layer 1 against its area a millimetre up, and
whether its first layers are overhang or support. The fan blades grew from 6 mm2 each to 71 mm2 within
1.4 mm. A piece whose first layer is under about a third of its section a millimetre later gets flagged
whatever check 2 says.

**4. Time for a layer to cool.** Per layer: the time the slicer gives it against the time that
material needs before the next layer lands (the preset's `slow_down_layer_time` is the maker's own
figure: 8 s for PLA Pure, 12 s for PETG Basic). Small cross-sections at high temperature are where
parts go soft and glossy. Also the reverse for PETG and ABS: too much fan on long layers costs layer
bonding. Needs only the G-code.

**5. Overhangs the slicer left unsupported.** Area of downward faces below the support threshold
that have no support under them, and the speed they are printed at. The compiler already reports flat
unsupported overhang in `next`; this adds angle bands and speed.

**6. Thin tall features in the air.** For walls and fins well above the bed: free height over
thickness. A thin fin printed fast rings and gets knocked. Needs the mesh; the hardest of the six to
do cheaply, and the last to build.

Left out on purpose: warping and shrinkage (needs temperature history, material data we do not have),
stringing, dimensional accuracy, layer-bond strength. Each is real; none is simple.

## Where it would live

- Checks 2, 3, 5 and 6 read geometry: a `coscad printcheck part.coscad` or a section of `next`'s
  manifest, in Haskell beside the existing printability warnings.
- Checks 1 and 4 read G-code and presets: in `print.sol slice`, written into `job.json` beside the
  existing analysis record.
- One line per check in the slice output, and the dashboard could show it.

## How it gets its limits

Every job folder already keeps the package, the settings and a run record. What is missing is the
outcome. One field per job, set by the owner or from their report: `ok`, `failed` with the layer and a
word for the cause, or `poor surface`. With that, each check's number can be tabulated for every past
job and the limit placed between the passes and the failures. Dozens of jobs are on record (not counted); few
have outcomes written down.

## Not known

- Adhesion per material and plate, and the sideways nozzle force. Without them check 2 only ranks
  pieces within one job; it cannot say pass or fail.
- Whether six numbers separate our failures from our passes at all. The first step answers that.
- How much the printer matters. Both of these failures were on the X2D.

## First step

Checks 1 and 4 in `print.sol slice` (G-code only, a day's work), plus an `outcome` field in the run
record. Then per-island contact area and height (checks 2 and 3) computed for the six most recent
jobs by hand, to see whether the numbers separate the failures before any code is written for them.
