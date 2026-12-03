# Tilted globe, revision 3 (2026-11-30)

A 100 mm globe (the earlier ones are 64 mm) that spins on an axis tilted 23.4 degrees. Printed in
green PLA with black PETG supports on the X2D, as the first trial of PETG supports.

![plate](plate-x2d.png)

- **Captive part:** globe on a fixed 7 mm axle inside a meridian ring (6 x 10 mm section), printed with
  the axle vertical. Bearing clearances are the ones that worked on the 64 mm globes: 0.6 mm radial,
  0.8 mm axial drop onto the lower collar; a 45 degree collar above stops the globe lifting more than
  about 1.5 mm.
- **Base:** a 110 mm disc with a square tenon leaning 23.4 degrees. The ring's foot has a 14 mm square
  socket (0.2 mm clearance a side, 60 degree roof so it needs no support). The tenon sits 29.4 mm off
  centre, so the assembled globe's centre is over the middle of the disc. Assembled height 148 mm.
- **Continents:** the outlines of the first globe, 1.0 mm relief.

`globe.coscad` is the source; `stand`, `rotor` and `base` are the parts and `main` is the plate.

## Checks (meshes, `coscad stl`)

| check | result |
|---|---|
| stand and globe as printed | no intersection |
| globe moved 0.5 mm sideways / 0.7 mm down | no intersection (touches at 0.7 / 0.9) |
| globe lifted 1.3 mm | free; touches the top collar by 1.6 |
| foot seated on the base | no intersection 0.1 mm above the seat |

## Slice (X2D, `print.json`)

0.20 mm layers, 3 walls, 10% lightning infill, 5 mm brim, tree supports from the bed and from the model,
bed 55 C (set by the PLA: `bed_temperature_formula` `by_first_filament`). The support body is PLA;
only the interface layers are PETG, with no gap to the part (`support_top_z_distance` 0), 3 layers
on top and 2 underneath. No prime tower.

8.3 h, 137 g PLA, 3.3 g PETG, 144 nozzle switches (10% gyroid was 11.8 h and 205 g; 2 walls
would save another 21 g but thins the ring and axle). PETG interfaces are at z 20.6 to 51.8 (under the
globe) and z 119 to 127.8 (under the ring's crown, standing on the globe). No support enters the
socket or the lower bearing; under the crown, support comes within about 4.5 mm of the axle and has
to be picked out around it.

## Second print: the whole tree in PETG (2026-11-30)

The first print (job `x2d/`) had only the interface layers in PETG and the tree bodies in green
PLA. The owner wanted the supports themselves in black PETG, so `print.json` now has
`"supports": "petg"` and no separate interface filament; the description above is the first print.

Job `x2d-petg-trees/`, sliced with `--cooldown=20` (fans at full speed for 20 minutes after the
print): 9.05 h, 114 g PLA, 25.3 g PETG, 856 nozzle switches. The PETG trees start on a 55 C
plate, cooler than PETG's usual 70 C; whether they hold is not yet known.

```
sol models/print.sol slice print-in-place-globe/v3-tilted --printer x2d
sol models/print.sol send  print-in-place-globe/v3-tilted --printer x2d --dry-run
```

Sent to the X2D on 2026-11-30 (`x2d/print-run.json`); it reached the first layer with no errors.
Outcome not yet known.

## Stringing on the second print, and two fixes (2026-12-01)

The owner saw a lot of stringing on the `x2d-petg-trees` print. Its
temperatures were the stock ones (PLA 220 C, PETG 250 C). Two things in the
slice explain stringing better:

- **The PLA retracted 0.4 mm on the Bowden nozzle.** The external spool
  feeds the X2D's Bowden-type nozzle, where Bambu's PLA Basic value is 3 mm.
  Our copy of the preset (`models/presets/x2d/filament/pla-basic.json`) listed
  only the "Direct Drive Standard" variant, so the slicer applied the
  direct-drive value. With the six variants restored, a re-slice retracts
  3.0 mm for PLA and still 0.4 mm for the PETG on the direct-drive nozzle.
- **No prime tower with 856 nozzle switches.** `print.json` had
  `enable_prime_tower` 0, so a nozzle was never primed or wiped after a
  switch. It is now 1, which is also the owner's rule for two-filament X2D
  prints.

Both jobs in this folder were sliced before these fixes; the figures above
are theirs. Nothing has been re-sliced or printed with the fixes, so their
effect on the stringing, and the tower's cost in time and filament, are not
yet known.

## After the fixes: less stringing, supports still hard to peel (2026-12-01)

The owner's report on a globe printed with the two fixes above: stringing
is drastically reduced. The tree supports are still hard to peel off.

On this part that is a matter of shape more than of settings. The same
PLA-on-PETG settings released cleanly on the flat test
(`models/x2d-support-test/`). Here the trees form one mass under the globe
that wraps the axle, the lower collar and the saddle, and more stand on the
globe's top under the ring's crown.

## The captive part alone, two ways (`gimbal/`, 2026-12-01)

`gimbal/print.json` prints `stand ⊕ rotor` without the base. Both jobs
below were sliced for the X2D with the prime tower and a 20 minute
cool-down. Neither has been printed.

| job | supports | time | PLA | PETG | nozzle switches |
|---|---|---|---|---|---|
| `bed-only` | slicer trees, from the bed only | 10.6 h | 112 g | 56 g | 612 |
| `custom-props` | modelled PETG parts, slicer supports off | 8.5 h | 108 g | 43 g | 294 |

**Strings inside the globe.** The `custom-props` print (sent 2026-12-01)
left green strings and zits inside the globe. The PLA preset is Bambu's
stock one; the cause is `reduce_infill_retraction_mode = Auto`, which for
PLA skips retraction on travels inside the infill area, and with 10%
lightning infill that area is the hollow of the globe: about 1,100 travels
over 20 mm, up to 96 mm, went without a retraction. `print.json` now sets
it to `Disabled`; the job `custom-props-retract` is the same slice with
that one change: 9.0 h instead of 8.5 h, and no unretracted PLA travel
over 5 mm outside the prime tower. Sent to the X2D on 2026-12-02 with a
20 minute cool-down (`gimbal/custom-props-retract/print-run.json`); it failed at
layer 554 with the prime tower knocked down, as below, so whether the strings
are gone is still unknown.

**Prime tower knocked down, twice (owner's reports, 2026-12-02).** The
`custom-props` print (sent 2026-12-01) and the `custom-props-retract` print
(sent 2026-12-02) both failed the same way at the same point: the prime tower
was knocked over, the X2D's camera flagged "potential print shift or
collapse" (0500-8099) and paused, and the owner stopped the job. The second
time the screen read layer 554 of 669 (82%, z 110.8 mm); the owner says the
first stopped at the same point. (The first report gave the tower as "around
5 cm+" tall; layer 554 is about 111 mm, so that was an estimate.) The tower's
brim was failing the first time.

Same G-code tower both times, so the failure is repeatable, not chance. The
likely cause, from the G-code: PLA builds the tower walls and PETG a block
inside them for layers 1 to 196; layers 197 to 540 are PLA alone; at layer
541 (z 108.2 mm) PETG comes back into the tower, laid straight onto PLA it
does not bond to, and the tower went 13 layers later. A tower about 30 x 30
mm and 128 mm tall on the slicer's automatic brim, on a 55 C bed (PLA's
temperature; PETG asks for 70 C), adds to it. Not yet tested: a tower that
stays two-material all the way up, a wider brim, a lower top, or purging into
an object instead.

**Supports from the bed only (`gimbal/bed-cup`, 2026-12-02).** After the two
tower failures `print.json` prints `props_bed`, the cup alone: every PETG
support starts on the bed and none rests on the globe. The crown pads are gone,
so PETG ends with the cup at layer 196 (z 39.2 mm) and so do the nozzle
switches (195, against 294) and the prime tower, which is now 39 mm tall
instead of 128. Nothing lays PETG on PLA in the tower. 7.5 h.

The cost: the ring's crown, where it is flatter than 45 degrees above the
globe, prints unsupported. The slicer prints it as overhang walls and bridges
from layer 580 up, anchored at the middle on the axle's top collar; its
underside is 3 to 4 mm above the globe, so some droop is room enough, but how
much it droops is not known until it prints. Not printed yet.

**Prototype of the bed-only supports (`demo/`, 2026-12-02).** A 24 mm slice
through the globe, ring and supports (`demo_slab`, y = -12 to 12), at full height:
the PETG cup on the bed under a slab of the globe, the 195 nozzle switches and
the 39 mm prime tower, then the crown printed unsupported on the axle's top
collar (bridges and overhang walls from layer 580). 134 mm tall, 5.7 h, 71 g
PLA and 19 g PETG; most of the time is the nozzle switches, which the thin
slice does not reduce. It stands on a 24 x 40 mm piece of the foot and the
cup, with the 5 mm brim. Sent to the X2D 2026-12-03 (`demo/x2d/print-run.json`).
It paused at layer 112 of 669 (z 22.4 mm, 27%) on the camera's "possible print shift or
collapse" detection (error 0500-8099, the same code the prime tower failures raised), and
was cancelled at the owner's request on 2026-12-03 (`print.sol stop`). That is below the
end of the cup and the nozzle switches, so it says nothing about the crown. At those layers
the G-code is printing the PETG cup and, in PLA, "floating vertical shell" and top surfaces:
PLA laid where the slice has nothing of its own underneath, which here is the PETG cup it
does not bond to. Cause not confirmed: no camera frame could be taken (the RTSPS stream
refused the connection from here and from the mini). Status reports from before and after
the stop are in `demo/x2d/incident-20261203/`.

**Bed-only trees** (`--set` values are in the job's `job.json`; print.json
now describes the other job). The trees do reach in over the foot and
support the globe from its first layer (contact from 9 mm off the axis at
z 25). Under the ring's crown they reach only a strip 24 to 30 mm from the
axle; the rest of the crown would bridge to the axle's top collar. The
mass under the globe is still one piece around the axle.

**Custom supports** (`cup` and `crown_pad` in `globe.coscad`, the `props`
part, printed in PETG touching the PLA with no gap):

- `cup`: four blocks on the bed under the globe's lower cap, out to where
  the sphere reaches 45 degrees (36 mm from the axis). Over the foot they
  lean in at 45 degrees; they stop 0.6 mm from the saddle and leave an
  11 mm slab open along the ring, which the globe's layers bridge. Nothing
  stands on the foot or ring, and nothing wraps the axle, so each block
  pulls out sideways, away from the ring.
- `crown_pad`: two slivers between the top of the globe and the underside
  of the crown, where the ring is flatter than 45 degrees. These do rest on
  the globe. They are 10 mm deep and slide out sideways once the cup is out
  and the globe has dropped 0.8 mm onto its collar.

Mesh checks: `props ∩ stand` and `props ∩ rotor` are both empty. The slicer
warns of floating regions, which is the globe starting on the PETG cup.

![sections of the custom-props slice](gimbal/custom-props-sections.png)

Green is PLA, black is PETG: in the ring's plane, across the ring, and
12 mm off the ring's plane.
