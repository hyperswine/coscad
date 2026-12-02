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
20 minute cool-down (`gimbal/custom-props-retract/print-run.json`).

**Prime tower knocked down (owner's report, 2026-12-02).** In the
`custom-props` print the prime tower was knocked over and its brim was
failing; the X2D detected a fault and paused, and the owner stopped the
job. The tower was a little over 50 mm tall at the time, just above the
z 39 mm change described below. Cause not established. What the G-code shows: the tower is about
30 x 30 mm and 128 mm tall, with the slicer's automatic brim
(`prime_tower_brim_width = -1`), on a 55 C bed (PLA's temperature; PETG
asks for 70 C). PLA builds the walls and PETG a block inside for layers 1
to 196 and 541 to 638; layers 197 to 540 are PLA alone, so PLA is laid
over the PETG block at z 39 mm. `custom-props-retract` has the same tower.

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
