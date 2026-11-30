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
