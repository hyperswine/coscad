# Pascal press

A small water-filled press that shows Pascal's principle: pressure put on a confined liquid is the
same everywhere in it. Two cylinders stand on one PETG body and are joined at the bottom. Push the
small plunger down and the large one rises, with more force and less travel.

![The press](preview.png)
![Cut through both bores](section.png)

Designed and printed 2026-12-28. **First trial: the rings grip too hard. Second trial (fine print, lighter rings): slides well, leaks at the bottom** (see Result and Second result).

## The numbers

| | small side | large side |
|---|---|---|
| bore | 12 mm | 24 mm |
| area | 113.1 mm² | 452.4 mm² |
| travel | 40 mm | 10 mm |

The areas are 1 to 4, so in an ideal press a push of F on the small plunger lifts 4 F on the large
one, and the large one moves a quarter as far: the work in and out is the same. 10 N on the small
pad (about a 1 kg weight) is 0.088 MPa in the water and 40 N on the large pad. The press holds
4.5 cm³ in its stroke, a little more with the wells and the channel.

The real one gives less than 4 to 1, because each plunger has two squeezed TPU rings that rub on
the bore. How much less is the thing to measure: stand a known weight on each pad and see what
balances.

## Parts

One source, `press.coscad`; `main` is the assembled press. `pascal-press.assemble` is the build plan, shown in the
manual's builds; its part files are written from `press.coscad` by `scripts/manual-parts.sol`.

| part | material | what it is |
|---|---|---|
| `body` | PETG | 4 mm base, two barrels (3.6 mm walls) with a sloped collar at the foot, a well under each bore with its floor 2 mm above the base's top, a 4 mm wide channel with a peaked roof between the wells |
| `plunger_l`, `plunger_s` | PETG | crown with two ring grooves, a stem that slides in the bore, a pad on top; both closed |
| `ring` (two a plunger) | TPU 95A | 2 mm round section, squeezed 0.25 mm between the groove and the bore |

Each bore stops on a ledge above its well, so a plunger lands on the ledge and its rings never
cross the channel's mouth. The small plunger had a 2.2 mm bleed hole and a TPU plug until
2027-01-01; it is now closed, and the air is kept out by filling to the brim.

Fits, taken from the piston vacuum pump's second revision (its rings were not reported on when
this was written): stem 0.3 under the bore radially, groove root 1.75 under the bore for a 2 mm
ring, ring 0.05 under the root inside and 0.2 over the bore outside.

## Printing

| job | plate | printer it was sliced for | time | filament |
|---|---|---|---|---|
| `rigid/` | `plate_rigid`: body and both plungers | X2D, PETG | 2.3 h | 70 g |
| `rigid-fine2/` | `plate_rigid` from the changed model: body with raised floor and collars, closed small plunger | X2D, PETG, 0.12 mm, 10 walls, random seams, flow 0.98 (`petg-x2d-flow98.json`) | 4.3 h | 77 g |
| `rigid-fine2-pla/` | the same plate and settings in PLA Pure (`pla-pure-x2d.json`) | X2D, PLA | 7.0 h | 76 g |
| `rigid-fine2-a1/` | the same plate and settings, flow 0.97 (`petg-a1-flow97.json`) | A1, PETG | 4.9 h | 76 g |
| `tpu/` | `plate_tpu`: six first rings (as sliced it also had two plugs and two posts) | X1C, TPU 95A | 0.7 h | 5 g |

- The PLA job failed on the X2D at its first layers on 2027-01-02; the A1 job is unprinted.
- No supports. The channel's roof was a 4 mm bridge in the two printed bodies and is a 45 degree
  peak now. The plungers print pad down: each groove has
  a 45 degree cone on the side that would otherwise overhang.
- The rigid job is five walls and solid, so the barrels hold water.
- The TPU plate has three rings of each size (one spare).
- The times and weights in the table are for the plates as first sliced; no job has been sliced
  from the changed model, which is 2 mm taller.

## Result (2026-12-28)

Both plates printed. The owner fitted the rings and tried it: too much friction. The plungers go
down and stay there, and are hard to pull back up. So the first rings (0.25 mm squeeze, two a
plunger, a fit copied from the vacuum pump's untried second revision) are too tight for a press
worked by hand.

Second rings, job `tpu-rings2` (`plate_rings2`, 0.4 h, 1.5 g, sliced for the X1C, unprinted when
written): two lighter grades, two of each for each bore. Grade a is 0.08 mm over the bore; grade b
is the bore's own size and has a small dimple in its top face. Both sit on the groove's root
unstretched. Try one ring a plunger first, grade a, with a little silicone grease; go to grade b
if it still sticks, or to two rings if it leaks.

Pulling a plunger up is not something the press needs: with water in it, a plunger rises when the
other one is pushed. The pads give little to grip for pulling.

## Second result (2027-01-01)

The fine body (`rigid-fine/`, 0.12 mm layers, ironed tops) printed on the X2D and was tried with
the lighter rings. The owner: less friction, which is better, but it leaks at the foot of a
barrel. What the model and the slice show down there:

- The wells' floor was at the height of the base plate's top (z = 4), so the layer joint under
  the barrels' feet ran from the water to the open air in 4 to 7.6 mm.
- The channel's roof was the only bridge in the print (one layer, at z = 8.12 in the slice).
- Between z = 4 and 8 the feet and the channel block are five wall loops and then infill at
  100 %, and the seams are aligned: one line of seams up each well.

Changed in `press.coscad`, unprinted: the wells' floor is 2 mm above the base plate's top, so the
joint where the plate ends and the barrels begin passes under solid floor; each barrel has a 3 mm
sloped collar at its foot; the channel has a peaked roof. Everything above the base is 2 mm
higher. Worth trying in the next slice: wall loops raised until the feet are all walls (10), the
seam set to random, and 2 to 4 % more flow.

The small plunger is closed from this date, at the owner's request: no bleed hole, no plug.

## Putting it together

1. Stretch two rings over each crown into the grooves. A little silicone grease or dish soap on
   them helps a lot.
2. Push the large plunger into its bore, down to the ledge. The air leaves through the channel.
3. Fill the small bore with water to the brim, so a little spills as the plunger's ring goes in:
   the small plunger is closed, and any air under it stays there.
4. Push the small plunger down: the large one rises.

Take it apart over a sink.

## Limits

- Printed walls and printed rings are not promised to be watertight: expect it to weep, and a
  slow leak past the rings lets the large plunger sink under load.
- Any air left under the plungers makes it springy, since air compresses and water does not.
- Nothing stops the large plunger at the top. If the press holds more water than its stroke, a
  full push of the small plunger can lift the large one out of its bore.
- This is a hand demonstration. Keep the push to what a thumb gives.
