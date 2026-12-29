# Pascal press

A small water-filled press that shows Pascal's principle: pressure put on a confined liquid is the
same everywhere in it. Two cylinders stand on one PETG body and are joined at the bottom. Push the
small plunger down and the large one rises, with more force and less travel.

![The press](preview.png)
![Cut through both bores](section.png)

Designed and printed 2026-12-28. **First trial: the rings grip too hard** (see Result).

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
| `body` | PETG | base, two barrels (3.6 mm walls), a well under each bore, a 4 x 4 mm channel between the wells |
| `plunger_l`, `plunger_s` | PETG | crown with two ring grooves, a stem that slides in the bore, a pad on top |
| `ring` (two a plunger) | TPU 95A | 2 mm round section, squeezed 0.25 mm between the groove and the bore |
| `plug` | TPU 95A | closes the bleed hole through the small plunger |

Each bore stops on a ledge above its well, so a plunger lands on the ledge and its rings never
cross the channel's mouth. The small plunger has a 2.2 mm hole down its middle to let air out.

Fits, taken from the piston vacuum pump's second revision (its rings were not reported on when
this was written): stem 0.3 under the bore radially, groove root 1.75 under the bore for a 2 mm
ring, ring 0.05 under the root inside and 0.2 over the bore outside.

## Printing

| job | plate | printer it was sliced for | time | filament |
|---|---|---|---|---|
| `rigid/` | `plate_rigid`: body and both plungers | X2D, PETG | 2.3 h | 70 g |
| `tpu/` | `plate_tpu`: six rings, two plugs, two posts | X1C, TPU 95A | 0.7 h | 5 g |

- No supports. The channel's roof is a 4 mm bridge. The plungers print pad down: each groove has
  a 45 degree cone on the side that would otherwise overhang.
- The rigid job is five walls and solid, so the barrels hold water.
- The TPU plate has three rings of each size (one spare) and two plugs. The two round posts are
  to be thrown away: they only give the plugs' thin stems time to cool between layers.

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

## Putting it together

1. Stretch two rings over each crown into the grooves. A little silicone grease or dish soap on
   them helps a lot.
2. Push the large plunger into its bore, down to the ledge. The air leaves through the channel.
3. Fill the small bore with water to the brim.
4. Start the small plunger into its bore with the bleed hole open. Push until water, not air,
   comes out of the hole, then press the plug in.
5. Push the small plunger down: the large one rises.

To take it apart over a sink, pull the plug first.

## Limits

- Printed walls and printed rings are not promised to be watertight: expect it to weep, and a
  slow leak past the rings lets the large plunger sink under load.
- Any air left under the plungers makes it springy, since air compresses and water does not.
- Nothing stops the large plunger at the top. If the press holds more water than its stroke, a
  full push of the small plunger can lift the large one out of its bore.
- This is a hand demonstration. Keep the push to what a thumb gives.
