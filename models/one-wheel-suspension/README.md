# One-wheel suspension and test track (2026-12-23, drawn and sliced, not printed)

A push toy for seeing a suspension work: one wheel in a fork, the fork's stem sliding in a sleeve
under a handle, a TPU spring between them, and a bumpy track to push it along. No bought hardware.

![assembled](suspension_asm.png)
![track](terrain_asm.png)

## Parts ([suspension.coscad](suspension.coscad))

| part | material | what it is |
|---|---|---|
| tyre | TPU 95A | 44 mm across, 17 wide, 16 grooves, after [../tpu-tyre](../tpu-tyre/README.md). A lip on each side reaches in to r 16, so it holds the rim like a sock. Bore r 18 on an r 18.5 rim (2.8 % stretch) |
| spring | TPU 95A | two rings joined by eight bowed leaves (1.6 thick, 5 wide), 30 mm free height |
| rim | PLA | 14 wide, chamfered under the tyre's lips, boss on one side, 8.3 bore |
| washer | PLA | 1.8 mm spacer for the rim's other side |
| fork | PLA | one flat profile 16 thick: two arms, crown, 16 x 12 stem with a pin hole. Prints lying down |
| seat | PLA | plate on the crown for the spring to stand on |
| body | PLA | 30 mm sleeve (0.3 mm clearance a side) under a 100 mm handle. Prints handle down |
| axle, pin | PLA | 8 mm and 4 mm bars with a flat, printed lying down, push fit in the fork |

Assembly: stretch the tyre onto the rim; rim and washer into the fork, axle through; seat and
spring over the stem; body over the stem; press it down 1 mm and push the pin through the stem.

## Build plan

[one-wheel-suspension.assemble](one-wheel-suspension.assemble) is the plan `coscad plan` orders:
six steps, one flip. The manual shows it at
https://manual.cswine.cloud/builds/one-wheel-suspension/index.html. Its part files are written by
`scripts/build-manual.sol` from `suspension.coscad` (table in `scripts/manual-parts.sol`). The
wheel is one unit there ([wheel.assemble](wheel.assemble)): the washer sits inside the tyre's lip,
so it cannot follow the wheel into the fork and goes in on the rim.

## Checked

- `coscad check suspension.assemble`: the only overlaps are the tyre's stretch on the rim (meant)
  and 0.3 mm3 where the drawn spring touches the body.
- `coscad stress fea/spring.coscad` (TPU at 30 MPa, cell 0.75, so a leaf is two cells thick):
  4 N gives 1.25 mm, about 3.2 N/mm; peak 1.2 MPa. A 10 N push should move it about 3 mm.
  Travel before the leaves fold is not worked out.

Not checked: every fit is new (stem in sleeve, axle and pin push fits, tyre lips over the rim).

## Track ([terrain.coscad](terrain.coscad))

240 x 46 mm, 6 mm deck with 3 mm kerbs, 40 mm between them. Along it: two speed bumps (3 and
5 mm), a washboard (six 1.5 mm ripples), a ramp to a 4 mm ledge with a sharp drop, a round
pothole and a trench (3 mm deep), then cobbles (2 mm).

## Print jobs

| job | printer | time | filament | result |
|---|---|---|---|---|
| `print-tpu` (tyre, spring) | X1C, TPU 95A, 230 C | 1.61 h | 15.5 g | sent 2026-12-23 |
| `print-pla-x2d` (seven frame parts) | X2D, PLA Pure, external spool | 3.57 h | 58.3 g | sent 2026-12-23, printer reports finished |
| `print-terrain` | P1S, black SUNLU PLA+ | 1.36 h | 40.6 g | **failed**: spaghetti after the first few flat layers |
| `print-terrain-x2d` (`trackY`) | X2D, PLA Pure, external spool | 2.31 h | 45.2 g | sent 2026-12-23 |
| `print-pla` (frame parts for the P1S) | P1S | 1.82 h | 56.4 g | sliced, not sent |

The P1S failure is the printer, not the slab: the owner reports it has been unreliable since a
noise fault that lubricating its lower belts only partly cured. On the X2D the track runs along y
(`trackY`), because the external spool feeds the right nozzle and that nozzle cannot reach the
bed's left edge.

## First assembly (owner, 2026-12-23): the axle is too tight

Printed on the X2D in PLA Pure, the r 4.0 axle had too much friction in its holes (fork r 4.05,
rim r 4.15): it did not go in on the first few tries and only went in when pushed harder.
`print-axle-trial` holds two thinner axles to try, r 3.9 and r 3.8 (the 3.8 one has a notch near
one end): 0.24 h, 2.4 g on the X2D. Sliced, not sent. The one that fits becomes `axle`.

## Tyre rev 2: one easy side (2026-12-23)

The first tyre was too hard to get onto the rim (owner): both lips reached in to r 16 and each
had to stretch 2.5 mm to pass the r 18.5 rim. Rev 2 keeps the full lip on the bed side and gives
the other side a flared mouth (r 18.6) and a small bead at r 17.5: 1 mm of stretch to go on, and
the bead then sits 1 mm inside the rim's edge. Put it on mouth first; the full lip ends against
the rim's far face. `print-tyre-rev2`: the tyre alone on the X1C, 1.14 h, 10.9 g. Sliced, not sent.
Untried: whether the small bead holds the tyre on sideways under load.

## First build works (owner, 2026-12-23)

Assembled without the tyre (rev 1 would not go on): held by the handle and rolled around on the
bare rim, it rolls; knocked down onto the desk, the spring takes the hit and returns. So the stem
slides in the sleeve, the pin holds the body on, and the TPU lantern spring works as a suspension
spring. Not measured: travel and rate. Still to try: with a tyre, and along the track.

## Reprints work; a spoked wheel (2026-12-24)

Owner: the rev 2 tyre and the thinner axles printed and work. The tyre is still a bit hard to get
on but goes on with repeated tries, clearly easier than rev 1. Which axle (r 3.9 or r 3.8) is in
use is not recorded yet.

`spokeWheel` is a spoked wheel for the same tyre: the rim's outside unchanged, a 3 mm rim band,
the same hub boss and bore, six flat spokes 3 mm thick across the 14 mm width. It replaces `rim`
in the fork with the same gaps (`coscad check`). `print-spoke-wheel`: X2D, PLA Pure, 0.68 h,
9.3 g (the solid rim's plate share was about the same; this is 4 walls, 25 % infill). Sliced, not
sent. No stress run: a toy's wheel load is a few newtons.

![spoked wheel and tyre](spoke-wheel_asm.png)

## Axle settled, track result, ironing (owner, 2026-12-24)

- Both thinner axles fit; the r 3.9 one is in use and is now `axle`. Rough surfaces in the holes
  and on the axle give enough friction to hold it.
- The track printed very well on the X2D. The cobbles show surface marks, like spirals near the
  top of each dome: these are the 0.2 mm layer steps of a shallow dome, each a small ring.
- Two re-slices with ironing on every top surface (`ironing_type: top`), X2D, PLA Pure, neither
  sent: `print-terrain-iron` at 0.2 mm layers (2.89 h, 45.4 g) and `print-terrain-iron-fine` at
  0.12 mm layers (3.96 h, 45.7 g). Ironing flattens flat tops (deck, ledge, each step's ring); it
  does not remove the steps themselves, which finer layers shrink.

## Spring rev 2: no overhang past 45 degrees (2026-12-24)

Owner: the rev 1 spring printed and works, but the top came out with loose strands of filament
under the top ring, between the leaves. Cause: the top ring was a flat band (r 10.5 to 14 at z 27)
and the leaves met it only at its outer 0.5 mm, so 252 mm2 of flat underside was laid over air.

Rev 2 replaces the top ring with a collar. Its underside is a 44 degree cone that starts on the
leaves at z 23.7 and closes in to the bore at z 29, and between leaves a 43 degree arch is cut
under it, so the collar grows sideways off each leaf's flanks. Both are a little inside 45 on
purpose: drawn at exactly 45, rounding put some faces over the limit. Measured on the mesh, the
steepest down-facing face leans 43.8 degrees from upright (rev 1: 252 mm2 flat), and the slice
reports no overhang. Free height, bore (r 10.5), bottom ring and leaves are unchanged; the top
face is r 10.5 to 14.5.

![spring rev 2](spring-rev2_asm.png)

- One body; in the assembly it sits as before (`coscad check`: the same 0.3 mm3 touch on the body).
- `coscad stress fea/spring.coscad`, 4 N: 1.28 mm (rev 1: 1.25 mm), about 3.1 N/mm, so the rate
  is unchanged. Peak 1.4 MPa, where a leaf enters the collar.
- `print-spring-rev2`: the spring alone, X1C, TPU 95A, 0.81 h, 4.7 g. Sent 2026-12-24.

**Ironed track result (owner, 2026-12-24).** `print-terrain-iron-fine` (0.12 mm layers, ironed
tops) printed on the X2D. The top surfaces improved only a little and the bumpy spirals are still
there. Ironing only touches flat tops, so the bumps on the sloped spiral are layer steps and are
not something it can remove.
