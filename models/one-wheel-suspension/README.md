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
