
**Owed:** the seven wall widths of the temperature tower (middle of each band, bottom to top). The
owner had nothing to measure with on 2026-12-22; no flow ratio can be chosen until they are taken.

## Wing frame at 230 C (2026-12-24)

[wing-section/wing.coscad](wing-section/wing.coscad): 100 mm of a 120 mm chord flat-bottomed wing
as a bare frame: five 1.2 mm ribs with lightening holes, two 1.6 mm spars, leading- and
trailing-edge strips. It lies on its flat underside, so nothing needs support.

![wing frame](wing-section/wing_asm.png)

Sent to the A1 (AMS slot 2) at 230 C, the fourth band of the temperature tower, which the owner
chose. Flow is 1.0 as on the tower: the tower's wall widths were never measured, so if 230 C does
foam, this print is over-filled and the walls come out wider than drawn. Slice: 1.18 h, 14.6 g by
the preset's density.

### Skinned wing (2026-12-24)

[wing-section/wing-skinned.coscad](wing-section/wing-skinned.coscad): the same frame with a skin,
0.6 mm over the top and 0.4 mm on the bed side, and seven ribs so the top skin bridges 15 mm from
rib to rib. It prints lying on its flat underside, so the top skin is laid over air between the
ribs and spars: expect a rough inside face and perhaps sag between ribs, more so if the filament
foams. `wing-section/skinned`: A1, 230 C, flow 1.0, 2.1 h, 28.7 g by the preset's density.

![skinned wing](wing-section/wing-skinned_asm.png)

Printed on the A1 on 2026-12-24. It was hard to take off the smooth cool plate: the whole flat
underside skin sits on the bed as one unbroken face. Owner's note for next time: keep large continuous
contact off the A1's plate, for example by printing the wing on its side.

**Wing frame result (owner, 2026-12-25):** quite strong when squeezed, but it broke quite easily
when bent further. Expected of this frame and material: with no skin the two spars carry all the
bending, each a 1.6 mm wall at most 13.5 mm tall, and foamed PLA is weaker and more brittle than
solid PLA; the sharp corners where ribs meet spars start the cracks. Where it broke was not noted.
A skin is what gives a wing its bending and twisting stiffness, so the skinned one should be
much better; its flow and layer bonding at 230 C are still unmeasured.
