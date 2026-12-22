# Long tweezers (2026-11-28)

310 mm PLA tweezers for picking things up about 25 cm away and for pinching a cloth around a lead
screw. Printed flat along the bed diagonal (241 mm square footprint), so the arms flex in the bed
plane and the bending stress runs along the extruded lines.

![design](preview.png)

- **Spring** (root to 100 mm): 4.7 mm wide, 12 mm tall, sets the closing force.
- **Beam** (100 to 285 mm): Warren truss tapering 14 to 7 mm, stiff so finger force reaches the tips.
- **Pads** 104-164 mm, ribbed. **Jaws** 285-310 mm with interleaved teeth; 26 mm apart at rest.
- Arms are unstressed when open (no creep at rest).

`sol design.sol` writes the models. From the repository root,
`cofab slice long-tweezers --printer x1c|a1|p1s|x2d` slices and
`cofab send long-tweezers --printer P --dry-run` checks the printer; the process
settings and the stress report the slice requires are in `print.json` ([docs/2026-11-30-PRINT-DRIVER.md](../../docs/2026-11-30-PRINT-DRIVER.md)).

## FEA (one arm, unit loads, superposed: `analysis.sol`, results in `fea/operating-points.txt`)

`fea.coscad` holds the three unit-load cases (close, tip, side); one
`coscad stress fea.coscad -o fea/cases.json --full` solves them on one mesh, then `sol analysis.sol`.

| pinch at jaws | finger force | peak von Mises | safety (50 MPa) |
|---|---|---|---|
| 0 N (touching) | 2.9 N | 7.2 MPa | 6.9 |
| 3 N | 12.0 N | 11.1 MPa | 4.5 |
| 5 N | 18.1 N | 13.8 MPa | 3.6 |

Each extra newton on the pads adds 0.33 N at the jaw. Sideways (z) flex is 3.1 mm per N at the jaw
(5.0 mm/N for the earlier 10 mm tall arms, `fea/h10/`). Linear small-strain model: fatigue, creep and
large deflection are not modelled.

## Outcome (owner, 2026-11-28)

Printed well on the X2D in black SUNLU PLA+ (2.08 h, 61 g, mouse ears, 10 min fan cool-down). It
has a decent balance of rigidity and flex and does not deform permanently. Next version: slightly
more rigid arms, with a zig-zag compression spring whose parameters set the pushing and restoring force.

## Left in a car (owner, 2026-12-12)

The tweezers printed in black SUNLU PLA+ 2.0 were left in a parked car, and the tips bent a long
way: the arms now curve apart and no longer close straight
([photo](photos-20261212/car-bent-tips.jpg), [second photo](photos-20261212/car-straight.jpg)).
The owner's reading is that the cabin went past the PLA's glass transition (about 60 C), so the
sprung arms relaxed. The cabin temperature was not measured. A PETG copy has not been tried.

**2026-12-18 (owner):** moved to a cooler, shaded place inside the car, the tweezers went back to their
normal shape after a while. So the bend was not permanent: PLA warmed with no load on it tends to
return to the shape it was printed in. It is still the wrong material for a part kept in a car.
