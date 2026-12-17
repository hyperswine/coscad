# Stress analysis of the printed joints and PETG bolts (2026-12-17)

`coscad stress` on every joint in `../joint-sampler`, `../server-1u/joint-coupon` and
`../server-1u/v2`, and on the five bolts of `../petg-bolt-test`. Each case file here is the part (or a
piece of it), its clamp, its load and its mesh. All PETG (E 2100 MPa; datasheet strength 45 MPa
in plane, 32 MPa across layers), drawn as printed, so layers are along z.

## How to read it

- The solver is linear, so stress scales with load. "Breaks at" is the load that brings the
  highest stress up to the material's strength, in plane or across layers, whichever comes first.
  Above that, PETG first yields (whitens, takes a set) and then cracks; a linear model can't follow
  that, so read the figure as **where damage starts**, not where it parts.
- For joints that are bent to go together (pins, tabs, clip), the force is set by the deflection
  the fit needs. "SF" is strength ÷ the stress at that deflection: under 1 means the datasheet
  strength is passed locally.
- Each case ran on two grid-aligned meshes (cell sizes below); both results are given. Where
  they differ a lot, the peak is at a sharp inside corner, which a linear model never settles. In
  a print those corners are rounded by the nozzle, so the truth is nearer the coarser figure.
- The stress right at a loaded face is skipped: the load is spread evenly there, which no real
  contact does.
- **Calibration from the real prints:** joints this predicts at SF 0.6 to 1.15 at install all went
  together without cracking: the original snap pin (0.72 to 0.78), the 0.4 lid tab (1.05 to 1.15),
  the 0.6 lid tab (about 0.7) and the C-clip (0.6). PETG gives a little; one push past SF 1 is not
  a break. Below about 0.6 is untested ground.

## Joints that bend to go together

| joint | deflection to fit | force | SF at install | overload | SF there |
|---|---:|---:|---:|---|---:|
| Snap pin, original (barb r3.55) | 0.35 | 15 to 16 N | 0.72 to 0.78 | prongs squeezed shut (1.0) | 0.25 to 0.27 |
| Snap pin rev 2, `snap_pin_055` | 0.55 | about 18 N | 0.52 to 0.57 | prongs squeezed shut (1.2) | 0.24 to 0.26 |
| Snap pin rev 2, `snap_pin_070` | 0.7 | 22 to 23 N | **0.41 to 0.45** | prongs squeezed shut (1.2) | 0.24 to 0.26 |
| Lid snap tab (0.4 bend) | 0.4 | 12 N a tab | 1.05 to 1.15 | pushed in until it meets the lip (1.3) | 0.32 to 0.35 |
| C-clip hinge (each lip 0.3) | 0.3 | 180 to 190 N, pushed square on | 0.60 to 0.61 | opened twice as far (0.6) | 0.30 |

- **Snap pins.** The stress peaks at the square end of the slot between the prongs. The new pins
  ask more of it than the original: `055` sits at the C-clip's level, which held; `070` is below
  anything printed so far and **may crack at the slot end going in**. Both are on the X1C now, so
  their result will say where the line is. Squeezing the prongs shut (pliers) will break any of them.
  Easing the slot end to a round would lower that peak.
- **Lid tabs** fit near the limit, at the tab's root. Lifting a lid takes about the force that
  deflects each tab 0.4 (the ridge is 45 degrees), about 12 N a tab, so roughly 50 N for a lid with
  four, plus friction.
- **The C-clip** would need about 180 N pushed square on along its full 23 mm. It went on by hand
  because a clip rolls on from one end, bending a short length at a time. It peaks where the ring
  meets the leaf.

## Joints that carry load once assembled

| joint, load | breaks at (coarse to fine mesh) | where | how it compares |
|---|---:|---|---|
| Snap pin pulled out (body) | 46 to 64 N | slot end | the barb's lip or the prongs camming in may give first; not modelled |
| Bayonet, halves pulled apart | 63 to 132 N (both pins) | pin root, where it meets the barrel | about 30 to 65 N a pin; the weakest held joint |
| Bowtie key, tiles pulled apart | 955 to 995 N | waist | strong |
| 1U seam dovetail, halves pulled apart | 516 to 817 N a tongue | tongue root on the wall | the slot's lips are not modelled and may go first |
| Shelf tenon, wedge driven | 719 to 1044 N of wedge pull | tenon root at the shoulder | a hammer tap is about 100 to 200 N: 4 to 10 times margin |
| Shelf tie splice, pulled apart | 1751 to 2363 N | tongue neck | the slot side not modelled |

## PETG bolts

Tension (a nut tightened, or a load hung on it) and bending (head held, a sideways push at the
thread tip, the hand test). The FEA peak is at the sharp step where the plain neck meets the
smaller thread root. "Section" is the same load on a plain rod of the thread's root diameter
(32 MPa across layers): the upper bound if that step were rounded.

| size | tension, FEA | tension, section | bending at the tip, FEA | bending, section |
|---|---:|---:|---:|---:|
| 6 | 107 to 135 N | 530 N | 6 to 9 N | 19 N |
| 8 | 166 to 215 N | 935 N | 13 to 16 N | 36 N |
| 10 | 420 to 560 N | 1650 N | 28 to 53 N | 70 N |
| 12 | 536 to 1047 N | 2560 N | 51 to 108 N | 135 N |
| 16 | about 1470 N (coarse only) | 4580 N | about 163 N (coarse only) | 257 N |

- Across layers governs every bolt in tension. Expect a clean break across a layer at the
  neck-to-thread step, not a stripped thread. The FEA can't model the thread stripping itself: the
  thread is only one to three cells deep.
- The 6 and 8 are the weak ones: a firm sideways push of 10 to 20 N on the tip can crack a 6.
- A short cone from the neck down to the thread root, in place of the square step, should lift
  the FEA figures toward the section ones.
- The 16's fine mesh exceeds the solver's 60,000-cell budget, so it has only the coarse result.

## Not covered

- The crush-rib press fit: the ribs are meant to deform permanently, which a linear model can't
  follow.
- Contact, friction and the push or pull to assemble a joint, beyond the bending above.
- The female sides of the dovetails and the splice, the bayonet collar and the bowtie tiles; and
  the 1U box itself under its contents.
- Real print strength. These are datasheet values; the PETG FEA coupon (`../petg-fea-coupon`) is
  printed but not yet measured.

## Running it

```
coscad stress pin-bend-055.coscad -o out.json --full
```

Each file's `cell=` is the coarse mesh, chosen so every clamped and loaded plane lies on a grid
line. The fine mesh was about 0.6 of it. Its runs, and the script that skips loaded faces and turns
the stress at one load into breaking loads, were kept outside the repository.
