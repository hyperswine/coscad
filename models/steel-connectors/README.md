# Stainless steel connectors (2026-12-24)

Small parts to have printed in stainless steel (316L, laser powder bed) by an outside service,
"just to see if it works": two vacuum parts and two moving-joint parts for the two-cylinder engine.
Drawn and exported.

**Ordered 2026-12-24 (owner):** the KF16 stub and blank, stainless steel SLM, A$20 in total, on the
slower Global Direct delivery. The two engine bolts were not ordered. Not yet received.

![parts](parts_asm.png)

(Left to right: the stub cut in half to show its bore, the stub, the blank, the short bolt, the long
crank-pin bolt; in front, the PETG gauge plate.)

## Files to upload (`stl/`)

| file | what | size (mm) | volume (cm3) |
|---|---|---|---:|
| `kf16-stub.stl` | KF16 flange necking down to a 6 mm tube, 4 mm bore | 30 across x 45 | 3.87 |
| `kf16-blank.stl` | KF16 blanking flange | 30 across x 6.84 | 2.51 |
| `engine-bolt.stl` | the engine's short shoulder bolt (piston pin) | 19 x 16.5 x 22.9 | 2.53 |
| `engine-pin_bolt.stl` | the engine's long shoulder bolt (crank pin) | 19 x 16.5 x 30.1 | 3.09 |

Rebuild: `kf16.coscad` with `main = stub` or `main = blank`; the bolts are
`../two-cylinder-engine/engine.coscad` with `main = bolt` or `main = pin_bolt`, unchanged.

Price: the stub and blank came to A$20 for the two (2026-12-24). Written before that order:
no stainless quote yet. The titanium and aluminium quotes in the owner's outsourced-parts
notes had a floor of about A$8 a part and A$1.64 to A$3.35 per cm3, so each of these is probably
A$8 to A$13; that is a guess until a 316L quote says otherwise.

## Vacuum parts ([kf16.coscad](kf16.coscad))

Both carry a KF16 (ISO-KF NW16) flange, to clamp against a bought KF16 port with a bought
centring ring and clamp.

The exported STLs use **finished dimensions**. The Ø30 flange has a 3 mm rim
and a 15° clamp taper. Both centring recesses are Ø17.30 mm, midway through
the 17.20–17.40 mm range in [ISO 2861:2020, figure 2 and table 1](https://cdn.standards.iteh.ai/samples/79409/1225ca6f632b456b9c26ffdd81771b45/ISO-2861-2020.pdf#page=7).
The stub has a 5 mm recess and a 45° transition to the 16 mm bore. The blank
has a 4.50 mm recess and a 2.34 mm floor.

Both profiles use 180 facets per revolution. The exported recesses measure
17.297 mm across flats. A centred Ø17.00 mm pilot clears each by 0.149 mm
radially. Both also passed a simulated Ø17.20 mm gauge to a depth of 2.5 mm.

**Optional machining stock.** For example, setting `main = stubWithStock 0.20`
or `main = blankWithStock 0.20` adds 0.20 mm to the sealing face and leaves
0.20 mm radially for boring (Ø16.90 mm) and turning the stub tube (Ø6.40 mm).
The clamp taper and through bore stay fixed. Confirm the allowance with the
supplier and export stock variants under separate filenames. Machine them
to the finished dimensions before assembly.

Check the finished 3.00 ± 0.05 mm rim after facing. Inspect the O-ring land
and tube finish, then try the actual centring ring and clamp. Leak-test the
blank first, then the stub with its fitting. Mesh checks cannot establish
vacuum performance or rule out porosity in printed 316L.

## Engine parts and the gauge ([gauge.coscad](gauge.coscad))

The two bolts are the two-cylinder engine's own, exported unchanged, so they should drop into the
printed engine: the shoulder is the pivot a rod turns on, the thread screws into a piston or the
crank. They test a steel pin running in a printed eye and a steel thread in a printed tap.

The engine's clearances (0.15 mm on the shoulder's radius, 0.35 mm on the thread's) were set for
printed plastic bolts. Printed steel comes out rough and typically 0.1 to 0.2 mm off size, so the
`gauge` job is a PETG plate to try the steel bolts in first:

- front row, plain holes for the 10 mm shoulder: 10.1, 10.2, 10.3 (the engine's eye), 10.4, 10.6 mm,
  left to right from the notched corner;
- back row, threaded holes cut 0.25, 0.35 (the engine's tap) and 0.45 mm oversize on the radius.

Job `gauge`: X2D, PETG, 0.69 h, 14.7 g. Sliced, not sent. In the model, the bolt's thread goes
into the middle tapped hole with no overlap.

Rough steel will also wear a plastic eye faster than a plastic pin does: polishing the shoulder
(a drill and fine paper) is worth doing before running it.
