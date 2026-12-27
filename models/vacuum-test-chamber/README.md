# Vacuum test chamber (2026-12-26)

A small closed chamber with a gauge port and a shut-off valve, and a TPU hose to the
[piston vacuum pump](../piston-vacuum-pump/README.md)'s inlet. It is for finding out how far the
pump pulls and how fast the vacuum leaks away. **Both beds were sent to print on 2026-12-26 (the body finished; outcomes not recorded here yet).
Nothing has been fitted together, so every fit and every seal is untried.** All of it is in [chamber.coscad](chamber.coscad).

![the chamber with its valve](preview.png)

| | |
|---|---|
| inside volume | 58 cm3: about 19 turns of the pump's 3.1 cm3 |
| size | 91 x 43 mm, 59 mm to the barb's tip, 80 mm to the valve's knob when open |
| PETG parts | body, bonnet, thumb screw |
| TPU 95A parts | diaphragm (1.2 mm), gauge washer, hose (150 mm, 6 mm bore) |
| gauge port | G 1/4 (1/4 inch BSP parallel) female, 12 mm deep |
| bought | the gauge |

## The gauge port is a guess

The gauge was not measured. G 1/4 is the usual thread on a 40 to 63 mm vacuum gauge (13.16 mm
across the thread, 19 threads to the inch). Measure yours before printing: for another thread change
`g_root`, `g_major` and `g_pitch`. The thread is finer than anything printed here so far (1.34 mm
pitch), so wrap the gauge's thread in PTFE tape and put the TPU washer under its shoulder. An
NPT (tapered) gauge will start in this hole but should not be forced.

## How the valve works

![cut through the middle](section.png)

It is a diaphragm valve, so no air path goes through a thread.

- A pocket in the top of the valve boss has a post in its middle. The hole in the post goes down to
  the chamber. The pocket itself leads through a channel to the hose barb.
- The TPU diaphragm lies over the pocket. The bonnet screws down on the boss and clamps the
  diaphragm's rim, which is the only seal.
- **Open:** the thumb screw is backed off and the diaphragm is flat, 1.5 mm above the post.
- **Shut:** half a turn of the thumb screw pushes the diaphragm's middle down onto the post.

The barb is the pump's own, with the same collar round its foot.

## Using it

1. Diaphragm on the boss, bonnet on hand tight, thumb screw in until it touches, then back half a turn.
2. Gauge in, with tape and the washer.
3. Hose from the chamber's barb to the pump's inlet barb (the one with the collar).
4. Pump and read the gauge. To see what leaks, shut the valve: if the needle then holds, the chamber
   is tight and the leak is in the pump or the hose; if it still falls, it is the chamber, the gauge
   thread or the valve seat.
5. To let the air back in, pull the hose off the pump and open the valve.

## Printing

Two jobs, both sent on 2026-12-26. The build plan is [vacuum-test-chamber.assemble](vacuum-test-chamber.assemble), on the manual's builds page.

| folder | plate | material | sliced as |
|---|---|---|---|
| `rigid/` | `plate_rigid`: body, bonnet, thumb screw | PETG, 5 walls, solid | X2D: 2.8 h, 90.9 g |
| `tpu/` | `plate_tpu`: hose, diaphragm, washer | TPU 95A, solid | X1C: 1.26 h, 12.8 g |

No supports. The slicer notes that the last 1 mm of the barb's tip prints faster than PETG's 12 s
a layer; it is the same barb as the pump's.

## What was checked, and what was not

- In the model, the bonnet, the thumb screw (open and shut) and the diaphragm do not overlap the
  body or each other once each thread is turned to where it meshes. Shut, the screw's nose goes
  1.5 mm into the flat diaphragm, which is the push that closes the seat.
- The cut picture shows both passages: post to chamber, and pocket to barb.

Not known until it is printed and tried:

- **Whether printed PETG holds a vacuum.** Five walls and solid infill are the best chance; a wipe of
  epoxy or varnish inside the gauge port and over the outside is the fallback.
- Whether the diaphragm stays up while pumping. The outside air pushes it towards the seat. By a
  flat-plate estimate with a guessed stiffness for printed TPU (30 MPa) it sags about 0.7 mm of the
  1.5 mm at a full vacuum. If the valve shuts itself, print the diaphragm thicker (`dia_t`).
- The 24 mm bonnet thread. Its form is the proven pitch-3 one (0.35 mm radial, 0.18 mm flank
  clearance) but it has not been printed at this diameter.
- The hose on the barbs: its ends are bored 6.4 mm for barbs of 6.6 to 7.8 mm.
- The hose prints lying flat, so its bore's roof is a 6 mm bridge in TPU.
