# Support removal warnings

22 December 2026. [Issue #53](https://github.com/hyperswine/coscad/issues/53)
describes a rail that printed with support inside its bed-facing T-slot.
Coverage alone could not tell the operator how to get the support out.

## Intent and limits

Use the placed mesh so the warning is available before slicing. Treat a
support as an intact plug for this check. Report a possible obstruction
and candidate exits. Retain exit 0 on a successful analysis. Support can
break apart, and a slicer can bridge a roof or leave it empty.

For each body, take the largest 64 connected flat underside patches above
0.8 mm, ignoring areas below 4 mm². Use an interior triangle centroid and
the longest boundary edge to align a vertical section to each patch. Measure
the air gap down to the next surface or the bed. At 16 heights and 0.1 mm
from the bottom, require walls on both sides. This avoids reporting a
simple eave. Compare a pocket at least 2 mm wide with the narrowest opening
below it. A loss of at least 0.6 mm and 10% flags a bed-facing pocket.
Above a part floor, require obstruction at both ends and above the centre.
The reported centre is a point in the sampled section, in mesh coordinates.

At the widest level check three parallel rays in each direction along the
channel. An open end can still leave a long, awkward extraction. The
suggestion gives the user that direction. Testing a handful of sections
costs less than sweeping a guessed support mesh through every body. Sloped
roofs, curved paths, thin obstructions, diagonal escape paths, tool
access, actual breakaway strength and the slicer's detailed support shape
remain outside this approximation. Use the sliced coverage fields alongside
this geometry warning.

The public `Body` record stays compatible. `bodyFlags` and `printCheckReport`
accept summaries alone. The file-based commands retain the associated
triangles for this additional spatial check.

## Checks

An open T-slot, a rotated and translated slot and a closed-end slot exercise
the exit count. Straight walls, an upward opening and a free overhang are
controls. On the 250 mm span rail in its diagonal plate position the check
found one 11 mm pocket, 6.2 mm opening, 6 mm depth, and one possible exit
toward negative X and positive Y. The standing 200 mm span variant gave
no pocket warning. These are geometric observations only.

## Update on 23 December 2026

[Support pockets in automatic print orientation](2026-12-23-POCKET-ORIENTATION-INTENT.md)
extends the flat-roof check to sloped roofs, describes the extra probes and
shows how `next` uses the result. The regression suite covers 15 placements
of the same extrusion, 36 sloped slots and five negative controls.
