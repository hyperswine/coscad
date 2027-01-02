# Rail quick lock

A carriage that slides on a 2020 rail and locks where it is by pressing one lever down. Drawn
2027-01-02. **Unprinted: every fit below is taken from other prints, none is proven here.** Stress and motion
checks were run and changed the drawing (see Checks run).

![Locked: lever down along the rail](locked.png)
![Unlocked: lever up](unlocked.png)

## How it works

The carriage is a square sleeve around the rail, split down one side. Two ears stand out beside
the split. One M5 screw goes down through both ears, and its lock nut sits in a hex pocket under
the lower ear, so the screw and nut stay on the carriage for good.

On top of the screw is a cam lever, the kind on a bicycle seat post. The screw's head rests on a
barrel, the barrel turns in the lever's two cheeks, and the cheeks are circles drawn 1.69 mm off
the barrel's centre.

- **Lever up:** the cheeks stand 1.3 mm off the ear. The split is open and the sleeve slides.
- **Lever down:** the cheeks push the ear 1.3 mm towards the screw's head. The split closes and the
  sleeve grips the rail.

The cam is tightest when the lever is still 12 degrees above level. Pressing it level takes it
0.04 mm past that point, so the squeeze holds the lever down instead of lifting it.

## Parts

One source, `lock.coscad`. `main` is the lock on a 150 mm rail with the lever down, `open` the
same with the lever up, `plate_parts` the three printed parts as they print.

| part | what it is | prints |
|---|---|---|
| `sleeve` | 40 mm long; 5 mm walls on top, bottom and the split side, 3.5 mm on the side that bends; ears 6.5 mm thick, 3 mm apart | standing on an end: one outline on every layer |
| `lever` | two 4.5 mm cheeks 9.4 mm apart; a 72 mm handle, 12.5 mm deep at the fork and 7 at the hand | top face down: the fork opens upwards, no support |
| `barrel` | 12 mm round, 18.4 mm long, a flat for the screw's head | lying on its flat |

Bought: one M5 x 40 socket head screw and one M5 lock nut.

The job in `parts/` is all three on one plate in PETG, four walls, solid: 1.7 h and 51 g sliced
for the X2D. `parts-p1s/` is the same plate for the P1S (0.6 mm nozzle) in PLA: 1.6 h and 52 g.
The model was sized for PETG; PLA is stiffer and less forgiving where the sleeve bends.

## Fits

| where | clearance | taken from |
|---|---|---|
| sleeve on the rail | 0.2 a side | between the two proven fits: 0.15 (turning bore) and 0.25 (sliding dovetail) |
| barrel in the cheeks | 0.15 radial | the rotating bore in `gt2-belt-crank` |
| screw holes | 0.3 radial | 0.6 was proven there; tighter here so the screw stays square |
| nut pocket | 0.2 a flat | the hex socket in `gt2-belt-crank` |

## Putting it together

1. Press the lock nut into the pocket under the lower ear.
2. Put the barrel between the lever's cheeks, flat side away from the handle's underside (the
   flat faces up when the lever is down).
3. Screw down through the barrel and both ears into the nut.
4. Slide the sleeve on the rail. With the lever down, turn the screw until the sleeve will not
   move by hand. Lift the lever: it should now slide with a light drag. Half a turn of the screw
   is 0.4 mm, so the setting is fine-grained.




## Checks run (2027-01-02)

Both the stress and the motion study changed the drawing. Neither has contact between parts,
friction or printed-layer effects in it, so the numbers are for sizing, not a promise.

### Motion: `coscad motion swing.assemble --view -o swing.json`

The lever is swung from down to up about the barrel, which stays where the screw holds it.

| lever above level | cam's distance from the ear |
|---|---|
| 0° (down) | touching |
| 12° | 0.04 mm into it: the tightest point |
| 24° | touching again |
| 40° | 0.16 mm clear |
| 60° | 0.52 mm |
| 90° (up) | 1.30 mm |

- The study reports a collision between 2° and 22°, and that is the intended squeeze over the
  tightest point: the parts are rigid in the study, the real ear gives.
- No other pair touches anywhere in the swing. The closest are the lever's cheeks and the
  screw's head, 0.46 mm a side.
- The first drawing failed this check: its tightest point was 14° *past* level, so the lever
  was never over centre and could have crept up. The cam's centre was moved.

### Stress: `coscad stress`, PETG, 1 mm cells

The loads: 150 N in the screw, which needs about 15 N on the end of the lever (friction 0.3 at
the cam and the barrel).

| part and case | result |
|---|---|
| sleeve, split closing freely, 10 N on the ears | ears close 0.40 mm, the faces on the rail 0.17 mm; peak 9 MPa at the bending side |
| sleeve locked (top and bottom held), 150 N on the ears | 19 MPa at the inside corner by the split; ears close 0.49 mm more |
| lever, 15 N on the tip | 18 MPa where the handle leaves the fork, tip moves 0.65 mm; safety factor 2.6 |
| barrel, 150 N on the flat | 6 MPa; safety factor 7.6 |

![Sleeve locked, 150 N](stress-sleeve.png)
![Lever, 15 N on the tip](stress-lever.png)

- The sleeve's locked case reports 47 MPa at the rim of the screw hole. That is where the run
  puts the whole load; the cheeks really bear along two lines beside it. The 19 MPa is the peak
  away from that rim.
- The run's across-layer figures assume layers stacked along z. The sleeve prints standing on an
  end, so its layers are stacked along the rail and these stresses run within each layer.
- By hand, the top wall bends under the ears' prying: 150 N x 15.2 mm on a 40 x 5 mm section is
  14 MPa.
- What it changed: the walls were 3.5 mm and the sleeve 30 mm long (the same sum gave 69 MPa at
  300 N); the handle was 7 mm deep all the way and showed 65 MPa at the fork with 30 N on the
  tip.
- The stress study files are not kept: each was `lock.coscad` with `main` set to one part and
  the support and load lines of the case added.

### Travel budget

From the two sleeve cases, the ears have to close about 0.95 mm to bring the sleeve onto the
rail (0.2 mm a side, and the ears move 2.4 times as far as the faces), then about 0.5 mm more
to reach 150 N: 1.45 mm in all. The cam gives 1.3 mm, so with the lever up the sleeve is left
with about 0.17 mm a side: it slides freely, and a little more on the screw adds drag. The
first drawing (0.25 mm a side, 1 mm of throw, a 2 mm split) could not have locked from a free
slide at all.

At 150 N in the screw the rail is pinched with about 250 N on each of two faces, which should
hold about 150 N along the rail if the friction is 0.3.

## What is not known

- Whether the travel budget above is right on a printed part. If the sleeve cannot both slide
  and lock at one screw setting, the throw (`cam_x`, `cam_z`) is the number to change.
- How hard it really holds along the rail: the 150 N above rests on an assumed friction of 0.3.
- Nothing stops the lever going past level; it is meant to end where the hand leaves it.
- The cheeks rub PETG on PETG on the ear. A drop of grease there will help.
- The sleeve's top is a plain flat face: it has no holes yet for fixing anything to it.

## Replaying the preload estimate

Run `coscad run models/rail-quick-lock/preload.analysis` from the repository root.
The reference assembly supplies dimensions from `lock.coscad`. The study uses
the PETG stress cases above as two linear slopes, 10/0.40 and 150/0.49 N/mm.
The example assumes 0.15 mm of screw closure with the lever up.

| Position | Total closure | Force during take-up | Additional force after seating | Screw force |
|---|---:|---:|---:|---:|
| Open | 0.150 mm | 3.75 N | 0 N | 3.75 N |
| Locked | 1.452 mm | 23.53 N | 156.37 N | 179.90 N |

At 0.2 mm clearance per side the sleeve seats after 0.40 × (2 × 0.2) / 0.17 =
0.941 mm of ear travel. The cam adds 1.302 mm to the screw setting. The earlier
150 N sizing calculation used the supported case alone. This estimate carries
the free sleeve load through seating and treats the supported case as the
incremental stiffness. Both assumptions need a measured force–travel curve.
The 3.75 N open load bends the sleeve while it still clears the rail.
The report's `contact_n` (0 N open, 156.37 N locked) is the part after seating, and is
what a `friction` line would take from these preloads.
Rail reactions, axial holding force and the over-centre peak remain unverified.
