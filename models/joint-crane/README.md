# Joint crane (2026-12-17)

A working desk crane, about 190 mm tall with its boom at the middle angle, held together by printed joints
only: no bought screws, no glue. Add about 1 m of thin cord. It turns on its post, the boom locks at three
angles, and a ratchet holds the load. **Printed 2026-12-17 and 18; nothing assembled yet.**

![The crane](joint-crane_final.png)

Build plan: `joint-crane.assemble` (22 steps), on the manual site as `joint-crane`.

## The joints, and why each is where it is

| Joint | Where | Fit | Printed before? |
|---|---|---|---|
| Bayonet twist-lock | `holder` on `tool` | as `../joint-sampler` | yes, in PETG: works |
| Bolt and nut, size 8 | boom pivot, boom lock, pawl | pitch 3, r3.05 / 4.0; nut +0.35 radial, +0.18 flank | yes, in PLA and PETG |
| Bowtie key | `dock` to `base`, two | 0.15 | yes, in PETG: works |
| Wedged tenon | `hook` shank in `tool` | slot 0.3 each side, wedge 1 in 12 | the form yes, this size no |
| Crush ribs | `peg` in `boom`, `knob` in `crank` | three r0.6 ribs, 0.2 into the peg | 0.15 and 0.25 both work in PETG |
| Snap C-clip | `clip` on the `crank`'s groove | each lip springs 0.3, then 0.15 clear | new |
| D-shaft | `crank` in `drum` | 0.15 | new |
| Post and sleeve | `mast` on `base` | 0.2 radial | new size |

- **The bayonet** only locks while its halves are pulled apart. On a hook that is always: the load drops each
  pin 1.2 mm into a notch. Push the tool up and twist to change it.
- **The boom** pivots on one bolt and is held by a second through its tail, at 10, 30 or 50 degrees.
- **The pawl** hangs so that its own weight drops it into the ratchet. Lift the finger behind the mast to lower.
- **The dock** lengthens the base under the load, so the crane is hardest to tip where it works.

## Putting it together

The plan's pictures give the order. Besides them:

1. Press `knob` into `crank` and `peg` (through `pulley`) into `boom` on the table, before either goes on the mast.
2. Tie the cord through the drum's small hole before the drum goes in. It leaves over the top of the drum, goes
   over the pulley and down into the holder's roof, where a knot inside keeps it.
3. Leave the pawl's nut loose enough for the pawl to fall by itself.
4. From the handle's side, turn anticlockwise to lift.

## Files

- One `.coscad` for each part, drawn as it prints. `plan_boom`, `plan_crank` and `plan_clip` are stand-ins for the
  planner, which cannot crush a rib or spring a clip. `bolt_print` is the bolt with a 0.2 mm disc to hold it to the
  bed; peel it off.
- `crane-print.assemble`: every part but the bolts and nuts. `crane-threads.assemble`: those, as their own print,
  because one small standing part that comes loose can cost a whole plate.

| Job | P1S, black SUNLU PLA+ 2.0 |
|---|---|
| `p1s/` | 5.7 h, 190 g, no supports |
| `p1s-threads/` | 0.85 h, 11 g, no supports |

**2026-12-18.** Bed 1 printed. The crate's handle opening ended in a 7 mm flat bridge, and it spaghettied there with no
support. `crate.coscad` now closes the opening to a point at 45 degrees, which needs no support (the slicer finds no
overhang flatter than 45 degrees). Before that fix, the old crate was reprinted alone on the X1C in green PETG with
tree supports from the bed only: `x1c-crate/`, 0.95 h, 7 g. The bolts and nuts (`p1s-threads/`) were sent the same day.

`sunlu-pla-plus-2-p1s.json` is Bambu Studio's `SUNLU PLA+ 2.0 @BBL X1C` (it lists the P1S) laid over cofab's P1S PLA preset.

## Checked

With `coscad check`, stand-ins in place:

- Assembled, the parts touch only where they should, at 10, 30 and 50 degrees. (The hook meets the crate's handle by
  1.6 mm3 because that pose has it 0.5 mm off centre.)
- A cord from drum to pulley clears the boom, mast, pawl and bolts at all three angles.
- Drum turned 3 degrees the way the load pulls: meets the pawl, so it holds. Pawl lifted 25 degrees: 4.8 mm clear.
- Bayonet with the load on, turned back 10 degrees: blocked.

## Not known

- Everything the print will show: the clip and the D-shaft are new fits, and PLA is stiffer than the PETG the crush ribs
  and bayonet were proven in.
- How much it lifts. Nothing has been calculated; start with a few coins.
