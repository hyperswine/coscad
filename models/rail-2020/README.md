# 2020 rail, diagonal profile (2027-01-01)

**This is the canonical printed 2020 rail.** Use this profile for any new rail or for anything
that has to fit one. The owner chose it on 2027-01-01 over the stepped profile.

[rail200.coscad](rail200.coscad): a plain 200 mm rail, 20 x 20 mm, slot 6, standing on z 0.
Change `len` for another length.

![a 3 mm slice: this profile on the left, the stepped one on the right](profile.png)

## The profile

It is drawn as a real extrusion is: a core, four corner blocks with lips, and four solid diagonal
webs from the core to the corners. Each slot is one outline.

| | mm |
|---|---|
| outside | 20 x 20 |
| slot mouth | 6.2 |
| lip | 1.8 |
| width under the lips | 11 |
| straight land under the lip | 1.8 |
| walls below the land | 45 degrees |
| flat bottom | 6.2 wide, 6.0 deep |
| diagonal web | 1.27 thick |
| centre bore | 4.2, the tap drill for M5 |

The profile comes from [../extrusion-bending-test](../extrusion-bending-test/parts.coscad), which
took its way of drawing from [../tslot-mini](../tslot-mini). The bending test's rail has a diamond
bore and a loading tongue; this one is plain.

## The older, stepped profile

[../rail-2020-200](../rail-2020-200) (`rail200.coscad`, `rail100.coscad`) and
[../tank-model-2020](../tank-model-2020) draw the pocket as three square steps (11, 8.4 and
6.2 mm wide). They stay as they are, because things were printed and fitted from them, but do not
start new work from them.

The two are close. The mouth, the lips and the 11 mm width under them are the same, so what
holds on the lips (M5 drop-in T-nuts, the splice bar's rib) meets the same faces. The stepped
pocket is 0.1 mm deeper (6.1 against 6.0); everywhere else this pocket is as wide or wider. This
rail has 4.8 % less material (35.96 against 37.78 cm3 at 200 mm).

## Printing

`upright` is the rail with four mouse ears, discs 16 mm across and one 0.3 mm layer thick under
the corners, for printing it standing. No print job has been sliced from this file and it has
not been printed. The stepped rail's history of standing prints is in
[../rail-2020-200/README.md](../rail-2020-200/README.md): two came off the bed on the P1S.

Checked in CAD only: the volume agrees with the outline worked out by hand (179.78 mm2 of section,
35 956 mm3), and the slice above was looked at.
