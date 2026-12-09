# PETG Basic: two observations (2026-12-09)

Both are the owner's reports of green Bambu PETG Basic (GFG00) prints, with the owner's photos.
Neither has been investigated.

## P1S: coupon holder bases, surface looks melted

![three holder bases](../models/photos-20261209/petg-p1s-holder-bases.jpg)

The part is the bending-test coupon holder base (`models/coupon-bending-test/holder-base.coscad`),
printed on the P1S several times: in the first prototype plate (`p1s-prototype`, 2026-12-02), lying
on its side (`holder-base-side/p1s`, 2026-12-03) and on its side with tree supports
(`holder-base-side/p1s-trees`, 2026-12-03). The photo shows three of them with their mouse-ear
pads removed.

The owner's words: all of them came out "quite weird"; it felt as if the surface had melted somehow
and become more like ordinary moulded plastic than a printed surface.

In the photo the faces are glossy and smooth, the layer lines are faint, edges and corners are
rounded over, and there are strings and blobs inside the slot of one part.

Settings on record: `models/presets/p1s/filament/petg.json`, which is the Bambu PETG Basic system
profile laid over a flattened PETG HF preset, not an export from Bambu Studio; nozzle 255 C,
textured plate 70 C, 15 mm3/s.

## X1C: AGVN sail boat, pitted deck

![boat deck](../models/photos-20261209/petg-x1c-agvn-boat-deck.jpg)

The part is `models/twin-boat-trials/agvn/sail/petg-green` (X1C, 1.42 h, 21 g, sent 2026-12-09).

The owner's words: it printed well for the most part, except the deck surface, which has a number
of random small hole-like valleys and bits sticking out.

In the photo the hull sides, mast foot and sail are clean. The deck (the flat top surface) has about
six small pits with raised rims, scattered, and a faint rough patch between them.

Settings on record: `models/presets/x1c/filament/petg.json`, which the presets page says is **Bambu
PETG HF** (245 C), not Basic. So this Basic spool was printed with the HF preset.

## Not known

- The cause of either. Guesses, not tested: on the P1S, too much heat for small parts (255 C, short
  layer times, little cooling); on the X1C, the HF preset's flow or speed on a Basic spool, or damp
  filament (pits and blobs on a top surface are a common sign of moisture). Neither spool's drying
  history is recorded.
- Whether the P1S surface affects the fit or the stiffness of the holder base.
- Whether the two lift plates sent in PETG today (P1S and X1C) show the same faults.

## Worth doing before the next PETG job

- Export real Bambu PETG Basic presets from Bambu Studio for the P1S and the X1C and replace the two
  files above.
- Dry the spool, or note when it was last dried.

## Presets corrected and jobs resliced (2026-12-09, later)

- The X1C preset was HF. It is now PETG Basic, built from Bambu Studio's own `Bambu PETG Basic @BBL
  X1C` profile; the HF one is kept as `petg-hf`. The P1S preset was compared with the same profile
  and matches it in every value, so the P1S holder bases were printed with Basic settings and the
  preset does not explain their surface.
- Resliced into new folders, leaving the sent jobs' records alone: `gt2-screw-lift/tall-rest-petg/x1c-basic`
  (5.17 h), `gt2-screw-lift/tall-threads-petg/p1s-basic` (1.17 h), `twin-boat-trials/agvn/sail/petg-green/x1c-basic` (1.9 h).

Read from the G-code inside each package:

| package | preset named in the G-code | filament id | nozzle (first layer) | max flow | overhang fan |
|---|---|---|---|---|---|
| boat, as printed (`x1c`) | Bambu PETG HF @BBL X1C | GFG02 | 245 C (230) | 21 mm3/s | 100 % |
| lift rest plate, as sent (`x1c`) | Bambu PETG HF @BBL X1C | GFG02 | 245 C (230) | 21 mm3/s | 100 % |
| lift threads plate, as sent (`p1s`) | Bambu PETG Basic @BBL P1S 0.4 nozzle | GFG00 | 255 C (245) | 15 mm3/s | 50 % |
| all three reslices (`*-basic`) | Bambu PETG Basic (X1C or P1S) | GFG00 | 255 C (245) | 15 mm3/s | 50 % |

None of the reslices has been sent.
