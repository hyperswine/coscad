# print.sol detect: is the print spaghetti? (2026-12-09)

```sh
sol models/print.sol detect --printer x2d [--out FILE.jpg]
sol models/print.sol detect --photo FILE.jpg
```

Takes one camera frame (as `photo` does; the P1S and A1 too since 2026-12-12) or a picture already on disk, posts it to
the failure detector on the Mac mini and prints its one-line answer and the boxes it found:

```
x1c: Looks right: no failure found
verdict: {"verdict":"ok","score":0.0,"detections":[]}
```

The verdict is "ok", "suspect" (strongest box from 0.25) or "failure" (from 0.50). The command
always exits 0 when the detector answered: it reports and decides nothing, and it sends nothing to
the printer.

The detector is Obico's open failure-detection model (AGPL-3.0, one class, "failure") behind a
small wrapper, `~/obico-ml/serve.py` on the mini, launchd agent `cloud.cswine.print-detect`,
`http://100.107.153.43:6740` (tailnet only). Another address goes in `PRINT_DETECT_URL` in
`~/.config/bambu/dashboard.env`. The same service answers the DETECT SPAGHETTI button on
3dprint.cswine.cloud (fprisc `docs/2026-12-09-PRINTER-SPAGHETTI-CHECK.md`).

## Checked in use

- Both running printers and two saved bed photos of good prints: "ok", no boxes.
- Obico's own example pictures: 0.75 gives "failure", 0.499 gives "suspect".

## Not known

- Behaviour on a real failure on these printers, and the false-alarm rate over a whole print.
- Failures that are not stringy (a loose part, a nozzle blob).
- The two cut-offs are a first guess.

## A real failure it missed (same day)

The X2D crank plate failed at about 44 % with a small tangle beside a toppled part
(`models/gt2-screw-lift/tall-cranks/failure-20261209/`). Both of the owner's phone photos of it,
the whole bed and a close-up of the tangle, came back "ok" with no boxes. So a small, pale tangle
on a mostly good bed is not caught, at least from a phone's angle; the printer's own camera view of
it was not tried. "Looks right" from this check is not evidence that a print is fine.
