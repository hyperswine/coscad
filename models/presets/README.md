# Shared slicer presets

One set of Bambu Studio presets per printer, read by [../print.sol](../print.sol):

```
<printer>/machine.json          the printer
<printer>/process.json          0.20 mm Standard; a model lays its own settings over this
<printer>/filament/<name>.json  print.json names it: "preset": "pla"
```

A model does not copy these. Its `print.json` lists only the process settings it changes, so a new
nozzle, firmware or slicer version is one edit here. To add a filament, export its preset from
Bambu Studio into `<printer>/filament/`.

Where they came from (2026-11-30):

| printer | machine, process | `filament/pla.json` |
|---|---|---|
| x1c, a1, x2d | the long tweezers' presets (2026-11-28) | Bambu PLA Basic (x1c, a1), SUNLU PLA+ 2.0 Black (x2d) |
| p1s | machine: the copy 35 earlier jobs share; process: the x1c one, which Bambu Studio also uses for the P1S | Bambu PLA Basic @BBL P1S |

These are exports, not stock profiles. The x1c and p1s process has `brim_type` `no_brim`, and the x2d
process has `enable_support` on: a model that cares about either should say so in its `print.json`.

Older model folders keep their own `presets/` copies as the record of what was printed.

2026-12-01: `x1c/filament/petg.json` is Bambu PETG HF @BBL X1C, copied from the beach outrigger's
`x1c-petg` job (a system preset, 245 C). It is HF, not Basic: export the Basic preset over it if that
is the spool in use.

`p1s/filament/petg.json` (2026-12-01) is Bambu PETG Basic (GFG00, 255 C, 15 mm3/s): the Bambu Studio
system profile `Bambu PETG Basic @BBL X1C`, which lists the P1S, with its inherited values resolved
and laid over the flattened P1S PETG HF preset from the beach outrigger so every key is present.
It is not an export from Bambu Studio.
