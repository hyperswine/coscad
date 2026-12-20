# Blink Sync Module holder

A cradle that holds a Blink Sync Module Core (81 x 45 x 21.6 mm, Blink's listed size) on a desk
leg. It rides on the top 2020 track of the [general-purpose rail clamp](../general-purpose-clamp/README.md).
Every part is printed: no bolts, nuts or T-nuts.

Drawn 2026-12-20. Not printed yet, so no fit here is proven on this model.

## Parts

| File | Count | Print |
| --- | --- | --- |
| `frame.coscad` | 1 | standing on its x = -38 end |
| `bar.coscad` | 1 | flat |
| `depth-screw.coscad` | 2 | upright on the knob |
| `lock-screw.coscad` | 1 | upright on the knob |

The rail clamp and its thumbscrew are the existing prints.

## How it goes together

1. Slide the frame's T tongue into the clamp's top track from either end.
2. Turn the lock screw (below the seat). Its tip presses on the track pad beside the slot and
   pulls the tongue against the slot lips.
3. Pass the cable's small plug down through the hole in the seat, plug it in, and stand the
   module on the seat.
4. Put the bar across the front and run the two depth screws through it into the frame until
   the bar touches the module.

The depth screws take a module 12 to 24 mm deep and up to 52 mm wide.

## Fits

- Thread: pitch 3, root r3.05, crest r4.0, socket +0.35 radial and +0.18 a flank (the size 8
  thread proven in PLA and PETG). The sockets here print with their axis level, as the clamp's does.
- Tongue: neck 7.0 in the 7.4 mouth, head 10.6 x 1.9 in the 11.2 x 2.2 pocket. New, unproven.
- Bar holes: r4.6 (0.6 radial).

## Checks

`coscad check blink-sync-holder.assemble`: 0 overlaps. The desk leg in the assembly is a 40 mm
stand-in; the real leg is not measured. The clamp opens 43 mm.

## Print jobs

`print/plate.coscad` holds the print orientations (frame on its end, bar flat, screws on their
knobs) with 0.2 mm ear pads. The screws are a job of their own, apart from the frame and bar.

| Job | Printer | Filament | Sent | Result |
| --- | --- | --- | --- | --- |
| `print/frame-bar` | X1C | green PETG | 2026-12-20 | not reported yet |
| `print/screws-p1s` | P1S | black SUNLU PLA+ | 2026-12-20 | not reported yet |
| `print/screws` | X1C | green PETG | sliced only | |

The first set therefore pairs PLA screws with PETG sockets, a mix not tried before.
