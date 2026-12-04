# Monitor phone mount (2026-12-04)

A one-piece saddle that sits on the top edge of the owner's LG 34WP65C-B and holds an iPhone 16e
on its long edge as a webcam (rear camera toward the user, camera end up).

Owner's measurements: the monitor is 23.8 mm thick at its top edge and 35.8 mm about 25 mm down.
`mount.coscad` holds them as `topT` and the rear-lip lean; `phoneT` is the bare phone (7.8 mm).

- Front lip 6 mm, rear lip 9 mm leaning back 35 degrees so it clears the bulging back.
- Slot 8.4 mm wide; a 4.6 x 1.5 mm floor groove keeps the volume and action buttons free.
- Printed with the profile on the bed (70 mm tall), no supports.

```
coscad check on-monitor.assemble      # mount on a stand-in monitor edge with a stand-in phone
sol models/print.sol slice monitor-phone-mount --printer x1c --colour "#FFFFFF"
```

Rev 1 sliced for the X1C (`x1c/`: white PLA, 0.76 h, 23.8 g, no supports). Not printed yet; fit on
the monitor and in the slot is untested.
