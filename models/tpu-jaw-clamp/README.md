# 2020-compatible clamp with TPU teeth (2026-12-07)

The rail clamp of [the general-purpose clamp](../general-purpose-clamp/README.md)
(`rail-body.coscad` and its thumbscrew) in PLA, with TPU on its two biting faces. The frame, its
two 2020 accessory tracks and the screw thread are unchanged, so the earlier accessories and the
thread fit carry over.

![the clamp assembled: green PLA, black TPU on the fixed jaw and the screw tip](preview.png)

The picture shows the screw in its socket, part closed. It was drawn from the four bodies' meshes
by a scratch script that is not in this repository, because the design-stage picture is one colour.

[`clamp.coscad`](clamp.coscad) holds four printed bodies, two in each material:

| body | material | what it is |
|---|---|---|
| `body_pla` | PLA | the rail-clamp frame, with three key pockets in the fixed jaw's face |
| `liner_tpu` | TPU | 1.5 mm liner on the fixed jaw's inner face and through the pole seat |
| `screw_pla` | PLA | the thumbscrew, with a headed stud in place of its tip |
| `cap_tpu` | TPU | a 10.6 mm cap over the stud |

- **Jaw liner.** It is added on top of the PLA face, so the jaw keeps its full section; the opening
  is 2.3 mm smaller (about 40.7 mm between the lower jaw and the teeth). The two flat lands carry
  15 ridges along the clamp's depth, 0.78 mm high and 2 mm apart. The pole seat is lined but smooth.
- **Keys.** PLA and TPU do not bond well, so the liner is held by shape: three dovetail keys (3 mm
  wide at the face, 5 mm wide 2.5 mm in) run into the jaw, and they stop 3 mm short of both sides
  of the clamp, so PLA closes them in above and below.
- **Screw cap.** 5.6 mm of TPU on the end of the thread, with two ring ridges 0.8 mm high on its
  end. It is held by a PLA stud with a head (4.4 mm neck, 7.2 mm head). The clamping force goes
  from the cap straight into the end of the thread; the stud only keeps the cap on. The stud is
  round, so if the cap breaks free of the PLA it turns on the stud like a swivel pad. The cap
  passes the frame's threaded socket (11.2 mm at the thread's root). The screw is 5.2 mm longer.

**Checked in the model:** the PLA and TPU bodies touch without overlapping (frame against liner,
screw against cap).

## Print

One job on the X2D, one material on each nozzle: green PLA Basic from the external spool and black
TPU for AMS. The frame lies on its side and the screw stands on its knob, as in the PLA rail clamp,
with tree supports from the bed in PLA, the prime tower, and a 10-minute fan cool-down:

```
sol models/print.sol slice tpu-jaw-clamp --printer x2d
```

4.49 h, 59.9 g PLA and 9.8 g TPU (tower included), 123 tool changes, 372 layers. Sent 2026-12-07 at 19:58
(`x2d/print-run.json`); it reached its first layer at 20:08 with no new errors.

**It printed well** (owner, 2026-12-08). **The TPU feels quite rigid, not rubbery** (owner): the
liner and cap do not give under the fingers the way rubber does. That fits the material: TPU for AMS
is Shore 68D with a modulus of about 1190 MPa, close to half of PLA's, where the usual flexible
TPU 95A is about 20 to 30 MPa. Printed solid at 1.5 mm, it acts as a tough hard plastic.

## Not yet known

- Whether the liner and cap stay on under load, and whether the PLA bridges cleanly over the keys.
- Whether the hard TPU teeth grip better than the bare PLA jaw.
- Whether a softer pad is wanted. Two ways to get one: a softer filament (TPU 95A or 85A, which
  cannot go through the AMS and would need the external spool, so the PLA would move to the AMS),
  or keeping this TPU and making the pad compliant by shape (thin ridges or fins over a hollow or
  sparse-infill liner).
- The frame's strength is the earlier clamp's, which was tried by hand only.
