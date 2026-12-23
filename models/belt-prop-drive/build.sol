# Belt propeller drive for the Bambu X1/P1 Z belt (GT2, 2 mm pitch, 1142 mm
# closed loop, 571 teeth). Dimensions in mm. Run from the CoScad root or this
# directory: sol build.sol
#
# A TT motor on top (or the hand crank, swapped in its place) turns a 60-tooth
# pulley. The belt runs round eight idlers and a slotted tensioner to a
# 20-tooth output pulley, a 3:1 step-up, whose shaft carries the TT propellers
# with the M5 gearbox's spacers and split collar. The input, socket, shaft,
# groove and crank details are the M5 gearbox and hand-crank ones.
#
# Frame: belt plane horizontal, floor top at z = 3, x to the output.
# Every part is written in the assembled frame for `coscad check`; plate*.coscad
# lay them out to print. belt.coscad is the belt's cord as a thin band (land and
# tension member only, no teeth) so the check sees its real path.
N = use "../lib/num".
R = use "../lib/root".

ps : F64 -> String .
ps x = N.psFixed 4 x.
pt : (F64, F64) -> String .
pt p = (x, y) = p; ps x + " " + ps y.
at : F64 -> F64 -> String .
at x y = " |> move " + ps x + " " + ps y + " 0".

# Belt width is not published; a Z belt measured 6 mm is assumed. Flanges
# sit 1 mm wider. Change beltW if yours differs and regenerate.
beltW = 6.0.
gap = beltW + 1.0.
pitch = 2.0.
pitchR : Int -> F64 .
pitchR z = (F64.ofInt z * pitch) / (2.0 * N.pi).
# Stack: 1 mm shoulders lift every pulley and idler to z = 4.
stackBot = 4.0.
flangeT = 1.0.
beltBot = stackBot + flangeT.
beltTop = beltBot + gap.
stackTop = beltTop + flangeT.
stackH = stackTop - stackBot.

# Belt path: (name, x, y, pitch radius, wrap), wrap +1 = teeth side, -1 = back
# side, in loop order (counter-clockwise). Smooth idlers are sized so the
# belt's pitch line sits on these radii: teeth-side tips 1.0 mm inside,
# back face 0.38 mm inside.
zD = 60.
zO = 20.
tensionY = 0.0 - 8.55.
path = [("drive", 0.0 - 85.0, 0.0 - 78.0, pitchR zD, 1.0), ("lowerRight", 60.0, 0.0 - 85.0, 10.0, 1.0), ("neckLow", 55.0, 0.0 - 15.0, 7.0, 0.0 - 1.0),
  ("output", 100.0, 0.0, pitchR zO, 1.0), ("neckHigh", 55.0, 15.0, 7.0, 0.0 - 1.0), ("upperRight", 60.0, 85.0, 10.0, 1.0),
  ("notch", 25.0, 0.0, 8.0, 0.0 - 1.0), ("upperMid", 0.0 - 15.0, 85.0, 10.0, 1.0), ("tensioner", 0.0 - 50.0, tensionY, 8.0, 0.0 - 1.0),
  ("upperLeft", 0.0 - 85.0, 85.0, 10.0, 1.0)].

# Tangent between consecutive circles, as in the belt calculator.
tangent : (String, F64, F64, F64, F64) -> (String, F64, F64, F64, F64) -> ((F64, F64), (F64, F64)) .
tangent p q =
  (_, x1, y1, r1, s1) = p; (_, x2, y2, r2, s2) = q;
  ra = s1 * r1; rb = s2 * r2;
  dx = x2 - x1; dy = y2 - y1; d = N.hypot dx dy;
  c = (ra - rb) / d; h = Num.sqrt (1.0 - c * c);
  ux = dx / d; uy = dy / d;
  nx = c * ux + h * uy; ny = c * uy - h * ux;
  ((x1 + ra * nx, y1 + ra * ny), (x2 + rb * nx, y2 + rb * ny)).
nexts xs = case xs of x :: rest -> rest + [x] | [] -> [].
prevs xs = case List.rev xs of x :: rest -> [x] + List.rev rest | [] -> [].
segs = List.map (fn pq -> (p, q) = pq; tangent p q) (List.zip path (nexts path)).
twoPi = 2.0 * N.pi.
wrap : F64 -> F64 .
wrap a = a - twoPi * F64.ofInt (Num.floor (a / twoPi)).
dist : (F64, F64) -> (F64, F64) -> F64 .
dist a b = (ax, ay) = a; (bx, by) = b; N.hypot (bx - ax) (by - ay).
# Arc on each pulley from the incoming tangent point to the outgoing one.
arcs = List.map (fn t -> (pul, io) = t; (inSeg, outSeg) = io;
    (_, cx, cy, r, s) = pul; (_, ain) = inSeg; (aout, _) = outSeg;
    (ix, iy) = ain; (ox, oy) = aout;
    t0 = N.atan2 (iy - cy) (ix - cx); t1 = N.atan2 (oy - cy) (ox - cx);
    sweep = if s > 0.0 then wrap (t1 - t0) else wrap (t0 - t1);
    (pul, t0, sweep))
  (List.zip path (List.zip (prevs segs) segs)).
beltLength = List.fold (fn acc ab -> (a, b) = ab; acc + dist a b) 0.0 segs
  + List.fold (fn acc arc -> (pul, _, sw) = arc; (_, _, _, r, _) = pul; acc + r * sw) 0.0 arcs.

# Pitch-line points with the left normal (towards the teeth) at each.
arcPoints : ((String, F64, F64, F64, F64), F64, F64) -> List ((F64, F64), (F64, F64)) .
arcPoints arc = (pul, t0, sw) = arc; (_, cx, cy, r, s) = pul;
  n = Numeric.max 2 (Num.floor ((r * sw) / 1.5) + 1);
  List.map (fn k -> th = t0 + s * ((sw * F64.ofInt k) / F64.ofInt n); c = N.cos th; sn = N.sin th;
      ((cx + r * c, cy + r * sn), (0.0 - s * c, 0.0 - s * sn))) (List.range 0 n).
pitchLine = List.concat (List.map arcPoints arcs).
band : F64 -> List (F64, F64) .
band off = List.map (fn pn -> (p, nrm) = pn; (x, y) = p; (nx, ny) = nrm; (x + off * nx, y + off * ny)) pitchLine.
poly : List (F64, F64) -> F64 -> F64 -> String .
poly pts h z = "(⮕ " + ps h + " (poly " + String.join " " (List.map pt pts) + ") |> z " + ps z + ")".
beltZ = beltBot + 0.5.
# The band runs from 0.2 mm on the teeth side (land, 0.254) to 0.32 mm on the
# back (back face, 0.38), less the 1.5 mm chords' sag, so it marks contact
# without counting tooth engagement as interference.
belt = "belt = " + poly (band (0.0 - 0.32)) beltW beltZ + " ⊖ " + poly (band 0.2) (beltW + 2.0) (beltZ - 1.0).

# GT2 pulley: outside radius 0.254 mm under the pitch radius, each groove a
# 0.7 mm radius round 0.75 mm deep.
gt2 : String -> Int -> F64 -> String .
gt2 name z hubR =
  rp = pitchR z; ro = rp - 0.254; fr = ro + 1.6;
  grooves = String.join " ⊕ " (List.map (fn k -> th = (twoPi * F64.ofInt k) / F64.ofInt z;
      "(zcyl 0.7 " + ps (gap + 2.0) + " |> move " + ps ((ro + 0.65) * N.cos th) + " " + ps ((ro + 0.65) * N.sin th) + " " + ps (beltBot + gap / 2.0) + ")") (List.range 0 (z - 1)));
  name + "Teeth = (zcyl " + ps ro + " " + ps gap + " |> z " + ps (beltBot + gap / 2.0) + ") ⊖ (" + grooves + ")\n"
  + name + "Flanges = (zcyl " + ps fr + " " + ps flangeT + " |> z " + ps (stackBot + flangeT / 2.0) + ") ⊕ (zcyl " + ps fr + " " + ps flangeT + " |> z " + ps (beltTop + flangeT / 2.0) + ")\n"
  + name + "Core = zcyl " + ps hubR + " " + ps stackH + " |> z " + ps (stackBot + stackH / 2.0).

# Shaft details shared with the M5 gearbox.
doubleD = "(zcyl 2.85 40 ∩ box 4 7.7 40)".
journalR = 4.0.
floorT = 3.0.
bearingR = 4.3.
barBot = stackTop + 1.0.
barT = 4.0.
barTop = barBot + barT.
driveTopJournal = barTop + 0.3.
outputShoulder = barTop + 6.0.
shaftLen = 28.8.
dx = 0.0 - 85.0.
dy = 0.0 - 78.0.
ox = 100.0.

# Both pulleys sit on a 1 mm floor shoulder and a 2.2 mm radius pin, so they
# print flat; the bars' bearings carry their top journals.
pinHole = "pinHole = zcyl 2.48 2.6 |> z " + ps (stackBot + 1.2).
drive = pinHole + "\n" + gt2 "drive" zD 8.0 + "\n" + String.join "\n"
  [ "driveJournals = zcyl 4 " + ps (driveTopJournal - stackTop + 0.1) + " |> z " + ps ((stackTop + driveTopJournal) / 2.0 - 0.05)
  , "driveSocket = (zcyl 2.85 " + ps (driveTopJournal - 6.9) + " ∩ box 4 7.7 40) |> z " + ps ((driveTopJournal + 7.1) / 2.0)
  , "drivePulley = ((driveTeeth ⊕ driveFlanges ⊕ driveCore ⊕ driveJournals) ⊖ driveSocket ⊖ pinHole)" + at dx dy ].

output = gt2 "output" zO 4.0 + "\n" + String.join "\n"
  [ "outputJournals = zcyl 4 " + ps (outputShoulder - stackTop + 0.1) + " |> z " + ps ((stackTop + outputShoulder) / 2.0 - 0.05)
  , "outputShaft = (zcyl 2.7 " + ps shaftLen + " ∩ box 3.7 8 40) |> z " + ps (outputShoulder + shaftLen / 2.0)
  , "outputGroove = (zcyl 4 2.6 ⊖ zcyl 1.68 4) |> z " + ps (outputShoulder + 23.3)
  , "outputPulley = ((outputTeeth ⊕ outputFlanges ⊕ outputCore ⊕ outputJournals ⊕ (outputShaft ⊖ outputGroove)) ⊖ pinHole)" + at ox 0.0 ].

# Idlers: smooth, flanged, on separate printed posts (shoulder r6, post r4,
# M5 clearance) clamped by a cap and one M5 x 20 screw into a nut under the
# floor. The tensioner's screw runs in a floor slot.
idlerBore = 4.25.
postTop = stackTop + 0.2.
idlerR : F64 -> F64 -> F64 .
idlerR r s = if s > 0.0 then r - 1.0 else r - 0.38.
idlerParts = String.join "\n" (List.concat (List.map (fn pul -> (name, x, y, r, s) = pul;
    if name == "drive" or name == "output" then [] else
      rr = idlerR r s;
      [ name + "Idler = ((zcyl " + ps rr + " " + ps gap + " |> z " + ps (beltBot + gap / 2.0) + ") ⊕ (zcyl " + ps (rr + 2.0) + " " + ps flangeT + " |> z " + ps (stackBot + flangeT / 2.0) + ") ⊕ (zcyl " + ps (rr + 2.0) + " " + ps flangeT + " |> z " + ps (beltTop + flangeT / 2.0) + ") ⊖ zcyl " + ps idlerBore + " 40)" + at x y
      , name + "Post = ((zcyl 6 1 |> z " + ps (floorT + 0.5) + ") ⊕ (zcyl 4 " + ps (postTop - stackBot) + " |> z " + ps ((stackBot + postTop) / 2.0) + ") ⊖ zcyl 2.8 40)" + at x y
      , name + "Cap = (((zcyl 6 2 |> frame seat top top bak) |> z " + ps (postTop + 1.0) + ") ⊖ zcyl 2.8 40)" + at x y ]) path)).
idlerNames = List.filter (fn n -> n != "drive" and n != "output") (List.map (fn pul -> (n, _, _, _, _) = pul; n) path).

# Bars over the two driven shafts, each on two floor pillars and two M5 x 25.
dp1 = (dx + 21.2132, dy + 21.2132).
dp2 = (dx - 21.2132, dy - 21.2132).
op1 = (ox, 30.0).
op2 = (ox, 0.0 - 30.0).
pillars = [dp1, dp2, op1, op2].
# Frames for `coscad plan`, on the hole cutters (40 mm long, centred on z 0):
# `seat` is under a screw's head, `hole` where the parts meet, `nut` where the nut bears.
seatHole : String -> F64 -> (F64, F64) -> String .
seatHole name z p = "(zcyl 2.8 40 |> frame " + name + " top top bak 0 0 " + ps (z - 20.0) + " |> move " + pt p + " 0)".
bars = String.join "\n"
  [ "driveBar = (((zcyl 6 " + ps barT + " |> move " + pt dp1 + " " + ps (barBot + barT / 2.0) + ") |> hull (zcyl 6 " + ps barT + " |> move " + pt dp2 + " " + ps (barBot + barT / 2.0) + ")) ⊕ (zcyl 7 " + ps barT + " |> move " + ps dx + " " + ps dy + " " + ps (barBot + barT / 2.0) + ")) ⊖ (zcyl " + ps bearingR + " 40" + at dx dy + ") ⊖ " + seatHole "seatA" barTop dp1 + " ⊖ " + seatHole "seatB" barTop dp2
  , "outputBar = ((zcyl 6 " + ps barT + " |> move " + pt op1 + " " + ps (barBot + barT / 2.0) + ") |> hull (zcyl 6 " + ps barT + " |> move " + pt op2 + " " + ps (barBot + barT / 2.0) + ")) ⊖ (zcyl " + ps bearingR + " 40" + at ox 0.0 + ") ⊖ " + seatHole "seatA" barTop op1 + " ⊖ " + seatHole "seatB" barTop op2 ].

# Base: 3 mm floor with lightening windows, a pin and shoulder under each
# pulley, idler screw holes, the tensioner slot, bar pillars and leg holes.
legs = [(0.0 - 112.0, 92.0), (106.0, 92.0), (106.0, 0.0 - 100.0), (0.0 - 112.0, 0.0 - 20.0)].
windows = [(0.0 - 72.0, 12.0, 0.0 - 28.0, 72.0), (0.0 - 28.0, 0.0 - 62.0, 12.0, 0.0 - 14.0), (0.0, 18.0, 40.0, 70.0), (15.0, 0.0 - 70.0, 40.0, 0.0 - 15.0),
  (0.0 - 100.0, 0.0 - 50.0, 0.0 - 80.0, 60.0), (70.0, 42.0, 98.0, 80.0), (70.0, 0.0 - 80.0, 98.0, 0.0 - 42.0), (0.0 - 25.0, 0.0 - 100.0, 45.0, 0.0 - 75.0)].
win : (F64, F64, F64, F64) -> String .
win w = (x0, y0, x1, y1) = w; "(box " + ps (x1 - x0) + " " + ps (y1 - y0) + " 10 |> move " + ps ((x0 + x1) / 2.0) + " " + ps ((y0 + y1) / 2.0) + " 1.5)".
hole : (F64, F64) -> String .
hole p = (x, y) = p; "(zcyl 2.8 40" + at x y + ")".
# The same hole with its frames: the meeting face at z, the nut under the floor.
jointHole : String -> F64 -> (F64, F64) -> String .
jointHole name z p = (x, y) = p; "(zcyl 2.8 40 |> frame hole_" + name + " top top bak 0 0 " + ps (z - 20.0) + " |> frame nut_" + name + " bot bot bak 0 0 20" + at x y + ")".
fixedIdlers = List.filter (fn pul -> (n, _, _, _, _) = pul; not (List.has n ["drive", "output", "tensioner"])) path.
slot : F64 -> F64 -> F64 -> String .
slot x ya yb = "((zcyl 2.8 40 |> move " + ps x + " " + ps ya + " 0) |> hull (zcyl 2.8 40 |> move " + ps x + " " + ps yb + " 0))".
base = String.join "\n"
  [ "floorPlate = box 228 208 " + ps floorT + " |> move -1 -4 " + ps (floorT / 2.0)
  , "barPillar = zcyl 5 " + ps (barBot - floorT) + " |> z " + ps (floorT + (barBot - floorT) / 2.0)
  , "shaftSeat = (zcyl 7 1 |> z " + ps (floorT + 0.5) + ") ⊕ (zcyl 2.2 3.3 |> z " + ps (floorT + 1.65) + ")"
  , "baseSolid = floorPlate ⊖ (" + String.join " ⊕ " (List.map win windows) + ") ⊕ " + String.join " ⊕ " (List.map (fn p -> (x, y) = p; "(barPillar" + at x y + ")") pillars) + " ⊕ (shaftSeat" + at dx dy + ") ⊕ (shaftSeat" + at ox 0.0 + ")"
  , "baseCuts = " + String.join " ⊕ " (List.map hole legs
      + List.map (fn np -> (n, p) = np; jointHole n barBot p) (List.zip ["driveA", "driveB", "outputA", "outputB"] pillars)
      + List.map (fn pul -> (n, x, y, _, _) = pul; jointHole n floorT (x, y)) fixedIdlers)
      + " ⊕ " + jointHole "tensioner" floorT (0.0 - 50.0, tensionY) + " ⊕ " + slot (0.0 - 50.0) (tensionY - 10.0) (tensionY + 10.0)
  , "beltBase = baseSolid ⊖ baseCuts" ].

# Legs: 12 mm, enough for the nuts and screw tips under the floor; a captive
# M5 nut at the top takes one M5 x 12 from above.
legParts = "leg = (zcyl 8 12 |> z -6) ⊖ (⎏ 6 4.792 4.2 |> z -4.19) ⊖ (zcyl 2.8 30 |> z -10)\n"
  + String.join "\n" (List.map (fn t -> (i, p) = t; (x, y) = p; "leg" + str i + " = leg" + at x y) (List.zip (List.range 1 4) legs)).

# Hand crank on the drive shaft: the hand-crank crank, with the drive pulley's
# own top journal as its bearing, so the crank is stub, collar and arm only.
throw = 32.0.
armBot = barTop + 6.5.
armT = 6.0.
armTop = armBot + armT.
crank = String.join "\n"
  [ "crankStub = (zcyl 2.65 " + ps (driveTopJournal + 0.2 - 8.5) + " ∩ box 3.6 7 40) |> move " + ps dx + " " + ps dy + " " + ps ((8.5 + driveTopJournal + 0.2) / 2.0)
  , "crankCollar = zcyl 6 " + ps (armBot - driveTopJournal) + " |> move " + ps dx + " " + ps dy + " " + ps ((driveTopJournal + 0.1 + armBot) / 2.0)
  , "crankArm = (zcyl 7 " + ps armT + " |> move " + ps dx + " " + ps dy + " " + ps (armBot + armT / 2.0) + ") |> hull (zcyl 7 " + ps armT + " |> move " + ps (dx + throw) + " " + ps dy + " " + ps (armBot + armT / 2.0) + ")"
  , "crank = (crankStub ⊕ crankCollar ⊕ crankArm) ⊖ (zcyl 2.8 20 |> move " + ps (dx + throw) + " " + ps dy + " " + ps armTop + " |> frame handleHole top top bak 0 0 -10) ⊖ (⎏ 6 4.792 4.2 |> move " + ps (dx + throw) + " " + ps dy + " " + ps (armBot - 0.01) + " |> frame handleNut top bot bak)"
  , "crankSleeve = ((zcyl 4 16.5 |> z " + ps (armTop + 8.25) + ") ⊕ (zcyl 6.5 1.5 |> frame handleSeat top top bak |> z " + ps (armTop + 17.25) + ") ⊖ (zcyl 2.75 40 |> z " + ps armTop + "))" + at (dx + throw) dy
  , "crankKnob = ((zcyl 8 16.1) ⊖ (zcyl 4.3 18.1)) |> move " + ps (dx + throw) + " " + ps dy + " " + ps (armTop + 0.2 + 8.05) ].

# Motor plate: replaces the drive bar for motor drive. The M5 gearbox tongue
# (46 x 48, clamp slots 32..46 mm out at +-18 mm) runs along the diagonal over
# pillar dp1; the TT motor lies on it, shaft down through the same bearing into
# the drive socket, and the gearbox's clamp bridge holds it from above.
tongueCut : F64 -> String .
tongueCut d = "((zcyl 2.8 40 |> move 32 " + ps d + " 0) |> hull (zcyl 2.8 40 |> move 46 " + ps d + " 0))".
motorPlate = "motorPlate = ((((box 46 48 " + ps barT + " |> move 34 0 " + ps (barBot + barT / 2.0) + ") ⊖ " + tongueCut 18.0 + " ⊖ " + tongueCut (0.0 - 18.0) + ") |> rotz 45 |> move " + ps dx + " " + ps dy + " 0) ⊕ driveBar) ⊖ (zcyl " + ps bearingR + " 40" + at dx dy + ") ⊖ (zcyl 2.8 40 |> move " + pt dp1 + " 0) ⊖ (zcyl 2.8 40 |> move " + pt dp2 + " 0)".
# TT motor clamp bar, the M5 gearbox `bridge`.
motorBridge = "motorBridge = (box 15 48 5 |> z 2.5) ⊖ (zcyl 2.8 12 |> move 0 18 3) ⊖ (zcyl 2.8 12 |> move 0 -18 3)".

> root = R.modelDir "models/belt-prop-drive" "build.sol";
  _ = print "belt pitch length {N.repr beltLength} mm (closed belt 1142)";
  defs = String.join "\n" [belt, drive, output, idlerParts, bars, base, legParts, crank, motorPlate, motorBridge] + "\n";
  part name expr = writePath "{root}/{name}.coscad" (defs + "main = " + expr + "\n");
  _ = part "belt" "belt";
  _ = part "base" "beltBase";
  _ = part "drive" "drivePulley";
  _ = part "output" "outputPulley";
  _ = part "driveBar" "driveBar";
  _ = part "outputBar" "outputBar";
  _ = part "crank" "crank";
  _ = part "sleeve" "crankSleeve";
  _ = part "knob" "crankKnob";
  _ = List.map (fn n -> _ = part (n + "Idler") (n + "Idler"); _ = part (n + "Post") (n + "Post"); part (n + "Cap") (n + "Cap")) idlerNames;
  _ = List.map (fn i -> part ("leg" + str i) ("leg" + str i)) (List.range 1 4);
  _ = part "motorPlate" "motorPlate";
  part "motorBridge" "motorBridge".
