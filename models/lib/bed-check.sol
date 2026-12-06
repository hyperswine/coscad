# Self-check for models/lib/bed.sol against the shared printer presets. No slicer, no printer.
#   sol models/lib/bed-check.sol
J = use "std/jsondoc".
Bambu = use "bambu".
Bed = use "bed".

expect what ok = if ok then Unit else error "bed-check failed: {what}".
near a b = a - b < 0.001 and b - a < 0.001.
machine root printer = unwrap (J.parse (Bambu.readText "{root}/models/presets/{printer}/machine.json")).

>! root = Bambu.repoRoot Unit;
  x1c = Bed.limits (machine root "x1c");
  p1s = Bed.limits (machine root "p1s");
  a1 = Bed.limits (machine root "a1");
  x2d = Bed.limits (machine root "x2d");
  # Published volumes are in models/presets/README.md. These assert the profiles as exported.
  u1 = expect "x1c bed" (near x1c.w 256.0 and near x1c.d 256.0 and near x1c.z 250.0 and not x1c.dual);
  u2 = expect "p1s bed" (near p1s.w 256.0 and near p1s.d 256.0 and near p1s.z 250.0 and not p1s.dual);
  u3 = expect "a1 bed" (near a1.w 256.0 and near a1.d 256.0 and near a1.z 256.0 and not a1.dual);
  # The X2D preset's last corner is the string "0x256 " (trailing space). It must still be 256.
  u4 = expect "x2d bed" (near x2d.w 256.0 and near x2d.d 256.0 and near x2d.z 261.0 and x2d.dual
    and near x2d.x0 20.5 and near x2d.y0 0.0 and near x2d.x1 256.0 and near x2d.y1 256.0 and near x2d.zBoth 256.0);
  one = Bed.region x2d 1;
  two = Bed.region x2d 2;
  u5 = expect "one filament keeps the whole X2D bed" (not one.shared and near one.x1 256.0 and near one.z 261.0);
  u6 = expect "two filaments share the nozzles' overlap" (two.shared and near two.x0 20.5 and near two.z 256.0);
  u7 = expect "250 mm fits an X1C; 256 mm fits an A1 and not an X1C"
    (Bed.fitsZ 250.0 (Bed.region x1c 1) and Bed.fitsZ 256.0 (Bed.region a1 1) and not (Bed.fitsZ 256.0 (Bed.region x1c 1)));
  u8 = expect "260 mm fits an X2D main nozzle and not a two-nozzle job"
    (Bed.fitsZ 260.0 one and not (Bed.fitsZ 260.0 two) and Bed.fitsZ 256.0 two and not (Bed.fitsZ 262.0 one));
  u9 = expect "a part on the left edge fits one X2D nozzle and not both"
    (Bed.fitsXY 0.0 40.0 30.0 70.0 one and not (Bed.fitsXY 0.0 40.0 30.0 70.0 two)
      and Bed.fitsXY 21.0 40.0 50.0 70.0 two);
  # A corner with a trailing space, and a height stored as a number rather than a string.
  synthetic = J.JObj [("printable_area", J.JArr [J.JStr "0x0", J.JStr "180x0", J.JStr "180x180", J.JStr "0x180 "]),
    ("printable_height", J.JNum 180)];
  mini = Bed.limits synthetic;
  u10 = expect "trimmed corner and numeric height" (near mini.w 180.0 and near mini.d 180.0 and near mini.z 180.0 and not mini.dual and List.len mini.cuts == 0);
  # Filament-cutter corner. The X1C and P1S profiles list one rectangle, (0,0) to (18,28).
  # The A1 and X2D profiles leave bed_exclude_area empty; nothing is added for them.
  cut = x1c.cuts ! 0;
  (cx0, cy0, cx1, cy1) = cut;
  pcut = p1s.cuts ! 0;
  (px0, py0, px1, py1) = pcut;
  u11 = expect "x1c and p1s cutter corner is 18 by 28 mm at the origin"
    (List.len x1c.cuts == 1 and List.len p1s.cuts == 1 and near cx0 0.0 and near cy0 0.0 and near cx1 18.0 and near cy1 28.0
      and near px0 0.0 and near py0 0.0 and near px1 18.0 and near py1 28.0);
  u12 = expect "a1 and x2d have no excluded corner" (List.len a1.cuts == 0 and List.len x2d.cuts == 0);
  u13 = expect "a part inside the corner is refused on x1c and p1s, and allowed on a1 and x2d"
    (List.len (Bed.hitCuts x1c 0.0 0.0 10.0 10.0) == 1 and List.len (Bed.hitCuts p1s 0.0 0.0 10.0 10.0) == 1
      and List.len (Bed.hitCuts a1 0.0 0.0 10.0 10.0) == 0 and List.len (Bed.hitCuts x2d 0.0 0.0 10.0 10.0) == 0);
  u14 = expect "sharing the corner's edge is not an intrusion; entering it is"
    (List.len (Bed.hitCuts x1c 18.0 0.0 40.0 40.0) == 0 and List.len (Bed.hitCuts x1c 0.0 28.0 10.0 50.0) == 0
      and List.len (Bed.hitCuts x1c 17.5 0.0 30.0 10.0) == 1 and List.len (Bed.hitCuts x1c 0.0 27.5 10.0 40.0) == 1);
  print "bed-check: ok".
