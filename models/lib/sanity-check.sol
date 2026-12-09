# Self-check for models/lib/sanity.sol and the preset check in models/lib/bambu.sol: a made-up
# G-code file and package in a scratch folder, no printer and no slicer.
#   sol models/lib/sanity-check.sol
J = use "std/jsondoc".
Bambu = use "bambu".
Sanity = use "sanity".

expect what ok = if ok then Unit else error "sanity-check failed: {what}".
near a b = d = a - b; d < 0.01 and d > 0.0 - 0.01.
# Layer 1: 100 mm at 10 mm/s = 10 s. Layer 2: 50 mm at 50 mm/s and a 2 s dwell = 3 s.
# Layer 3: half a circle of radius 10 at 10 mm/s (3.14 s) and a 0.8 mm retract at 30 mm/s.
# The start move before the first layer and the dwell after the last are not counted.
gcode = Str.join Bambu.nl [
  "G1 X0 Y0 F6000",
  "G4 S100",
  "; CHANGE_LAYER", "; Z_HEIGHT: 0.2",
  "G1 X100 Y0 E1 F600",
  "; CHANGE_LAYER", "; Z_HEIGHT: 0.4",
  "G1 X100 Y50 E1 F3000",
  "; filament end gcode ",
  "G4 S2",
  "; CHANGE_LAYER", "; Z_HEIGHT: 0.6",
  "G3 X100 Y30 I0 J-10 E1 F600",
  "G1 E-.8 F1800",
  "; filament end gcode ",
  "G4 S600",
  "; filament_ids = GFG02;GFA00",
  "; slow_down_layer_time = 4,8", ""].
feed idx slot = {unit = 0, slot = slot, external = False, material = "PETG", colour = "00AE42FF", idx = idx}.
row key idx slot = {key = key, feed = feed idx slot, nozzle = 1, mapping = slot}.
planOf rows = {rows = rows, useAms = True, mapping = [0, 1], filamentMap = "1 1"}.

>! root = Bambu.out ["mktemp", "-d"];
  u0 = Bambu.runCmd ["mkdir", "-p", "{root}/Metadata"];
  path = "{root}/Metadata/plate_1.gcode";
  u1 = Bambu.putNow path gcode;
  rows = Sanity.layers path;
  u2 = expect "three layers, got {List.len rows}" (List.len rows == 3);
  times = List.map (fn r -> r.seconds) rows;
  u3 = expect "layer times 10, 3 and 3.17 s, got {Str.join " " (List.map Bambu.show times)}" (near (times ! 0) 10.0 and near (times ! 1) 3.0 and near (times ! 2) 3.17);
  arc = rows ! 2;
  u4 = expect "extruding path of the arc is its length" (near arc.path 31.4);
  c = Sanity.layerTime path;
  u5 = expect "the limit is the largest filament's: 8 s" (Bambu.real "limit_s" c == 8.0);
  u6 = expect "two short layers, shortest layer 2 at z 0.4: {J.render c}" (Bambu.num "short_layers" c == 2 and Bambu.num "shortest_layer" c == 2 and Bambu.real "shortest_z_mm" c == 0.4 and Bambu.real "short_to_z_mm" c == 0.6);
  u7 = expect "the line names the count" (Str.contains "2 of 3 layers" (Sanity.layerLine c));
  ok = Sanity.judge 3.0 rows;
  u8 = expect "a 3 s limit passes all three" (Bambu.num "short_layers" ok == 0 and Str.contains "ok" (Sanity.layerLine ok));
  # The preset check reads filament_ids from the package's G-code.
  package = "{root}/job.gcode.3mf";
  u9 = Bambu.runCmd ["sh", "-c", "cd \"$1\" && zip -q -r job.gcode.3mf Metadata", "sanity-zip", root];
  same = Bambu.presetMismatches (planOf [row "petg" "GFG02" 0, row "pla" "GFA00" 1]) package;
  other = Bambu.presetMismatches (planOf [row "petg" "GFG00" 0, row "pla" "GFA00" 1]) package;
  blank = Bambu.presetMismatches (planOf [row "petg" "" 0, row "pla" "GFA00" 1]) package;
  u10 = expect "matching ids pass" (List.len same == 0);
  # Packing and reading the package need zip and unzip, which a bare CI image may not have.
  ProcessResult tools _ _ = Bambu.runCmd ["sh", "-c", "command -v zip >/dev/null && command -v unzip >/dev/null"];
  u11 = if tools != 0 then Unit else expect "PETG HF preset on a PETG Basic spool is named: {Str.join "; " other}" (List.len other == 1 and Str.contains "GFG02" (other ! 0) and Str.contains "GFG00" (other ! 0) and Str.contains "petg" (other ! 0));
  u12 = expect "a spool without an id is not compared" (List.len blank == 0);
  u13 = Bambu.runCmd ["rm", "-rf", root];
  print (if tools == 0 then "sanity-check: ok" else "sanity-check: ok (the preset check was not run: zip or unzip is not installed)").
