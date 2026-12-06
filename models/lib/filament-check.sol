# Self-check for models/lib/filament.sol: runs the ledger against a scratch folder, no printer.
#   sol models/lib/filament-check.sol
J = use "std/jsondoc".
Bambu = use "bambu".
Filament = use "filament".

expect what ok = if ok then Unit else error "filament-check failed: {what}".
feed unit slot external colour = {unit = unit, slot = slot, external = external, material = "PLA", colour = colour, idx = "GFA00"}.
left : J.Json -> F64 .
left e = Bambu.real "remaining_g" e.
entry root id name = case List.filter (fn e -> Bambu.text "feed" e == name) (Filament.spoolsOf id (Filament.load root)) of e :: _ -> e | [] -> J.JNull.

>! root = Bambu.out ["mktemp", "-d"];
  u0 = Bambu.runCmd ["mkdir", "-p", "{root}/models"];
  a1 = Bambu.printer "a1";
  x2d = Bambu.printer "x2d";
  white = feed 0 0 False "ffffffff";
  # A job on a spool whose mass was never given: only the use is counted.
  n1 = Filament.used root a1 "job-one" [(white, 42.0)];
  e1 = entry root "a1" "AMS 1 slot 1";
  u1 = expect "use counted without a mass" (Bambu.real "used_g" e1 == 42.0 and Bambu.get "remaining_g" e1 == J.JNull);
  # The owner weighs it, then two jobs come off, one with a fractional estimate.
  s = Filament.setMass root a1 white 1000.0;
  n2 = Filament.used root a1 "job-two" [(white, 23.8)];
  n3 = Filament.used root a1 "job-three" [(white, 25.6), (feed 254 0 True "000000ff", 5.0)];
  e3 = entry root "a1" "AMS 1 slot 1";
  u2 = expect "remaining after two jobs is 950.6, got {Bambu.show (left e3)}" (left e3 == 950.6 and Bambu.real "used_g" e3 == 49.4);
  u3 = expect "last job recorded" (Bambu.text "last_job" e3 == "job-three" and Bambu.real "last_g" e3 == 25.6);
  u4 = expect "external spool has its own entry" (Bambu.real "used_g" (entry root "a1" "External spool") == 5.0);
  # Another spool in the same slot starts a new entry with the mass unknown.
  n4 = Filament.used root a1 "job-four" [(feed 0 0 False "000000ff", 10.0)];
  e4 = entry root "a1" "AMS 1 slot 1";
  u5 = expect "a changed spool starts over" (Bambu.text "colour" e4 == "000000FF" and Bambu.real "used_g" e4 == 10.0 and Bambu.get "remaining_g" e4 == J.JNull);
  u6 = expect "one entry per feed" (List.len (Filament.spoolsOf "a1" (Filament.load root)) == 2);
  # Printers are kept apart, and a two-nozzle printer names its external spools by unit.
  n5 = Filament.used root x2d "job-five" [(feed 255 0 True "0acc38ff", 6.0)];
  u7 = expect "x2d entry" (Bambu.real "used_g" (entry root "x2d" "External spool 255") == 6.0 and List.len (Filament.spoolsOf "a1" (Filament.load root)) == 2);
  log = Str.lines (Str.trim (Bambu.readText (Filament.logPath root)));
  u8 = expect "eight log lines (6 jobs, 1 mass, 1 spool change), got {List.len log}" (List.len log == 8);
  u9 = print (Filament.show root "");
  u10 = Bambu.runCmd ["rm", "-rf", root];
  print "filament-check: ok".
