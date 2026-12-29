# Run from this model directory. "prepare" refreshes the plan and gear inputs.
# "check" takes the compiler to use as an optional second word (the checkout's, from
# `cabal list-bin exe:coscad`); without it the `coscad` on PATH runs, which may be an older release.
bin = case args Unit of [_, given] -> given | _ -> "coscad".
command argv cwd = unwrap (Proc.runNow (ProcessSpec argv cwd [] "" 0)).
required argv = ProcessResult code out err = command argv ""; if code == 0 then out else error err.
source = readPath "telescope.coscad".
part expr = if String.endsWith "main = half\n" source then
  String.slice source 0 (String.len source - String.len "main = half\n") + "main = " + expr + "\n"
  else error "expected telescope.coscad to end in main = half".
inputs = [("plan-parts/barrel","tube_with 0.05"),("plan-parts/drawtube","drawtube_in |> add rack_in"),
  ("plan-parts/eyepiece","eyepiece_in"),("plan-parts/cap","cap_in"),("plan-parts/shaft","shaft_in"),
  ("plan-parts/pin","pin_in"),("plan-parts/objective","objective_in"),("plan-parts/ring","ring_plan"),
  ("mesh-pinion","pinion_2d |> extrude tooth_h"),
  ("mesh-rack","rack |> move (0 - 3 * rack_pitch) (0 - 2.6 - pitch_r - shift - mesh_gap) 1")].
prepare Unit =
  _ = required ["mkdir","-p","plan-parts"];
  _ = List.map (fn pair -> (name,expr) = pair; writePath "{name}.coscad" (part expr)) inputs;
  print "Prepared assembly parts and gear probes".
travel position = "(tube_with 0.05) |> isect (drawtube |> z (0 - w_stop - {position}))".
probes = [("inward", travel "0", False), ("infinity", travel "s_inf", False),
  ("outer", travel "travel", False), ("beyond-stop", travel "(travel + 0.2)", True),
  ("retainer-seated", "shaft_in |> isect pin_in", False),
  ("retainer-catches-shaft", "(shaft_in |> x -1) |> isect pin_in", True),
  ("retainer-cannot-pull-out", "barrel |> isect (pin_in |> y 1)", True)].
probe folder spec =
  (name,expr,blocked) = spec;
  ProcessResult written _ why = unwrap (Proc.runNow (ProcessSpec ["tee","{name}.coscad"] folder [] (part expr) 0));
  if written != 0 then error why else
  ProcessResult code out err = command [bin,"stl","{name}.coscad"] folder;
  log = "{out}{err}";
  if code != 0 and String.trim log != "Error: native: empty mesh" then error log else
  if code == 0 and not (String.contains " mm^3, bounds " log) then error log else
  solid = code == 0 and not (String.contains "volume 0.000 mm^3" log);
  if solid != blocked then error "{name}: unexpected intersection: {log}" else "{name}: passed".
check Unit =
  folder = String.trim (required ["mktemp","-d"]);
  results = List.map (probe folder) probes;
  _ = required ["rm","-r",folder];
  print (String.join "\n" results).
>! case args Unit of ["prepare"] -> prepare Unit | ["check"] -> check Unit | ["check", _] -> check Unit | _ -> error "use prepare, check or check COSCAD".
