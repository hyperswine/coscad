# Report Bambu sliced mass and assembly balance, including explicit hardware.
# The toolpath integrator is lib/mass.sol; this script checks the paths, adds the receipts
# and writes the reports. One transaction: the manifest and G-code are read as one snapshot
# and both reports land together, or nothing is written.
C = use "sol/lib/cli".
J = use "std/jsondoc".
L = use "std/list".
P = use "sol/lib/proc".
Mass = use "lib/mass".

env key fallback = case unwrap (Env.get key) of EnvMissing -> fallback | EnvText s -> if s == "" then fallback else s.
fail why = _ = unwrap (IO.stderrText ("error: {why}\n")); Script.exit 1.
must result = case result of Ok value -> value | Err why -> _ = fail why; error why.
usage = "usage: slice-mass.sol MANIFEST [-o REPORT] [--components-out COMPONENTS]".
dirOf path = if not (Str.contains "/" path) then "." else
  case List.rev (Str.split 47 path) of last :: rest -> Str.join "/" (List.rev rest) | [] -> ".".
baseOf path = case List.rev (Str.split 47 path) of last :: rest -> last | [] -> path.
# An absolute path with symbolic links resolved; the file itself need not exist.
resolved path =
  dir = Str.trim (must (P.output (Proc.query (P.spec ["realpath", (if dirOf path == "" then "/" else dirOf path)]))));
  name = baseOf path;
  whole = "{dir}/{name}";
  case P.output (Proc.query (P.spec ["realpath", whole])) of Ok real -> Str.trim real | Err why -> whole.
mass opts input =
  scripts = env "COSCAD_MASS_SCRIPTS" "scripts";
  reader = "{scripts}/lib/mass.sol";
  source = must (readBytes input);
  manifest = must (Utf8.decode source |>? J.parse);
  base = dirOf input;
  jobs = case J.get "jobs" manifest of Ok v -> (case J.items v of Ok xs -> xs | Err e -> []) | Err e -> [];
  gcodes = List.map (fn j -> case J.get "gcode" j of Ok (J.JStr t) -> resolved (if Str.startsWith "/" t then t else "{base}/{t}") | _ -> "") jobs;
  inputs = resolved input :: gcodes;
  reportOut = C.values "output" opts;
  componentsOut = C.values "components-out" opts;
  targets = List.map resolved (reportOut + componentsOut);
  if List.len (L.unique targets) != List.len targets or List.any (fn path -> List.has path inputs) targets
  then fail "outputs must be distinct and must not overwrite inputs" else
    value = must (Mass.report manifest base);
    receipt = value |> J.set "source" (J.JStr input)
                    |> J.set "source_sha256" (J.JStr (Hex.encode (Sha256.bytes source)))
                    |> J.set "reader_sha256" (J.JStr (Hex.encode (Sha256.bytes (must (readBytes reader)))));
    _ = case reportOut of [] -> print (J.pretty receipt) | path :: rest -> writePath path (J.pretty receipt + "\n");
    case componentsOut of
        [] -> Unit
      | path :: rest -> writePath path (J.pretty (J.JObj [("schema", J.JStr "coscad.mass-components/1"),
                                                         ("components", must (J.get "components" receipt))]) + "\n").
> argv = args Unit;
  if List.has "--help" argv or List.has "-h" argv then print usage else
    opts = case C.parse [C.Option "output" "o" C.One,C.Option "components-out" "" C.One] argv of
      Ok choices -> choices | Err why -> _ = unwrap (IO.stderrText ("{why}\n{usage}\n")); _ = Script.exit 2; error why;
    case C.operands opts of [path] -> mass opts path | _ -> _ = unwrap (IO.stderrText (usage + "\n")); Script.exit 2.
