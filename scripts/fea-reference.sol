# Batch native FEA comparisons with an independent reference solution.
# The reference kernels (an independent NumPy/SciPy/scikit-fem assembly and solve) were
# removed with the repository's Python helpers and have no Sol replacement yet: each batch
# runs its first native case and then stops with a clear message at the comparison.

B = use "sol/lib/base".
C = use "sol/lib/cli".
J = use "std/jsondoc".
P = use "sol/lib/proc".

beam = [["axial","4","2","2"],["bend","10","2","2"],["bend","20","4","4"],["bend","30","6","6"]].
cad =
  bracket level = ["experiments/cad/l-bracket.coscad","experiments/cad/l-bracket-{level}.json","bracket"];
  List.map bracket ["coarse","medium","fine"] + [["examples/assemble/constraints/post.coscad","experiments/cad/existing-post.json","post"]].

realOf : J.Json -> Result F64 String .
realOf j = case j of J.JNum n -> Ok (F64.ofInt n) | J.JReal t -> Try.parseF64 t | _ -> Err "json: not a number".
missing = "the independent FEA reference (scikit-fem kernels, formerly scripts/fea_reference_host.py and scripts/compare-*-reference.py) is not part of this Sol-only checkout; no comparison was made".
# The comparison of one native result with the reference: a record with "line" and
# "worst" for hex20, "passed" for the others.
reference family source target params = Err missing.

integer n = case Try.parseInt n of Ok cell -> str cell | Err why -> error "invalid cell count: {n}".

fixtures family cells = case family of
    "hex20" ->
      levels = if cells == [] then ["1","2","3"] else List.map integer cells;
      List.map (fn mode -> List.map (fn n -> [mode,n]) levels) ["axial","bend"] |> List.concat
  | "beam" -> if cells == [] then beam else error "cell overrides require hex20"
  | "cad" -> if cells == [] then cad else error "cell overrides require hex20"
  | _ -> error "unknown reference: {family}".

runCase exe family tmp entry =
  (index,params) = entry;
  source = "{tmp}/actual-{index}.json";
  target = "{tmp}/case-{index}.json";
  argv = [exe,family] + (if family == "cad" then List.take 2 params else params);
  limit = case family of "beam" -> 60000 | "cad" -> 120000 | _ -> 600000;
  # CAD nodal arrays can exceed Sol's in-memory process-output limit.
  cmd = PipelineSpec [P.spec argv] (PipeBytes (Bytes.empty Unit)) (PipeFileNew source) PipeOutputInherit limit PipeFail;
  _ = case Proc.pipeline cmd of Ok (PipelineResult 0 _ _ _) -> Unit | other -> error "FEA case {params} failed: {other}";
  result = case reference family source target params of
    Ok value -> value | Err why -> _ = unwrap (IO.stderrText "fea-reference: {why}\n"); _ = Script.exit 1; J.JNull;

  passed =
    if family == "hex20" then
      _ = print (unwrap (J.text (unwrap (J.get "line" result))));
      unwrap (realOf (unwrap (J.get "worst" result))) <= 0.000001
    else
      unwrap (J.get "passed" result) == J.JBool True;

  (target, passed).

batch exe family cells =
  tmp = tempDir "coscad-fea-reference";
  records = List.map (runCase exe family tmp) (B.indexed (fixtures family cells));
  passed = List.all (fn r -> (file,ok) = r; ok) records;
  _ = print "{family}: {List.len (List.filter (fn r -> (file,ok) = r; ok) records)} of {List.len records} cases within the reference tolerance";

  if passed then
    Unit
  else
    _ = if family == "hex20" then unwrap (IO.stderrText "Hex20 differs from the independent reference\n") else Unit;
    Script.exit 1.

>! usage = "usage: fea-reference.sol beam|cad|hex20 --exe PATH [HEX20-CELLS ...]";
  argv = args Unit;
  if List.has "--help" argv or List.has "-h" argv then
    print usage
  else
    opts = unwrap (C.parse [C.Option "exe" "" C.One] argv);
    exe = C.valueOr "" "exe" opts;
    case C.operands opts of
      family :: cells ->
        if exe == "" then
          error usage
        else
          batch exe family cells
    | [] ->
        error usage.
