# Batch native FEA comparisons with an independent reference solution, in Sol.
#
#   sol scripts/fea-reference.sol hex20|beam|cad --exe PATH [HEX20-CELLS ...]
#
# PATH is the coscad-experiments executable (`cabal list-bin coscad-experiments`). Run
# from the repository root. Each case runs the native solver, then solves the same case
# again with scripts/lib/fea.sol, an independent assembly and solve written in Sol (its
# header describes the elements, quadrature and solver), and compares the two. These are
# the comparisons the old scikit-fem drivers made (git show 926e93b^:scripts/compare-*.py):
#
#   hex20  20 x 4 x 4 mm cantilever of 20-node serendipity bricks, NY cells across
#          (default 1 2 3), clamped at x=0, 1 N on x=20 (axial: +X, nu=0; bend: -Z,
#          nu=0.3). Compares the traction-weighted end displacement vector and the strain
#          energy; "worst" is the larger relative difference, and must be <= 1e-6.
#   beam   the same cantilever in 8-node bricks, 4x2x2 axial and 10x2x2, 20x4x4, 30x6x6
#          bending. Passes when the tip displacement in the load direction and the energy
#          agree to 1e-7 relative, the support reaction to 1e-6 N and its moment about the
#          origin to 1e-5 N mm.
#   cad    the L-bracket at three grids and the existing post, through `coscad-experiments
#          cad`. The exported occupancy must equal the fixture geometry (bracket: the
#          20 x 20 x 4 plate without its x>10, y>10 quarter; post: every cell), the volume
#          1200 mm^3. Every nodal displacement and cell-centre stress agrees to 1e-6 relative
#          L2, the energy to 1e-6, the reaction to 1e-6 N, the moment to 1e-5 N mm.
#
# Analytic checks are added where they exist: an axial case must give PL/(EA) = 6.25e-4 mm
# to 1e-9 (the linear field is in both element spaces, so the discretisation is exact).
# Bending cases report the difference from Euler-Bernoulli PL^3/(3EI) = 0.0625 mm, which
# omits shear and the clamp, so it is printed and not judged.
#
# Output: hex20 prints one line per case and the worst difference; beam and cad print one
# line per case, then a JSON report (schema coscad.fea-reference.v2 or
# coscad.cad-fea-reference.v2). Every batch ends with "FAMILY: N of M cases within the
# reference tolerance" and exits 1 if any case fails. Measured on an M-series Mac under
# load (2026-12-06, two runs): hex20 1-3 45-60 s in all, beam 55-95 s, cad 85-115 s (the
# fine bracket 60-80 s, 0.4-0.5 GB peak, since the reference holds a dense matrix).

B = use "sol/lib/base".
C = use "sol/lib/cli".
J = use "std/jsondoc".
L = use "std/list".
M = use "std/sortedmap".
O = use "std/order".
P = use "sol/lib/proc".
F = use "lib/fea".
N = use "../models/lib/num".
T = use "../models/lib/tools".

beam = [["axial","4","2","2"],["bend","10","2","2"],["bend","20","4","4"],["bend","30","6","6"]].
cad =
  bracket level = ["experiments/cad/l-bracket.coscad","experiments/cad/l-bracket-{level}.json","bracket"];
  List.map bracket ["coarse","medium","fine"] + [["examples/assemble/constraints/post.coscad","experiments/cad/existing-post.json","post"]].

# ---- numbers and JSON ------------------------------------------------------------

realOf : J.Json -> Result F64 String .
realOf j = T.realOf j.

fabs : F64 -> F64 .
fabs x = if x < 0.0 then 0.0 - x else x.
finite : F64 -> Bool .
finite x = x - x == 0.0.
fmax : F64 -> F64 -> F64 .
fmax a b = N.fmax a b.

# a JSON field, or why it is missing
field : String -> J.Json -> Result J.Json String .
field key obj = case J.get key obj of Ok v -> Ok v | Err e -> Err "missing key '{key}'".
num : List String -> J.Json -> Result F64 String .
num keys doc = case J.path keys doc of Ok v -> realOf v | Err e -> Err "missing {keys}".
reals : J.Json -> Result (List F64) String .
reals j = case J.items j of
    Ok xs -> List.fold (fn acc x -> acc |>? (fn done -> realOf x |>? (fn v -> Ok (v :: done)))) (Ok []) xs |>? (fn r -> Ok (List.rev r))
  | Err e -> Err "expected a list of numbers".
ints : J.Json -> Result (List Int) String .
ints j = case J.items j of
    Ok xs -> List.fold (fn acc x -> acc |>? (fn done -> J.num x |>? (fn v -> Ok (v :: done)))) (Ok []) xs |>? (fn r -> Ok (List.rev r))
  | Err e -> Err "expected a list of integers".
vec3Of : J.Json -> Result (F64, F64, F64) String .
vec3Of v = case reals v of Ok [a, b, c] -> Ok (a, b, c) | Ok other -> Err "not a 3-vector" | Err e -> Err e.
vec3 : List String -> J.Json -> Result (F64, F64, F64) String .
vec3 keys doc = case J.path keys doc of
    Ok v -> (case vec3Of v of Ok t -> Ok t | Err e -> Err "{keys}: {e}")
  | Err e -> Err "missing {keys}".
triple3 : List Int -> Result (Int, Int, Int) String .
triple3 xs = case xs of [a, b, c] -> Ok (a, b, c) | _ -> Err "expected three integers".

real : F64 -> J.Json .
real x = if finite x then J.JReal (F64.str x) else J.JStr "non-finite".
real3 : (F64, F64, F64) -> J.Json .
real3 v = (a, b, c) = v; J.JArr [real a, real b, real c].

# decimal text of x rounded to `places` decimals, without trailing zeros
fixed : Int -> F64 -> String .
fixed places x =
  scale = 10 ^ places;
  k = Num.round (fabs x * F64.ofInt scale);
  digits = str (k % scale);
  frac = trimZeros (String.join "" (List.map (fn i -> "0") (L.range 1 (places - String.len digits))) + digits);
  sign = if x < 0.0 and k != 0 then "-" else "";
  if frac == "" then "{sign}{k / scale}" else "{sign}{k / scale}.{frac}".
trimZeros : String -> String .
trimZeros s = Sys.loop s (fn cur -> if String.len cur > 0 and String.at cur (String.len cur - 1) == 48 then (True, String.sub cur 0 (String.len cur - 1)) else (False, cur)).
# x with three significant digits, for the case lines
sci : F64 -> String .
sci x =
  if not (finite x) then "non-finite"
  else if x == 0.0 then "0"
  else
    e0 = Num.floor (F64.log (fabs x) / F64.log 10.0);
    m0 = x / F64.pow 10.0 (F64.ofInt e0);
    (m, e) = if fabs m0 >= 9.995 then (m0 / 10.0, e0 + 1) else if fabs m0 < 1.0 then (m0 * 10.0, e0 - 1) else (m0, e0);
    "{fixed 2 m}e{e}".
# rounded to nine decimals, as the old driver printed tips
nine : F64 -> String .
nine x = fixed 9 x.
show3 : (F64, F64, F64) -> String .
show3 v = (a, b, c) = v; "[{nine a}, {nine b}, {nine c}]".
norm3 : (F64, F64, F64) -> F64 .
norm3 v = F.norm3 v.

# ---- the cantilever families (hex20, beam) -------------------------------------------

cantilever kind mode nx ny nz =
  axial = mode == "axial";
  { kind = kind, origin = (0.0, 0.0, 0.0), cell = (20.0 / F64.ofInt nx, 4.0 / F64.ofInt ny, 4.0 / F64.ofInt nz),
    counts = (nx, ny, nz), cells = F.boxCells nx ny nz, young = 2000.0, poisson = if axial then 0.0 else 0.3,
    force = if axial then (1.0, 0.0, 0.0) else (0.0, 0.0, 0.0 - 1.0),
    support = F.region (0.0, 0.0, 0.0) (0.0, 4.0, 4.0) (F.m1, 0, 0),
    load = F.region (20.0, 0.0, 0.0) (20.0, 4.0, 4.0) (1, 0, 0), stresses = False }.

# PL/(EA) for axial, PL^3/(3EI) for bending: (formula, value, judged)
analytic : String -> (String, F64, Bool) .
analytic mode = if mode == "axial" then ("PL/(EA)", 20.0 / (2000.0 * 16.0), True)
  else ("PL^3/(3EI)", 8000.0 / (3.0 * 2000.0 * (4.0 * 64.0 / 12.0)), False).

analyticRecord : String -> F64 -> (J.Json, Bool, String) .
analyticRecord mode tip =
  (formula, value, judged) = analytic mode;
  rel = fabs (tip / value - 1.0);
  ok = not judged or rel <= 0.000000001;
  text = if judged then "{formula} rel {sci rel}" else "{formula} {F64.str value} rel {sci rel} (not judged)";
  (J.JObj [("formula", J.JStr formula), ("value_mm", real value), ("reference_relative", real rel), ("judged", J.JBool judged), ("passed", J.JBool ok)], ok, text).

hex20Reference : J.Json -> List String -> Result J.Json String .
hex20Reference doc params =
  mode = params ! 0;
  ny = String.parse (params ! 1);
  t0 = Sys.uptimeMs Unit;
  vec3 ["tip_displacement_mm"] doc |>? (fn tip -> num ["strain_energy_n_mm"] doc |>? (fn energy ->
    (J.path ["degrees_of_freedom"] doc |>? J.num) |>? (fn dofs -> F.solve (cantilever "hex20" mode (5 * ny) ny ny) |>? (fn s ->
      err = norm3 (F.sub3 tip s.average) / norm3 s.average;
      eErr = fabs (energy - s.energy) / fabs s.energy;
      worst = if finite err and finite eErr then fmax err eErr else 1.0;
      (axis, sign) = if mode == "axial" then (0, 1.0) else (2, 0.0 - 1.0);
      (ana, anaOk, anaText) = analyticRecord mode (sign * F.pick3 axis s.average);
      sameDofs = s.dofs == dofs;
      line = "{mode} ny={ny}: coscad dofs {dofs} reference dofs {s.dofs}  tip {show3 tip} vs {show3 s.average}  rel {sci err}  energy rel {sci eErr}  {anaText}  [{s.iterations} iterations, residual {sci s.residual}, {Sys.uptimeMs Unit - t0} ms]";
      Ok (J.JObj [("line", J.JStr line), ("worst", real worst), ("checks", J.JBool (anaOk and sameDofs)),
                  ("analytic", ana), ("reference_tip_mm", real3 s.average), ("reference_energy_n_mm", real s.energy)]))))).

beamReference : J.Json -> List String -> Result J.Json String .
beamReference doc params =
  mode = params ! 0;
  (nx, ny, nz) = (String.parse (params ! 1), String.parse (params ! 2), String.parse (params ! 3));
  t0 = Sys.uptimeMs Unit;
  (axis, sign) = if mode == "axial" then (0, 1.0) else (2, 0.0 - 1.0);
  vec3 ["tip_displacement_mm"] doc |>? (fn tip -> num ["strain_energy_n_mm"] doc |>? (fn energy ->
    vec3 ["support_reaction_n"] doc |>? (fn reaction -> vec3 ["support_moment_n_mm"] doc |>? (fn moment ->
      F.solve (cantilever "hex8" mode nx ny nz) |>? (fn s ->
        dispRel = fabs (sign * F.pick3 axis tip / s.work - 1.0);
        eRel = fabs (energy / s.energy - 1.0);
        rAbs = norm3 (F.sub3 reaction s.reaction);
        mAbs = norm3 (F.sub3 moment s.moment);
        (ana, anaOk, anaText) = analyticRecord mode s.work;
        ok = L.all finite [dispRel, eRel, rAbs, mAbs] and dispRel < 0.0000001 and eRel < 0.0000001
             and rAbs < 0.000001 and mAbs < 0.00001 and anaOk;
        ms = Sys.uptimeMs Unit - t0;
        _ = print "{mode} {nx}x{ny}x{nz}: tip {nine (sign * F.pick3 axis tip)} vs {nine s.work} rel {sci dispRel}, energy rel {sci eRel}, reaction {sci rAbs} N, moment {sci mAbs} N mm, {anaText}; {if ok then "passed" else "FAILED"} [{s.dofs} dofs, {s.iterations} iterations, residual {sci s.residual}, {ms} ms]";
        Ok (J.JObj [("case", J.JStr mode), ("cells", J.nums [nx, ny, nz]),
          ("reference", J.JObj [("tip_in_load_direction_mm", real s.work), ("reaction_n", real3 s.reaction),
                                ("moment_n_mm", real3 s.moment), ("energy_n_mm", real s.energy), ("degrees_of_freedom", J.JNum s.dofs),
                                ("iterations", J.JNum s.iterations), ("relative_residual", real s.residual)]),
          ("errors", J.JObj [("displacement_relative", real dispRel), ("energy_relative", real eRel),
                             ("reaction_absolute_n", real rAbs), ("moment_absolute_n_mm", real mAbs)]),
          ("analytic", ana), ("seconds", J.JReal (fixed 3 (F64.ofInt ms / 1000.0))), ("passed", J.JBool ok)])))))).

# ---- CAD -----------------------------------------------------------------------

regionOf : J.Json -> Result { lo : (F64, F64, F64), hi : (F64, F64, F64), normal : (Int, Int, Int) } String .
regionOf r =
  (field "normal" r |>? ints |>? triple3) |>? (fn normal -> field "bounds_mm" r |>? (fn bounds ->
    (J.at 0 bounds |>? vec3Of) |>? (fn lo -> (J.at 1 bounds |>? vec3Of) |>? (fn hi -> Ok (F.region lo hi normal))))).

unwrapOr d r = case r of Ok v -> v | Err e -> d.

# the cells the fixture geometry occupies, independently of the CAD export
fixtureCells : String -> (F64, F64, F64) -> (F64, F64, F64) -> (Int, Int, Int) -> Result (List (Int, Int, Int)) String .
fixtureCells fixture origin cell counts =
  (nx, ny, nz) = counts; (ox, oy, oz) = origin; (hx, hy, hz) = cell;
  all = F.boxCells nx ny nz;
  if fixture == "bracket" then
    Ok (L.filter (fn c -> (i, j, k) = c; cx = ox + (F64.ofInt i + 0.5) * hx; cy = oy + (F64.ofInt j + 0.5) * hy; not (cx > 10.0 and cy > 10.0)) all)
  else if fixture == "post" then Ok all
  else Err "unknown fixture: {fixture}".

# native node displacements against the reference, matched by position
nodeErrors : J.Json -> (F64, F64, F64) -> (F64, F64, F64) -> (Int, Int, Int) -> M.SortedMap Int (F64, F64, F64) -> (F64, F64, Int) .
nodeErrors nodes origin cell counts disp =
  (ox, oy, oz) = origin; (hx, hy, hz) = cell;
  latticeOf x o h = Num.round ((x - o) / (h / 2.0));
  List.fold (fn acc node -> (dd, rr, bad) = acc;
      case (vec3 ["position_mm"] node, vec3 ["displacement_mm"] node) of
          (Ok pos, Ok u) ->
            (x, y, z) = pos;
            q = (latticeOf x ox hx, latticeOf y oy hy, latticeOf z oz hz);
            exact = norm3 (F.sub3 pos (F.position origin cell q)) <= 0.000000001;
            key = F.latticeKey counts q;
            if exact and M.member key disp then
              r = M.getOr F.zero3 key disp;
              d = F.sub3 u r;
              (dd + F.dot3 d d, rr + F.dot3 r r, bad)
            else (dd, rr, bad + 1)
        | _ -> (dd, rr, bad + 1))
    (0.0, 0.0, 0) (unwrapOr [] (J.items nodes)).

# native cell-centre stresses against the reference, matched by cell
stressErrors : J.Json -> (F64, F64, F64) -> (F64, F64, F64) -> (Int, Int, Int) -> M.SortedMap Int (List F64) -> (F64, F64, Int) .
stressErrors cells origin cell counts stress =
  (ox, oy, oz) = origin; (hx, hy, hz) = cell;
  cellOf x o h = Num.floor ((x - o) / h);
  List.fold (fn acc c -> (dd, rr, bad) = acc;
      case (vec3 ["centre_mm"] c, J.get "xx_yy_zz_xy_yz_zx_mpa" c |>? reals) of
          (Ok centre, Ok s) ->
            (x, y, z) = centre;
            key = F.cellKey counts (cellOf x ox hx, cellOf y oy hy, cellOf z oz hz);
            if M.member key stress and List.len s == 6 then
              r = M.getOr [] key stress;
              (dd + F.sumF (L.zipWith (fn a b -> (a - b) * (a - b)) s r), rr + F.dotF r r, bad)
            else (dd, rr, bad + 1)
        | _ -> (dd, rr, bad + 1))
    (0.0, 0.0, 0) (unwrapOr [] (J.items cells)).

vonMises : List F64 -> F64 .
vonMises s = case s of
    [a, b, c, d, e, f] -> F64.sqrt (0.5 * ((a - b) * (a - b) + (b - c) * (b - c) + (c - a) * (c - a)) + 3.0 * (d * d + e * e + f * f))
  | _ -> 0.0.

cadReference : J.Json -> List String -> Result J.Json String .
cadReference doc params =
  (source, conditions, fixture) = (params ! 0, params ! 1, params ! 2);
  t0 = Sys.uptimeMs Unit;
  J.parse (readPath conditions) |>? (fn config ->
  vec3 ["grid", "origin_mm"] doc |>? (fn origin -> vec3 ["grid", "size_mm"] doc |>? (fn size ->
  (J.path ["grid", "cells"] doc |>? ints |>? triple3) |>? (fn counts ->
  (J.path ["grid", "active_cells"] doc |>? J.items) |>? (fn exported ->
  num ["young_mpa"] config |>? (fn young -> num ["poisson"] config |>? (fn poisson -> vec3 ["force_n"] config |>? (fn force ->
  (field "support" config |>? regionOf) |>? (fn support -> (field "load" config |>? regionOf) |>? (fn load ->
    (nx, ny, nz) = counts; (sx, sy, sz) = size;
    cell = (sx / F64.ofInt nx, sy / F64.ofInt ny, sz / F64.ofInt nz);
    fixtureCells fixture origin cell counts |>? (fn cells ->
      want = L.fold (fn m c -> M.insert (F.cellKey counts c) True m) (M.empty O.int) cells;
      got = L.fold (fn m c -> case ints c |>? triple3 of Ok t -> M.insert (F.cellKey counts t) True m | Err e -> M.insert (0 - 1) True m) (M.empty O.int) exported;
      if M.keys want != M.keys got then Err "CAD occupancy of {source} differs from the independent fixture geometry"
      else
        F.solve { kind = "hex8", origin = origin, cell = cell, counts = counts, cells = cells, young = young, poisson = poisson,
                  force = force, support = support, load = load, stresses = True } |>? (fn s ->
          result = unwrap (field "result" doc);
          nodes = unwrap (field "nodes" result);
          stresses = unwrap (field "cell_stresses" result);
          (du, ru, badNodes) = nodeErrors nodes origin cell counts s.disp;
          (ds, rs, badCells) = stressErrors stresses origin cell counts s.stress;
          nNodes = List.len (unwrapOr [] (J.items nodes));
          nCells = List.len (unwrapOr [] (J.items stresses));
          energy = unwrap (num ["strain_energy_n_mm"] result);
          reaction = unwrap (vec3 ["support_reaction_n"] result);
          moment = unwrap (vec3 ["support_moment_n_mm"] result);
          errors = [("all_displacements_relative_l2", F64.sqrt (du / ru)), ("all_centre_stresses_relative_l2", F64.sqrt (ds / rs)),
                    ("energy_relative", fabs (energy / s.energy - 1.0)), ("reaction_absolute_n", norm3 (F.sub3 reaction s.reaction)),
                    ("moment_absolute_n_mm", norm3 (F.sub3 moment s.moment)), ("volume_absolute_mm3", fabs (s.volume - 1200.0))];
          within = L.all (fn e -> (k, v) = e; finite v and v < (if k == "moment_absolute_n_mm" then 0.00001 else 0.000001)) errors;
          matched = badNodes == 0 and badCells == 0 and nNodes == s.nodes and nCells == List.len cells;
          ok = within and matched;
          refMises = L.fold (fn acc v -> fmax acc (vonMises v)) 0.0 (M.values s.stress);
          ms = Sys.uptimeMs Unit - t0;
          shown = L.map (fn e -> (k, v) = e; "{k} {sci v}") errors;
          _ = print "{fixture} {nx}x{ny}x{nz}: {String.join ", " shown}{if matched then "" else ", UNMATCHED nodes {badNodes} cells {badCells} (counts {nNodes}/{s.nodes}, {nCells}/{List.len cells})"}; {if ok then "passed" else "FAILED"} [{s.dofs} dofs, {s.iterations} iterations, residual {sci s.residual}, {ms} ms]";
          Ok (J.JObj [("source", J.JStr source), ("conditions", J.JStr conditions), ("cells", J.nums [nx, ny, nz]),
            ("elements", J.JNum (List.len cells)),
            ("load_average_displacement_mm", unwrapOr J.JNull (J.get "load_average_displacement_mm" result)),
            ("reference_load_average_displacement_mm", real3 s.average),
            ("max_cell_centre_von_mises_mpa", unwrapOr J.JNull (J.get "max_cell_centre_von_mises_mpa" result)),
            ("reference_max_cell_centre_von_mises_mpa", real refMises),
            ("reference", J.JObj [("degrees_of_freedom", J.JNum s.dofs), ("iterations", J.JNum s.iterations), ("relative_residual", real s.residual)]),
            ("errors", J.JObj (L.map (fn e -> (k, v) = e; (k, real v)) errors)),
            ("nodes_compared", J.JNum (nNodes - badNodes)), ("cells_compared", J.JNum (nCells - badCells)),
            ("seconds", J.JReal (fixed 3 (F64.ofInt ms / 1000.0))), ("passed", J.JBool ok)]))))))))))))).

# The comparison of one native result with the reference: a record with "line" and
# "worst" for hex20, "passed" for the others.
reference : String -> String -> List String -> Result J.Json String .
reference family source params = case J.parse (readPath source) of
    Err why -> Err "native result {source}: {why}"
  | Ok doc -> (case family of
        "hex20" -> hex20Reference doc params
      | "beam" -> beamReference doc params
      | _ -> cadReference doc params).

integer n = case Try.parseInt n of Ok cell -> str cell | Err why -> error "invalid cell count: {n}".

fixtures family cells = case family of
    "hex20" ->
      levels = if cells == [] then ["1","2","3"] else List.map integer cells;
      List.map (fn mode -> List.map (fn n -> [mode,n]) levels) ["axial","bend"] |> List.concat
  | "beam" -> if cells == [] then beam else error "cell overrides require hex20"
  | "cad" -> if cells == [] then cad else error "cell overrides require hex20"
  | _ -> error "unknown reference: {family}".

runCase : String -> String -> String -> (Int, List String) -> (J.Json, Bool) .
runCase exe family tmp entry =
  (index,params) = entry;
  source = "{tmp}/actual-{index}.json";
  argv = [exe,family] + (if family == "cad" then List.take 2 params else params);
  limit = case family of "beam" -> 60000 | "cad" -> 120000 | _ -> 600000;
  # CAD nodal arrays can exceed Sol's in-memory process-output limit.
  cmd = PipelineSpec [P.spec argv] (PipeBytes (Bytes.empty Unit)) (PipeFileNew source) PipeOutputInherit limit PipeFail;
  _ = case Proc.pipeline cmd of Ok (PipelineResult 0 _ _ _) -> Unit | other -> error "FEA case {params} failed: {other}";
  result = case reference family source params of
    Ok value -> value | Err why -> _ = unwrap (IO.stderrText "fea-reference: {params}: {why}\n"); _ = Script.exit 1; J.JNull;

  passed =
    if family == "hex20" then
      _ = print (unwrap (J.text (unwrap (J.get "line" result))));
      unwrap (realOf (unwrap (J.get "worst" result))) <= 0.000001 and J.get "checks" result == Ok (J.JBool True)
    else
      unwrap (J.get "passed" result) == J.JBool True;

  (result, passed).

worstOf records = List.fold (fn acc r -> (doc, ok) = r; fmax acc (unwrapOr 1.0 (J.get "worst" doc |>? realOf))) 0.0 records.

batch : String -> String -> List String -> Unit .
batch exe family cells =
  tmp = tempDir "coscad-fea-reference";
  records = List.map (runCase exe family tmp) (B.indexed (fixtures family cells));
  passed = List.all (fn r -> (doc,ok) = r; ok) records;
  docs = List.map (fn r -> (doc,ok) = r; doc) records;
  _ = if family == "hex20" then print "worst relative difference {sci (worstOf records)}"
      else print (J.pretty (J.JObj [
        ("schema", J.JStr (if family == "cad" then "coscad.cad-fea-reference.v2" else "coscad.fea-reference.v2")),
        ("reference", J.JStr "scripts/lib/fea.sol: independent Sol assembly, Jacobi-preconditioned conjugate gradients to 1e-12 relative residual"),
        ("scope", J.JStr (if family == "cad"
            then "Independent occupancy, Hex8 assembly, surface traction, all nodal displacements and cell-centre stresses; not physical validation."
            else "Independent assembly and solve of the same fully integrated Hex8 discretization. Not physical validation.")),
        ("passed", J.JBool passed), ("cases", J.JArr docs)]));
  _ = print "{family}: {List.len (List.filter (fn r -> (doc,ok) = r; ok) records)} of {List.len records} cases within the reference tolerance";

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
