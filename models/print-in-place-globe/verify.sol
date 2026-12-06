# Mesh checks for the globe builds (2026-12-06), in place of the deleted verify.py (A1 globe)
# and v2-threaded/verify.py. Writes validation.json in their format.
#
#   sol verify.sol DIR a1 [--coscad PATH] [--jobs N]        DIR is the A1 model directory
#   sol verify.sol DIR threaded [--coscad PATH] [--jobs N]  DIR is v2-threaded
#
# The rendered STL files are measured as trimesh measured them (models/lib/mesh-check): every
# part must be watertight with consistent winding, positive volume and the expected number of
# pieces. The moving-clearance sweeps re-render the parts from the CoScad source with the
# transform applied and intersect them in the CoScad kernel (`coscad mass` on `main = a ∩ b`);
# an empty intersection is zero, and so is a flat one (a sheet where faces only touch, which
# `coscad mass` refuses for want of a centre; such probes are named in the output). The compiler
# is --coscad, else $COSCAD; N probes run at once (--jobs, default 4).
#
# a1: stand, rotor and globe.stl (stand and rotor in one file, written here as the Python build
# wrote it) are measured; the rotor turned every 15 degrees at axial offsets 0, -0.6 and +0.6 mm
# must not touch the stand. The clearance block records the faceted radial clearance of the
# 50-segment native renders.
#
# threaded: gimbal, rotor, base and both coupons are measured; the rotor turned every 15 degrees
# at -0.6, 0 and +0.6 mm must not touch the gimbal; the gimbal screwed into the base (15 degree
# steps over two turns, 6 mm a turn from 7 mm up) must not touch it, while the two negative
# controls (half a turn out of phase, 1.5 mm off axis) must overlap by more than 10 mm3; and the
# rotor must still be the A1 globe's rotor raised 10 mm (../globe.coscad, symmetric difference
# under 0.1 mm3). Writes captive-assembly.stl (gimbal and rotor) and assembled.stl (base, with
# gimbal and rotor raised 7 mm) as the Python check did.
#
# Not ported: the matplotlib preview.png of v2-threaded; the tracked image stays as it was.
C = use "sol/lib/cli".
J = use "std/jsondoc".
S = use "../../scripts/lib/stl".
N = use "../lib/num".
Mesh = use "../lib/mesh-check".
Py = use "pyjson".
W = use "workflow".

real : F64 -> J.Json .
real x = Mesh.jreal x.
angles : Int -> List Int .
angles last = List.map (fn i -> 15 * i) (List.range 0 (last / 15)).
fmax : F64 -> F64 -> F64 .
fmax a b = if a > b then a else b.
maxOf : List F64 -> F64 .
maxOf xs = List.fold fmax 0.0 xs.
number : F64 -> String .
number x = Mesh.coscadNumber x.

# One measured part: (name, measurement).
measured : unsafe String -> String -> Int -> F64 -> (String, {watertight : Bool, winding : Bool, components : Int, triangles : Int, volume : F64, bounds : List F64, facets : List (List F64)}) .
measured dir name count floor =
  fs = Mesh.load "{dir}/{name}.stl";
  m = Mesh.measure fs;
  _ = if m.watertight and m.winding and m.volume > 0.0 then Unit
    else error "verify.sol: {name} is not a closed, consistently wound solid (watertight {m.watertight}, winding {m.winding}, volume {F64.str m.volume})";
  _ = if m.components == count then Unit else error "verify.sol: {name} has {m.components} pieces, expected {count}";
  _ = if m.bounds ! 2 >= floor then Unit else error "verify.sol: {name} reaches below the bed (z {F64.str (m.bounds ! 2)})";
  (name, m).
statsA1 : (String, {watertight : Bool, winding : Bool, components : Int, triangles : Int, volume : F64, bounds : List F64, facets : List (List F64)}) -> (String, J.Json) .
statsA1 part = (name, m) = part;
  (name, J.JObj [("watertight", J.JBool m.watertight), ("components", J.JNum m.components), ("triangles", J.JNum m.triangles),
    ("volume_mm3", real m.volume), ("bounds_mm", Mesh.boundsJson m.bounds)]).
statsThreaded : (String, {watertight : Bool, winding : Bool, components : Int, triangles : Int, volume : F64, bounds : List F64, facets : List (List F64)}) -> (String, J.Json) .
statsThreaded part = (name, m) = part;
  (name, J.JObj [("components", J.JNum m.components), ("watertight", J.JBool m.watertight), ("triangles", J.JNum m.triangles),
    ("volume_mm3", real m.volume), ("bounds_mm", Mesh.boundsJson m.bounds)]).
partOf part = (name, m) = part; m.
sndOf p = (a, b) = p; b.
facetsOf part = (name, m) = part; m.facets.
boundsOf part = (name, m) = part; m.bounds.
# The probe volumes; a flat result (faces that only touch: zero volume) is named on the way.
results : List (String, F64) -> List (String, String) -> List F64 .
results found probes =
  flat = List.map (fn pr -> (r, p) = pr; (name, expr) = p; name) (List.filter (fn pr -> (r, p) = pr; (kind, v) = r; kind == "flat") (List.zip found probes));
  _ = if flat == [] then Unit else print "Zero-volume contact (the intersection is a sheet, counted as 0 mm3): {Str.join ", " flat}";
  List.map (fn r -> (kind, v) = r; v) found.
# Every value under the limit, or stop with the first that is not.
allBelow : String -> List (String, F64) -> Unit .
allBelow what labelled = case List.filter (fn lv -> (label, v) = lv; not (v < 0.00001)) labelled of
    (label, v) :: rest -> error "verify.sol: {what} at {label}: {F64.str v} mm3 of intersection"
  | [] -> Unit.

verifyA1 : unsafe String -> String -> Int -> Unit .
verifyA1 dir compiler jobs =
  stand = measured dir "stand" 1 (0.0 - 1000000.0);
  rotor = measured dir "rotor" 1 (0.0 - 1000000.0);
  # The Python build kept both bodies in one file without a combined re-tessellation; trimesh
  # computed the normals of the joined triangles afresh (Mesh.save does too).
  together = facetsOf stand + facetsOf rotor;
  _ = Mesh.save "{dir}/globe.stl" together;
  whole = measured dir "globe" 2 (0.0 - 0.00001);
  wb = boundsOf whole;
  _ = if fmax ((wb ! 3) - (wb ! 0)) ((wb ! 4) - (wb ! 1)) < 100.0 then Unit else error "verify.sol: the globe is 100 mm or wider";
  offsets = [0.0, 0.0 - 0.6, 0.6];
  positions = List.fold (fn acc z -> acc + List.map (fn a -> (a, z)) (angles 345)) [] offsets;
  probes = List.map (fn p -> (a, z) = p; ("rotation-{a}-{number z}", "stand ∩ (ζ {number z} (ω {a} rotor))")) positions;
  probeDir = tempDir "globe-probes";
  volumes = results (Mesh.volumes compiler probeDir (W.prefixOf "{dir}/globe.coscad") jobs probes) probes;
  _ = allBelow "the rotor against the stand" (List.map (fn pv -> ((a, z), v) = pv; ("{a} degrees, {number z} mm", v)) (List.zip positions volumes));
  report = J.JObj ([statsA1 stand, statsA1 rotor, ("assembled", sndOf (statsA1 whole))] + [
    ("rotation_check", J.JObj [("angles_degrees", J.JArr (List.map J.JNum (angles 345))),
      ("axial_offsets_mm", J.JArr [J.JNum 0, J.JReal "-0.6", J.JReal "0.6"]),
      ("maximum_intersection_mm3", real (maxOf volumes))]),
    ("clearance", J.JObj [("nominal_radial_mm", J.JReal "0.6"),
      ("conservative_faceted_radial_mm", real (3.1 * Num.cos (3.141592653589793 / 50.0) - 2.5)),
      ("nominal_conical_bearing_axial_gap_mm", J.JReal "0.8"),
      ("lowest_rotor_z_mm", real ((boundsOf rotor) ! 2)),
      ("ring_vs_land_minimum_radial_mm", real (36.0 - 32.8)),
      ("bearing_support_blocker_radius_mm", J.JReal "5.5")])]);
  text = Py.indented 2 report;
  _ = writeNow "{dir}/validation.json" (text + "\n");
  print text.

verifyThreaded : unsafe String -> String -> Int -> Unit .
verifyThreaded dir compiler jobs =
  parts = List.map (fn n -> measured dir n 1 (0.0 - 0.0001)) ["gimbal", "rotor", "base", "coupon-female", "coupon-male"];
  gimbal = parts ! 0; rotor = parts ! 1; base = parts ! 2;
  prefix = W.prefixOf "{dir}/assembly.coscad";
  rotations = List.fold (fn acc z -> acc + List.map (fn a -> (a, z)) (angles 345)) [] [0.0 - 0.6, 0.0, 0.6];
  turns = angles 720;
  lift = fn a -> 7.0 + 6.0 * F64.ofInt a / 360.0;
  probes = List.map (fn p -> (a, z) = p; ("rotation-{a}-{number z}", "gimbal ∩ (ζ {number z} (ω {a} rotor))")) rotations +
    List.map (fn a -> ("screw-{a}", "base ∩ (ζ {number (lift a)} (ω {a} gimbal))")) turns +
    [("wrong-phase", "base ∩ (ζ 7 (ω 180 gimbal))"), ("lateral", "base ∩ (χ 1.5 (ζ 7 gimbal))")];
  probeDir = tempDir "globe-probes";
  volumes = results (Mesh.volumes compiler probeDir prefix jobs probes) probes;
  rotation = List.take (List.len rotations) volumes;
  insertion = List.take (List.len turns) (List.drop (List.len rotations) volumes);
  controls = List.drop (List.len rotations + List.len turns) volumes;
  wrong = controls ! 0; shifted = controls ! 1;
  _ = allBelow "the rotor against the gimbal" (List.map (fn pv -> ((a, z), v) = pv; ("{a} degrees, {number z} mm", v)) (List.zip rotations rotation));
  _ = allBelow "the gimbal screwed into the base" (List.map (fn av -> (a, v) = av; ("{a} degrees", v)) (List.zip turns insertion));
  # Negative controls: the sweep must see a mismatched thread.
  _ = if wrong > 10.0 and shifted > 10.0 then Unit
    else error "verify.sol: the negative controls did not overlap (wrong phase {F64.str wrong}, 1.5 mm off axis {F64.str shifted} mm3)";
  # The successful A1 rotor, raised 10 mm, against this one: renamed so both sources share a file.
  both = Mesh.renamed "orig_" (W.prefixOf "{dir}/../globe.coscad") + prefix;
  keptProbes = [("original", "ζ 10 orig_rotor"), ("rotor", "rotor"), ("common", "(ζ 10 orig_rotor) ∩ rotor")];
  kept = results (Mesh.volumes compiler probeDir both jobs keptProbes) keptProbes;
  vo = kept ! 0; vr = kept ! 1; common = kept ! 2;
  difference = N.abs (vo + vr - 2.0 * common);
  _ = if N.abs (vo - vr) < 0.1 and difference < 0.1 then Unit
    else error "verify.sol: the rotor is not the A1 globe's rotor raised 10 mm (volumes {F64.str vo} and {F64.str vr}, symmetric difference {F64.str difference} mm3)";
  up = fn part -> S.translate [0.0, 0.0, 7.0] (facetsOf part);
  captive = facetsOf gimbal + facetsOf rotor;
  assembled = facetsOf base + up gimbal + up rotor;
  _ = Mesh.save "{dir}/captive-assembly.stl" captive;
  _ = Mesh.save "{dir}/assembled.stl" assembled;
  report = J.JObj (List.map statsThreaded parts + [
    ("rotation", J.JObj [("positions_checked", J.JNum (List.len rotation)), ("axial_offsets_mm", J.JArr [J.JReal "-0.6", J.JNum 0, J.JReal "0.6"]),
      ("maximum_intersection_mm3", real (maxOf rotation))]),
    ("thread_fit", J.JObj [("positions_checked", J.JNum (List.len insertion)), ("travel_mm", J.JNum 12),
      ("maximum_intersection_mm3", real (maxOf insertion)), ("wrong_phase_intersection_mm3", real wrong),
      ("lateral_offset_1_5mm_intersection_mm3", real shifted),
      ("physical_fit", J.JStr "Requires a printed test; geometric clearance only")]),
    ("successful_rotor_preserved", J.JObj [("translation_mm", J.JNum 10), ("absolute_symmetric_difference_mm3", real difference)])]);
  text = Py.indented 2 report;
  _ = writeNow "{dir}/validation.json" (text + "\n");
  print text.

verify : unsafe List String -> Unit .
verify argv =
  usage = "usage: verify.sol DIR a1|threaded [--coscad PATH] [--jobs N]";
  opts = case C.parse [C.Option "coscad" "" C.One, C.Option "jobs" "" C.One] argv of Ok o -> o | Err why -> error "{why}\n{usage}";
  compiler = C.valueOr (W.env "COSCAD" "") "coscad" opts;
  jobs = case Try.parseInt (C.valueOr "4" "jobs" opts) of Ok n -> (if n > 0 then n else error usage) | Err why -> error usage;
  _ = if compiler == "" then error "verify.sol: give the CoScad compiler with --coscad PATH or COSCAD\n{usage}" else Unit;
  case C.operands opts of
      [dir, "a1"] -> verifyA1 dir compiler jobs
    | [dir, "threaded"] -> verifyThreaded dir compiler jobs
    | _ -> error usage.
>! verify (args Unit).
