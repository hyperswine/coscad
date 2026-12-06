# Read the computational saddle gauges from a full assembly stress report.
J = use "std/jsondoc".
P = use "sol/lib/proc".
N = use "../../lib/num".
near = [8,40,0].
far = [24,40,0].
corners = [[184,172,0],[184,176,0],[188,172,0],[188,176,0]].
realOf : J.Json -> Result F64 String .
realOf j = case j of J.JNum n -> Ok (F64.ofInt n) | J.JReal t -> Try.parseF64 t | _ -> Err "json: not a number".
number : J.Json -> F64 .
number v = unwrap (realOf v).
# A number as the earlier Sol JSON writer printed it, so the report reads as before: a
# whole value as an integer, else the shortest digits that read back, in exponent form
# (1.0e-2) below 0.1 and from 1e7 up.
shown : F64 -> J.Json .
shown x =
  w = Num.floor x;
  ax = N.abs x;
  (d0, e10) = N.reprDigits ax;
  d = N.dropTrailingZeros d0;
  if F64.ofInt w == x then J.JNum w
  else if and (ax >= 0.1) (ax < 10000000.0) then J.JReal (N.positional (x < 0.0) d e10)
  else J.JReal ((if x < 0.0 then "-" else "") + N.take 1 d + "." + (if Str.len d == 1 then "0" else N.drop 1 d) + "e" + str (e10 - 1)).
# The same for every number inside a value read from the report.
shownAll : unsafe J.Json -> J.Json .
shownAll j = case j of
    J.JNum k -> J.JNum k
  | J.JReal t -> shown (unwrap (Try.parseF64 t))
  | J.JArr xs -> J.JArr (List.map shownAll xs)
  | J.JObj kvs -> J.JObj (List.map (fn kv -> (k, v) = kv; (k, shownAll v)) kvs)
  | _ -> j.
field name obj = unwrap (J.get name obj).
items name obj = unwrap (J.items (field name obj)).
samePosition point node =
  coords = items "position_mm" node;
  # Integer gauge locations have even final digits at seven decimal places.
  # Compare the distance directly to avoid rounding a scaled coordinate twice.
  and (List.len coords == List.len point) (List.all (fn pair ->
    (value,target) = pair; N.abs (number value - F64.ofInt target) <= 0.00000005) (List.zip coords point)).
displacement body point =
  pointName = unwrap (J.text (field "name" body));
  matches = List.filter (samePosition point) (items "nodes" body);
  case List.rev matches of
    node :: others -> List.map number (items "displacement_mm" node)
  | [] -> error "missing gauge {point} on {pointName}".
bodyNamed name result =
  matches = List.filter (fn body -> field "name" body == J.JStr name) (items "bodies" result);
  case matches of body :: others -> body | [] -> error "missing body: {name}".
angle body =
  a = displacement body near;
  b = displacement body far;
  dz = (b ! 2) - (a ! 2);
  dx = (16.0 + (b ! 0)) - (a ! 0);
  # jq's atan2 uses the host libm. Preserve the quadrant for a rotated baseline.
  query = P.spec ["jq","-n","--argjson","dy",N.repr dz,"--argjson","dx",N.repr dx,"atan2($dy;$dx)"];
  unwrap (P.output (Proc.query query) |>? J.parse |>? realOf).
gauges : unsafe String -> J.Json .
gauges report =
  # jq projects just the requested nodes from the full report. Matching the
  # nearest integer here is deliberately broad; Sol applies the seven-place test.
  targets = J.render (J.JArr (List.map J.nums ([near,far] + corners)));
  selection = Str.join " " [
    "def required($keys): . as $obj | if all($keys[]; . as $k | $obj | has($k)) then . else error(\"missing gauge input\") end;",
    ".result | required([\"degrees_of_freedom\",\"iterations\",\"free_residual_relative\",\"equilibrium_residual\",\"interfaces\",\"bodies\"]) |",
    "\{degrees_of_freedom, iterations, free_residual_relative, equilibrium_residual,",
    "interfaces: [.interfaces[] | required([\"name\",\"on_a\"]) | \{name,on_a\}],",
    "bodies: [.bodies[] | select(.name == \"wing\" or .name == \"body\") |",
    "\{name, nodes: [.nodes[] | (.position_mm | map(round)) as $p |",
    "select(any($targets[]; . == $p))]\}]\}"];
  path = if Str.startsWith "/" report then report else "./{report}";
  compact = unwrap (P.output (Proc.query (P.spec ["jq","-ce","--argjson","targets",targets,selection,path])));
  result = unwrap (J.parse compact);
  wing = bodyNamed "wing" result;
  rotation = angle wing - angle (bodyNamed "body" result);
  padZ = List.map (fn point -> (displacement wing point) ! 2) corners;
  wrenches = List.fold (fn obj i -> J.set (unwrap (J.text (field "name" i))) (field "on_a" i) obj)
                       (J.JObj []) (items "interfaces" result);
  J.JObj [("load_pad_corner_mean_z_mm",shown (List.fold (fn a b -> a + b) 0.0 padZ / 4.0)),
          ("root_baseline_angle_rad",shown rotation),("baseline_mm",J.JArr [J.nums near,J.nums far]),
          ("degrees_of_freedom",shownAll (field "degrees_of_freedom" result)),("iterations",shownAll (field "iterations" result)),
          ("relative_residual",shownAll (field "free_residual_relative" result)),("equilibrium",shownAll (field "equilibrium_residual" result)),
          ("interface_wrenches",shownAll wrenches)].
main : unsafe List String -> Unit .
main argv = case argv of [path] -> print (J.pretty (gauges path)) | _ -> error "usage: wing-gauges.sol REPORT.json".
> main (args Unit).
