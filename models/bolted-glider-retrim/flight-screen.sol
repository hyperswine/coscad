J = use "std/jsondoc".
R = use "../lib/root".
N = use "../lib/num".
realOf : J.Json -> Result F64 String .
realOf j = case j of J.JNum n -> Ok (F64.ofInt n) | J.JReal t -> Try.parseF64 t | _ -> Err "json: not a number".
number : J.Json -> String -> F64 .
number j key = unwrap (J.get key j |>? realOf).
# A number as the earlier Sol JSON writer printed it, so the screen reads as before: a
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
speed : F64 -> F64 .
speed mass = Num.sqrt (2.0 * mass * 0.00980665 / (1.225 * 0.05 * 0.6)).
> dir = R.modelDir "models/bolted-glider-retrim" "flight-screen.sol";
  reference = unwrap (J.parse (readPath "{dir}/../bolted-glider/balance.json"));
  mac = number reference "target_cg_y" / number reference "target_cg_fraction_mac";
  parts = [(45.0,74.0),(45.0,74.0),(57.7,51.7),(15.5,195.0),(6.7,195.0),(15.2,74.0),(8.8,184.0)];
  (mass,moment) = List.fold (fn acc part -> (m,q) = acc; (w,y) = part; (m+w,q+w*y)) (0.0,0.0) parts;
  cg = moment / mass; initial = mac * number reference "neutral_point_fraction_mac";
  tail = (initial - mac/4.0) / (184.0 - mac/4.0); neutral = initial + 24.0*(1.0 - tail);
  print (J.pretty (J.JObj [("assumed_mass_g",shown mass),("cg_y_mm",shown cg),("neutral_point_y_mm",shown neutral),
    ("static_margin_percent",shown (100.0*(neutral - cg)/mac)),("target_cg_y_mm",J.JArr [shown (neutral - 0.15*mac),shown (neutral - 0.10*mac)]),
    ("speed_m_s_at_CL_0.6",shown (speed mass)),("reference_speed_m_s_at_CL_0.6",shown (speed (number reference "flying_g")))])).
