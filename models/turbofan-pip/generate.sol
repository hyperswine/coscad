# Write the turbofan's CoScad sources: rotor.coscad, stator.coscad and turbofan.coscad (both in
# print position, names prefixed r_ and s_). Run from anywhere in the repository:
#   sol models/turbofan-pip/generate.sol
# (2026-12-10: replaces gen.py, which the repository's Sol-only rule does not allow; the three
# files it writes are byte for byte what gen.py wrote.)
N = use "../lib/num".
P = use "sol/lib/proc".
nl = String.fromCode 10.
repoRoot unused = String.trim (unwrap (P.output (Proc.query (P.spec ["git", "rev-parse", "--show-toplevel"])))).
# Written by an external process, so the file lands now, not at the end of the transaction.
putNow path text = ProcessResult code _ err = unwrap (Proc.query (P.withStdin text (P.spec
    ["sh", "-c", "cat > \"$1.tmp\" && mv \"$1.tmp\" \"$1\"", "put", path])));
  if code == 0 then Unit else error "cannot write {path}: {err}".

f2 x = N.fixed 2 x.
f3 x = N.fixed 3 x.
i2f k = F64.ofInt k.
union xs = String.join " ⊕ " xs.
hull xs = String.join " ⇓ " xs.
zc r z0 z1 = "(zcyl {f3 r} {f3 (z1 - z0)} |> move 0 0 {f3 ((z0 + z1) / 2.0)})".
fr r0 z0 r1 z1 = "({zc r0 (z0 - 0.01) (z0 + 0.01)} ⇓ {zc r1 (z1 - 0.01) (z1 + 0.01)})".
ring name item n off = "{name} = " + union (List.map (fn k -> "(ω {f3 (off + (i2f k * 360.0) / i2f n)} {item})") (List.range 0 (n - 1))).
# pts: [(r, z)]; t and tilt are written as given.
plate pts t tilt =
  zm = List.fold (fn acc p -> (r, z) = p; acc + z) 0.0 pts / i2f (List.len pts);
  h = hull (List.map (fn p -> (r, z) = p; "(χ {f3 r} (ζ {f3 (z - zm)} (box 0.05 {t} 0.05)))") pts);
  "(ζ {f3 zm} (θ {tilt} ({h})))".

# ---------------- key numbers ----------------
rd = 10.0.        # rotor drum radius
rs = 4.5.         # shaft radius in the bearing
gr = 0.35.        # radial bearing gap (print-in-place)
gc = 0.7.         # vertical gap between the 45-degree cones (0.5 normal)
a = 57.0.         # stator underside line: z = a - r (45 degrees from the nacelle wall to the bore)
rn = 37.0.        # nacelle inner radius; walls 2 mm
rc = 19.0.        # core inner radius
zrt = 66.0.       # bearing ring top

# ---------------- rotor ----------------
sinD d = N.sin (N.radians d).
cosD d = N.cos (N.radians d).
sBox s = z = (s.b * N.abs (sinD s.pitch) + s.c * N.abs (cosD s.pitch)) / 2.0;
  "(χ {f3 s.x} (ζ {f3 z} (θ {f2 s.pitch} (box 0.05 {f2 s.b} {f2 s.c}))))".
# Flat foot (2026-12-09): the wedge between each blade's lower end face (22 to 40 degrees from the
# bed) and the bed is filled, so a blade stands on a strip c*sin(pitch) wide (2.8 mm at the hub,
# 1.2 mm at the tip) instead of on one corner.
sFoot s = sp = sinD s.pitch; cp = cosD s.pitch; z = (s.b * sp + s.c * cp) / 2.0;
  face = "(χ {f3 s.x} (ζ {f3 z} (θ {f2 s.pitch} (ψ {f3 (0.01 - s.b / 2.0)} (box 0.05 0.02 {f2 s.c})))))";
  flat = "(χ {f3 s.x} (ψ {f3 ((0.0 - s.b / 2.0) * cp)} (ζ 0.010 (box 0.05 {f3 (s.c * sp)} 0.02))))";
  "({face} ⇓ {flat})".
stations = List.map (fn i -> t = i2f i;
  {x = 9.5 + ((35.6 - 9.5) * t) / 6.0, pitch = 68.0 + ((0.0 - 18.0) * t) / 6.0, b = 20.0 + ((0.0 - 5.0) * t) / 6.0, c = 3.0 + ((1.6 - 3.0) * t) / 6.0}) (List.range 0 6).
pairs shape = union (List.map (fn i -> "({shape (stations ! i)} ⇓ {shape (stations ! (i + 1))})") (List.range 0 5)).
fanBlade = pairs sBox + " ⊕ " + pairs sFoot.
zl1 = a - gc - rd.
zl2 = a - gc - rs.
comp = plate [(9.5, 23.3), (18.4, 36.1), (12.5, 42.0), (9.5, 42.0)] "1.6" "30".
trow z0 = plate [(9.5, z0), (17.0, z0 + 10.7), (17.0, z0 + 13.0), (9.5, z0 + 13.0)] "1.6" "-30".
rotor = [
  "// Rotor (one piece): fan on the bed, drum, compressor row, shaft through the bearing, two turbine rows, tail cone.",
  "// All mid-air blades have a swept lower edge (about 45 degrees after the 30 degree twist), so they need no support.",
  "fan_blade = {fanBlade}", ring "fan" "fan_blade" 9 0.0,
  "comp_blade = {comp}", ring "comp" "comp_blade" 9 20.0,
  "t1_blade = {trow 73.0}", ring "turb1" "t1_blade" 11 0.0,
  "t2_blade = {trow 88.0}", ring "turb2" "t2_blade" 11 16.36,
  "body = {zc rd 0.0 (zl1 + 0.01)} ⊕ {fr rd zl1 rs zl2} ⊕ {zc rs (zl2 - 0.01) 66.51} ⊕ {fr rs 66.5 rd 72.0} ⊕ {zc rd 71.99 102.01} ⊕ {fr rd 102.0 1.5 128.0}",
  "main = body ⊕ fan ⊕ comp ⊕ turb1 ⊕ turb2"].

# ---------------- stator ----------------
w = 2.83.  # vertical thickness of the 45-degree cone wall (2 mm normal)
outer = union [zc (rn + 2.0) 0.0 (a - rn + w + 0.01), fr (rn + 2.0) (a - rn + w) (rc + 2.0) (a - rc + w), zc (rc + 2.0) (a - rc + w - 0.01) 101.01, fr (rc + 2.0) 101.0 18.0 108.0].
inner = union [zc rn (0.0 - 1.0) (a - rn + 0.01), fr rn (a - rn) rc (a - rc), zc rc (a - rc - 0.01) 101.01, fr rc 101.0 16.0 108.02].
strut = plate [(13.0, a - 13.0), (rc + 0.8, a - rc - 0.8), (rc + 0.8, 52.0), (13.0, 52.0)] "2.4" "0".
tent = "(χ 9 (((box 10 12 0.02) |> move 0 0 {f2 (a - 13.0 - 0.1)}) ⇓ ((box 10 0.02 0.02) |> move 0 0 {f2 (a - 13.0 + 6.0)})))".
window = "(ζ 87 (χ 20 (θ 45 (box 8 11 11))))".
stator = [
  "// Stator (one piece): fan nacelle on the bed, 45-degree converging cone, core tube, nozzle, six struts and the bearing ring.",
  "// Every underside follows z = 57.0 - r (45 degrees) from the nacelle wall to the bore; the ring bottom between struts is arched.",
  "shell = ({outer}) ⊖ ({inner})",
  "strut = {strut}", ring "struts" "strut" 6 0.0,
  "tent = {tent}", ring "tents" "tent" 6 30.0,
  "window = {window}", ring "windows" "window" 6 30.0,
  "ring_blank = {zc 13.0 (a - 13.0) zrt} ⊖ {fr 13.01 (a - 13.01) (rs + gr) (a - rs - gr)} ⊖ {zc (rs + gr) 30.0 80.0}",
  "main = ((shell ⊖ windows) ⊕ struts ⊕ (ring_blank ⊖ tents))"].

# ---------------- combined print ----------------
# A definition's name is the text before " = " at the start of a line. Every whole word equal to
# a name gets the prefix; a word is a run of letters, digits, underscores and non-ASCII bytes.
wordByte c = (c >= 48 and c <= 57) or (c >= 65 and c <= 90) or (c >= 97 and c <= 122) or c == 95 or c >= 128.
nameOf line = i = String.indexOf " = " line; if i < 1 then "" else String.slice line 0 i.
renameLine names prefix line =
  n = String.len line;
  (out, start) = List.fold (fn acc i -> (text, from) = acc;
      inWord = wordByte (String.at line i);
      wasWord = i > 0 and wordByte (String.at line (i - 1));
      if i > 0 and inWord != wasWord then
        piece = String.slice line from i;
        (text + (if wasWord and List.has piece names then "{prefix}_{piece}" else piece), i)
      else acc) ("", 0) (List.range 0 (n - 1));
  last = String.slice line start n;
  out + (if n > 0 and wordByte (String.at line (n - 1)) and List.has last names then "{prefix}_{last}" else last).
prefixed lines prefix =
  body = List.filter (fn l -> not (String.startsWith "//" l)) lines;
  names = List.filter (fn s -> s != "") (List.map nameOf body);
  String.join nl (List.map (fn l -> renameLine names prefix l) body).

>! dir = "{repoRoot Unit}/models/turbofan-pip";
  u1 = putNow "{dir}/rotor.coscad" (String.join nl rotor + nl);
  u2 = putNow "{dir}/stator.coscad" (String.join nl stator + nl);
  u3 = putNow "{dir}/turbofan.coscad" ("// Print-in-place turbofan: rotor and stator in print position (fan on the bed). Two separate bodies, 0.35 mm bearing gap." + nl
    + prefixed rotor "r" + nl + prefixed stator "s" + nl + "main = r_main ⊕ s_main" + nl);
  print "wrote rotor.coscad, stator.coscad and turbofan.coscad in {dir}".
