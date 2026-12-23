# Long tweezers v2 (2026-11-29): rigid arms, a short root hinge and a zig-zag compression spring.
#
# v1 printed well (good balance, no permanent set); the owner wanted the next one slightly more rigid
# with a zig-zag spring whose parameters set the pushing and restoring force. So here the arms are
# rigid from x = hingeEnd to the jaws (solid frame, then the v1 Warren truss), each joined to the root
# by a short thin hinge, and the closing force comes mostly from a zig-zag spring between the arms.
# The spring sits in a pocket cut into each arm just behind the pads, where the arms close by only a
# few millimetres, so its legs bend well within PLA's range.
#
# Spring parameters (the force knobs):
#   legs     number of zig-zag legs (more legs: softer, less stress per leg, but less room between them)
#   amp      leg length along the arm, mm (longer: softer, much less stress)
#   springGap  clearance between the outer legs and the end bars, mm
#   strut    leg width in the bed plane, mm (stiffness grows with the cube)
#   springAt spring centre along the arm, mm (further from the hinge: more compression, more force)
# Hinge: hingeWidth (thickness in the bed plane) and hingeEnd (length = hingeEnd - rootEnd).
#
#   sol design.sol     writes tweezers.coscad, print.coscad, fea-spring.coscad and fea.coscad (the three load cases)
N = use "../../lib/num".

prm unused = {height = 12.0, total = 310.0, rootEnd = 18.0, slotHalf = 1.25, keyhole = 2.0,
  hingeEnd = 40.0, hingeWidth = 2.4, hingeRamp = 6.0, armWidth = 14.0, beamFrom = 106.0, beamRoot = 14.0, beamTip = 7.0,
  jaw = 285.0, jawTip = 3.0, gap = 25.0, chord = 2.4, web = 2.2, panel = 16.0, minWindow = 9.5,
  springAt = 80.0, amp = 38.0, legs = 5, strut = 2.0, springGap = 1.8, endPad = 1.6, pocketDepth = 10.0, pocketMargin = 4.0,
  padFrom = 108.0, padTo = 168.0, ribPitch = 4.0, rib = 0.8, toothPitch = 1.6, toothDepth = 0.6, toothFrom = 289.0, toothTo = 306.0,
  rootHalf = 8.0, hole = 3.0, holeX = 8.0}.

f : F64 -> String .
f x = N.fixed 3 x.
pt : (F64, F64) -> String .
pt p = (x, y) = p; f x + " " + f y.
area : List (F64, F64) -> F64 .
area pts = List.fold (fn acc i -> (x0, y0) = pts ! i; (x1, y1) = pts ! ((i + 1) % List.len pts); acc + x0 * y1 - x1 * y0) 0.0 (List.range 0 (List.len pts - 1)).
poly : F64 -> List (F64, F64) -> String .
poly h pts = ccw = if area pts < 0.0 then List.rev pts else pts;
  "(⮕ {f h} (poly " + String.join " " (List.map pt ccw) + "))".
cut : F64 -> List (F64, F64) -> String .
cut h pts = "(ζ -1 " + poly (h + 2.0) pts + ")".
mirror : List (F64, F64) -> List (F64, F64) .
mirror pts = List.map (fn p -> (x, y) = p; (x, 0.0 - y)) pts.
lerp : F64 -> F64 -> F64 -> F64 .
lerp a b t = a + (b - a) * t.

# Arm A (y > 0): inner edge as v1, straight from (rootEnd, slotHalf) to (jaw, gap / 2).
inner : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> F64 -> F64 .
inner p x = p.slotHalf + (p.gap / 2.0 - p.slotHalf) * (x - p.rootEnd) / (p.jaw - p.rootEnd).
width : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> F64 -> F64 .
width p x = if x <= p.hingeEnd then p.hingeWidth
  else if x <= p.hingeEnd + p.hingeRamp then lerp p.hingeWidth p.armWidth ((x - p.hingeEnd) / p.hingeRamp)
  else if x <= p.beamFrom - 6.0 then p.armWidth
  else if x <= p.beamFrom then lerp p.armWidth p.beamRoot ((x - (p.beamFrom - 6.0)) / 6.0)
  else if x <= p.jaw then lerp p.beamRoot p.beamTip ((x - p.beamFrom) / (p.jaw - p.beamFrom))
  else lerp p.beamTip p.jawTip ((x - p.jaw) / (p.total - p.jaw)).
outer : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> F64 -> F64 .
outer p x = inner p x + width p x.
xs : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> List F64 .
xs p = [p.rootEnd - 1.0, p.hingeEnd, p.hingeEnd + p.hingeRamp, p.beamFrom - 6.0, p.beamFrom, p.jaw, p.total].
outline : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> List (F64, F64) .
outline p = List.map (fn x -> (x, inner p x)) (xs p) + List.rev (List.map (fn x -> (x, outer p x)) (xs p)).

# Warren truss from beamFrom to the jaw (as v1).
node : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> Int -> (F64, F64) .
node p k = x = p.beamFrom + F64.ofInt k * p.panel / 2.0; (x, if k % 2 == 0 then inner p x + p.chord else outer p x - p.chord).
lineX : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> (F64, F64) -> (F64, F64) -> F64 -> ((F64, F64), (F64, F64)) .
lineX p a b side = (ax, ay) = a; (bx, by) = b; dx = bx - ax; dy = by - ay; len = Num.sqrt (dx * dx + dy * dy);
  nx = 0.0 - dy / len; ny = dx / len; o = side * p.web / 2.0; ((ax + nx * o, ay + ny * o), (dx, dy)).
meet : ((F64, F64), (F64, F64)) -> ((F64, F64), (F64, F64)) -> (F64, F64) .
meet l1 l2 = ((px, py), (dx, dy)) = l1; ((qx, qy), (ex, ey)) = l2;
  den = dx * ey - dy * ex; t = ((qx - px) * ey - (qy - py) * ex) / den; (px + t * dx, py + t * dy).
chordLine : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> Int -> ((F64, F64), (F64, F64)) .
chordLine p k = x0 = p.beamFrom; x1 = p.jaw;
  if k % 2 == 1 then ((x0, outer p x0 - p.chord), (x1 - x0, outer p x1 - outer p x0)) else ((x0, inner p x0 + p.chord), (x1 - x0, inner p x1 - inner p x0)).
window : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> Int -> List (F64, F64) .
window p k = a = node p k; b = node p (k + 1); c = node p (k + 2);
  s = if k % 2 == 0 then 1.0 else 0.0 - 1.0;
  d1 = lineX p a b (0.0 - s); d2 = lineX p b c (0.0 - s); ch = chordLine p k;
  [meet d1 ch, meet d1 d2, meet d2 ch].
windowFits : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> Int -> Bool .
windowFits p k = (x, _) = node p (k + 2); x < p.jaw - 4.0 and width p x >= p.minWindow.
windows : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> List (List (F64, F64)) .
windows p = List.filter (windowFits p) (List.range 0 (Num.floor ((p.jaw - p.beamFrom) / (p.panel / 2.0)) - 2)) |> List.map (window p).

rib : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> F64 -> List (F64, F64) .
rib p x = [(x, outer p x - 0.2), (x + 1.6, outer p (x + 1.6) - 0.2), (x + 1.6, outer p (x + 1.6) + p.rib), (x, outer p x + p.rib)].
ribs : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> List (List (F64, F64)) .
ribs p = List.map (fn i -> rib p (p.padFrom + F64.ofInt i * p.ribPitch)) (List.range 0 (Num.floor ((p.padTo - p.padFrom) / p.ribPitch))).
tooth : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> F64 -> F64 -> List (F64, F64) .
tooth p off x = x0 = x + off; [(x0, inner p x0 - 0.1), (x0 + p.toothPitch / 2.0, inner p (x0 + p.toothPitch / 2.0) + p.toothDepth), (x0 + p.toothPitch, inner p (x0 + p.toothPitch) - 0.1)].
teeth : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> F64 -> List (List (F64, F64)) .
teeth p off = List.map (fn i -> tooth p off (p.toothFrom + F64.ofInt i * p.toothPitch)) (List.range 0 (Num.floor ((p.toothTo - p.toothFrom) / p.toothPitch) - 1)).

# ---------------------------------------------------------------- the zig-zag spring
pocketFrom : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> F64 .
pocketFrom p = p.springAt - p.amp / 2.0 - p.pocketMargin - 1.5.
pocketTo : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> F64 .
pocketTo p = p.springAt + p.amp / 2.0 + p.pocketMargin + 1.5.
floor : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> F64 -> F64 .
floor p x = inner p x + p.pocketDepth.
pocket : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> List (F64, F64) .
pocket p = a = pocketFrom p; b = pocketTo p; [(a, inner p a - 0.5), (b, inner p b - 0.5), (b, floor p b), (a, floor p a)].
# The spring is a square zig-zag (meander): `legs` straight legs along the arm, joined by short links
# at alternating ends, with a post from each end bar to the outer legs. Straight legs bend over their
# whole length; a pointed zig-zag with legs this long fuses its neighbouring legs near every vertex
# (the first try, 2026-11-29: about 10 mm of each leg merged, 8-12x stiffer than the beam estimate).
# Bar on arm A's pocket floor (fused 0.4 mm into it), straight along x.
barY : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> F64 .
barY p = floor p (p.springAt + p.amp / 2.0 + 1.5) - p.endPad.
bar : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> List (F64, F64) .
bar p = a = p.springAt - p.amp / 2.0 - 1.5; b = p.springAt + p.amp / 2.0 + 1.5; y = barY p;
  [(a, y), (b, y), (b, floor p b + 0.4), (a, floor p a + 0.4)].
unit : (F64, F64) -> (F64, F64) -> (F64, F64) .
unit a b = (ax, ay) = a; (bx, by) = b; dx = bx - ax; dy = by - ay; len = Num.sqrt (dx * dx + dy * dy); (dx / len, dy / len).
add : (F64, F64) -> (F64, F64) -> F64 -> (F64, F64) .
add q d k = (qx, qy) = q; (dx, dy) = d; (qx + k * dx, qy + k * dy).
seg : F64 -> (F64, F64) -> (F64, F64) -> List (F64, F64) .
seg w a b = d = unit a b; (dx, dy) = d; n = (0.0 - dy, dx); r = w / 2.0;
  [add a n r, add b n r, add b n (0.0 - r), add a n (0.0 - r)].
joint : F64 -> F64 -> (F64, F64) -> String .
joint h w q = (x, y) = q; "(χ {f x} (ψ {f y} (◎ {f (w / 2.0)} {f h})))".
# Leg centre lines between bars at y = -yb and +yb (inner edges).
legY : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> F64 -> Int -> F64 .
legY p yb k = lerp (0.0 - yb + p.springGap + p.strut / 2.0) (yb - p.springGap - p.strut / 2.0) (Num.div k (p.legs - 1)).
meander : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> F64 -> F64 -> String .
meander p h yb = l = p.springAt - p.amp / 2.0; r = p.springAt + p.amp / 2.0; w = p.strut;
  legs = List.map (fn k -> y = legY p yb k; seg w (l, y) (r, y)) (List.range 0 (p.legs - 1));
  links = List.map (fn k -> x = if k % 2 == 0 then r else l; seg w (x, legY p yb k) (x, legY p yb (k + 1))) (List.range 0 (p.legs - 2));
  topX = if (p.legs - 1) % 2 == 0 then r else l;
  posts = [seg w (l, 0.0 - yb - 0.3) (l, legY p yb 0), seg w (topX, legY p yb (p.legs - 1)) (topX, yb + 0.3)];
  corners = List.concat (List.map (fn k -> [(l, legY p yb k), (r, legY p yb k)]) (List.range 0 (p.legs - 1)));
  String.join " ⊕ " (List.map (poly h) (legs + links + posts) + List.map (joint h w) corners).
spring : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> String .
spring p = meander p p.height (barY p) + " ⊕ " + poly p.height (bar p) + " ⊕ " + poly p.height (mirror (bar p)).
springReport : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> String .
springReport p = yb = barY p; pitch = legY p yb 1 - legY p yb 0;
  "spring: {p.legs} legs {f p.strut} x {f p.amp} mm, span {f (2.0 * yb)} mm, leg gap {f (pitch - p.strut)} mm, bar gap {f p.springGap} mm".

armA : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> String .
armA p = h = p.height;
  body = String.join " ⊕ " ([poly h (outline p)] + List.map (poly h) (ribs p));
  holes = [cut h (pocket p)] + List.map (cut h) (windows p) + List.map (cut h) (teeth p 0.0);
  "(" + body + ")" + String.join "" (List.map (fn c -> " ⊖ " + c) holes).
armB : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> String .
armB p = h = p.height;
  body = String.join " ⊕ " ([poly h (mirror (outline p))] + List.map (fn r -> poly h (mirror r)) (ribs p));
  holes = [cut h (mirror (pocket p))] + List.map (fn w -> cut h (mirror w)) (windows p) + List.map (fn t -> cut h (mirror t)) (teeth p (p.toothPitch / 2.0));
  "(" + body + ")" + String.join "" (List.map (fn c -> " ⊖ " + c) holes).
root : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> String .
root p = poly p.height [(0.0, 0.0 - p.rootHalf + 3.0), (3.0, 0.0 - p.rootHalf), (p.rootEnd, 0.0 - p.rootHalf), (p.rootEnd, p.rootHalf), (3.0, p.rootHalf), (0.0, p.rootHalf - 3.0)].
relief : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> String .
relief p = "(χ {f p.rootEnd} (ζ -1 (◎ {f p.keyhole} {f (p.height + 2.0)})))".
slot : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> String .
slot p = cut p.height [(p.rootEnd, 0.0 - p.slotHalf), (p.rootEnd + 2.0, 0.0 - inner p (p.rootEnd + 2.0)), (p.rootEnd + 2.0, inner p (p.rootEnd + 2.0)), (p.rootEnd, p.slotHalf)].
hang : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> String .
hang p = "(χ {f p.holeX} (ζ -1 (◎ {f p.hole} {f (p.height + 2.0)})))".
tweezers : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> String .
tweezers p = "((" + String.join " ⊕ " [root p, armA p, armB p] + ") ⊖ " + relief p + " ⊖ " + slot p + " ⊖ " + hang p + ") ⊕ " + spring p.
ears : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> String .
ears p = String.join " ⊕ " (List.map (fn q -> (x, y) = q; "(χ {f x} (ψ {f y} (◎ 7 0.2)))")
  [(2.0, 0.0), (p.total - 2.0, inner p p.total + 1.5), (p.total - 2.0, 0.0 - inner p p.total - 1.5)]).

# ---------------------------------------------------------------- FEA cases
# Spring alone, as a plane problem: 3 mm tall (stiffness scales with height, stress does not), flat
# end blocks, the -y block clamped, 1 N compressing the +y block. Span = the pocket-to-pocket span at springAt.
springFea : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> List String .
springFea p = h = 3.0; yb = barY p; a = p.springAt - p.amp / 2.0 - 1.5; b = p.springAt + p.amp / 2.0 + 1.5;
  block = [(a, yb), (b, yb), (b, yb + 3.0), (a, yb + 3.0)];
  ["// Square zig-zag spring alone, 3 mm tall (stiffness scales with height, stress does not) (generated by design.sol).",
   "// {springReport p}",
   "main = " + meander p h yb + " ⊕ " + poly h block + " ⊕ " + poly h (mirror block),
   "", "support fwd", "load bak 0 -1 0", "stress material=pla safety=2 cell=0.5"].
marker : String -> F64 -> F64 -> F64 -> String .
marker name x y z = "(χ {f x} (ψ {f y} (ζ {f z} (▬ 0.4 0.4 0.4)))) |> datum {name} ctr 0 0 0".
padXs : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> List F64 .
padXs p = List.map (fn i -> p.padFrom + 6.0 + F64.ofInt i * 12.0) (List.range 0 4).
jawXs : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> List F64 .
jawXs p = [p.toothFrom + 2.0, (p.toothFrom + p.toothTo) / 2.0, p.toothTo - 2.0].
markers : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> List String .
markers p = List.map (fn i -> x = padXs p ! i; "a{i} = " + marker "padA{i}" x (outer p x - 0.2) (p.height / 2.0)) (List.range 0 4) +
  List.map (fn i -> x = padXs p ! i; "b{i} = " + marker "padB{i}" x (0.0 - outer p x + 0.2) (p.height / 2.0)) (List.range 0 4) +
  List.map (fn i -> x = jawXs p ! i; "c{i} = " + marker "jawA{i}" x (inner p x + 0.7) (p.height / 2.0)) (List.range 0 2) +
  List.map (fn i -> x = jawXs p ! i; "d{i} = " + marker "jawB{i}" x (0.0 - inner p x - 0.7) (p.height / 2.0)) (List.range 0 2).
markerNames = ["a0", "a1", "a2", "a3", "a4", "b0", "b1", "b2", "b3", "b4", "c0", "c1", "c2", "d0", "d1", "d2"].
# Both arms loaded oppositely; the root block's back face is clamped. 1 N per arm.
fullCase : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> String -> List String -> List String .
fullCase p name loads = ["// Full tweezers v2, case {name} (generated by design.sol).", "tw = " + tweezers p] + markers p +
  ["main = tw" + String.join "" (List.map (fn m -> " ⊕ " + m) markerNames), "", "support lft"] + loads + ["stress material=pla safety=2 cell=1.2"].
# One source for the three unit-load cases: the same solid, supports and mesh, a `case` per load set.
# (Until 2026-12-05 each case had its own file, fea-close/tip/side.coscad; those stay as the record
# of the first runs and are no longer written.)
fullCases : {height : F64, total : F64, rootEnd : F64, slotHalf : F64, keyhole : F64, hingeEnd : F64, hingeWidth : F64, hingeRamp : F64, armWidth : F64, beamFrom : F64, beamRoot : F64, beamTip : F64, jaw : F64, jawTip : F64, gap : F64, chord : F64, web : F64, panel : F64, minWindow : F64, springAt : F64, amp : F64, legs : Int, strut : F64, springGap : F64, endPad : F64, pocketDepth : F64, pocketMargin : F64, padFrom : F64, padTo : F64, ribPitch : F64, rib : F64, toothPitch : F64, toothDepth : F64, toothFrom : F64, toothTo : F64, rootHalf : F64, hole : F64, holeX : F64} -> List String .
fullCases p = ["// Full tweezers v2, three unit-load cases (generated by design.sol).", "tw = " + tweezers p] + markers p +
  ["main = tw" + String.join "" (List.map (fn m -> " ⊕ " + m) markerNames), "", "support lft", "stress material=pla safety=2 cell=1.2",
   "// close: 1 N on each arm's pads", "case close"] + closeLoads +
  ["// tip: 1 N outward on each jaw", "case tip"] + tipLoads +
  ["// side: 1 N along z on jaw A", "case side"] + sideLoads.
closeLoads = List.map (fn i -> "load @padA{i} 0 -0.2 0") (List.range 0 4) + List.map (fn i -> "load @padB{i} 0 0.2 0") (List.range 0 4).
tipLoads = List.map (fn i -> "load @jawA{i} 0 0.333333 0") (List.range 0 2) + List.map (fn i -> "load @jawB{i} 0 -0.333333 0") (List.range 0 2).
sideLoads = List.map (fn i -> "load @jawA{i} 0 0 0.333333") (List.range 0 2).

saveFile path text = ProcessResult code _ err = unwrap (Proc.query (ProcessSpec ["sh", "-c", "cat > \"$1\"", "w", path] "" [] text 0));
  if code == 0 then print "wrote {path}" else error err.
nl = String.fromCode 10.
> p = prm Unit;
  here = String.trim (unwrap (IO.cwd Unit));
  u0 = if String.endsWith "models/long-tweezers/v2" here then Unit else error "run from models/long-tweezers/v2";
  model = "tweezers = " + tweezers p;
  u1 = saveFile "tweezers.coscad" (String.join nl ["// Long PLA tweezers v2, design frame (generated by design.sol).", model, "main = tweezers", ""]);
  u2 = saveFile "print.coscad" (String.join nl ["// Long PLA tweezers v2 on the bed diagonal with mouse ears (generated by design.sol).", model,
    "ears = " + ears p, "main = ω -45 (χ {f (0.0 - p.total / 2.0)} (tweezers ⊕ ears))", ""]);
  u3 = saveFile "fea-spring.coscad" (String.join nl (springFea p) + nl);
  u4 = saveFile "fea.coscad" (String.join nl (fullCases p) + nl);
  print "{springReport p}; windows per arm {List.len (windows p)}".
