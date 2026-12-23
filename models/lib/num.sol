# Shared numerics for model generators and studies (Sol has + - * /, Num.sqrt,
# Num.floor, Num.round, Num.div and Numeric.abs/min/max, but no libm).
#
#   N = use "../lib/num".      N.sin x   N.fixed 4 x   N.repr x   N.fmin a b
#
# Trig and exp use Cody-Waite argument reduction and Taylor polynomials on a
# small interval; results agree with the platform libm to about 1 ulp, which
# is enough for fixed-decimal output. Formatting follows Python: `fixed n x`
# is f"{x:.nf}", `trim x` is the CoScad generators' f() (4 places, trailing
# zeros dropped), `repr x` is repr(float(x)).
#
# Sol numbers (0.17 and later): Int and F64 do not mix. Everything here takes and
# gives F64 unless its signature says otherwise; convert with F64.ofInt, Num.floor,
# Num.round. `/` on two Ints floors (7 / 2 = 3). F64.str and "{x}" cut a float to 15
# digits (49.4 prints as 49.3999999999999): print floats with `fixed`, `trim` or `repr`.
# Limits: `fixed` is exact while |x|*10^n < 2^53; `repr` is the shortest text that reads
# back as the same float for 1e-30 < |x| < 1e22 and 17 digits outside that.

pi = 3.141592653589793.
halfPi = 1.5707963267948966.
# pi/2 in three parts (fdlibm pio2_1, pio2_2, pio2_2t); the first two have 33
# significant bits, so k*part is exact for |k| < 2^20.
piO2Hi = 1.5707963267341256.
piO2Mid = 6.077100506303966e-11.
piO2Lo = 2.0222662487959506e-21.
ln2Hi = 0.6931471803691238.
ln2Lo = 1.9082149292705877e-10.

radians : F64 -> F64 .
radians d = (d * pi) / 180.0.
degrees : F64 -> F64 .
degrees r = (r * 180.0) / pi.
abs : F64 -> F64 .
abs x = if x < 0.0 then 0.0 - x else x.
iabs : Int -> Int .
iabs k = if k < 0 then 0 - k else k.
sign : F64 -> F64 .
sign x = if x < 0.0 then 0.0 - 1.0 else 1.0.
hypot : F64 -> F64 -> F64 .
hypot a b = Num.sqrt (a * a + b * b).
clamp : F64 -> F64 -> F64 -> F64 .
clamp lo hi x = if x < lo then lo else if x > hi then hi else x.
# Lesser and greater. When neither comparison holds (NaN, or +0 against -0),
# these keep the second argument. fminFirst and fmaxFirst keep the first.
# Ordered numbers agree, so a generator's text does not change either way.
fmin : F64 -> F64 -> F64 .
fmin a b = if a < b then a else b.
fmax : F64 -> F64 -> F64 .
fmax a b = if a > b then a else b.
fminFirst : F64 -> F64 -> F64 .
fminFirst a b = if b < a then b else a.
fmaxFirst : F64 -> F64 -> F64 .
fmaxFirst a b = if b > a then b else a.
square : F64 -> F64 .
square x = x * x.

# Horner over coefficients from highest to lowest power.
horner : List F64 -> F64 -> F64 .
horner cs x = List.fold (fn acc c -> acc * x + c) 0.0 cs.

# sin and cos on |r| <= pi/4 (Taylor to degree 17 and 18).
sinCoeffs = [1.0 / 355687428096000.0, 0.0 - 1.0 / 1307674368000.0, 1.0 / 6227020800.0,
             0.0 - 1.0 / 39916800.0, 1.0 / 362880.0, 0.0 - 1.0 / 5040.0, 1.0 / 120.0, 0.0 - 1.0 / 6.0, 1.0].
cosCoeffs = [0.0 - 1.0 / 6402373705728000.0, 1.0 / 20922789888000.0, 0.0 - 1.0 / 87178291200.0,
             1.0 / 479001600.0, 0.0 - 1.0 / 3628800.0, 1.0 / 40320.0, 0.0 - 1.0 / 720.0,
             1.0 / 24.0, 0.0 - 0.5, 1.0].
# Horner unrolled with literal coefficients (top-level values are re-evaluated
# on every reference in Sol 0.13, so constants are inlined here).
kSin : F64 -> F64 .
kSin r = x = r * r; r * ((((((((2.8114572543455206e-15 * x - 7.647163731819816e-13) * x + 1.6059043836821613e-10) * x - 2.505210838544172e-8) * x + 2.7557319223985893e-6) * x - 0.0001984126984126984) * x + 0.008333333333333333) * x - 0.16666666666666666) * x + 1.0).
kCos : F64 -> F64 .
kCos r = x = r * r; ((((((((((0.0 - 1.5619206968586225e-16) * x + 4.779477332387385e-14) * x - 1.1470745597729725e-11) * x + 2.08767569878681e-9) * x - 2.755731922398589e-7) * x + 2.48015873015873e-5) * x - 0.001388888888888889) * x + 0.041666666666666664) * x - 0.5) * x + 1.0).

# Reduce x to r in [-pi/4, pi/4] with x = k*pi/2 + r; returns (k mod 4, r).
reduce : F64 -> (Int, F64) .
reduce x =
  k = Num.round (x / halfPi);
  kf = F64.ofInt k;
  r = ((x - kf * piO2Hi) - kf * piO2Mid) - kf * piO2Lo;
  # Sol's % keeps the dividend's sign, so a negative k needs folding into 0..3.
  ((k % 4 + 4) % 4, r).
quadrantSin : Int -> F64 -> F64 .
quadrantSin q r | q == 0 = kSin r.
quadrantSin q r | q == 1 = kCos r.
quadrantSin q r | q == 2 = 0.0 - kSin r.
quadrantSin q r = 0.0 - kCos r.
sin : F64 -> F64 .
sin x = (q, r) = reduce x; quadrantSin q r.
cos : F64 -> F64 .
cos x = (q, r) = reduce x; quadrantSin ((q + 1) % 4) r.
tan : F64 -> F64 .
tan x = sin x / cos x.

# atan: atan(x) = pi/2 - atan(1/x) for |x| > 1, then two half-angle steps
# (atan x = 2 atan(x / (1 + sqrt(1 + x^2)))) bring |x| under 0.2, where the
# series converges quickly.
atanSeries : F64 -> F64 .
atanSeries x =
  x2 = x * x;
  (acc, term) = List.fold (fn st n -> (a, t) = st; (a + t / F64.ofInt n, 0.0 - t * x2)) (0.0, x) (List.map (fn i -> 2 * i + 1) (List.range 0 20));
  acc.
atanSmall : F64 -> F64 .
atanSmall x =
  h1 = x / (1.0 + Num.sqrt (1.0 + x * x));
  h2 = h1 / (1.0 + Num.sqrt (1.0 + h1 * h1));
  4.0 * atanSeries h2.
atan : F64 -> F64 .
atan x | x > 1.0 = halfPi - atanSmall (1.0 / x).
atan x | x < 0.0 - 1.0 = 0.0 - halfPi - atanSmall (1.0 / x).
atan x = atanSmall x.
atan2 : F64 -> F64 -> F64 .
atan2 y x | x > 0.0 = atan (y / x).
atan2 y x | and (x < 0.0) (y >= 0.0) = atan (y / x) + pi.
atan2 y x | x < 0.0 = atan (y / x) - pi.
atan2 y x | y > 0.0 = halfPi.
atan2 y x | y < 0.0 = 0.0 - halfPi.
atan2 y x = 0.0.
asin : F64 -> F64 .
asin x = atan2 x (Num.sqrt (1.0 - x * x)).
acos : F64 -> F64 .
acos x = atan2 (Num.sqrt (1.0 - x * x)) x.

# exp: x = k ln2 + r, |r| <= ln2/2, Taylor to degree 20, then scale by 2^k.
pow2 : Int -> F64 .
pow2 k =
  base = if k >= 0 then 2.0 else 0.5;
  List.fold (fn acc i -> acc * base) 1.0 (List.range 1 (iabs k)).
expSeries : F64 -> F64 .
expSeries r =
  (acc, term) = List.fold (fn st n -> (a, t) = st; t2 = (t * r) / F64.ofInt n; (a + t2, t2)) (1.0, 1.0) (List.range 1 20);
  acc.
exp : F64 -> F64 .
exp x =
  k = Num.round (x / 0.6931471805599453);
  kf = F64.ofInt k;
  r = (x - kf * ln2Hi) - kf * ln2Lo;
  expSeries r * pow2 k.
# natural log by Newton on exp (enough for occasional use)
# natural log: Newton on exp from a bit-length estimate
ln : F64 -> F64 .
ln x =
  _ = if x <= 0.0 then error "log of a non-positive number" else Unit;
  List.fold (fn y i -> y - 1.0 + x / exp y) (if x > 1.0 then x - 1.0 else 0.0 - 1.0) (List.range 1 60).
pow : F64 -> F64 -> F64 .
pow x y = exp (y * ln x).

# ---- formatting ---------------------------------------------------------------

take : Int -> String -> String .
take n s = String.slice s 0 n.
drop : Int -> String -> String .
drop n s = String.slice s n (String.len s).

pow10 : Int -> Int .
pow10 n = List.fold (fn acc i -> acc * 10) 1 (List.range 1 n).
# 10^n as a float, exact for 0 <= n <= 22.
pow10f : Int -> F64 .
pow10f n = List.fold (fn acc i -> acc * 10.0) 1.0 (List.range 1 n).
zeros : Int -> String .
zeros n = String.join "" (List.map (fn i -> "0") (List.range 1 n)).
padLeft : Int -> String -> String -> String .
padLeft w c s = if String.len s >= w then s else String.join "" (List.map (fn i -> c) (List.range 1 (w - String.len s))) + s.
digitsOf : Int -> String .
digitsOf n = str n.
# Exact product a*b = p + e (Dekker), used to settle rounding ties exactly.
splitHi : F64 -> F64 .
splitHi a = c = 134217729.0 * a; c - (c - a).
twoProd : F64 -> F64 -> (F64, F64) .
twoProd a b =
  p = a * b;
  ah = splitHi a; al = a - ah; bh = splitHi b; bl = b - bh;
  (p, ((ah * bh - p) + ah * bl + al * bh) + al * bl).
# Python f"{x:.nf}" rounds the exact binary value, half to even on true ties.
# Valid while |x| * 10^n stays below 2^53 (about 9e11 at four places).
roundScaled : Int -> F64 -> Int .
roundScaled n ax =
  (sv, err) = twoProd ax (pow10f n);
  k = Num.floor sv;
  frac = sv - F64.ofInt k;
  if frac > 0.5 then k + 1 else if frac < 0.5 then k
  else if err > 0.0 then k + 1 else if err < 0.0 then k
  else if k % 2 == 0 then k else k + 1.
fixedBody : Int -> Int -> String .
fixedBody n scaled =
  whole = digitsOf (scaled / pow10 n);
  if n == 0 then whole else "{whole}.{padLeft n "0" (digitsOf (scaled % pow10 n))}".
fixed : Int -> F64 -> String .
fixed n x =
  body = fixedBody n (roundScaled n (abs x));
  if x < 0.0 then "-" + body else body.
# The generators' f(): fixed 4, trailing zeros and a bare point dropped.
# drop trailing zeros after a decimal point, then a bare point
countTrailing : Int -> String -> Int .
countTrailing c s = List.fold (fn acc i -> if and (acc == i - 1) (String.at s (String.len s - i) == c) then i else acc) 0 (List.range 1 (String.len s)).
countLeading : Int -> String -> Int .
countLeading c s = List.fold (fn acc i -> if and (acc == i) (String.at s i == c) then i + 1 else acc) 0 (List.range 0 (String.len s - 1)).
stripZeros : String -> String .
stripZeros s =
  t = if String.contains "." s then take (String.len s - countTrailing 48 s) s else s;
  if String.endsWith "." t then take (String.len t - 1) t else t.
trim : F64 -> String .
trim x =
  s = stripZeros (fixed 4 x);
  if s == "-0" then "0" else s.

# Python repr of a float: the shortest digits that read back as the same float.
dropTrailingZeros : String -> String .
dropTrailingZeros s = take (String.len s - countTrailing 48 s) s.
# digits d (no point) with decimal exponent e10 meaning value = 0.d * 10^e10
positional : Bool -> String -> Int -> String .
positional neg d e10 =
  n = String.len d;
  body = if e10 <= 0 then "0." + zeros (0 - e10) + d
         else if e10 >= n then d + zeros (e10 - n) + ".0"
         else take e10 d + "." + drop e10 d;
  if neg then "-" + body else body.
scientific : Bool -> String -> Int -> String .
scientific neg d e10 =
  e = e10 - 1;
  m = if String.len d == 1 then d else take 1 d + "." + drop 1 d;
  es = if e < 0 then "-" + padLeft 2 "0" (str (0 - e)) else "+" + padLeft 2 "0" (str e);
  (if neg then "-" else "") + m + "e" + es.
# The decimal exponent e with 10^e <= ax < 10^(e+1), for ax > 0.
decade : F64 -> Int .
decade ax =
  up = List.fold (fn acc i -> if ax >= pow10f i then i else acc) 0 (List.range 0 22);
  down = List.fold (fn acc i -> if acc == 0 and ax * pow10f i >= 1.0 then i else acc) 0 (List.range 1 44);
  if ax >= 1.0 then up else 0 - down.
# ax * 10^(k+3) cut to an integer (18 digits when ax * 10^k has 15), and whether nothing
# was cut off: the first 15 digits come from an exact product, three more from its
# remainder. Cut, not rounded, so that rounding it again to fewer digits is right.
digits18 : F64 -> Int -> (Int, Bool) .
digits18 ax k =
  (p1, e1) = twoProd ax (pow10f (if k > 22 then 22 else k));
  more = pow10f (if k > 22 then k - 22 else 0);
  (p, e2) = twoProd p1 more;
  e = e2 + e1 * more;
  whole = Num.floor p;
  scaled = ((p - F64.ofInt whole) + e) * 1000.0;
  rest = Num.floor scaled;
  (whole * 1000 + rest, e == 0.0 and scaled == F64.ofInt rest).
# 1e15 <= ax < 2^53 still has halves and quarters: its whole digits, then three more.
bigDigits : F64 -> (String, Bool) .
bigDigits ax =
  whole = Num.floor ax;
  scaled = (ax - F64.ofInt whole) * 1000.0;
  rest = Num.floor scaled;
  (str whole + padLeft 3 "0" (str rest), scaled == F64.ofInt rest).
# The digit string d rounded to n digits, half to even when `exact` says d is the whole
# number; (digits, 1 if it carried into a new digit).
roundDigits : Int -> String -> Bool -> (String, Int) .
roundDigits n d exact =
  v = unwrap (Try.parseInt (take (n + 1) d));
  tail = drop (n + 1) d;
  tie = v % 10 == 5 and exact and countTrailing 48 tail == String.len tail;
  up = v % 10 > 5 or (v % 10 == 5 and (not tie or (v / 10) % 2 == 1));
  t = str (v / 10 + (if up then 1 else 0));
  if String.len t > n then (take n t, 1) else (padLeft n "0" t, 0).
reprDigits : F64 -> (String, Int) .
reprDigits ax =
  e0 = decade ax;
  big = e0 > 14;
  (cut, exactCut) = digits18 ax (if big then 0 else 14 - e0);
  (bigRaw, bigExact) = bigDigits ax;
  raw = if big then bigRaw else str cut;
  exact = if big then bigExact else exactCut;
  # the cut can land one digit long or short when ax sits at a power of ten
  e = if big then String.len raw - 4 else e0 + (String.len raw - 18);
  d18 = if String.len raw >= 18 then raw else raw + zeros (18 - String.len raw);
  List.fold (fn acc n ->
      (best, be) = acc;
      (c, carry) = roundDigits n d18 exact;
      back = Try.parseF64 (positional False c (e + carry + 1));
      same = case back of Ok y -> y == ax | Err _ -> False;
      if best == "" and (same or n == 17) then (c, e + carry + 1) else acc) ("", 0) (List.range 1 17).
repr : F64 -> String .
repr x =
  neg = x < 0.0;
  (d0, e10) = if x == 0.0 then ("", 1) else reprDigits (abs x);
  d1 = dropTrailingZeros d0;
  d = if d1 == "" then "0" else d1;
  # Python switches to exponent form when the exponent is < -4 or >= 16
  if x == 0.0 then "0.0"
  else if or (e10 - 1 < 0 - 4) (e10 - 1 >= 16) then scientific neg d e10
  else positional neg d e10.
# A number as CoScad source text, the generators' ps(): a whole number without a
# point, anything else as repr (the shortest text that reads back as the same float).
ps : F64 -> String .
ps x = n = Num.floor x; if F64.ofInt n == x then str n else repr x.
# As ps, but a non-whole number is fixed to `places` decimals instead of repr.
# belt-prop-drive writes four places; the other generators use ps.
psFixed : Int -> F64 -> String .
psFixed places x = n = Num.floor x; if F64.ofInt n == x then str n else fixed places x.
