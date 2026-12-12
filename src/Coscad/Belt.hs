-- | Belt drive analysis by arithmetic on the layout: one closed toothed belt
-- round any number of pulleys in a plane. From the pulley centres, tooth
-- counts and the belt's length it works out the path, the wrap and teeth in
-- mesh at each pulley and what a tensioner's travel covers; from the loads
-- on the driven pulleys (lead screws, journal friction, a plain drag torque)
-- it works out the span tensions, the pull each pulley's teeth must carry
-- against a first-order estimate of what they hold, the tension below which
-- the belt jumps, and the drag at each pulley that would make it jump.
--
-- No meshes are read. Pulleys are listed in the order the belt meets them;
-- lengths are mm, forces N, torques N mm. Friction coefficients are inputs:
-- the report says what would follow from them, not what a printed part has.
module Coscad.Belt
  ( BeltPulley (..), BeltGeometry (..), beltGeometry, beltGeometryNamed, screwTorques, processBelt
  ) where

import Coscad.IO (readFileUtf8)
import Coscad.Json
import Coscad.Report
import Coscad.Validate (finite)
import Control.Monad (unless, when)
import Data.List (foldl')
import Data.Maybe (fromMaybe, isJust, isNothing)
import Text.Printf (printf)

type V2 = (Double, Double)

data Screw = Screw
  { scLead :: Double, scRadius :: Double, scFriction :: Double, scFlank :: Double, scAxial :: Double
  , scRaises :: Raises }

-- | Which way of belt travel lifts a screw's load: the listed order
-- (forward), the other way (reverse), or either (both, the conservative
-- choice for a load that is pushed both ways).
data Raises = RaisesForward | RaisesReverse | RaisesBoth
  deriving (Eq)

raisesName :: Raises -> String
raisesName RaisesForward = "forward"
raisesName RaisesReverse = "reverse"
raisesName RaisesBoth = "both"

-- Does running in direction dirn (+1 listed order, -1 the other way) raise the load?
raisesIn :: Raises -> Double -> Bool
raisesIn RaisesForward d = d > 0
raisesIn RaisesReverse d = d < 0
raisesIn RaisesBoth _ = True

data Bearing = Bearing
  { brRadius :: Double, brFriction :: Double, brClearance :: Maybe Double
  , brThrustRadius :: Double, brWeight :: Double }

data BeltPulley = BeltPulley
  { bpName :: String
  , bpAt :: V2
  , bpTeeth :: Maybe Int          -- ^ Nothing: a smooth pulley
  , bpRadius :: Double            -- ^ pitch-line radius
  , bpSign :: Double              -- ^ +1 when the belt turns left round it, -1 right
  , bpDrive :: Maybe (Maybe Double)   -- ^ the drive, with its available torque when known
  , bpTensioner :: Maybe (V2, Double, Double)
  , bpBearing :: Maybe Bearing
  , bpScrew :: Maybe Screw
  , bpDrag :: Double
  }

data BeltGeometry = BeltGeometry
  { bgHeadings :: [V2]            -- ^ unit direction of the span leaving each pulley
  , bgSpans :: [Double]           -- ^ free length of the span leaving each pulley
  , bgWraps :: [Double]           -- ^ radians of belt on each pulley
  , bgLength :: Double
  }

-- | The path of a belt round circles (centre, pitch radius, sign), in order.
-- The pulleys are named by their place in the list in any error.
beltGeometry :: [(V2, Double, Double)] -> Either String BeltGeometry
beltGeometry cs = beltGeometryNamed ["pulley " ++ show k | k <- [1 :: Int .. length cs]] cs

-- | 'beltGeometry' with the pulleys' names for its errors. Refused, as no
-- belt can run that way: two pitch circles that overlap or touch; a span
-- that runs through a pulley it does not join; a pulley whose declared side
-- makes the belt cross itself there (its spans in and out cross, wrapping
-- nearly a full turn: the side is the wrong way round); and a path that
-- winds round more than once. A crossed drive, whose spans in and out of a
-- pulley both go to pulleys on the other side, is a deliberate crossing.
beltGeometryNamed :: [String] -> [(V2, Double, Double)] -> Either String BeltGeometry
beltGeometryNamed names0 cs
  | n < 2 = Left "a belt needs at least two pulleys"
  | otherwise = do
      mapM_ overlap [(i, j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1]]
      spans <- mapM tangent [(i, cs !! i, cs !! ((i + 1) `mod` n)) | i <- [0 .. n - 1]]
      let heads = map fst spans
          lens = map snd spans
          angs = [atan2 uy ux | (ux, uy) <- heads]
          before = last angs : angs
          wraps = [norm (s * (out - inn)) | ((_, _, s), inn, out) <- zip3 cs before angs]
          total = sum lens + sum [r * w | ((_, r, _), w) <- zip cs wraps]
          -- where each span leaves its pulley and meets the next
          starts = [ (cx + s * r * uy, cy - s * r * ux) | (((cx, cy), r, s), (ux, uy)) <- zip cs heads ]
          ends = [ (px + l * ux, py + l * uy) | ((px, py), (ux, uy), l) <- zip3 starts heads lens ]
      mapM_ (throughPulley starts ends) [(j, k) | j <- [0 .. n - 1], k <- [0 .. n - 1], k /= j, k /= (j + 1) `mod` n]
      mapM_ (crossesAt lens wraps) [0 .. n - 1]
      let turning = sum [s * w | ((_, _, s), w) <- zip cs wraps] / (2 * pi)
      when (abs turning > 1 + 1.0e-6)
        (Left ("the belt winds round " ++ show (round (abs turning) :: Int) ++ " times: a pulley's side is the wrong way round"))
      Right (BeltGeometry heads lens wraps total)
  where
    n = length cs
    names = take n (names0 ++ ["pulley " ++ show k | k <- [length names0 + 1 ..]])
    nameOf i = names !! i
    sideOf (_, _, s) = s
    f2 x = printf "%.2f" x :: String
    norm a = let t = a - 2 * pi * fromIntegral (floor (a / (2 * pi)) :: Int) in if t < 0 then t + 2 * pi else t
    overlap (i, j) =
      let ((x1, y1), r1, _) = cs !! i
          ((x2, y2), r2, _) = cs !! j
          l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      in when (l <= r1 + r2)
           (Left (nameOf i ++ " and " ++ nameOf j ++ " overlap: their centres are " ++ f2 l
                  ++ " mm apart and their pitch radii add to " ++ f2 (r1 + r2) ++ " mm"))
    tangent (i, ((x1, y1), r1, s1), ((x2, y2), r2, s2)) =
      let dx = x2 - x1; dy = y2 - y1
          l = sqrt (dx * dx + dy * dy)
          k = s2 * r2 - s1 * r1
      in if l <= abs k || l == 0
           then Left (nameOf i ++ " and " ++ nameOf ((i + 1) `mod` n) ++ " overlap or sit one inside the other: no belt span joins them")
           else let psi = atan2 dy dx + acos (k / l)
                in Right ((sin psi, negate (cos psi)), sqrt (l * l - k * k))
    -- the span leaving pulley j against a pulley k it does not touch
    throughPulley starts ends (j, k) =
      let (ax, ay) = starts !! j
          (bx, by) = ends !! j
          ((cx, cy), r, _) = cs !! k
          ex = bx - ax; ey = by - ay
          ee = ex * ex + ey * ey
          t = if ee > 0 then max 0 (min 1 (((cx - ax) * ex + (cy - ay) * ey) / ee)) else 0
          d = sqrt ((ax + t * ex - cx) ^ (2 :: Int) + (ay + t * ey - cy) ^ (2 :: Int))
      in when (d < r - 1.0e-9 * max 1 r)
           (Left ("the span " ++ nameOf j ++ " to " ++ nameOf ((j + 1) `mod` n) ++ " runs through " ++ nameOf k
                  ++ ", " ++ f2 (r - d) ++ " mm inside its pitch circle"))
    -- Two tangents to one circle meet r |tan (w/2)| from the tangent points.
    -- Over half a turn of wrap that point is behind the belt's arrival and
    -- ahead of its departure, so if both spans reach it they cross.
    -- Intent: a plain "wrap > 180 deg" test would refuse real drives: the
    -- larger pulley of an unequal open drive wraps 180 + 2 asin((R - r)/C),
    -- and both pulleys of a close crossed drive wrap up to nearly 360. What
    -- is actually wrong with a wrong-side idler is that the belt crosses
    -- itself there. The open drive's spans meet beyond the small pulley
    -- (r |tan (w/2)| is longer than the span), so they do not trip it. A crossed
    -- drive's spans really do cross, so a pulley whose spans in and out both
    -- go to opposite-side pulleys is let through as a deliberate crossing.
    -- The winding-number check after it is a backstop for wrong-side cases
    -- whose spans are too short to reach the meeting point.
    crossesAt lens wraps i =
      let prev = (i - 1) `mod` n
          next = (i + 1) `mod` n
          (_, r, s) = cs !! i
          w = wraps !! i
          reach = r * abs (tan (w / 2))
          crossed = sideOf (cs !! prev) /= s && sideOf (cs !! next) /= s
      in when (w > pi + 1.0e-9 && lens !! prev >= reach && lens !! i >= reach && not crossed)
           (Left (nameOf i ++ ": the belt would wrap it " ++ printf "%.1f" (w * 180 / pi)
                  ++ " degrees and cross itself there (its spans in and out cross): its side is the wrong way round, or it is not touching the belt"))

-- | Torque to raise and to lower a load on a screw thread (lead, mean
-- radius, friction, flank half-angle in degrees, axial load). A raising
-- torque of Nothing means friction locks the thread; a lowering torque
-- below zero means the load winds the screw down by itself.
screwTorques :: Double -> Double -> Double -> Double -> Double -> (Maybe Double, Double)
screwTorques lead r mu flankDeg w =
  let tanL = lead / (2 * pi * r)
      mu' = mu / cos (flankDeg * pi / 180)
      up = if mu' * tanL >= 1 then Nothing else Just (w * r * (tanL + mu') / (1 - mu' * tanL))
  in (up, w * r * (mu' - tanL) / (1 + mu' * tanL))

data Run = Run
  { rnTensions :: [Double]      -- ^ span leaving each pulley
  , rnPull :: [Double]          -- ^ belt pull across each pulley
  , rnHold :: [Maybe Double]    -- ^ what the teeth hold; Nothing for a smooth pulley
  , rnSide :: [Double]          -- ^ belt's sideways force on each shaft
  , rnDriveTorque :: Double    -- ^ infinite when the tensions do not settle
  , rnSettled :: Bool           -- ^ the tension iteration converged
  }

data Setup = Setup
  { suPulleys :: [BeltPulley], suGeo :: BeltGeometry, suClimb :: Double, suDrive :: Int }

-- Loads for one direction of travel (+1: the listed order) at static tension t0,
-- with an extra drag torque on each pulley. The journal friction depends on
-- the tensions it changes, so the tensions are iterated until they settle
-- (a step under 1e-9 of their size); a run that does not settle in
-- 'settleSteps' steps, or blows up, is marked unsettled and never holds.
runBelt :: Setup -> Double -> [Double] -> Double -> Run
runBelt su dirn extra t0 = settle (0 :: Int) (replicate (length ps) t0)
  where
    settle k ts =
      let ts' = step ts
          moved = maximum (0 : zipWith (\a b' -> abs (a - b')) ts ts')
          size = maximum (1 : map abs ts')
          -- unsettled: no tension figure means anything, so none is reported
          unsettled = finish False (map (const (0 / 0)) ts)
      in if not (all finite ts') then unsettled
         else if moved <= 1.0e-9 * size then finish True ts'
         else if k >= settleSteps then unsettled
         else settle (k + 1) ts'
    ps = suPulleys su
    geo = suGeo su
    heads = bgHeadings geo
    arcs = [bpRadius p * w | (p, w) <- zip ps (bgWraps geo)]
    weights = [s + (a + b) / 2 | (s, a, b) <- zip3 (bgSpans geo) arcs (drop 1 arcs ++ take 1 arcs)]
    isDrive i = i == suDrive su
    -- the screw raises its load one way and lowers it the other; a lowering
    -- torque below zero is the load driving the belt
    -- Intent: charging the raising torque in both directions was "safe" for
    -- the load but wrong for the belt: lowering an overhauling thread pushes
    -- the belt the other way, which changes which span goes slack and loads
    -- the teeth in reverse. The layout cannot say which way is up, so
    -- screw.raises names it (forward by default). "both" keeps the old
    -- both-ways raising figures for a load that really is pushed both ways.
    screwLoad s =
      let (up, down) = screwTorques (scLead s) (scRadius s) (scFriction s) (scFlank s) (scAxial s)
      in if raisesIn (scRaises s) dirn then fromMaybe 0 up else down
    fixed = [ maybe 0 screwLoad (bpScrew p) + bpDrag p + e + thrust p
            | (p, e) <- zip ps extra ]
    thrust p = case bpBearing p of
      Just b -> brFriction b * brThrustRadius b * (brWeight b + maybe 0 scAxial (bpScrew p))
      Nothing -> 0
    sides ts = [ let tin = max 0 a; tout = max 0 b
                     (ix, iy) = hin; (ox, oy) = hout
                     fx = tout * ox - tin * ix; fy = tout * oy - tin * iy
                 in sqrt (fx * fx + fy * fy)
               | (a, b, hin, hout) <- zip4' (last ts : ts) ts (last heads : heads) heads ]
    journal ts = [maybe 0 (\b -> brFriction b * brRadius b * r) (bpBearing p) | (p, r) <- zip ps (sides ts)]
    torques ts = zipWith (+) fixed (journal ts)
    pulls ts = [if isDrive i then 0 else m / bpRadius p | (i, p, m) <- zip3 [0 ..] ps (torques ts)]
    tensionsFor fs =
      let total = sum fs
          onBelt = [if isDrive i then dirn * total else negate (dirn * f) | (i, f) <- zip [0 :: Int ..] fs]
          offs = drop 1 (scanl (-) 0 onBelt)
          base = t0 - sum (zipWith (*) offs weights) / sum weights
      in map (+ base) offs
    step ts = tensionsFor (pulls ts)
    finish settled ts =
      let fs = pulls ts
          total = sum fs
          across = [if isDrive i then total else f | (i, f) <- zip [0 :: Int ..] fs]
          hold = [ fmap (const (w * max 0 (max 0 a + max 0 b) / 2 / suClimb su)) (bpTeeth p)
                 | (p, w, a, b) <- zip4' ps (bgWraps geo) (last ts : ts) ts ]
          drv = ps !! suDrive su
      in Run ts across hold (sides ts)
             (if settled then total * bpRadius drv + journal ts !! suDrive su else 1 / 0) settled

-- Intent: the old fixed 40 steps of 'iterate' could not tell "converged"
-- from "running away". When journal friction x bearing radius is large
-- against the pulley radius, the iteration's gain is over 1 and it climbed
-- to +-1e6 N or more, which was then reported as a load. The gain does not
-- depend on the static tension, so a run that does not settle means the drive
-- locks at every tension. It is flagged and reported as null rather than
-- extrapolated. 2000 steps are enough for a gain up to about 0.99 to reach
-- the 1e-9 relative step (0.99^2000 ~ 2e-9). A diverging run turns
-- non-finite long before that.
settleSteps :: Int
settleSteps = 2000

zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a:as) (b:bs) (c:cs) (d:ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

-- Every span taut and every toothed pulley holding the pull across it, in
-- this run's own direction. A pull below zero (a load driving the belt)
-- loads the teeth the other way and counts as much as one resisting.
holds :: Run -> Bool
holds r = rnSettled r && all (> 0) (rnTensions r) && and [maybe True (>= abs f) h | (f, h) <- zip (rnPull r) (rnHold r), f /= 0]

-- Smallest x in (0, inf) where p turns from False to True (p monotone), if any.
threshold :: (Double -> Bool) -> Maybe Double
threshold p = grow (0.001 :: Double) (0 :: Int)
  where
    grow x k | p x = Just (bisect (if k == 0 then 0 else x / 2) x (60 :: Int))
             | k >= 60 = Nothing
             | otherwise = grow (x * 2) (k + 1)
    bisect _ hi 0 = hi
    bisect lo hi k = let mid = (lo + hi) / 2 in if p mid then bisect lo mid (k - 1) else bisect mid hi (k - 1)

data BeltSpec = BeltSpec
  { bsLength :: Double, bsPitch :: Double, bsStiffness :: Maybe Double, bsTension :: Maybe Double
  , bsFlank :: Double, bsBeltFriction :: Double, bsMinTeeth :: Double, bsPulleys :: [BeltPulley] }

processBelt :: FilePath -> IO (Either Failure JValue)
processBelt input = runCommand $ do
  text <- readFileUtf8 input
  spec <- either (abort . inputFailure . ("belt: " ++)) pure (decode text >>= beltSpec)
  either (abort . inputFailure . ("belt: " ++)) pure (beltReport input spec)

beltReport :: FilePath -> BeltSpec -> Either String JValue
beltReport input spec = do
  let ps0 = bsPulleys spec
      circles ps = [(bpAt p, bpRadius p, bpSign p) | p <- ps]
      geometryOf ps = beltGeometryNamed (map bpName ps) (circles ps)
      beltLen = bsLength spec
      tens = [(i, t) | (i, p) <- zip [0 :: Int ..] ps0, Just t <- [bpTensioner p]]
      moved x = case tens of
        (i, ((ax, ay), _, _)) : _ -> [ if j == i then p { bpAt = (fst (bpAt p) + x * ax, snd (bpAt p) + x * ay) } else p
                                     | (j, p) <- zip [0 ..] ps0 ]
        [] -> ps0
      pathAt x = bgLength <$> geometryOf (moved x)
  nominal <- pathAt 0
  -- the tensioner: where along its travel the path equals the belt
  tensioner <- case tens of
    [] -> Right Nothing
    (i, (_, lo, hi)) : _ -> do
      plo <- pathAt lo
      phi <- pathAt hi
      let rising = phi >= plo
          inside = beltLen >= min plo phi && beltLen <= max plo phi
          solve a b k | k == (0 :: Int) = Right ((a + b) / 2)
                      | otherwise = do
                          let mid = (a + b) / 2
                          pm <- pathAt mid
                          if (pm < beltLen) == rising then solve mid b (k - 1) else solve a mid (k - 1)
      fit <- if inside then Just <$> solve lo hi 50 else Right Nothing
      rate <- case fit of
        Just x -> do
          let h = (hi - lo) * 1.0e-4
          a <- pathAt (x - h)
          b <- pathAt (x + h)
          Right (Just ((b - a) / (2 * h)))
        Nothing -> Right Nothing
      let rest = [p | (j, p) <- zip [0 ..] ps0, j /= i]
          without = if length rest >= 2 then either (const Nothing) (Just . bgLength) (geometryOf rest) else Nothing
      Right (Just (bpName (ps0 !! i), lo, hi, plo, phi, fit, rate, without))
  let fitX = case tensioner of
        Just (_, _, _, _, _, Just x, _, _) -> x
        _ -> 0
      ps = moved fitX
  geo <- geometryOf ps
  let n = length ps
      names = map bpName ps
      driveIx = case [i | (i, p) <- zip [0 ..] ps, isJust (bpDrive p)] of
        i : _ -> i
        [] -> 0
      drive = ps !! driveIx
      available = fromMaybe Nothing (bpDrive drive)
      climb = tan (bsFlank spec * pi / 180 - atan (bsBeltFriction spec))
      su = Setup ps geo climb driveIx
      none = replicate n 0
      both extra t0 = [runBelt su 1 extra t0, runBelt su (-1) extra t0]
      okAt extra t0 = all holds (both extra t0)
      needTorque extra t0 = maximum (map rnDriveTorque (both extra t0))
      minTension = threshold (okAt none)
      stallTension = available >>= \m ->
        if needTorque none 0.001 > m then Just 0 else threshold (\t -> needTorque none t > m)
      tension = fromMaybe (fromMaybe 0 minTension) (bsTension spec)
      runs = both none tension
      directions = zip ["forward", "reverse"] runs
      settled = all rnSettled runs
      worst f = [maximum [f r !! i | r <- runs] | i <- [0 .. n - 1]]
      least f = [minimum [f r !! i | r <- runs] | i <- [0 .. n - 1]]
      -- the pull's size: below zero the load drives the belt, which the teeth carry as much
      pull = worst (map abs . rnPull)
      side = worst rnSide
      hold = [ if isJust (bpTeeth p) then Just (minimum [fromMaybe 0 (rnHold r !! i) | r <- runs]) else Nothing
             | (i, p) <- zip [0 ..] ps ]
      -- hold against pull in the same direction of travel, the worse direction kept
      marginIn r i = case rnHold r !! i of
        Just h | abs (rnPull r !! i) > 0 -> Just (h / abs (rnPull r !! i))
        _ -> Nothing
      margin i = case [m | r <- runs, Just m <- [marginIn r i]] of
        [] -> Nothing
        ms -> Just (minimum ms)
      slackest = least rnTensions
      tightest = worst rnTensions
      need = needTorque none tension
      mesh = [fmap (\z -> w / (2 * pi) * fromIntegral z) (bpTeeth p) | (p, w) <- zip ps (bgWraps geo)]
      -- the drag at one pulley that makes the belt jump, the others as given
      jumpDrag i | i == driveIx || not (okAt none tension) = Nothing
                 | otherwise = threshold (\e -> not (okAt [if j == i then e else 0 | j <- [0 .. n - 1]] tension))
      jumps = map jumpDrag [0 .. n - 1]
      jumpNeed i e = needTorque [if j == i then e else 0 | j <- [0 .. n - 1]] tension
      screws = [ fmap (\s -> (s, screwTorques (scLead s) (scRadius s) (scFriction s) (scFlank s) (scAxial s))) (bpScrew p) | p <- ps ]
      f1 x = printf "%.1f" x :: String
      f2 x = printf "%.2f" x :: String
      slack = beltLen - bgLength geo
      -- warnings: the design as given will not work, or cannot be judged
      wTensioner = case tensioner of
        Just (nm, _, _, plo, phi, Nothing, _, _)
          | beltLen < min plo phi -> ["the belt is " ++ f1 (min plo phi - beltLen) ++ " mm shorter than the shortest path " ++ nm ++ "'s travel allows: it will not go on"]
          | otherwise -> ["the belt is " ++ f1 (beltLen - max plo phi) ++ " mm longer than the longest path " ++ nm ++ "'s travel allows: it cannot be tensioned"]
        Nothing | slack > 1.0e-6
                    -> ["the belt is " ++ f2 slack ++ " mm longer than the path and no pulley is a tensioner: it runs slack"]
                | slack < -1.0e-6
                    -> ["the belt is " ++ f2 (negate slack) ++ " mm shorter than the path and no pulley is a tensioner: it will not go on without stretching"
                        ++ maybe "" (\ea -> " (" ++ f1 (negate slack / beltLen * ea) ++ " N of tension at the given stiffness)") (bsStiffness spec)]
        _ -> []
      wSettle = [ "the span tensions do not settle: bearing friction under the belt's side load adds pull faster than the belt carries it "
                  ++ "(journal friction x bearing radius is too large against the pulley radius); the drive locks at any tension, "
                  ++ "and the tensions, pulls and torques below are not meaningful"
                | not settled ]
      wMesh = [ nm ++ " has " ++ f1 m ++ " teeth in mesh, under the usual minimum of " ++ f1 (bsMinTeeth spec)
              | (nm, Just m) <- zip names mesh, m < bsMinTeeth spec ]
      wLock = [ nm ++ ": friction locks the screw thread at this lead and friction; it cannot be driven"
              | (nm, Just (_, (Nothing, _))) <- zip names screws ]
      wTension = case (bsTension spec, minTension) of
        _ | not settled -> []
        (_, Nothing) -> ["no belt tension makes the teeth hold these loads: the load at some pulley grows with tension as fast as its hold"]
        (Just t, Just tm) | t < tm -> ["at " ++ f1 t ++ " N the belt jumps: " ++ jumpWhere ++ "; it needs at least " ++ f1 tm ++ " N"]
        _ -> []
      jumpWhere =
        let slackSpans = [names !! i ++ " to " ++ names !! ((i + 1) `mod` n) | (i, t) <- zip [0 ..] slackest, t <= 0]
            short = [ nm ++ " (" ++ dir ++ ": pull " ++ f1 (abs f) ++ " N, teeth hold " ++ f1 h ++ " N)"
                    | (dir, r) <- directions, (nm, f, Just h) <- zip3 names (rnPull r) (rnHold r), abs f > h ]
        in case (slackSpans, short) of
             ([], []) -> "the hold is marginal"
             (ss, sh) -> unwordsSep "; " ([ "the span " ++ s ++ " goes slack" | s <- ss ] ++ sh)
      wStall = case (available, stallTension, minTension) of
        _ | not settled -> []
        (Just m, Just 0, _) -> ["the drive's " ++ f1 m ++ " N mm cannot turn these loads at any belt tension (needs " ++ f1 (needTorque none 0.001) ++ " N mm with a slack belt)"]
        (Just m, Just ts, Just tm) | ts < tm -> ["no tension works: the teeth hold from " ++ f1 tm ++ " N, but journal friction stalls the drive's " ++ f1 m ++ " N mm above " ++ f1 ts ++ " N"]
        (Just m, _, _) | need > m && isJust (bsTension spec) -> ["the drive stalls at " ++ f1 tension ++ " N of tension: it needs " ++ f1 need ++ " N mm and has " ++ f1 m]
        _ -> []
      warnings = wTensioner ++ wMesh ++ wLock ++ wSettle ++ wTension ++ wStall
      -- notices: what to look at on the built thing
      nJump = [ nm ++ ": a drag over about " ++ f1 e ++ " N mm on this pulley (" ++ f2 (e / bpRadius p)
                ++ " N at its pitch radius) makes the belt jump at " ++ f1 tension ++ " N of tension"
                ++ (case available of
                      Just m | jumpNeed i e <= m -> "; the drive has the torque to do that, so if it sticks the belt clicks before the drive stalls"
                      Just m -> "; the drive's " ++ f1 m ++ " N mm stalls first"
                      Nothing -> "")
              | (i, nm, p, Just e) <- zip4' [0 :: Int ..] names ps jumps ]
      nFit = grouped
             [ (nm, "drawn with " ++ f2 c ++ " mm radial clearance on the bearing, friction taken as " ++ f2 (brFriction b)
                    ++ ": turn by hand with the belt off; any drag found there is belt load the figures here do not have")
             | (nm, p) <- zip names ps, Just b <- [bpBearing p], Just c <- [brClearance b] ]
      nOverhaul = grouped
                  [ (nm, "the thread is not self-locking at friction " ++ f2 (scFriction s) ++ " (the load gives back "
                         ++ f1 (negate down) ++ " N mm); it winds down unless something holds it")
                  | (nm, Just (s, (_, down))) <- zip names screws, down < 0 ]
      nJournal = [ "each newton of static tension adds about " ++ f1 perN ++ " N mm at the drive, from friction at the bearings under the belt's side load"
                 | let perN = needTorque none (tension + 1) - need, perN > 0 ]
      grouped rows = [ unwordsSep ", " [nm | (nm, b) <- rows, b == body] ++ ": " ++ body | body <- dedupe (map snd rows) ]
      dedupe = foldr (\x acc -> if x `elem` acc then acc else x : acc) []
      nWindow = case (minTension, stallTension) of
        (Just tm, Just ts) | ts >= tm && ts > 0 -> ["working tension is between " ++ f1 tm ++ " N (teeth hold) and " ++ f1 ts ++ " N (drive stalls)"]
        (Just tm, Nothing) -> ["the teeth hold from " ++ f1 tm ++ " N of static tension" ++ (if isJust available then "; the drive does not stall at any tension tried" else "")]
        _ -> []
      nTravel = case (tensioner, bsStiffness spec) of
        (Just (nm, _, _, _, _, Just _, Just rate, _), Just ea) ->
          [ nm ++ ": each mm of travel changes the tension by about " ++ f1 (abs rate * ea / beltLen) ++ " N"
            ++ maybe "" (\tm -> case stallTension of
                  Just ts | ts > tm -> ", so the working window is " ++ f2 ((ts - tm) * beltLen / ea / abs rate) ++ " mm of travel wide"
                  _ -> "") minTension ]
        (Just (nm, _, _, _, _, Just _, Just rate, _), Nothing) ->
          [ nm ++ ": each mm of travel changes the path by " ++ f2 (abs rate) ++ " mm; give belt.stiffness_n to turn that into tension" ]
        _ -> []
      nAssumed = [ "tension was not given: the loads below are at the minimum holding tension, " ++ f1 tension ++ " N" | isNothing (bsTension spec), isJust minTension ]
      notices = nAssumed ++ nWindow ++ nJournal ++ nTravel ++ nJump ++ nFit ++ nOverhaul
      -- a run that did not settle has no figures: written as null
      num x = if finite x then JNumber x else JNull
      mnum = maybe JNull num
      pulleyRow (i, p) = JObject
        [ ("name",JString (bpName p))
        , ("at_mm",JArray [num (fst (bpAt p)), num (snd (bpAt p))])
        , ("pitch_radius_mm",num (bpRadius p))
        , ("teeth",maybe (JString "smooth") (num . fromIntegral) (bpTeeth p))
        , ("wrap_deg",num (bgWraps geo !! i * 180 / pi))
        , ("teeth_in_mesh",mnum (mesh !! i))
        , ("role",JString (if i == driveIx then "drive" else if isJust (bpTensioner p) then "tensioner" else "driven"))
        , ("belt_pull_n",num (pull !! i))
        , ("teeth_hold_n",mnum (hold !! i))
        , ("hold_margin",mnum (margin i))
        , ("by_direction",JArray
            [ JObject [ ("direction",JString dir), ("belt_pull_n",num (rnPull r !! i))
                      , ("teeth_hold_n",mnum (rnHold r !! i)), ("hold_margin",mnum (marginIn r i)) ]
            | (dir, r) <- directions ])
        , ("shaft_side_load_n",num (side !! i))
        , ("jump_drag_n_mm",mnum (jumps !! i))
        , ("screw",case screws !! i of
            Just (s, (up, down)) -> JObject
              [ ("raise_torque_n_mm",mnum up), ("lower_torque_n_mm",num down), ("self_locking",JBool (down >= 0))
              , ("raises",JString (raisesName (scRaises s)))
              , ("helix_deg",num (atan (scLead s / (2 * pi * scRadius s)) * 180 / pi)) ]
            Nothing -> JNull)
        ]
      spanRow i = JObject
        [ ("from",JString (names !! i)), ("to",JString (names !! ((i + 1) `mod` n)))
        , ("length_mm",num (bgSpans geo !! i))
        , ("tension_min_n",num (slackest !! i)), ("tension_max_n",num (tightest !! i))
        , ("goes_slack",JBool (slackest !! i <= 0)) ]
  Right (JObject
    [ ("schema",JString "coscad.belt-drive-report/1")
    , ("source",JString input)
    , ("verdict",JString (if null warnings then "ok" else "warnings"))
    , ("warnings",JArray (map JString warnings))
    , ("notices",JArray (map JString notices))
    , ("belt",JObject [("length_mm",num beltLen),("pitch_mm",num (bsPitch spec)),("path_nominal_mm",num nominal)
                      ,("path_mm",num (bgLength geo)),("belt_minus_path_mm",num slack)])
    , ("tensioner",case tensioner of
        Nothing -> JNull
        Just (nm, lo, hi, plo, phi, fit, rate, without) -> JObject
          [ ("pulley",JString nm), ("travel_mm",JArray [num lo, num hi]), ("path_at_travel_mm",JArray [num plo, num phi])
          , ("fit_at_mm",mnum fit), ("path_mm_per_mm",mnum rate)
          , ("tension_n_per_mm",mnum ((\r ea -> abs r * ea / beltLen) <$> rate <*> bsStiffness spec))
          , ("path_without_it_mm",mnum without) ])
    , ("tension",JObject
        [ ("analysed_at_n",num tension), ("given",JBool (isJust (bsTension spec)))
        , ("min_holding_n",mnum minTension), ("drive_stalls_above_n",mnum stallTension) ])
    , ("drive",JObject
        [ ("pulley",JString (bpName drive)), ("torque_needed_n_mm",num need), ("torque_available_n_mm",mnum available)
        , ("belt_pull_available_n",mnum (fmap (/ bpRadius drive) available)) ])
    , ("pulleys",JArray (map pulleyRow (zip [0 ..] ps)))
    , ("spans",JArray (map spanRow [0 .. n - 1]))
    , ("assumptions",JArray (map JString
        [ "Rigid pulleys on fixed centres and a belt of uniform stiffness: the span tensions move about the static tension so the belt's total stretch stays the same. Both directions of travel are run and the worse figure reported."
        , "Teeth hold: the belt's tension presses it into the grooves with wrap x mean tension; a pull across the pulley lifts it out with pull x tan(flank - belt friction angle). Flank "
            ++ f1 (bsFlank spec) ++ " deg and belt friction " ++ f2 (bsBeltFriction spec) ++ " are inputs. This is a first-order estimate that has not been calibrated against a measured belt; printed tooth error and belt stiffness across the teeth are not in it."
        , "Journal friction is coefficient x the belt's side load x the bearing radius, thrust friction coefficient x axial load x thrust radius; the coefficients are inputs, and a printed bore that came out tight has more drag than any coefficient gives. Put a measured or guessed figure in drag_n_mm to see its effect."
        , "Screw torque is the square-thread formula with the flank angle correction: the raising torque in the direction of travel that raises the load (screw.raises, default forward, the listed order) and the lowering torque the other way. A lowering torque below zero is the load driving the belt; the teeth carry that pull as much as a resisting one."
        , "A span tension below zero (tension_min_n, goes_slack) means the span would have to push: it goes slack and the belt can jump there. Side loads and tooth hold count a slack span as zero tension."
        , "Static analysis: no speed, inertia or belt mass." ]))
    ])
  where
    unwordsSep sep = foldl' (\acc s -> if null acc then s else acc ++ sep ++ s) ""

beltSpec :: JValue -> Either String BeltSpec
beltSpec root = do
  known "spec" root ["schema","belt","tension_n","flank_deg","belt_friction","min_teeth_in_mesh","pulleys"]
  schema <- maybe (Left "missing schema") Right (lookupKey "schema" root >>= asString)
  unless (schema == "coscad.belt-drive/1") (Left "expected schema coscad.belt-drive/1")
  belt <- maybe (Left "missing belt") Right (lookupKey "belt" root)
  known "belt" belt ["pitch_mm","teeth","length_mm","stiffness_n"]
  pitch <- reqPos "belt" belt "pitch_mm"
  teeth <- optPos "belt" belt "teeth"
  when (maybe False (\z -> z /= fromIntegral (round z :: Int)) teeth) (Left "belt: teeth must be a whole number")
  len <- optPos "belt" belt "length_mm"
  beltLen <- case (teeth, len) of
    (Just z, Nothing) -> Right (z * pitch)
    (Nothing, Just l) -> Right l
    _ -> Left "belt needs exactly one of teeth or length_mm"
  stiff <- optPos "belt" belt "stiffness_n"
  tension <- optPos "spec" root "tension_n"
  flank <- fromMaybe 25 <$> optPos "spec" root "flank_deg"
  mu <- fromMaybe 0 <$> optNonNeg "spec" root "belt_friction"
  unless (flank < 90 && flank * pi / 180 > atan mu) (Left "flank_deg must be under 90 and steeper than the belt friction angle")
  minTeeth <- fromMaybe 6 <$> optPos "spec" root "min_teeth_in_mesh"
  rows <- maybe (Left "missing pulleys") Right (lookupKey "pulleys" root >>= asArray)
  ps <- mapM (pulley pitch) rows
  when (length ps < 2) (Left "a belt needs at least two pulleys")
  unless (length [() | p <- ps, isJust (bpDrive p)] == 1) (Left "exactly one pulley must have drive")
  when (length [() | p <- ps, isJust (bpTensioner p)] > 1) (Left "at most one pulley may be the tensioner")
  let names = map bpName ps
  unless (length names == length (dedupe names)) (Left "pulley names must be different")
  Right (BeltSpec beltLen pitch stiff tension flank mu minTeeth ps)
  where
    dedupe = foldr (\x acc -> if x `elem` acc then acc else x : acc) []
    known what o keys = case o of
      JObject kvs -> case [k | (k, _) <- kvs, k `notElem` keys] of
        [] -> Right ()
        ks -> Left (what ++ ": unknown key(s): " ++ unwords ks)
      _ -> Left (what ++ " must be an object")
    numAt what o k ok = case lookupKey k o of
      Nothing -> Right Nothing
      Just JNull -> Right Nothing
      Just v -> case asNumber v of
        Just x | finite x && ok x -> Right (Just x)
        _ -> Left (what ++ ": invalid " ++ k)
    optPos what o k = numAt what o k (> 0)
    optNonNeg what o k = numAt what o k (>= 0)
    optNum what o k = numAt what o k (const True)
    reqPos what o k = optPos what o k >>= maybe (Left (what ++ ": missing " ++ k)) Right
    vec2 what v = case asArray v >>= mapM asNumber of
      Just [x, y] | finite x && finite y -> Right (x, y)
      _ -> Left (what ++ " must be [x, y]")
    pulley pitch o = do
      name <- maybe (Left "a pulley needs a name") Right (lookupKey "name" o >>= asString)
      let what = "pulley " ++ name
      known what o ["name","at","teeth","pitch_radius_mm","side","drive","tensioner","bearing","screw","drag_n_mm"]
      at <- maybe (Left (what ++ ": missing at")) (vec2 (what ++ ": at")) (lookupKey "at" o)
      teeth <- either (const (Left (what ++ ": teeth must be a whole number, 3 or more"))) Right
                 (numAt what o "teeth" (\x -> x >= 3 && x == fromIntegral (round x :: Int)))
      smooth <- optPos what o "pitch_radius_mm"
      (zs, radius) <- case (teeth, smooth) of
        (Just z, Nothing) -> Right (Just (round z), z * pitch / (2 * pi))
        (Nothing, Just r) -> Right (Nothing, r)
        _ -> Left (what ++ ": give teeth, or pitch_radius_mm for a smooth pulley")
      sign <- case lookupKey "side" o >>= asString of
        Nothing | isNothing (lookupKey "side" o) -> Right 1
        Just "left" -> Right 1
        Just "right" -> Right (-1)
        _ -> Left (what ++ ": side is left or right (which way the belt turns round it, in listed order)")
      drive <- case lookupKey "drive" o of
        Nothing -> Right Nothing
        Just d -> do
          known (what ++ ".drive") d ["torque_n_mm","arm_mm","force_n"]
          tq <- optPos (what ++ ".drive") d "torque_n_mm"
          arm <- optPos (what ++ ".drive") d "arm_mm"
          force <- optPos (what ++ ".drive") d "force_n"
          case (tq, arm, force) of
            (Just t, Nothing, Nothing) -> Right (Just (Just t))
            (Nothing, Just a, Just f) -> Right (Just (Just (a * f)))
            (Nothing, Nothing, Nothing) -> Right (Just Nothing)
            _ -> Left (what ++ ".drive: give torque_n_mm, or arm_mm and force_n, or nothing")
      tensioner <- case lookupKey "tensioner" o of
        Nothing -> Right Nothing
        Just t -> do
          known (what ++ ".tensioner") t ["along","from","to"]
          (ax, ay) <- maybe (Left (what ++ ".tensioner: missing along")) (vec2 (what ++ ".tensioner: along")) (lookupKey "along" t)
          let l = sqrt (ax * ax + ay * ay)
          unless (l > 0) (Left (what ++ ".tensioner: along must be nonzero"))
          lo <- optNum (what ++ ".tensioner") t "from" >>= maybe (Left (what ++ ".tensioner: missing from")) Right
          hi <- optNum (what ++ ".tensioner") t "to" >>= maybe (Left (what ++ ".tensioner: missing to")) Right
          unless (lo < hi) (Left (what ++ ".tensioner: from must be below to"))
          Right (Just ((ax / l, ay / l), lo, hi))
      bearing <- case lookupKey "bearing" o of
        Nothing -> Right Nothing
        Just b -> do
          let w = what ++ ".bearing"
          known w b ["radius_mm","friction","clearance_mm","thrust_radius_mm","weight_n"]
          r <- reqPos w b "radius_mm"
          f <- optNonNeg w b "friction" >>= maybe (Left (w ++ ": missing friction")) Right
          c <- optNum w b "clearance_mm"
          tr <- fromMaybe 0 <$> optNonNeg w b "thrust_radius_mm"
          wt <- fromMaybe 0 <$> optNonNeg w b "weight_n"
          Right (Just (Bearing r f c tr wt))
      screw <- case lookupKey "screw" o of
        Nothing -> Right Nothing
        Just s -> do
          let w = what ++ ".screw"
          known w s ["lead_mm","radius_mm","friction","flank_deg","axial_n","raises"]
          lead <- reqPos w s "lead_mm"
          r <- reqPos w s "radius_mm"
          f <- optNonNeg w s "friction" >>= maybe (Left (w ++ ": missing friction")) Right
          fl <- fromMaybe 0 <$> numAt w s "flank_deg" (\x -> x >= 0 && x < 90)
          ax <- optNonNeg w s "axial_n" >>= maybe (Left (w ++ ": missing axial_n")) Right
          raises <- case lookupKey "raises" s of
            Nothing -> Right RaisesForward
            Just v -> case asString v of
              Just "forward" -> Right RaisesForward
              Just "reverse" -> Right RaisesReverse
              Just "both" -> Right RaisesBoth
              _ -> Left (w ++ ": raises is forward, reverse or both (the direction of travel, in listed order, that lifts the load)")
          Right (Just (Screw lead r f fl ax raises))
      drag <- fromMaybe 0 <$> optNonNeg what o "drag_n_mm"
      when (isJust drive && (isJust screw || drag > 0)) (Left (what ++ ": the drive pulley takes no screw or drag"))
      Right (BeltPulley name at zs radius sign drive tensioner bearing screw drag)
