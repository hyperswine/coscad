-- | DXF export (@coscad export --dxf@) of a flat plate for a CNC router: the
-- plate seen from above, one layer per cutting depth, with the kernel's
-- inscribed polygons turned back into circles and arcs.
--
-- The part stays an ordinary solid. A plate is a mesh whose every face is
-- horizontal or vertical, so its outlines are the edges of its flat faces:
-- the bottom face gives what is cut through, and the upward faces below the
-- top give the pocket floors. Nothing is sliced and no 2D boolean runs, so
-- every outline vertex is a mesh vertex.
--
-- The stages are pure and exported for the tests: 'plateOf' (mesh to loops of
-- straight edges, or why the part is not a plate), 'recoverArcs' (one loop to
-- circles and arcs), 'renderDxf' and 'parseDxf' (the file and back), and
-- 'routerNotes' (what a given bit cannot cut). See
-- docs/2026-12-26-DXF-EXPORT.md.
module Coscad.Dxf
  ( DxfOptions (..)
  , defaultDxfOptions
  , exportDxf
  , dxfPathFor
  , P2
  , Vertex (..)
  , Loop (..)
  , Layer (..)
  , Plate (..)
  , plateOf
  , recoverArcs
  , polygonLoop
  , loopArea
  , loopCounts
  , layerArea
  , renderDxf
  , parseDxf
  , routerNotes
  ) where

import Control.Monad (guard, unless, when)
import Coscad.Assembly.Instances (protectInputs)
import Coscad.Backend (nativeIndexedCSGMesh)
import Coscad.Geometry (anchorWarnings, formatAnchorWarning)
import Coscad.IO (readFileUtf8, writeFileUtf8Atomic)
import Coscad.Linalg (V3, cross, vlen, vsub)
import Coscad.Mesh.Indexed (IndexedMesh, indexedFaces, indexedVertices)
import Coscad.Parser (parseProgramNamed)
import Coscad.Report (Diag (..), Emit, Failure, abort, designFailures, inputFailure, runCommand)
import Data.Array (Array, elems, listArray, (!), (//))
import Data.Char (isSpace)
import Data.List (foldl', intercalate, minimumBy, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Set as Set
import Numeric (showFFloat)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (replaceExtension, takeDirectory, takeExtension)
import Text.Printf (printf)
import Text.Read (readMaybe)

type P2 = (Double, Double)

-- | A point of a closed path and the bulge of the edge that leaves it: 0 for a
-- straight edge, else the tangent of a quarter of the arc's angle, positive
-- when the arc turns counter-clockwise (the DXF convention).
data Vertex = Vertex {vAt :: P2, vBulge :: Double}
  deriving (Eq, Show)

-- | A closed outline. What it bounds is on its left: the material on the
-- through layer, the region to clear on a pocket layer. A whole circle is kept
-- apart because a CAM program treats a DXF CIRCLE as a hole it can drill.
data Loop
  = Circle P2 Double Bool -- ^ centre, radius, counter-clockwise
  | Path [Vertex]
  deriving (Eq, Show)

-- | The loops cut to one depth. 'layerDepth' is measured down from the top of
-- the plate; the through layer's is the plate's thickness.
data Layer = Layer
  { layerName :: String
  , layerDepth :: Double
  , layerThrough :: Bool
  , layerLoops :: [Loop]
  }
  deriving (Eq, Show)

data Plate = Plate
  { plateBottom :: Double
  , plateTop :: Double
  , plateMin :: P2
  , plateMax :: P2
  , plateLayers :: [Layer] -- ^ the through layer first, then pockets from shallow to deep
  }
  deriving (Eq, Show)

data DxfOptions = DxfOptions
  { dxfTool :: Maybe Double -- ^ bit diameter for the router notes
  , dxfStock :: Maybe Double -- ^ sheet thickness to compare the part with
  , dxfArcs :: Bool -- ^ turn inscribed polygons back into circles and arcs
  }

defaultDxfOptions :: DxfOptions
defaultDxfOptions = DxfOptions Nothing Nothing True

-- * The command

dxfPathFor :: FilePath -> Maybe FilePath -> FilePath
dxfPathFor input = fromMaybe (replaceExtension input ".dxf")

-- | Export one @.coscad@ part. A part that is not a plate is a design error
-- (exit 2); the router notes are information and never fail the command.
exportDxf :: Emit -> DxfOptions -> FilePath -> Maybe FilePath -> IO (Either Failure ())
exportDxf emit opts input out = runCommand $ do
  exists <- doesFileExist input
  unless exists (abort (inputFailure ("file not found: " ++ input)))
  unless (takeExtension input == ".coscad") (abort (inputFailure ("expected a .coscad file for --dxf, got " ++ input)))
  let outF = dxfPathFor input out
  protectInputs [input] outF
  src <- readFileUtf8 input
  shape <- case parseProgramNamed input src of
    Left err -> abort (inputFailure err)
    Right (_, sh) -> do
      mapM_ (emit . Warning . formatAnchorWarning input) (anchorWarnings sh)
      return sh
  mesh <- nativeIndexedCSGMesh shape >>= either (abort . inputFailure) return
  when (null (indexedFaces mesh)) (abort (inputFailure "native: empty mesh"))
  raw <- either (abort . designFailures . map ((input ++ ": ") ++)) return (plateOf mesh)
  let plate
        | dxfArcs opts = fitted raw {plateLayers = [l {layerLoops = map curved (layerLoops l)} | l <- plateLayers raw]}
        | otherwise = raw
      -- a circle reaches past the corners of the polygon inscribed in it
      fitted p = case unzip (map loopBox (concatMap layerLoops (plateLayers p))) of
        ([], _) -> p
        (los, his) -> p {plateMin = (minimum (map fst los), minimum (map snd los)), plateMax = (maximum (map fst his), maximum (map snd his))}
      curved lp = case lp of
        Path vs -> recoverArcs (map vAt vs)
        circle -> circle
      thickness = plateTop plate - plateBottom plate
      (x0, y0) = plateMin plate
      (x1, y1) = plateMax plate
  createDirectoryIfMissing True (takeDirectory outF)
  writeFileUtf8Atomic outF (renderDxf plate)
  printf "Wrote %s: plate %s mm thick, %s x %s mm, %d layer(s)\n"
    outF (num2 thickness) (num2 (x1 - x0)) (num2 (y1 - y0)) (length (plateLayers plate))
  mapM_ (putStrLn . ("  " ++) . layerSummary) (plateLayers plate)
  case dxfStock opts of
    Just t | abs (t - thickness) > 0.01 ->
      putStrLn ("  stock: the part is " ++ num2 thickness ++ " mm thick, the sheet " ++ num2 t ++ " mm")
    _ -> return ()
  case dxfTool opts of
    Just d -> case concatMap (routerNotes d) (plateLayers plate) of
      [] -> putStrLn ("  tool " ++ num3 d ++ ": nothing the bit cannot cut as drawn")
      notes -> mapM_ (putStrLn . ("  tool " ++) . ((num3 d ++ ": ") ++)) notes
    Nothing -> return ()

layerSummary :: Layer -> String
layerSummary l =
  let (circles, arcs, lines') = foldl' add (0, 0, 0) (map loopCounts (layerLoops l))
      add (a, b, c) (x, y, z) = (a + x, b + y, c + z) :: (Int, Int, Int)
      what
        | layerThrough l = "cut through " ++ num2 (layerDepth l) ++ " mm"
        | otherwise = num2 (layerDepth l) ++ " mm deep"
   in layerName l ++ ": " ++ what ++ ", " ++ show (length (layerLoops l)) ++ " loop(s): "
        ++ show circles ++ " circle(s), " ++ show arcs ++ " arc(s), " ++ show lines' ++ " straight edge(s), "
        ++ num2 (layerArea l) ++ " mm^2"

-- * From the mesh to loops of straight edges

data Face = Up Double | Down Double | Wall | Skew | Thin

-- | Heights closer than this are one level, and a face whose corners differ in
-- height by less is flat. The kernel works in doubles, so a real step is far
-- larger and rounding far smaller.
zTol :: Double
zTol = 1e-6

faceKind :: (V3, V3, V3) -> Face
faceKind (a@(_, _, az), b@(_, _, bz), c@(_, _, cz))
  | len <= 1e-12 = Thin
  | maximum zs - minimum zs <= zTol = if nz > 0 then Up (sum zs / 3) else Down (sum zs / 3)
  | abs nz <= 1e-6 * len = Wall
  | otherwise = Skew
  where
    n@(_, _, nz) = cross (vsub b a) (vsub c a)
    len = vlen n
    zs = [az, bz, cz]

-- | The plate a mesh is, or the reasons it is not one.
plateOf :: IndexedMesh -> Either [String] Plate
plateOf mesh
  | null tris = Left ["the part has no faces"]
  | not (null skew) =
      Left
        [ "not a flat plate: " ++ show (length skew) ++ " of " ++ show (length tris)
            ++ " faces are neither horizontal nor vertical, the first near " ++ firstAt skew
            ++ ". A router plate has flat floors and upright walls: a chamfer, a rounded edge or a sloped wall cannot go in a DXF."
        ]
  | not (null under) =
      Left
        [ "undercut: " ++ show (length under) ++ " faces look down from above the bottom of the part, the first near "
            ++ firstAt under ++ ". A router cuts from the top only."
            ++ (if null pocketsUp then " Turning the part over (|> rotx 180) puts every step on top." else "")
        ]
  | otherwise = do
      through <- loopsOf [flipTri t | (t, Down _) <- kinds]
      pockets <- mapM pocket levels
      let (xs, ys) = unzip [(x, y) | ((x, y, _), _, _) <- tris]
      Right
        Plate
          { plateBottom = zBot
          , plateTop = zTop
          , plateMin = (minimum xs, minimum ys)
          , plateMax = (maximum xs, maximum ys)
          , plateLayers = Layer "THROUGH" (zTop - zBot) True through : pockets
          }
  where
    vs = indexedVertices mesh
    va = listArray (0, length vs - 1) vs :: Array Int V3
    tris = [(va ! a, va ! b, va ! c) | (a, b, c) <- indexedFaces mesh]
    kinds = [(t, faceKind t) | t <- tris]
    skew = [t | (t, Skew) <- kinds]
    allZ = [z | ((_, _, z1), (_, _, z2), (_, _, z3)) <- tris, z <- [z1, z2, z3]]
    zBot = minimum allZ
    zTop = maximum allZ
    same a b = abs (a - b) <= 10 * zTol
    under = [t | (t, Down z) <- kinds, not (same z zBot)]
    pocketsUp = [z | (_, Up z) <- kinds, not (same z zTop)]
    -- the pocket floors, shallow first
    levels = foldr (\z acc -> if any (same z) acc then acc else z : acc) [] (reverse (sort pocketsUp))
    pocket z = do
      loops <- loopsOf [t | (t, Up z') <- kinds, same z z']
      let depth = zTop - z
      Right (Layer ("POCKET_" ++ num2 depth) depth False loops)
    flipTri (a, b, c) = (a, c, b)
    firstAt ts = maybe "?" (at3 . centre) (listToMaybe ts)
    centre ((ax, ay, az), (bx, by, bz), (cx, cy, cz)) = ((ax + bx + cx) / 3, (ay + by + cy) / 3, (az + bz + cz) / 3)
    at3 (x, y, z) = "(" ++ intercalate ", " (map num2 [x, y, z]) ++ ")"
    loopsOf ts = map polygonLoop . orderLoops <$> boundaryLoops [(xy a, xy b, xy c) | (a, b, c) <- ts]
    xy (x, y, _) = (x, y)

-- | The edges of a set of counter-clockwise triangles that no other triangle
-- of the set shares, chained into closed loops with the set on their left.
-- Corners are matched by position: the faces of one level may come from
-- vertices the kernel does not connect.
boundaryLoops :: [(P2, P2, P2)] -> Either [String] [[P2]]
boundaryLoops ts = map (tidy . map (pts Map.!)) <$> trace outgoing
  where
    ids = Map.fromList (zip (Set.toList (Set.fromList (concat [[a, b, c] | (a, b, c) <- ts]))) [0 :: Int ..])
    pts = Map.fromList [(i, p) | (p, i) <- Map.toList ids]
    edges = Set.fromList
      [ e
      | (a, b, c) <- ts
      , let (i, j, k) = (ids Map.! a, ids Map.! b, ids Map.! c)
      , i /= j, j /= k, k /= i
      , e <- [(i, j), (j, k), (k, i)]
      ]
    outgoing = Map.fromListWith (flip (++)) [(i, [j]) | (i, j) <- Set.toList edges, not (Set.member (j, i) edges)]
    trace m = case Map.lookupMin m of
      Nothing -> Right []
      Just (s, _) -> walk s s [] m
    walk start v acc m = case Map.lookup v m of
      Just (w : ws) ->
        let m' = if null ws then Map.delete v m else Map.insert v ws m
         in if w == start then (reverse (v : acc) :) <$> trace m' else walk start w (v : acc) m'
      _ -> Left ["an outline does not close near " ++ show (pts Map.! v) ++ ": the mesh is not a closed solid there"]

-- | Drop repeated points and points in the middle of a straight run. The
-- kernel leaves such points along an edge that a boolean touched.
tidy :: [P2] -> [P2]
tidy ps0 = go (dedupe ps0)
  where
    go ps
      | length ps < 3 = ps
      | length ps' == length ps = ps
      | otherwise = go ps'
      where
        ps' = [b | (a, b, c) <- zip3 (last ps : ps) ps (drop 1 ps ++ take 1 ps), not (straight a b c)]
    straight (ax, ay) (bx, by) (cx, cy) =
      let (ux, uy) = (bx - ax, by - ay)
          (wx, wy) = (cx - bx, cy - by)
       in abs (ux * wy - uy * wx) <= 1e-9 * sqrt ((ux * ux + uy * uy) * (wx * wx + wy * wy))
            && ux * wx + uy * wy > 0
    dedupe ps = [b | (a, b) <- zip (last ps : ps) ps, dist a b > 1e-9]

-- | Largest first, so an outline comes before its holes; then by position,
-- so the file does not depend on the order the kernel numbered its vertices.
orderLoops :: [[P2]] -> [[P2]]
orderLoops = sortOn (\ps -> (negate (abs (polyArea ps)), minimum ps)) . filter ((>= 3) . length)

polyArea :: [P2] -> Double
polyArea ps = sum [ax * by - bx * ay | ((ax, ay), (bx, by)) <- zip ps (drop 1 ps ++ take 1 ps)] / 2

-- | A loop of straight edges, starting at its lowest-left point.
polygonLoop :: [P2] -> Loop
polygonLoop ps = Path (fromLowest [Vertex p 0 | p <- ps])

fromLowest :: [Vertex] -> [Vertex]
fromLowest [] = []
fromLowest vs =
  let i = snd (minimum (zip (map vAt vs) [0 :: Int ..]))
   in drop i vs ++ take i vs

-- * Circles and arcs

-- | A circle the kernel inscribed a polygon in: centre, radius, which way the
-- loop goes round it (1 counter-clockwise), the largest angle between
-- neighbouring vertices, and the run of edges it was found in.
data Circ = Circ {cCentre :: P2, cRadius :: Double, cSign :: Double, cStep :: Double, cRun :: Int}

-- | A vertex is on a circle when it is this close to it. Inscribed vertices
-- are exact to rounding; a corner that only happens to be near is not.
onTol :: Double
onTol = 1e-6

-- | The largest angle between two vertices of an arc. The kernel's coarsest
-- curve is 50 facets a turn (7.2 degrees); a polygon the author drew has
-- fewer sides than that unless it is meant as a curve.
maxStep :: Double
maxStep = 7.5 * pi / 180 + 1e-9

dist :: P2 -> P2 -> Double
dist (ax, ay) (bx, by) = sqrt ((ax - bx) ^ (2 :: Int) + (ay - by) ^ (2 :: Int))

circleThrough :: P2 -> P2 -> P2 -> Maybe (P2, Double)
circleThrough (ax, ay) (bx, by) (cx, cy)
  | abs d <= 1e-12 * (b2 + c2) = Nothing
  | otherwise = Just ((ax + ux, ay + uy), sqrt (ux * ux + uy * uy))
  where
    (px, py) = (bx - ax, by - ay)
    (qx, qy) = (cx - ax, cy - ay)
    b2 = px * px + py * py
    c2 = qx * qx + qy * qy
    d = 2 * (px * qy - py * qx)
    ux = (qy * b2 - py * c2) / d
    uy = (px * c2 - qx * b2) / d

-- | The signed angle from one point to another, seen from a centre.
stepAbout :: P2 -> P2 -> P2 -> Double
stepAbout (cx, cy) (ax, ay) (bx, by) =
  let (ux, uy) = (ax - cx, ay - cy)
      (wx, wy) = (bx - cx, by - cy)
   in atan2 (ux * wy - uy * wx) (ux * wx + uy * wy)

onCircle :: P2 -> Double -> P2 -> Bool
onCircle c r p = abs (dist c p - r) <= onTol

-- | One closed polygon with its inscribed curves written as circles and arcs.
--
-- Four vertices in a row on one circle, each a small step from the last, start
-- an arc; it runs on while the next vertex is on the same circle. The walk
-- starts at a vertex that is inside no such four, so an arc is never split by
-- where the polygon happens to begin.
recoverArcs :: [P2] -> Loop
recoverArcs ps
  | n < 4 = polygonLoop ps
  | Just c <- wholeCircle = c
  | otherwise = assemble n (tangentJoins n moved labels') labels'
  where
    n = length ps
    arr = listArray (0, n - 1) ps :: Array Int P2
    pt i = arr ! (i `mod` n)

    wholeCircle = do
      guard (n >= 8)
      (c, r) <- circleThrough (pt 0) (pt (n `div` 3)) (pt (2 * n `div` 3))
      let steps = [stepAbout c (pt i) (pt (i + 1)) | i <- [0 .. n - 1]]
      guard (all (onCircle c r) ps && sameTurn steps)
      Just (Circle c r (sum steps > 0))

    sameTurn ss = all (\s -> abs s <= maxStep) ss && (all (> 0) ss || all (< 0) ss)

    window i = do
      (c, r) <- circleThrough (pt i) (pt (i + 1)) (pt (i + 2))
      guard (r <= 1e6 && onCircle c r (pt (i + 3)))
      let ss = [stepAbout c (pt (i + k)) (pt (i + k + 1)) | k <- [0, 1, 2]]
      guard (sameTurn ss)
      Just (c, r, signum (sum ss))

    start = fromMaybe 0 (listToMaybe [i | i <- [0 .. n - 1], isNothing (window (i - 2)), isNothing (window (i - 1))])
    q k = pt (start + k)

    -- one label per edge q k -> q (k + 1)
    label k run
      | k >= n = []
      | k + 3 <= n, Just (c, r, sg) <- window (start + k) =
          let fits e = e + 1 <= n && onCircle c r (q (e + 1)) && ok (stepAbout c (q e) (q (e + 1)))
              ok s = abs s <= maxStep && signum s == sg
              end = until (not . fits) (+ 1) (k + 3)
              -- the three points furthest apart give the best centre
              (c', r') = fromMaybe (c, r) (circleThrough (q k) (q ((k + end) `div` 2)) (q end))
              widest = maximum [abs (stepAbout c' (q e) (q (e + 1))) | e <- [k .. end - 1]]
           in replicate (end - k) (Just (Circ c' r' sg widest run)) ++ label end (run + 1)
      | otherwise = Nothing : label (k + 1) run

    labels = listArray (0, n - 1) (label 0 0) :: Array Int (Maybe Circ)
    points = listArray (0, n - 1) [q k | k <- [0 .. n - 1]] :: Array Int P2
    (moved, labels') = closeStubs n points labels

-- | Where a boolean cut an inscribed circle part way along a facet, the arc's
-- last vertex is followed by a short straight piece of that facet. Carry the
-- arc on to where the neighbouring edge meets the true circle, which is the
-- corner the source describes.
--
-- A stub is a straight edge next to an arc that lies along the facet the arc
-- would have had next. Its far end is moved onto the circle: along the other
-- edge at that point, or to the crossing of two circles when both edges there
-- are stubs. A move that does not land close by is not made.
closeStubs :: Int -> Array Int P2 -> Array Int (Maybe Circ) -> (Array Int P2, Array Int (Maybe Circ))
closeStubs n points labels = (points // [(i, p) | (i, p, _) <- moves], labels // concat [es | (_, _, es) <- moves])
  where
    pt i = points ! (i `mod` n)
    lab i = labels ! (i `mod` n)
    rot (cx, cy) a (x, y) = (cx + (x - cx) * cos a - (y - cy) * sin a, cy + (x - cx) * sin a + (y - cy) * cos a)
    -- within a segment, ends included
    along a b p = dist a p + dist p b <= dist a b + 1e-7
    -- edge j leaves the arc before it: its far end is point j + 1
    stubOut j = do
      guard (isNothing (lab j))
      c <- lab (j - 1)
      let v = pt j
      guard (along v (rot (cCentre c) (cSign c * cStep c) v) (pt (j + 1)) && dist v (pt (j + 1)) > 1e-9)
      Just c
    -- edge j enters the arc after it: its free end is point j
    stubIn j = do
      guard (isNothing (lab j))
      c <- lab (j + 1)
      let v = pt (j + 1)
      guard (along (rot (cCentre c) (negate (cSign c * cStep c)) v) v (pt j) && dist v (pt j) > 1e-9)
      Just c
    moves =
      [ (i `mod` n, p', es)
      | i <- [0 .. n - 1]
      , let before = stubOut (i - 1) -- the edge into point i
            after = stubIn i -- the edge out of point i
      , Just (p', es) <- [place i before after]
      ]
    place i before after = case (before, after) of
      (Just a, Just b) -> do
        p' <- circleCircle a b (pt i)
        guard (near a p' && near b p')
        Just (p', [((i - 1) `mod` n, Just a), (i `mod` n, Just b)])
      (Just a, Nothing) | isNothing (lab i), isNothing (stubOut i) -> do
        p' <- lineCircle (pt i) (pt (i + 1)) a
        guard (near a p' && signum (stepAbout (cCentre a) (pt (i - 1)) p') == cSign a)
        Just (p', [((i - 1) `mod` n, Just a)])
      (Nothing, Just b) | isNothing (lab (i - 1)), isNothing (stubIn (i - 1)) -> do
        p' <- lineCircle (pt i) (pt (i - 1)) b
        guard (near b p' && signum (stepAbout (cCentre b) p' (pt (i + 1))) == cSign b)
        Just (p', [(i `mod` n, Just b)])
      _ -> Nothing
      where
        near c p' = dist (pt i) p' <= 2 * cRadius c * sin (cStep c / 2) + onTol

-- | A hull of inscribed circles joins them with an edge between the two
-- vertices nearest the tangent points, up to half a facet off on each circle:
-- a slot from two radius-3 cylinders is 5.988 mm wide in the mesh. Where a
-- straight edge leaves or enters an arc within that half facet of its tangent,
-- move its end along the circle to the tangent point, which is what the source
-- describes. An edge between two arcs takes their common tangent.
tangentJoins :: Int -> Array Int P2 -> Array Int (Maybe Circ) -> Array Int P2
tangentJoins n points labels = points // concat [m | j <- [0 .. n - 1], isNothing (lab j), Just m <- [joined j]]
  where
    pt i = points ! (i `mod` n)
    lab i = labels ! (i `mod` n)
    perp (x, y) = (negate y, x)
    -- the way the loop is going where it passes a point of a circle
    travel c (x, y) = let (cx, cy) = cCentre c; (tx, ty) = perp (x - cx, y - cy) in (cSign c * tx, cSign c * ty)
    kink (ux, uy) (wx, wy) = abs (atan2 (ux * wy - uy * wx) (ux * wx + uy * wy))
    joined j = do
      let a@(ax, ay) = pt j
          b@(bx, by) = pt (j + 1)
          d = (bx - ax, by - ay)
          atStart = do c <- lab (j - 1); guard (kink (travel c a) d <= 0.6 * cStep c); Just c
          atEnd = do c <- lab (j + 1); guard (kink d (travel c b) <= 0.6 * cStep c); Just c
          -- a circle's centre and signed radius; a plain end is a circle of radius 0
          ((cax, cay), ka) = maybe (a, 0) (\c -> (cCentre c, cSign c * cRadius c)) atStart
          ((cbx, cby), kb) = maybe (b, 0) (\c -> (cCentre c, cSign c * cRadius c)) atEnd
          (dx, dy) = (cbx - cax, cby - cay)
          k = ka - kb
          l2 = dx * dx + dy * dy - k * k
      guard (not (isNothing atStart && isNothing atEnd) && l2 > 1e-12)
      let l = sqrt l2
          (ux, uy) = ((l * dx - k * dy) / (l2 + k * k), (l * dy + k * dx) / (l2 + k * k))
          (nx, ny) = perp (ux, uy)
          a' = (cax - ka * nx, cay - ka * ny)
          b' = (cbx - kb * nx, cby - kb * ny)
          reach = maybe onTol (\c -> cRadius c * cStep c + onTol)
      guard (dist a a' <= reach atStart && dist b b' <= reach atEnd)
      Just ([(j `mod` n, a') | not (isNothing atStart)] ++ [((j + 1) `mod` n, b') | not (isNothing atEnd)])

-- | Where the line through @p@ and @q@ meets a circle, nearest @p@.
lineCircle :: P2 -> P2 -> Circ -> Maybe P2
lineCircle (px, py) (qx, qy) c
  | len <= 1e-12 || disc < 0 = Nothing
  | otherwise = Just (px + t * dx, py + t * dy)
  where
    (cx, cy) = cCentre c
    len = sqrt ((qx - px) ^ (2 :: Int) + (qy - py) ^ (2 :: Int))
    (dx, dy) = ((qx - px) / len, (qy - py) / len)
    (fx, fy) = (px - cx, py - cy)
    b = fx * dx + fy * dy
    disc = b * b - (fx * fx + fy * fy - cRadius c * cRadius c)
    t = minimumBy (comparing abs) [negate b - sqrt disc, negate b + sqrt disc]

-- | Where two circles cross, nearest @p@.
circleCircle :: Circ -> Circ -> P2 -> Maybe P2
circleCircle a b p
  | d <= 1e-12 || h2 < 0 = Nothing
  | otherwise = Just (minimumBy (comparing (dist p)) [(mx + ox, my + oy), (mx - ox, my - oy)])
  where
    (ax, ay) = cCentre a
    (bx, by) = cCentre b
    d = dist (ax, ay) (bx, by)
    along = (cRadius a ^ (2 :: Int) - cRadius b ^ (2 :: Int) + d * d) / (2 * d)
    h2 = cRadius a ^ (2 :: Int) - along * along
    (ex, ey) = ((bx - ax) / d, (by - ay) / d)
    (mx, my) = (ax + along * ex, ay + along * ey)
    (ox, oy) = (negate ey * sqrt h2, ex * sqrt h2)

-- | Join the labelled edges: neighbours of one run become one arc.
assemble :: Int -> Array Int P2 -> Array Int (Maybe Circ) -> Loop
assemble n points labels
  | (Just c : rest) <- ls, all ((== Just (cRun c)) . run) rest = Circle (cCentre c) (cRadius c) (cSign c > 0)
  | otherwise = Path (fromLowest (groups 0))
  where
    ls = elems labels
    run = fmap cRun
    -- an edge that does not continue the one before it; one exists here
    first = fromMaybe 0 (listToMaybe [i | i <- [0 .. n - 1], isNothing (labels ! i) || run (labels ! i) /= run (labels ! ((i - 1) `mod` n))])
    pt k = points ! ((first + k) `mod` n)
    groups k
      | k >= n = []
      | otherwise = case lab' k of
          Nothing -> Vertex (pt k) 0 : groups (k + 1)
          Just c ->
            let end = until (\e -> e >= n || run (lab' e) /= Just (cRun c)) (+ 1) (k + 1)
                sweep = sum [stepAbout (cCentre c) (pt e) (pt (e + 1)) | e <- [k .. end - 1]]
             in Vertex (pt k) (tan (sweep / 4)) : groups end
    lab' k = labels ! ((first + k) `mod` n)

-- * Measures

-- | The signed area a loop encloses: positive counter-clockwise.
loopArea :: Loop -> Double
loopArea (Circle _ r ccw) = (if ccw then 1 else -1) * pi * r * r
loopArea (Path vs) = polyArea (map vAt vs) + sum (zipWith3 cap vs (drop 1 vs ++ take 1 vs) (map vBulge vs))
  where
    -- the sliver between an arc and its chord
    cap (Vertex a _) (Vertex b _) bulge
      | bulge == 0 = 0
      | otherwise =
          let theta = 4 * atan bulge
              r = dist a b / (2 * sin (abs theta / 2))
           in r * r / 2 * (theta - sin theta)

-- | The area of a layer: on the through layer the material, holes taken out.
layerArea :: Layer -> Double
layerArea = sum . map loopArea . layerLoops

-- | The corners of the box a loop fits in, the bulge of its arcs included.
loopBox :: Loop -> (P2, P2)
loopBox (Circle (cx, cy) r _) = ((cx - r, cy - r), (cx + r, cy + r))
loopBox (Path vs) = ((minimum xs, minimum ys), (maximum xs, maximum ys))
  where
    (xs, ys) = unzip (map vAt vs ++ concat (zipWith quadrants vs (drop 1 vs ++ take 1 vs)))
    -- where an arc passes straight left, right, up or down of its centre
    quadrants (Vertex a@(ax, ay) bulge) (Vertex b@(bx, by) _)
      | bulge == 0 = []
      | otherwise =
          let theta = 4 * atan bulge
              r = dist a b / (2 * sin (abs theta / 2))
              h = r * cos (theta / 2) * signum theta
              (ux, uy) = ((bx - ax) / dist a b, (by - ay) / dist a b)
              c@(cx, cy) = ((ax + bx) / 2 - uy * h, (ay + by) / 2 + ux * h)
              inside p = let s = stepAbout c a p; s' = if s * theta < 0 then s + signum theta * 2 * pi else s in abs s' <= abs theta
           in filter inside [(cx + r, cy), (cx - r, cy), (cx, cy + r), (cx, cy - r)]

-- | Circles, arcs and straight edges in a loop.
loopCounts :: Loop -> (Int, Int, Int)
loopCounts (Circle {}) = (1, 0, 0)
loopCounts (Path vs) = (0, length (filter ((/= 0) . vBulge) vs), length (filter ((== 0) . vBulge) vs))

-- * Router notes

-- | What a bit of this diameter cannot cut as drawn on one layer: inside
-- corners, inside arcs tighter than the bit, and holes narrower than it.
--
-- The bit runs beside each loop on the side that is cut away: outside the
-- material on the through layer, inside the region on a pocket layer. A
-- corner that turns towards the bit is one it cannot reach into.
routerNotes :: Double -> Layer -> [String]
routerNotes diameter layer =
  [ layerName layer ++ ": " ++ counted (length corners) "inside corner" ++ " sharper than the bit, the first at " ++ at2 c
  | c : _ <- [corners] ]
    ++ [ layerName layer ++ ": " ++ counted (length tight) "inside arc" ++ " tighter than the bit, the smallest of radius " ++ num3 (minimum tight) ++ " mm"
       | not (null tight) ]
    ++ [ layerName layer ++ ": " ++ counted (length narrow) "hole" ++ " narrower than the bit, the smallest " ++ num3 (2 * minimum narrow) ++ " mm across"
       | not (null narrow) ]
  where
    toolR = diameter / 2
    -- 1 when the bit is on the left of a loop, -1 on its right
    side = if layerThrough layer then -1 else 1 :: Double
    narrow = [r | Circle _ r ccw <- layerLoops layer, (side > 0) == ccw, r < toolR - 1e-9]
    paths = [vs | Path vs <- layerLoops layer]
    corners = concatMap cornersOf paths
    tight = concatMap tightOf paths
    edges vs = zip vs (drop 1 vs ++ take 1 vs)
    tightOf vs =
      [ r
      | (Vertex a bulge, Vertex b _) <- edges vs
      , bulge * side > 0
      , let r = dist a b / (2 * sin (2 * abs (atan bulge)))
      , r < toolR - 1e-9
      ]
    cornersOf vs =
      [ vAt (fst e2)
      | (e1, e2) <- zip (last es : es) es
      , let turn = angleBetween (leaving e1) (entering e2)
      , turn * side > cornerTurn
      ]
      where es = edges vs
    -- the direction an edge has where it starts and where it ends
    entering (Vertex a bulge, Vertex b _) = rotate (negate (2 * atan bulge)) (b `minus` a)
    leaving (Vertex a bulge, Vertex b _) = rotate (2 * atan bulge) (b `minus` a)
    minus (ax, ay) (bx, by) = (ax - bx, ay - by)
    rotate a (x, y) = (x * cos a - y * sin a, x * sin a + y * cos a)
    angleBetween (ux, uy) (wx, wy) = atan2 (ux * wy - uy * wx) (ux * wx + uy * wy)
    counted k what = show k ++ " " ++ what ++ (if k == 1 then " is" else "s are")
    at2 (x, y) = "(" ++ num2 x ++ ", " ++ num2 y ++ ")"

-- | A turn sharper than this is a corner. Where a straight edge leaves an
-- inscribed curve the two meet at up to half a facet (3.6 degrees), which is
-- a tangent in the source and not a corner.
cornerTurn :: Double
cornerTurn = 6 * pi / 180

-- * The file

-- | ASCII DXF, release 12: a header, the layer table, then one CIRCLE or one
-- closed POLYLINE with bulges per loop. Millimetres, z = 0 throughout.
renderDxf :: Plate -> String
renderDxf plate = unlines (concatMap pair (header ++ tables ++ entities ++ [(0, "EOF")]))
  where
    pair (code, v) = [show (code :: Int), v]
    layers = plateLayers plate
    (x0, y0) = plateMin plate
    (x1, y1) = plateMax plate
    header =
      [ (999, "CoScad plate, millimetres, " ++ num2 (plateTop plate - plateBottom plate) ++ " mm thick; layer names give the depth below the top")
      , (0, "SECTION"), (2, "HEADER")
      , (9, "$ACADVER"), (1, "AC1009")
      , (9, "$INSUNITS"), (70, "4")
      , (9, "$EXTMIN"), (10, num x0), (20, num y0), (30, "0.0")
      , (9, "$EXTMAX"), (10, num x1), (20, num y1), (30, "0.0")
      , (0, "ENDSEC") ]
    tables =
      [ (0, "SECTION"), (2, "TABLES")
      , (0, "TABLE"), (2, "LTYPE"), (70, "1")
      , (0, "LTYPE"), (2, "CONTINUOUS"), (70, "0"), (3, "Solid line"), (72, "65"), (73, "0"), (40, "0.0")
      , (0, "ENDTAB")
      , (0, "TABLE"), (2, "LAYER"), (70, show (length layers)) ]
        ++ concat [[(0, "LAYER"), (2, layerName l), (70, "0"), (62, show colour), (6, "CONTINUOUS")] | (l, colour) <- zip layers colours]
        ++ [(0, "ENDTAB"), (0, "ENDSEC")]
    -- white for the through cut, then the plain colours in turn
    colours = 7 : cycle [1 .. 6 :: Int]
    entities = [(0, "SECTION"), (2, "ENTITIES")] ++ concat [loop (layerName l) lp | l <- layers, lp <- layerLoops l] ++ [(0, "ENDSEC")]
    loop name (Circle (cx, cy) r _) = [(0, "CIRCLE"), (8, name), (10, num cx), (20, num cy), (30, "0.0"), (40, num r)]
    loop name (Path vs) =
      [(0, "POLYLINE"), (8, name), (66, "1"), (10, "0.0"), (20, "0.0"), (30, "0.0"), (70, "1")]
        ++ concat [[(0, "VERTEX"), (8, name), (10, num x), (20, num y), (30, "0.0")] ++ [(42, numLong b) | b /= 0] | Vertex (x, y) b <- vs]
        ++ [(0, "SEQEND"), (8, name)]

-- | The loops of a DXF this module wrote, each with its layer. A CIRCLE does
-- not say which way round it goes and reads as counter-clockwise.
parseDxf :: String -> Either String [(String, Loop)]
parseDxf text = pairs (map trim (lines text)) >>= entities . dropWhile (/= (2, "ENTITIES"))
  where
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
    pairs (c : v : rest) = case readMaybe c of
      Just code -> ((code :: Int, v) :) <$> pairs rest
      Nothing -> Left ("DXF: not a group code: " ++ c)
    pairs [_] = Left "DXF: a group code without a value"
    pairs [] = Right []
    entities [] = Left "DXF: no ENTITIES section"
    entities (_ : rest) = go rest
    go ((0, "ENDSEC") : _) = Right []
    go ((0, "CIRCLE") : rest) = do
      let (body, more) = break ((== 0) . fst) rest
      x <- number body 10
      y <- number body 20
      r <- number body 40
      ((text' 8 body, Circle (x, y) r True) :) <$> go more
    go ((0, "POLYLINE") : rest) = do
      let (body, more) = break ((== 0) . fst) rest
      (vs, more') <- vertices more
      ((text' 8 body, Path vs) :) <$> go more'
    go ((0, other) : _) = Left ("DXF: unexpected entity " ++ other)
    go _ = Left "DXF: the ENTITIES section does not end"
    vertices ((0, "VERTEX") : rest) = do
      let (body, more) = break ((== 0) . fst) rest
      x <- number body 10
      y <- number body 20
      let bulge = fromMaybe 0 (lookup 42 body >>= readMaybe)
      (vs, more') <- vertices more
      Right (Vertex (x, y) bulge : vs, more')
    vertices ((0, "SEQEND") : rest) = Right ([], dropWhile ((/= 0) . fst) rest)
    vertices _ = Left "DXF: a POLYLINE without SEQEND"
    number :: [(Int, String)] -> Int -> Either String Double
    number body code = maybe (Left ("DXF: group " ++ show code ++ " is missing or not a number")) Right (lookup code body >>= readMaybe)
    text' code body = fromMaybe "" (lookup code body)

-- | A coordinate: six decimals, trailing zeros dropped, never @-0@.
num :: Double -> String
num = trimmed 6

-- | A bulge needs more digits than a coordinate: it is the tangent of an angle.
numLong :: Double -> String
numLong = trimmed 12

trimmed :: Int -> Double -> String
trimmed places x =
  let s = showFFloat (Just places) (if abs x < 0.5 * 10 ^^ negate places then 0 else x) ""
      cut = reverse (dropWhile (== '0') (reverse s))
   in if last cut == '.' then cut ++ "0" else cut

num2, num3 :: Double -> String
num2 x = showFFloat (Just 2) (if abs x < 0.005 then 0 else x) ""
num3 = trimmed 3
