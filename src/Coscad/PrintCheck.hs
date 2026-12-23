-- | `coscad printcheck`: what a mesh in print position stands on. For each
-- separate body: the area it touches the bed with, how much that grows in
-- the first millimetre, its height against its footprint, and its
-- down-facing area by angle. Numbers with stated meanings, and no verdict:
-- the limits are not known yet (docs/2026-12-10-PRINT-GEOMETRY-CHECK.md).
--
-- The bed is the mesh's lowest z. A section is the mesh cut by a horizontal
-- plane; its area is summed from the cut segments, each directed by its
-- triangle's outward normal, so holes subtract and no loops are assembled.
--
-- A *foot* is a piece of a body that is connected within the first
-- millimetre: triangles that reach down into that slab, joined across
-- edges that do too. Two legs of an arch are two feet; two toes that merge
-- 0.5 mm up are one.
module Coscad.PrintCheck
  ( Foot (..)
  , Body (..)
  , firstLayerZ
  , startHeight
  , startRatioLimit
  , shallowAngle
  , shallowLimit
  , tipWatch
  , SlicedBody (..)
  , Flag (..)
  , bodyFlags
  , checkBodiesWith
  , sectionArea
  , sectionPoints
  , slabGroups
  , checkBodies
  , printCheckReport
  , printCheckLines
  , processPrintCheck
  , processPrintCheckWith
  ) where

import Coscad.Backend (nativeCSGMesh)
import Coscad.Format (showD)
import Coscad.Json
import Coscad.Mesh (Tri, meshBounds, parseStlAscii, triArea, triNormal)
import Coscad.Mesh.Indexed (indexedComponents, indexedTriangles, weldTriangles)
import Coscad.Parser (parseProgramFull)
import qualified Coscad.PrintCheck.Removal as R
import qualified Coscad.Mesh.Tree as Tree
import Coscad.PrintCheck.Gcode
import Coscad.Printability (firstLayerBand)
import Coscad.Report
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl', sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Word (Word32)
import GHC.Float (castWord32ToFloat)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.FilePath (takeExtension)

type P2 = (Double, Double)

-- | Height of the first section above the bed: the middle of a 0.2 mm layer.
firstLayerZ :: Double
firstLayerZ = 0.1

-- | A foot is compared with its section this far above the first one.
startHeight :: Double
startHeight = 1.0

-- | A foot whose first layer is under this share of its section a
-- millimetre up is flagged. A guess (the proposal's "about a third"), kept
-- because the one failure it is meant for sits far below it (0.07).
startRatioLimit :: Double
startRatioLimit = 1 / 3

-- | An underside flatter than this that starts on the bed is counted as a
-- shallow start: the body touches the bed along its low edge and the rest
-- of that face is printed over air a fraction of a millimetre up.
shallowAngle :: Double
shallowAngle = 30

-- | Shallow start over contact above which a body is flagged. A guess.
shallowLimit :: Double
shallowLimit = 0.5

-- | A body whose tip index (with any brim) is under this is flagged as a
-- weak hold. A guess from the survey: the one plate on record that toppled
-- had a body at 18 mm2, and the next jobs up (31, 37, 47) have no recorded
-- outcome. It marks what to look at, not what fails.
tipWatch :: Double
tipWatch = 40

-- | The G-code is used when at least this share of the mesh's first
-- section has the model's first layer printed within a millimetre of it.
-- A wrong position gives a share near zero; a right one can fall well
-- short of one, because the slicer leaves out contact too thin to print.
linedUpShare :: Double
linedUpShare = 0.5

-- | What the sliced G-code adds to a body.
data SlicedBody = SlicedBody
  { sbBrim :: Double               -- ^ first-layer brim area printed next to the body, mm²
  , sbBrimWidth :: Double          -- ^ narrowest width of the hull of the contact and the brim together, mm
  , sbOverhangSupported :: [Double] -- ^ the share of each overhang band with support printed under it, mm²
  , sbShallowSupported :: Double   -- ^ the share of the shallow start with support under it, mm²
  } deriving (Show)

data Foot = Foot
  { footContact :: Double        -- ^ section area at 'firstLayerZ', mm²
  , footUp :: Maybe Double       -- ^ section area 'startHeight' higher; Nothing when the body ends below it
  , footWidth :: Double          -- ^ narrowest width of the first section's convex hull, mm
  , footCentre :: P2
  } deriving (Show)

data Body = Body
  { bodyBounds :: ((Double, Double, Double), (Double, Double, Double))
  , bodyHeight :: Double         -- ^ top of the body above the bed, mm
  , bodyStart :: Double          -- ^ lowest point above the bed, mm (0 when it stands on the bed)
  , bodyFeet :: [Foot]
  , bodyContact :: Double        -- ^ all feet together, mm²
  , bodyWidth :: Double          -- ^ narrowest width of the hull of all its first sections, mm
  , bodyOverhang :: [Double]     -- ^ down-facing area above the first layer at 0-15, 15-30 and 30-45 degrees from flat, mm²
  , bodyShallow :: Double        -- ^ undersides under 'shallowAngle' from flat that rise from the bed, the part above the first layer, mm²
  , bodyShallowAt :: P2          -- ^ area centre of those undersides
  , bodySliced :: Maybe SlicedBody
  } deriving (Show)

vz :: (Double, Double, Double) -> Double
vz (_, _, z) = z

minZ, maxZ :: Tri -> Double
minZ (a, b, c) = minimum [vz a, vz b, vz c]
maxZ (a, b, c) = maximum [vz a, vz b, vz c]

-- | The directed segment a triangle leaves on the plane z, solid on its left.
cut :: Double -> Tri -> Maybe (P2, P2)
cut z t@(a, b, c) =
  case [at u v | (u, v) <- [(a, b), (b, c), (c, a)], (vz u >= z) /= (vz v >= z)] of
    [p, q] ->
      let (nx, ny, _) = triNormal t
          (px, py) = p
          (qx, qy) = q
       in Just (if (qx - px) * negate ny + (qy - py) * nx >= 0 then (p, q) else (q, p))
    _ -> Nothing
  where
    -- interpolate from the lower end, so both triangles on an edge get the same point
    at u v
      | vz u <= vz v = point u v
      | otherwise = point v u
    point (x0, y0, z0) (x1, y1, z1) = let s = (z - z0) / (z1 - z0) in (x0 + s * (x1 - x0), y0 + s * (y1 - y0))

-- | Area of the section of a closed mesh at height z, mm².
sectionArea :: Double -> [Tri] -> Double
sectionArea z tris = 0.5 * sum [px * qy - qx * py | ((px, py), (qx, qy)) <- mapMaybe (cut z) tris]

sectionPoints :: Double -> [Tri] -> [P2]
sectionPoints z tris = concat [[p, q] | (p, q) <- mapMaybe (cut z) tris]

-- | Triangles that reach down to z or below, grouped by edges that do.
slabGroups :: Double -> [Tri] -> [[Tri]]
slabGroups z tris = map (map (table IM.!) . IS.toAscList) (groups (IS.fromList (IM.keys table)))
  where
    table = IM.fromList (zip [0 ..] [t | t <- tris, minZ t <= z])
    edges (a, b, c) = [(min u v, max u v) | (u, v) <- [(a, b), (b, c), (c, a)], min (vz u) (vz v) <= z]
    byEdge = Map.fromListWith (++) [(e, [i]) | (i, t) <- IM.toList table, e <- edges t]
    next = IM.fromListWith (++) [(i, js) | js <- Map.elems byEdge, i <- js]
    walk found [] = found
    walk found (x : xs)
      | IS.member x found = walk found xs
      | otherwise = walk (IS.insert x found) (IM.findWithDefault [] x next ++ xs)
    groups remaining = case IS.minView remaining of
      Nothing -> []
      Just (first, _) -> let g = walk IS.empty [first] in g : groups (remaining `IS.difference` g)

-- | Narrowest width of the convex hull of a point set (rotating calipers).
hullWidth :: [P2] -> Double
hullWidth pts = case hull (map head' (groupSorted (sort pts))) of
  hs@(h0 : _ : _ : _) ->
    let width ((ax, ay), (bx, by)) =
          let l = sqrt ((bx - ax) ^ (2 :: Int) + (by - ay) ^ (2 :: Int))
           in if l < 1e-12 then 1 / 0 else maximum [abs ((bx - ax) * (py - ay) - (by - ay) * (px - ax)) / l | (px, py) <- hs]
     in minimum (map width (zip hs (drop 1 hs ++ [h0])))
  _ -> 0
  where
    head' (x : _) = x
    head' [] = (0, 0)
    groupSorted (x : y : r) | x == y = groupSorted (y : r)
    groupSorted (x : r) = [x] : groupSorted r
    groupSorted [] = []
    hull ps
      | length ps < 3 = ps
      | otherwise = init (chain ps) ++ init (chain (reverse ps))
    chain = reverse . foldl' (\acc p -> keep (p : acc)) []
    keep (p : q : r : rest) | turn r q p <= 0 = keep (p : r : rest)
    keep xs = xs
    turn (ox, oy) (ax, ay) (bx, by) = (ax - ox) * (by - oy) - (ay - oy) * (bx - ox)

-- | The bodies of a mesh in print position, weakest hold first (bodies
-- that do not touch the bed last). Left when the mesh cannot be welded.
checkBodies :: [Tri] -> Either String [Body]
checkBodies = checkBodiesWith Nothing

-- | As 'checkBodies', with the sliced plate and where the mesh's origin is
-- on it: brim lines go to the nearest body within 15 mm, and overhangs are
-- split by whether support was printed under them.
checkBodiesWith :: Maybe (Sliced, P2) -> [Tri] -> Either String [Body]
checkBodiesWith _ [] = Right []
checkBodiesWith sliced tris = map fst <$> bodiesAndMeshes sliced tris

-- Keep the corresponding mesh beside each ranked body for spatial checks,
-- without adding fields to the public Body constructor.
bodiesAndMeshes :: Maybe (Sliced, P2) -> [Tri] -> Either String [(Body,[Tri])]
bodiesAndMeshes sliced tris = do
  welded <- weldTriangles tris
  let ((_, _, bed), _) = meshBounds tris
      parts = map indexedTriangles (indexedComponents welded)
      boxes = map meshBounds parts
      top = bed + firstLayerBand
      onBed ((_, _, z0), _) = z0 - bed <= firstLayerBand
      away ((x0, y0, _), (x1, y1, _)) (x, y) = sqrt (max 0 (max (x0 - x) (x - x1)) ^ (2 :: Int) + max 0 (max (y0 - y) (y - y1)) ^ (2 :: Int))
      -- brim lines in mesh coordinates, each with the body it belongs to
      brims = case sliced of
        Nothing -> []
        Just (sl, (ox, oy)) ->
          [ (k, (p, area))
          | ((px, py), area) <- slBrim sl, let p = (px - ox, py - oy)
          , (d, k) <- take 1 (sort [(away box p, k) | (k, box) <- zip [0 :: Int ..] boxes, onBed box]), d <= 15 ]
      under (x, y, z) = case sliced of
        Just (sl, (ox, oy)) -> supportedAt sl (x + ox, y + oy, z - bed)
        Nothing -> False
      -- the share of a face with support under it: its centre and three points towards its corners
      supportedShare (a, b, c) =
        let mid (x0, y0, z0) (x1, y1, z1) = ((x0 + x1) / 2, (y0 + y1) / 2, (z0 + z1) / 2)
            (ax, ay, az) = a; (bx, by, bz) = b; (cx, cy, cz) = c
            g = ((ax + bx + cx) / 3, (ay + by + cy) / 3, (az + bz + cz) / 3)
         in fromIntegral (length (filter under [g, mid g a, mid g b, mid g c])) / 4 :: Double
      one (k, ts) =
        let bounds@((_, _, z0), (_, _, z1)) = meshBounds ts
            zlo = bed + firstLayerZ
            zhi = zlo + startHeight
            touches = onBed bounds
            feet = [ Foot area (if z1 > zhi then Just (max 0 (sectionArea zhi g)) else Nothing) (hullWidth pts) (centre pts)
                   | touches, g <- slabGroups zhi ts
                   , let area = sectionArea zlo g, area > 1e-6
                   , let pts = sectionPoints zlo g ]
            centre ps = let (xs, ys) = unzip ps in ((minimum xs + maximum xs) / 2, (minimum ys + maximum ys) / 2)
            down t = let (_, _, nz) = triNormal t in if nz < 0 then Just (acos (min 1 (negate nz)) * 180 / pi) else Nothing
            inBand lo hi = [ t | t <- ts, minZ t > top, Just angle <- [down t], angle >= lo, angle < hi ]
            bands = [inBand 0 15, inBand 15 30, inBand 30 45]
            -- the share of each face above the first layer, taken as linear in height
            shallows = [ (triArea t * (maxZ t - top) / (maxZ t - minZ t), t) | touches, t <- ts, minZ t <= top, maxZ t > top
                       , Just angle <- [down t], angle < shallowAngle ]
            shallow = sum (map fst shallows)
            shallowAt
              | shallow > 0 = let w f = sum [a * f t | (a, t) <- shallows] / shallow
                                  mx ((ax, _, _), (bx, _, _), (cx, _, _)) = (ax + bx + cx) / 3
                                  my ((_, ay, _), (_, by, _), (_, cy, _)) = (ay + by + cy) / 3
                               in (w mx, w my)
              | otherwise = (0, 0)
            first = sectionPoints zlo ts
            mine = [b | (k', b) <- brims, k' == k]
            extra = case sliced of
              Nothing -> Nothing
              Just _ -> Just (SlicedBody (sum (map snd mine)) (if touches then hullWidth (first ++ map fst mine) else 0)
                                [sum [triArea t * supportedShare t | t <- band] | band <- bands]
                                (sum [a * supportedShare t | (a, t) <- shallows]))
         in Body bounds (z1 - bed) (max 0 (z0 - bed)) (sortOn footContact feet) (sum (map footContact feet))
              (if touches then hullWidth first else 0) (map (sum . map triArea) bands) shallow shallowAt extra
  Right (sortOn (rank . fst) (zip (map one (zip [0 :: Int ..] parts)) parts))
  where
    rank b = (null (bodyFeet b), maybe (1 / 0) id (holdIndex b))

-- | Contact area times half the footprint width, over the height: the
-- sideways force at the top that tips the body, per unit of bed adhesion
-- (mm²). Nothing for a body that does not stand on the bed.
tipIndex :: Body -> Maybe Double
tipIndex b
  | null (bodyFeet b) || bodyHeight b <= 0 = Nothing
  | otherwise = Just (bodyContact b * bodyWidth b / 2 / bodyHeight b)

startRatio :: Foot -> Maybe Double
startRatio f = case footUp f of
  Just up | up > 1e-9 -> Just (footContact f / up)
  _ -> Nothing

-- | The tip index with the brim counted: its area added to the contact,
-- and its extent to the footprint. Nothing without G-code or without a brim.
tipIndexBrim :: Body -> Maybe Double
tipIndexBrim b = case bodySliced b of
  Just sb | sbBrim sb > 0, not (null (bodyFeet b)), bodyHeight b > 0 -> Just ((bodyContact b + sbBrim sb) * sbBrimWidth sb / 2 / bodyHeight b)
  _ -> Nothing

-- | The best figure there is for how a body holds: with its brim when the
-- G-code shows one.
holdIndex :: Body -> Maybe Double
holdIndex b = maybe (tipIndex b) Just (tipIndexBrim b)

-- | One thing to look at on one body, with what could be done about it.
data Flag = Flag
  { flagBody :: Int
  , flagKind :: String     -- ^ "off-bed", "weak-hold", "shallow-start" or "small-start"
  , flagText :: String
  , flagSuggest :: String
  } deriving (Show)

-- | Bodies in the air, weak holds, shallow starts and feet that start on
-- much less than they become. Bodies are numbered as listed.
bodyFlags :: [Body] -> [Flag]
bodyFlags bodies = concat (zipWith flagsOf [1 :: Int ..] bodies)
  where
    r2 = showD . round2
    at (x, y) = "(" ++ r2 x ++ ", " ++ r2 y ++ ")"
    middle b = let ((x0, y0, _), (x1, y1, _)) = bodyBounds b in ((x0 + x1) / 2, (y0 + y1) / 2)
    flagsOf i b
      | null (bodyFeet b) =
          [ Flag i "off-bed" ("body " ++ show i ++ " does not stand on the bed: it starts " ++ r2 (bodyStart b) ++ " mm up")
              "print it on supports from the bed, or turn the part so that it rests on the bed" ]
      | otherwise =
          [ Flag i "weak-hold"
              ("body " ++ show i ++ " at " ++ at (middle b) ++ " holds weakly: " ++ r2 (bodyHeight b) ++ " mm tall on " ++ r2 (bodyContact b)
                 ++ " mm2, " ++ r2 (bodyWidth b) ++ " mm wide (tip index " ++ r2 tip ++ " mm2" ++ brimNote ++ ", watch level " ++ showD tipWatch ++ ")")
              ("put a mouse ear under it (a disc 20 mm across would give about " ++ r2 (eared b) ++ " mm2), or print it as its own job so that it cannot spoil the rest")
          | Just tip <- [holdIndex b], tip < tipWatch
          , let brimNote = maybe "" (const " with its brim") (tipIndexBrim b) ] ++
          [ Flag i "shallow-start"
              ("body " ++ show i ++ ": " ++ r2 (bodyShallow b) ++ " mm2 of underside flatter than " ++ showD shallowAngle
                 ++ " degrees rises from the bed around " ++ at (bodyShallowAt b) ++ ", against " ++ r2 (bodyContact b) ++ " mm2 of contact" ++ held)
              "give those faces a flat foot on the bed (a pad one or two layers thick under each), or turn the part so that a flat face is down"
          | bodyShallow b > shallowLimit * bodyContact b
          , let held = case bodySliced b of
                  Just sb -> "; support was printed under " ++ r2 (sbShallowSupported sb) ++ " mm2 of it"
                  Nothing -> "" ] ++
          [ Flag i "small-start"
              ("body " ++ show i ++ ": a foot at " ++ at (footCentre f) ++ " starts on " ++ r2 (footContact f)
                 ++ " mm2 and is " ++ r2 up ++ " mm2 one millimetre up (ratio " ++ r2 r ++ ")")
              "widen that foot over its first millimetre, or put a mouse ear under it"
          | f <- bodyFeet b, Just r <- [startRatio f], r < startRatioLimit, Just up <- [footUp f] ]
    -- the tip index with a 20 mm disc under the body
    eared b = max (bodyContact b) (pi * 100) * max (bodyWidth b) 20 / 2 / bodyHeight b

type Located = (Int, R.Pocket)

removalFlag :: Located -> Flag
removalFlag (i,p) = Flag i "trapped-support"
  ("body " ++ show i ++ " near " ++ vector (R.centre p) ++ ": possible trapped support in a pocket, width "
   ++ mm (R.width p) ++ " mm, downward opening " ++ mm (R.throat p) ++ " mm; "
   ++ if null (R.exits p) then "no sampled straight exit" else "check end access along " ++ unwords (map vector (R.exits p)))
  "turn the opening upwards, split the part or use a breakaway or soluble interface"
  where
    mm = showD . round2
    vector (x,y,z) = "(" ++ mm x ++ ", " ++ mm y ++ ", " ++ mm z ++ ")"

pocketJSON :: Located -> JValue
pocketJSON (i,p) = JObject
  [ ("body", JNumber (fromIntegral i)), ("centre_mm", vec (R.centre p))
  , ("opening_mm", num (R.throat p)), ("width_mm", num (R.width p))
  , ("depth_mm", num (R.depth p)), ("roof_mm2", num (R.roofArea p))
  , ("possible_exit_directions", JArray (map vec (R.exits p))) ]
  where
    num = JNumber . round2
    vec (x,y,z) = JArray (map num [x,y,z])

round2 :: Double -> Double
round2 x = fromIntegral (round (x * 100) :: Integer) / 100

printCheckReport :: [Body] -> JValue
printCheckReport = reportWith []

reportWith :: [Located] -> [Body] -> JValue
reportWith risks bodies = JObject
  [ ("schema", JString "coscad.printcheck/1")
  , ("first_section_mm", JNumber firstLayerZ)
  , ("start_height_mm", JNumber startHeight)
  , ("start_ratio_limit", JNumber (round2 startRatioLimit))
  , ("shallow_angle_deg", JNumber shallowAngle)
  , ("shallow_limit", JNumber shallowLimit)
  , ("tip_watch_mm2", JNumber tipWatch)
  , ("bodies", JArray (zipWith body [1 :: Int ..] bodies))
  , ("support_pockets", JArray (map pocketJSON risks))
  , ("flags", JArray (map (JString . flagText) warnings))
  , ("suggestions", JArray [ JObject [("body", JNumber (fromIntegral (flagBody f))), ("kind", JString (flagKind f)), ("do", JString (flagSuggest f))]
                           | f <- warnings ])
  , ("limitations", JArray (map JString
      [ "Support pockets sample the largest 64 overhang roofs (within 45 deg of horizontal) per body. Escape rays cannot prove removal of actual sliced supports, and a pocket need not contain support."
      , "No verdict: tip_index_mm2 ranks bodies and jobs against each other; bed adhesion and nozzle force are not known."
      , "The mesh is taken as placed: its lowest point is the bed. A brim and supports are counted only when the sliced G-code is given (--gcode)."
      , "start_ratio_limit, shallow_limit and tip_watch_mm2 are guesses. A brim is counted as if it held like the part's own first layer." ]))
  ]
  where
    warnings = bodyFlags bodies ++ map removalFlag risks
    num = JNumber . round2
    body i b = JObject
      [ ("body", JNumber (fromIntegral i))
      , ("bounds_mm", let ((x0, y0, z0), (x1, y1, z1)) = bodyBounds b in JArray (map num [x0, y0, z0, x1, y1, z1]))
      , ("height_mm", num (bodyHeight b))
      , ("starts_at_mm", num (bodyStart b))
      , ("contact_mm2", num (bodyContact b))
      , ("footprint_min_width_mm", num (bodyWidth b))
      , ("slenderness", if bodyWidth b > 0 then num (bodyHeight b / bodyWidth b) else JNull)
      , ("tip_index_mm2", maybe JNull num (tipIndex b))
      , ("shallow_start_mm2", num (bodyShallow b))
      , ("shallow_start_at_mm", if bodyShallow b > 0 then let (x, y) = bodyShallowAt b in JArray [num x, num y] else JNull)
      , ("feet", JArray [ JObject [ ("contact_mm2", num (footContact f)), ("area_1mm_up_mm2", maybe JNull num (footUp f))
                                  , ("start_ratio", maybe JNull num (startRatio f)), ("min_width_mm", num (footWidth f))
                                  , ("centre_mm", let (x, y) = footCentre f in JArray [num x, num y]) ]
                        | f <- bodyFeet b ])
      , ("overhang_mm2", case bodyOverhang b of
           [a, c, d] -> JObject [("0_15_deg", num a), ("15_30_deg", num c), ("30_45_deg", num d)]
           _ -> JNull)
      ] `withFields` case bodySliced b of
        Nothing -> []
        Just sb ->
          [ ("brim_mm2", num (sbBrim sb))
          , ("tip_index_with_brim_mm2", maybe JNull num (tipIndexBrim b))
          , ("overhang_supported_mm2", case sbOverhangSupported sb of
               [a, c, d] -> JObject [("0_15_deg", num a), ("15_30_deg", num c), ("30_45_deg", num d)]
               _ -> JNull)
          , ("shallow_start_supported_mm2", num (sbShallowSupported sb)) ]
    withFields (JObject fields) more = JObject (fields ++ more)
    withFields other _ = other

-- | One line per body (at most eight, weakest first) and one per flag.
printCheckLines :: [Body] -> [String]
printCheckLines bodies =
  [ "body " ++ show i ++ ": " ++ line b | (i, b) <- take 8 (zip [1 :: Int ..] bodies) ]
    ++ [ "... and " ++ show (length bodies - 8) ++ " more bodies (all in the report)" | length bodies > 8 ]
    ++ concat [["flag: " ++ flagText f, "  could: " ++ flagSuggest f] | f <- bodyFlags bodies]
  where
    line b = case tipIndex b of
      Nothing -> "not on the bed (starts " ++ showD (round2 (bodyStart b)) ++ " mm up), " ++ showD (round2 (bodyHeight b)) ++ " mm tall"
      Just tip -> showD (round2 (bodyHeight b)) ++ " mm tall on " ++ showD (round2 (bodyContact b)) ++ " mm2 in "
        ++ show (length (bodyFeet b)) ++ (if length (bodyFeet b) == 1 then " foot" else " feet") ++ ", footprint "
        ++ showD (round2 (bodyWidth b)) ++ " mm wide, tip index " ++ showD (round2 tip) ++ " mm2"
        ++ maybe "" (\t -> " (" ++ showD (round2 t) ++ " with its " ++ showD (round2 (maybe 0 sbBrim (bodySliced b))) ++ " mm2 brim)") (tipIndexBrim b)
        ++ (case bodySliced b of
              Just sb | sum (bodyOverhang b) > 0 -> ", overhang " ++ showD (round2 (sum (bodyOverhang b))) ++ " mm2 of which "
                          ++ showD (round2 (sum (sbOverhangSupported sb))) ++ " supported"
              _ -> "")

-- | A binary STL: an 80-byte header, a triangle count, then 50 bytes a
-- triangle (normal, three corners as little-endian floats, two spare
-- bytes). Recognised by its length alone. Triangles of no area are dropped.
binaryStl :: BS.ByteString -> Maybe [Tri]
binaryStl bytes
  | BS.length bytes >= 84 && BS.length bytes == 84 + 50 * count = Just (filter ((> 0) . triArea) (map tri [0 .. count - 1]))
  | otherwise = Nothing
  where
    word at = foldr (\k acc -> acc * 256 + fromIntegral (BS.index bytes (at + k))) (0 :: Word32) [0 .. 3]
    count = fromIntegral (word 80) :: Int
    real at = realToFrac (castWord32ToFloat (word at)) :: Double
    corner at = (real at, real (at + 4), real (at + 8))
    tri i = let base = 84 + 50 * i + 12 in (corner base, corner (base + 12), corner (base + 24))

-- | The report, with the lines of 'printCheckLines' under "summary".
processPrintCheck :: FilePath -> IO (Either Failure JValue)
processPrintCheck = processPrintCheckWith Nothing

-- | As 'processPrintCheck', with the sliced plate's G-code and where the
-- mesh's origin sits on the plate (the object's position in the slicer).
-- The G-code is used only when the model's first layer in it lies on the
-- mesh's first section at that position; otherwise the report says so.
processPrintCheckWith :: Maybe (FilePath, (Double, Double)) -> FilePath -> IO (Either Failure JValue)
processPrintCheckWith gcode input = runCommand $ do
  bytes <- BS.readFile input
  let get = either (abort . inputFailure . ("printcheck: " ++)) pure
      text = either (const (Left "input is not UTF-8")) (Right . Text.unpack) (Text.decodeUtf8' bytes)
  tris <- case takeExtension input of
    ".stl" -> get (maybe (text >>= parseStlAscii) Right (binaryStl bytes))
    ".coscad" -> do
      source <- get text
      (_, shape, _, _) <- get (parseProgramFull input source)
      nativeCSGMesh shape >>= get
    _ -> abort (inputFailure "printcheck: expected a .coscad part or an .stl mesh, in print position")
  sliced <- case gcode of
    Nothing -> pure Nothing
    Just (file, at) -> do
      sl <- parseSliced <$> BS.readFile file
      pure (Just (file, sl, at))
  let ((_, _, bed), _) = meshBounds tris
      outline = sectionPoints (bed + firstLayerZ) tris
      lined = case sliced of
        Just (_, sl, (ox, oy)) | not (null outline) ->
          fromIntegral (length [() | (x, y) <- outline, firstLayerNear sl (x + ox, y + oy)]) / fromIntegral (length outline) :: Double
        _ -> 0
      usable = case sliced of
        Just (_, sl, at) | lined >= linedUpShare -> Just (sl, at)
        _ -> Nothing
  ranked <- get (bodiesAndMeshes usable tris)
  let bodies = map fst ranked
      tree = Tree.build tris
      risks = [(i,p) | (i,(_,ts)) <- zip [1..] ranked, p <- R.pockets bed tree ts]
      extra = concat [["flag: " ++ flagText f, "  could: " ++ flagSuggest f] | f <- map removalFlag risks]
      slicedField = case sliced of
        Nothing -> []
        Just (file, sl, (ox, oy)) ->
          [ ("gcode", JObject
              [ ("file", JString file), ("at_mm", JArray [JNumber ox, JNumber oy]), ("layers", JNumber (fromIntegral (slLayers sl)))
              , ("lined_up_share", JNumber (round2 lined)), ("used", JBool (lined >= linedUpShare))
              , ("brim_mm2", JNumber (round2 (sum (map snd (slBrim sl)))))
              , ("has_support", JBool (not (null (slSupportCells sl)))) ]) ]
      slSupportCells = take 1 . Map.toList . slSupport
      warning = [ "the G-code was not used: only " ++ showD (round2 (lined * 100)) ++ " % of the mesh's first section lies on the model's first layer in it at this position"
                | Just _ <- [sliced], lined < linedUpShare ]
  pure (case reportWith risks bodies of
    JObject fields -> JObject (fields ++ slicedField ++ [("summary", JArray (map JString (printCheckLines bodies ++ extra ++ warning))), ("source", JString input)])
    other -> other)
