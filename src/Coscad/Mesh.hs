-- | Triangle meshes: ASCII STL in and out, bounds, volume, and the
-- small vector helpers the manufacturing and checking stages share.
module Coscad.Mesh
  ( Tri
  , parseStlAscii
  , stlAscii
  , triNormal
  , triArea
  , meshMap
  , meshBounds
  , meshVolume
  , meshVolumeCentre
  , doubledSheets
  , doubledSheetWarnings
  ) where

import Coscad.Geometry (BBox, fromCorners)
import Coscad.Linalg (cross, dot3, vlen, vnormed, vsub, vadd, scale3)
import Coscad.Validate (readFinite)
import Data.Char (isSpace)
import Data.List (isPrefixOf, foldl')
import qualified Data.Map.Strict as Map
import Text.Printf (printf)

type Tri = ((Double, Double, Double), (Double, Double, Double), (Double, Double, Double))

-- | Parse an ASCII STL. Left explains a binary file (OpenSCAD ignored or
-- was not given `--export-format asciistl`), a vertex that is not a finite
-- number (CGAL can emit nan/inf after a degenerate boolean), or a facet
-- with the wrong vertex count.
parseStlAscii :: String -> Either String [Tri]
parseStlAscii s
  | hasBinaryByte || not ("solid" `isPrefixOf` dropWhile isSpace s) =
      Left "STL is not ASCII (binary or truncated): OpenSCAD must be 2021.01 or newer and a COSCAD_OPENSCAD wrapper must pass its arguments through"
  | otherwise = do
      verts <- mapM vertexOf (zip [1 :: Int ..] (lines s))
      let vs = concat verts
      if length vs `mod` 3 /= 0
        then Left ("STL has " ++ show (length vs) ++ " vertices, not a multiple of three")
        else Right (group3 vs)
  where
    hasBinaryByte = any (\c -> c < ' ' && c `notElem` "\n\r\t") (take 4096 s)
    vertexOf (n, l) = case words l of
      ("vertex" : ws) -> case mapM readFinite ws of
        Just [x, y, z] -> Right [(x, y, z)]
        _ -> Left ("STL line " ++ show n ++ ": vertex is not three finite numbers: " ++ l)
      _ -> Right []
    group3 (a : b : c : r) = (a, b, c) : group3 r
    group3 _ = []

triNormal :: Tri -> (Double, Double, Double)
triNormal (a, b, c) = vnormed (cross (vsub b a) (vsub c a))

triArea :: Tri -> Double
triArea (a, b, c) = vlen (cross (vsub b a) (vsub c a)) / 2

meshMap :: ((Double, Double, Double) -> (Double, Double, Double)) -> [Tri] -> [Tri]
meshMap f = map (\(a, b, c) -> (f a, f b, f c))

-- | Bounds of a mesh; the empty mesh is a point at the origin.
meshBounds :: [Tri] -> BBox
meshBounds [] = ((0, 0, 0), (0, 0, 0))
meshBounds tris = fromCorners [v | (a, b, c) <- tris, v <- [a, b, c]]

-- | Signed-volume sum (absolute), exact for closed meshes.
meshVolume :: [Tri] -> Double
meshVolume = fst . meshVolumeCentre

-- | Volume and uniform-density centre for consistently oriented closed meshes.
-- Translate near the mesh before taking tetrahedral moments: a small model far
-- from the world origin must not lose its volume to cancellation. Degenerate
-- meshes have no centre; callers decide whether a bounding-box fallback is valid.
meshVolumeCentre :: [Tri] -> (Double, Maybe (Double, Double, Double))
meshVolumeCentre [] = (0, Nothing)
meshVolumeCentre tris =
  let (lo, hi) = meshBounds tris
      ref = vadd lo (scale3 0.5 (vsub hi lo))
      step (vol, acc) (a0,b0,c0) =
        let a = vsub a0 ref; b = vsub b0 ref; c = vsub c0 ref
            dv = dot3 a (cross b c) / 6
            total = vol + dv
            (mx,my,mz) = vadd acc (scale3 (dv/4) (vadd a (vadd b c)))
        in total `seq` mx `seq` my `seq` mz `seq` (total, (mx,my,mz))
      (signed, moment) = foldl' step (0, (0,0,0)) tris
      centre = vadd ref (scale3 (1/signed) moment)
      finite q = not (isNaN q || isInfinite q)
      (x,y,z) = centre
  in (abs signed, if signed /= 0 && all finite [signed,x,y,z] then Just centre else Nothing)

stlAscii :: String -> [Tri] -> String
stlAscii name tris =
  "solid " ++ name ++ "\n"
    ++ concatMap facet tris
    ++ ("endsolid " ++ name ++ "\n")
  where
    facet t@(a, b, c) =
      let (nx, ny, nz) = triNormal t
       in "  facet normal " ++ unwords (map show [nx, ny, nz]) ++ "\n"
            ++ "    outer loop\n"
            ++ concatMap vtx [a, b, c]
            ++ "    endloop\n  endfacet\n"
    vtx (x, y, z) = "      vertex " ++ unwords (map show [x, y, z]) ++ "\n"

-- | Surface that lies exactly on a face pointing the opposite way: a
-- zero-thickness sheet (two cuts that met on one plane leave one) or two
-- bodies with no gap between them. A closed mesh can carry either with the
-- right volume, so nothing else notices. One entry per plane that has any:
-- the doubled area in mm^2, counted on one side, and a point on it.
--
-- Triangles are bucketed by plane; within a plane every pair facing opposite
-- ways is intersected exactly (convex clipping in the plane's own 2D frame).
doubledSheets :: [Tri] -> [(Double, (Double, Double, Double))]
doubledSheets tris =
  [ (area, at)
  | (ups, downs) <- Map.elems planes
  , not (null ups), not (null downs)
  , let overlaps = [o | a <- ups, b <- downs, samePlane a b, Just o <- [overlap a b]]
        area = sum (map fst overlaps)
  , area > minArea
  , (_, at) : _ <- [overlaps]
  ]
  where
    minArea = 0.01
    -- (unit normal, offset, bounds, triangle), normal as wound
    facets = [(n, dot3 n a, t) | t@(a, b, c) <- tris, let raw = cross (vsub b a) (vsub c a), vlen raw > 1e-12, let n = vnormed raw]
    planes = foldl' add Map.empty facets
    add m f@(n, d, _) =
      let (sgn, key) = planeKey n d
       in Map.insertWith merge key (if sgn then ([f], []) else ([], [f])) m
    merge (a, b) (c, e) = (a ++ c, b ++ e)
    -- The same plane for both windings: the normal flipped so that its first
    -- component of any size is positive. The rounding grid is offset so that
    -- round coordinates (0.125, 2.375) do not sit on a bucket boundary.
    planeKey (x, y, z) d =
      let up = case [c > 0 | c <- [x, y, z], abs c > 1e-6] of
            (w : _) -> w
            [] -> True
          f = if up then 1 else -1
          q step v = floor (v / step + 0.137) :: Integer
       in (up, (q 1e-4 (f * x), q 1e-4 (f * y), q 1e-4 (f * z), q 1e-3 (f * d)))
    samePlane (n1, d1, _) (n2, d2, _) = vlen (vadd n1 n2) < 1e-6 && abs (d1 + d2) < 1e-6 * (1 + abs d1)
    -- intersection of two coplanar triangles: area and centroid, if any
    overlap (n, _, (a, b, c)) (_, _, (p, q, r)) =
      let u = vnormed (vsub b a)
          v = cross n u
          to2 w = let e = vsub w a in (dot3 e u, dot3 e v)
          subject = map to2 [a, b, c] -- counter-clockwise about n
          clipper = map to2 [p, r, q] -- the other triangle winds the other way
          poly = foldl' clipEdge subject (zip clipper (drop 1 clipper ++ take 1 clipper))
          ar = polyArea poly
          (cx, cy) = (sum (map fst poly) / fromIntegral (length poly), sum (map snd poly) / fromIntegral (length poly))
       in if length poly >= 3 && ar > 1e-9 then Just (ar, vadd a (vadd (scale3 cx u) (scale3 cy v))) else Nothing
    -- Sutherland-Hodgman: keep what is to the left of the edge e0 -> e1
    clipEdge [] _ = []
    clipEdge poly ((x0, y0), (x1, y1)) =
      let side (x, y) = (x1 - x0) * (y - y0) - (y1 - y0) * (x - x0)
          cut s1@(sx, sy) e1@(ex, ey)
            | fs >= 0 && fe >= 0 = [e1]
            | fs >= 0 = [mid]
            | fe >= 0 = [mid, e1]
            | otherwise = []
            where
              fs = side s1
              fe = side e1
              k = fs / (fs - fe)
              mid = (sx + k * (ex - sx), sy + k * (ey - sy))
       in concat (zipWith cut (last poly : poly) poly)
    polyArea ps = abs (sum (zipWith (\(x0, y0) (x1, y1) -> x0 * y1 - x1 * y0) ps (drop 1 ps ++ take 1 ps))) / 2

-- | 'doubledSheets' as warning text, one line per plane.
doubledSheetWarnings :: [Tri] -> [String]
doubledSheetWarnings tris =
  [ printf "%.1f mm^2 of the surface lies exactly on a face pointing the other way, near [%.2f %.2f %.2f]: a zero-thickness sheet (two cuts meeting on one plane) or two bodies with no gap; move one face a little or join the cuts" area x y z
  | (area, (x, y, z)) <- doubledSheets tris
  ]
