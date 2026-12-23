-- | Geometry-only warning for a pocket behind a narrow throat. Probe a
-- transverse section of a roof, then test exits along its longest edge.
-- The part can lie diagonally on the bed, so the axes come from the mesh.
module Coscad.PrintCheck.Removal (Pocket (..), pockets) where

import Coscad.Linalg (V3, dot3, scale3, vadd, vlen, vnormed, vsub)
import Coscad.Mesh (Tri, triArea, triNormal)
import Coscad.Mesh.Indexed (indexedComponents, indexedTriangles, weldTriangles)
import Coscad.Mesh.Tree (Tree, verticalSection)
import Data.List (find, maximumBy, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (comparing, Down (..))

data Pocket = Pocket
  { centre :: V3
  , throat :: Double
  , width :: Double
  , depth :: Double
  , roofArea :: Double
  , exits :: [V3]
  } deriving (Show)

edges :: Tri -> [(V3, V3)]
edges (a,b,c) = [(a,b),(b,c),(c,a)]

-- Intersect a vertical plane through origin with the triangles. The
-- resulting segments are in (distance across the slot, height) coordinates.
type Point = (Double, Double)
type Segment = (Point, Point)

section :: V3 -> V3 -> V3 -> Tree -> [Segment]
section origin normal across = mapMaybe segment . verticalSection origin normal
  where
    project p@(_,_,z) = (dot3 across (vsub p origin), z)
    -- Compute each shared edge crossing in the same direction on both faces.
    -- Tiny differences here can cause a later ray to miss the join.
    segment t = case
      [ project (vadd a (scale3 (u / (u-v)) (vsub b a)))
      | (v1,v2) <- edges t, let (a,b) = (min v1 v2, max v1 v2), let u = dot3 normal (vsub a origin)
      , let v = dot3 normal (vsub b origin), (u > 0) /= (v > 0) ] of
        [a,b] -> Just (a,b)
        _ -> Nothing

hits :: Double -> [Segment] -> [Double]
hits h lines2 = [x + (h-y) * (x'-x) / (y'-y)
  | ((x,y),(x',y')) <- lines2, (y > h) /= (y' > h)]

-- Only sample an interior point of a triangle. The centre of a concave
-- region or a ring need not be under that roof at all. Try the largest
-- triangles in order so a gable or multi-strip roof still hits an open mouth
-- if the first triangle's centroid sits over a lip.
probe :: Double -> Tree -> [Tri] -> Maybe Pocket
probe bed mesh roof
  | null boundary || area < 4 = Nothing
  | otherwise = case find ((>0) . throat) candidates of
      Just p -> Just p
      Nothing -> listToMaybe candidates
  where
    -- A centroid can land over a lip. Also sample just inside the high
    -- edge and prefer a measured opening over an inferred sealed cavity.
    large = take 8 (sortOn (Down . triArea) roof)
    candidates = mapMaybe probeAt (map centroid large ++ map ridge large)
    ridge t = let (a,b) = maximumBy (comparing (\((_,_,z),(_,_,w)) -> z+w)) (edges t)
               in vadd (scale3 0.1 (centroid t)) (scale3 0.45 (vadd a b))
    area = sum (map triArea roof)
    occurrences = M.fromListWith (+)
      [ ((min a b, max a b),1::Int) | t <- roof, (a,b) <- edges t ]
    boundary = [ e | ((a,b),1) <- M.toList occurrences, let (x,y,_) = vsub b a, let e = (x,y,0), vlen e > 1e-6 ]
    along@(dx,dy,_) = vnormed (maximumBy (comparing vlen) boundary)
    across = (-dy,dx,0)
    centroid (pa,pb,pc) = scale3 (1/3) (vadd pa (vadd pb pc))
    probeAt origin@(_,_,top)
      | gap < 0.8 = Nothing
      | otherwise = case spans of
          [] -> Nothing
          _ | spanWidth < 2 -> Nothing
            -- A side window or upward-facing slot has other ways out.
            -- Require an enclosed cross section. Above a part floor we
            -- report only if all sampled horizontal exits are blocked.
            | length spans /= length levels -> Nothing
            | (onBed && narrow) || (not onBed && null waysOut && covered) ->
                Just (Pocket location (if onBed then mouth else 0) spanWidth gap area waysOut)
            | otherwise -> Nothing
      where
        cut = section origin along across mesh
        floors = hits 0 [ ((y,x),(v,u)) | ((x,y),(u,v)) <- cut ]
        floorZ = maximum (bed : [ h | h <- floors, h < top - 1e-5 ])
        gap = top - floorZ
        onBed = floorZ <= bed + 0.1
        covered = any (> floorZ+height) (hits ((lo+hi)/2) [ ((y,x),(v,u)) | ((x,y),(u,v)) <- cut ])
        -- Probe near the base and at regular intervals under the roof.
        levels = 0.1 : [gap * (fromIntegral i + 0.5) / 16 | i <- [0..15::Int]]
        -- Bracketing intersections alone can describe solid material.
        -- A probe in air has an even number of crossings to either side.
        spans = [ (h,left,right) | h <- levels, let xs = hits (floorZ+h) cut
                , let ls = filter (<0) xs, let rs = filter (>0) xs
                , not (null ls || null rs), even (length ls), even (length rs)
                , let left = maximum ls, let right = minimum rs ]
        size (_,l,r) = r-l
        (height,lo,hi) = maximumBy (comparing size) spans
        spanWidth = hi-lo
        mouth = minimum (spanWidth : [size s | s@(h,_,_) <- spans, h < height])
        narrow = spanWidth - mouth >= max 0.6 (spanWidth * 0.1)
        point x = vadd origin (scale3 x across)
        location = vadd (point ((lo+hi)/2)) (0,0,floorZ+height-top)
        -- A centre ray alone can miss the lips of an end wall. Test the
        -- centre and both shoulders of a putative plug at its widest level.
        blocks = concat [hits (floorZ+height) (section (point (lo+f*spanWidth)) across along mesh)
                        | f <- [0.05,0.5,0.95]]
        waysOut = [scale3 sign along | sign <- [-1,1], not (any (\x -> sign*x > 1e-6) blocks)]

-- Bound the cost on decorative meshes. Existing bed-contact and support
-- coverage measurements still use every triangle.
pockets :: Double -> Tree -> [Tri] -> [Pocket]
pockets bed mesh body = case weldTriangles roofs of
  Left _ -> []
  Right w -> mapMaybe (probe bed mesh) (take 64 (sortOn (Down . sum . map triArea) patches))
    where patches = map indexedTriangles (indexedComponents w)
  where
    -- Include sloped overhang roofs within 45 deg of horizontal (nz < -cos 45 deg),
    -- matching the printcheck overhang threshold.
    roofs = [ t | t@((_,_,za),(_,_,zb),(_,_,zc)) <- body
            , (za + zb + zc) / 3 > bed + 0.8
            , let (_,_,nz) = triNormal t, nz < -0.70710678 ]
