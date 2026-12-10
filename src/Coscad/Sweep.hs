-- | Where a 2D profile sits at each point of a 3D path, for `sweep`.
-- Pure vector arithmetic, so the bounding box, the datum walk, the
-- validator and the tessellator all place the profile the same way.
--
-- The path is a polyline. Each segment carries a frame (u, v) at right
-- angles to its direction d, with u x v = d; profile (x, y) is x u + y v.
-- The first frame puts profile +Y as near world +Z as the direction
-- allows (profile +X on world +X when the path starts along Z, so a sweep
-- straight up is an extrusion). Each later frame is the previous one
-- turned by the smallest rotation that takes one direction to the next,
-- so the profile does not twist about the path. At a corner the section
-- is the mitre: the profile projected along the incoming direction onto
-- the plane that bisects the corner, so both segments keep the profile's
-- true cross-section.
module Coscad.Sweep
  ( sweepStations
  , sweepPathErrors
  ) where

import Coscad.Linalg (V3, cross, dot3, scale3, vadd, vlen, vsub)

-- | Why a path cannot be swept along, if it cannot.
sweepPathErrors :: [V3] -> Either String ()
sweepPathErrors pts
  | length pts < 2 = Left "sweep needs a path of at least two points (x y z x y z ...)"
  | any (\(a, b, c) -> bad a || bad b || bad c) pts = Left "sweep path points must be finite"
  | otherwise = case [i | (i, (p, q)) <- zip [1 :: Int ..] (zip pts (drop 1 pts)), vlen (vsub q p) == 0] of
      i : _ -> Left ("sweep path points " ++ show i ++ " and " ++ show (i + 1) ++ " are the same point; a path segment needs a length")
      [] -> case [i | (i, (a, b)) <- zip [2 :: Int ..] (zip dirs (drop 1 dirs)), vlen (vadd a b) < 1e-9] of
        i : _ -> Left ("sweep path doubles back on itself at point " ++ show i ++ "; a corner must turn by less than 180 degrees")
        [] -> Right ()
  where
    bad x = isNaN x || isInfinite x
    dirs = directions pts

directions :: [V3] -> [V3]
directions pts = [unit (vsub q p) | (p, q) <- zip pts (drop 1 pts)]

unit :: V3 -> V3
unit v = scale3 (1 / vlen v) v

-- | For each path point, the map from profile coordinates to space. Call
-- only on a path 'sweepPathErrors' accepts.
sweepStations :: [V3] -> [(Double, Double) -> V3]
sweepStations pts = case dirs of
  [] -> []
  d0 : _ ->
    let frames = scanl turn (firstFrame d0) (zip dirs (drop 1 dirs))
        flat p (u, v) (x, y) = vadd p (vadd (scale3 x u) (scale3 y v))
        first = flat (headOr pts) (headOr frames)
        final = flat (last pts) (last frames)
        corner p (d, d', f) q =
          let b = unit (vadd d d')
              at = flat p f q
           in vadd at (scale3 (dot3 (vsub p at) b / dot3 d b) d)
        corners = zipWith corner (drop 1 pts) (zip3 dirs (drop 1 dirs) frames)
     in first : corners ++ [final]
  where
    dirs = directions pts
    headOr xs = case xs of x : _ -> x; [] -> error "sweepStations: empty"
    turn (u, v) (d, d') = (rotate d d' u, rotate d d' v)

firstFrame :: V3 -> (V3, V3)
firstFrame d@(_, _, dz)
  | vlen (cross (0, 0, 1) d) < 1e-9 = let u = (1, 0, 0) in (u, cross d u)
  | otherwise =
      let v = unit (vsub (0, 0, 1) (scale3 dz d))
       in (cross v d, v)

-- | The smallest rotation taking unit vector a to unit vector b, applied
-- to x (Rodrigues' formula). a and b are never opposite here.
rotate :: V3 -> V3 -> V3 -> V3
rotate a b x
  | s < 1e-15 = x
  | otherwise = vadd (vadd (scale3 c x) (scale3 s (cross k x))) (scale3 (dot3 k x * (1 - c)) k)
  where
    axis = cross a b
    s = vlen axis
    c = dot3 a b
    k = scale3 (1 / s) axis
