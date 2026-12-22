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
  , SweepOptions (..)
  , plainSweep
  , sweepWith
  , sweepProfile
  , sweepLayout
  ) where

import Coscad.Shape (Shape (..))
import Data.List (stripPrefix)
import Text.Read (readMaybe)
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

-- | Close the path, scale the last profile and rotate it in degrees.
data SweepOptions = SweepOptions Bool Double Double deriving (Eq, Show, Read)

plainSweep :: SweepOptions
plainSweep = SweepOptions False 1 0

-- A metadata tag on the immediate profile keeps the public 2.x Sweep
-- constructor and its original path intact. NUL cannot begin a part name.
-- Encode and inspect the tag only here. A plain sweep needs no wrapper.
optionKey :: String
optionKey = "\0coscad.sweep.v1/"

sweepWith :: SweepOptions -> Shape -> [V3] -> Shape
sweepWith opts p = Sweep (if opts == plainSweep then p else Tag (optionKey ++ show opts) p)

sweepProfile :: Shape -> (SweepOptions, Shape)
sweepProfile (Tag k p) | Just opts <- stripPrefix optionKey k >>= readMaybe = (opts, p)
sweepProfile p = (plainSweep, p)

type Station = (Double, Double) -> V3

-- | For each path point, the map from profile coordinates to space.
sweepStations :: [V3] -> [(Double, Double) -> V3]
sweepStations = either (const []) (map snd) . sweepLayout plainSweep

-- | Pair the centreline and profile maps, including intermediate twist
-- stations. Reuse the first ring exactly at a closed seam.
sweepLayout :: SweepOptions -> [V3] -> Either String [(V3, Station)]
sweepLayout (SweepOptions closed taper degrees) input
  | not (taper > 0) || isInfinite taper = Left "sweep taper needs a finite positive end scale"
  | not (abs degrees <= 3600) = Left "sweep twist must be finite and within ten turns"
  | closed && length pts < 3 = Left "a closed sweep needs at least three points"
  | closed && (taper /= 1 || degrees /= 360 * fromIntegral (round (degrees / 360) :: Int)) =
      Left "a closed sweep must finish at scale 1 with a whole number of turns"
  | otherwise = do
      sweepPathErrors (if closed then path ++ take 1 (drop 1 pts) else path)
      if isInfinite total || isNaN total then Left "sweep path is too long" else
        Right (zip samples placed)
  where
    first (x:_) = x
    first [] = error "sweepLayout: validated empty path"
    pts | closed && length input > 1 && last input == first input = init input
        | otherwise = input
    path = if closed then pts ++ take 1 pts else pts
    dirs = directions path
    d0 = first dirs
    (u0,v0) = firstFrame d0
    turn (u,v) (d,e) = (rotate d e u, rotate d e v)
    frames = scanl turn (u0,v0) (zip dirs (drop 1 dirs))
    -- Transport once around the loop. Cancel the residual roll gradually,
    -- distributing both this correction and the requested twist by length.
    correction
      | not closed = 0
      | otherwise = let (u,_) = turn (last frames) (last dirs,d0)
                     in atan2 (dot3 u v0) (dot3 u u0)
    angle = degrees * pi / 180 - correction
    lengths = zipWith (\p q -> vlen (vsub q p)) path (drop 1 path)
    total = sum lengths
    steps len = max 1 (ceiling (abs angle * len / total * 18 / pi) :: Int)
    split p q len = let n = steps len in p : [vadd p (scale3 (fromIntegral i / fromIntegral n) (vsub q p)) | i <- [1..n-1]]
    samples = concat (zipWith3 split path (drop 1 path) lengths) ++ [last path]
    tangents = concat (zipWith (replicate . steps) lengths dirs)
    axes = concat (zipWith (replicate . steps) lengths frames)
    distances = scanl (+) 0 (zipWith (\p q -> vlen (vsub q p)) samples (drop 1 samples))
    flat p (u,v) (x,y) = vadd p (vadd (scale3 x u) (scale3 y v))
    mitre p (d,e,f) xy =
      let b = unit (vadd d e)
          at = flat p f xy
       in vadd at (scale3 (dot3 (vsub p at) b / dot3 d b) d)
    start | closed = mitre (first pts) (d0,last dirs,(u0,v0))
          | otherwise = flat (first pts) (u0,v0)
    corners = zipWith mitre (drop 1 samples) (zip3 tangents (drop 1 tangents) axes)
    change dist place (x,y) =
      let t = min 1 (dist / total)
          k = 1 + t * (taper - 1)
          a = t * angle
       in place (k * (x*cos a - y*sin a), k * (x*sin a + y*cos a))
    placed = start : zipWith change (drop 1 distances) corners
      ++ [if closed then start else change total (flat (last path) (last frames))]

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
