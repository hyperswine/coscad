-- | Which exterior cell faces of a voxel grid a directive's place names.
-- `coscad stress` and `coscad thermal` both hold and load a part on faces
-- chosen by a bounding-box anchor or by a plane through a datum, so the rule
-- lives here once: the faces with the asked normal on the voxel level nearest
-- the asked plane, and an error when two levels are equally near.
module Coscad.Stress.Region
  ( Regions (..), regionsOf, datumPoint, selectFaces, facePlane ) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import Coscad.Directive (Where (..))
import Coscad.Geometry (bbox, datumPoints)
import Coscad.Linalg (V3)
import Coscad.Shape (Shape)
import Coscad.Stress.Voxel

-- | What a selection needs: the grid, its exterior faces, the part's
-- bounding box and datums, and the command name that starts each message.
data Regions = Regions
  { rgLabel :: String
  , rgGrid :: VoxelGrid
  , rgFaces :: [Face]
  , rgLo :: V3
  , rgHi :: V3
  , rgDatums :: Map.Map String [V3]
  }

-- | From a resolved shape and its voxel grid.
regionsOf :: String -> Shape -> VoxelGrid -> Regions
regionsOf label resolved grid =
  let (lo, hi) = bbox resolved
  in Regions label grid (exteriorFaces grid) lo hi (datumPoints resolved)

-- | The one point a datum names; unknown and copied datums are errors.
datumPoint :: Regions -> String -> Either String V3
datumPoint rg name = case Map.lookup name (rgDatums rg) of
  Nothing -> Left (rgLabel rg ++ ": unknown datum '@" ++ name ++ "'; available datums: " ++ (case Map.keys (rgDatums rg) of [] -> "none"; ns -> unwords (map ('@':) ns)))
  Just [p] -> Right p
  Just ps -> Left (rgLabel rg ++ ": ambiguous datum '@" ++ name ++ "': " ++ show (length ps) ++ " copies")

-- | The coordinate, along its own axis, of the plane an exterior face lies in.
facePlane :: VoxelGrid -> Face -> Double
facePlane grid (Face c axis sgn) = component axis (cellCorner grid c) + (if sgn > 0 then vgCell grid else 0)

component :: Int -> V3 -> Double
component 0 (x,_,_) = x
component 1 (_,y,_) = y
component _ (_,_,z) = z

axisOf :: V3 -> (Int, Double)
axisOf (x,y,z) | x /= 0 = (0, signum x) | y /= 0 = (1, signum y) | otherwise = (2, signum z)

-- A voxel surface may be displaced from the CAD plane, but that does not
-- make neighbouring step levels part of the same region. Select only the
-- nearest plane; equally near alternatives are ambiguous.
planarFaces :: Regions -> V3 -> Double -> Either String [Face]
planarFaces rg normal target = do
  let grid = rgGrid rg
      h = vgCell grid
      (axis, sgn) = axisOf normal
      epsilon = 1e-9 * max 1 h
      candidates = [f | f@(Face _ a s) <- rgFaces rg, a == axis, fromIntegral s == sgn,
                         abs (facePlane grid f - target) <= h + epsilon]
  case candidates of
    [] -> Right []
    _ -> do
      let distance = minimum [abs (facePlane grid f - target) | f <- candidates]
          selected = [f | f <- candidates, abs (abs (facePlane grid f - target) - distance) <= epsilon]
          planes = map (facePlane grid) selected
      unless (maximum planes - minimum planes <= epsilon)
        (Left (rgLabel rg ++ ": ambiguous face plane: two exterior voxel levels are equally close; choose a datum on the intended face or refine cell="))
      Right selected

-- | The exterior faces a place names. A bare datum and the whole part name
-- no face and give none.
selectFaces :: Regions -> Where -> Either String [Face]
selectFaces rg w = case w of
  AtBox normal -> let (axis, sgn) = axisOf normal
                  in planarFaces rg normal (component axis (if sgn > 0 then rgHi rg else rgLo rg))
  AtDatumFace name normal -> do
    p <- datumPoint rg name
    planarFaces rg normal (component (fst (axisOf normal)) p)
  AtDatum _ -> Right []
  Everywhere -> Right []
