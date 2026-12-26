-- | One-way transfer of the final temperature field. A grid includes
-- fractional boundary cells, so equal counts alone are insufficient.
module Coscad.Thermal.Transfer (gridIdentity, cornerIndex, transferStrain, expansionCoefficient) where

import Control.Monad (unless)
import qualified Crypto.Hash.SHA256 as SHA
import qualified Data.ByteString.Char8 as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Numeric (showHex)
import Coscad.Json
import Coscad.Stress.Voxel
import Coscad.Thermal.Solve (allCorners)
import Coscad.Validate (finite)

type Index = (Int,Int,Int)

cornerIndex :: Index -> JValue
cornerIndex (x,y,z) = JArray (map (JNumber . fromIntegral) [x,y,z])

point :: (Double,Double,Double) -> JValue
point (x,y,z) = JArray (map JNumber [x,y,z])

closeNum :: Double -> Double -> Bool
closeNum expected got = finite got && abs (got - expected) <= 1e-9 * max 1 (abs expected)

closePoint :: (Double,Double,Double) -> Maybe JValue -> Bool
closePoint (ex,ey,ez) (Just (JArray [JNumber x,JNumber y,JNumber z])) =
  closeNum ex x && closeNum ey y && closeNum ez z
closePoint _ _ = False

-- | Sorted occupied indices and the number of solid samples out of 27.
gridIdentity :: VoxelGrid -> [(String,JValue)]
gridIdentity g =
  [ ("origin_mm", point (vgOrigin g))
  , ("occupied_sha256", JString (concatMap hex (BS.unpack digest))) ]
  where
    hex c = showHex (fromEnum c `div` 16) (showHex (fromEnum c `mod` 16) "")
    row k = show k ++ ":" ++ show (round (27 * Map.findWithDefault 1 k (vgFill g)) :: Int) ++ "\n"
    digest = SHA.hash (BS.pack (concatMap row (Set.toAscList (vgCells g))))

-- | Nominal isotropic linear expansion per kelvin. Screening defaults
-- only, especially for polymers with unknown print direction and infill.
expansionCoefficient :: String -> Either String Double
expansionCoefficient name = case lookup name table of
  Just ppm -> Right (ppm * 1e-6)
  Nothing -> Left ("stress: missing thermal expansion coefficient for " ++ name)
  where
    table = [("pla",68),("petg",65),("abs",90),("asa",90),("pa",90),
             ("tpu",150),("aluminium",23.6),("steel",12)]

transferStrain :: String -> Double -> JValue -> VoxelGrid -> Either String (Map.Map Index Double)
transferStrain material ref report grid = do
  unless (finite ref && ref >= -273.15) (Left "stress: invalid stress-free temperature in C")
  alpha <- expansionCoefficient material
  unless (lookupKey "schema" report == Just (JString "coscad.thermal/1"))
    (Left "stress: expected a coscad.thermal/1 report")
  unless ((lookupKey "material" report >>= lookupKey "name") == Just (JString material))
    (Left "stress: thermal and structural materials must match")
  let mesh = lookupKey "mesh" report
      sha = lookup "occupied_sha256" (gridIdentity grid)
      gridMatches =
        maybe False (closeNum (vgCell grid)) (mesh >>= lookupKey "cell_mm" >>= asNumber)
        && (mesh >>= lookupKey "grid_cells") == Just (cornerIndex (vgCounts grid))
        && closePoint (vgOrigin grid) (mesh >>= lookupKey "origin_mm")
        && (mesh >>= lookupKey "occupied_sha256") == sha
  unless gridMatches
    (Left "stress: thermal grid mismatch or missing grid identity; regenerate thermal --full with matching geometry and cell size")
  rows <- maybe (Left "stress: missing corners; regenerate with thermal --full") Right (lookupKey "corners" report >>= asArray)
  pairs <- mapM readRow rows
  let values = Map.fromList pairs
  unless (length pairs == Map.size values && Map.keysSet values == allCorners grid)
    (Left "stress: duplicate, missing or extra thermal corners")
  return (Map.map (\temp -> alpha*(temp-ref)) values)
  where
    readRow row = case (lookupKey "index" row, lookupKey "temperature_c" row) of
      (Just (JArray [JNumber x,JNumber y,JNumber z]), Just (JNumber temp))
        | all finite [x,y,z,temp] && temp >= -273.15
        , let key = (round x, round y, round z)
        , Just (cornerIndex key) == lookupKey "index" row
        , closePoint (cellCorner grid key) (lookupKey "position_mm" row) -> Right (key,temp)
      _ -> Left "stress: invalid thermal corner index, position or temperature"
