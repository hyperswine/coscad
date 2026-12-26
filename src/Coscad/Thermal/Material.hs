-- | Thermal properties for `coscad thermal`, by the material names of the
-- stress table (the density comes from there). Values are typical figures
-- for the solid material; they are starting points, not measurements of a
-- spool or of a printed part, whose infill and layer lines conduct less.
module Coscad.Thermal.Material
  ( ThermalMaterial (..), thermalMaterialNamed, thermalTable ) where

import Coscad.Stress.Material (Material (..), materialNamed)

data ThermalMaterial = ThermalMaterial
  { tmName :: String
  , tmConductivity :: Double     -- ^ W/(m K)
  , tmSpecificHeat :: Double     -- ^ J/(kg K)
  , tmDensity :: Double          -- ^ g/cm3, from the stress table
  , tmSoftensC :: Maybe Double   -- ^ where a polymer starts to soften (its glass transition), C; none for metals and for TPU, which is used above its own
  } deriving (Eq, Show)

-- | Name, conductivity, specific heat and softening temperature.
thermalTable :: [(String, Double, Double, Maybe Double)]
thermalTable =
  [ ("pla",       0.13, 1800, Just 60)
  , ("petg",      0.20, 1200, Just 80)
  , ("abs",       0.17, 1400, Just 105)
  , ("asa",       0.17, 1300, Just 100)
  , ("pa",        0.25, 1700, Just 70)    -- nylon, dry; moisture lowers it
  , ("tpu",       0.20, 1700, Nothing)
  , ("aluminium", 167,   896, Nothing)    -- 6061-T6
  , ("steel",      50,   490, Nothing)    -- mild steel
  ]

thermalMaterialNamed :: String -> Either String ThermalMaterial
thermalMaterialNamed raw = do
  m <- materialNamed raw
  case [ ThermalMaterial name k cp (matDensity m) soft | (name, k, cp, soft) <- thermalTable, name == matName m ] of
    (tm:_) -> Right tm
    [] -> Left ("thermal: no thermal properties for material '" ++ matName m ++ "'")
