-- | Analysis directives a part file may carry next to its geometry:
--
-- > support bot                 all exterior faces on the part's bottom plane
-- > support @foot bot           the faces with that normal in the plane through datum foot
-- > load top 0 0 -20            20 N total, spread over the faces on the top plane
-- > load @tip 0 0 -20           20 N at the surface node nearest datum tip
-- > load @tip top 0 0 -20       spread over the +z faces coplanar with datum tip
-- > stress material=pla safety=2 cell=1
-- > case close                  start a named load case; the load lines after it
-- >                             belong to it, up to the next `case` line
--
-- A file with `case` lines is solved once per case on one mesh and one
-- stiffness matrix. Supports are shared by every case and come before the
-- first `case`; so do loads meant for every case.
--
-- `coscad thermal` reads its own lines from the same file:
--
-- > hold bot 60                 the bottom faces are kept at 60 C
-- > heat top 5                  5 W in total, spread over the top faces
-- > heat @chip 2                2 W at the node nearest datum chip
-- > heat everywhere 3           3 W generated evenly through the solid
-- > convect everywhere 10 25    every other exterior face loses heat to 25 C air
-- >                             with a film coefficient of 10 W/m2K
-- > thermal material=petg cell=1 limit=70 start=25 time=600 steps=60
--
-- Data only: the front end parses them into an 'Analysis' and hands it to
-- the stress command; the geometry paths ignore them. They live in this
-- neutral leaf so the parser does not depend on the stress feature.
module Coscad.Directive
  ( Where (..), Load (..), Heat (..), Analysis (..), Thermal (..), emptyAnalysis, emptyThermal, faceAnchor, faceAnchorName, describeWhere, describeLoad, describeHeat ) where

import Coscad.Linalg (V3)

-- | Where a support holds or a load acts.
data Where
  = AtBox V3                -- ^ the part's bounding-box face with this outward normal
  | AtDatumFace String V3   -- ^ exterior faces with this normal in the plane through a datum
  | AtDatum String          -- ^ the surface node nearest a datum
  | Everywhere              -- ^ the whole part (self-weight)
  deriving (Eq, Show)

-- | What acts there.
data Load
  = Force V3              -- ^ total force in N, spread evenly over the selected faces
  | Water Double Double   -- ^ still liquid against the selected faces: free-surface height (z, mm) and density (g/cm3)
  | Gravity V3            -- ^ the part's own weight: acceleration in g (0 0 -1 is down)
  deriving (Eq, Show)

-- | What a `coscad thermal` line does at its place.
data Heat
  = Hold Double             -- ^ kept at this temperature, C
  | Power Double            -- ^ total heat put in, W (negative takes heat out)
  | Convect Double Double   -- ^ film coefficient in W/m2K and the surrounding temperature in C
  deriving (Eq, Show)

data Analysis = Analysis
  { aSupports :: [Where]
  , aLoads :: [(Where, Load)]        -- ^ with cases, the loads every case shares
  , aSettings :: [(String, String)]  -- ^ key=value pairs from `stress` lines, in order
  , aCases :: [(String, [(Where, Load)])]  -- ^ named load cases, in order, each with its own loads
  } deriving (Eq, Show)

-- | The lines `coscad thermal` reads. They are kept apart from 'Analysis',
-- whose fields are part of the 2.x API and stay as they are.
data Thermal = Thermal
  { thLines :: [(Where, Heat)]          -- ^ `hold`, `heat` and `convect` lines, in order
  , thSettings :: [(String, String)]    -- ^ key=value pairs from `thermal` lines, in order
  } deriving (Eq, Show)

emptyThermal :: Thermal
emptyThermal = Thermal [] []

emptyAnalysis :: Analysis
emptyAnalysis = Analysis [] [] [] []

-- | A single bounding-box face anchor; edges and corners are not faces.
faceAnchor :: String -> Maybe V3
faceAnchor name = lookup name
  [ ("top",(0,0,1)), ("bot",(0,0,-1)), ("rt",(1,0,0)), ("lft",(-1,0,0)), ("bak",(0,1,0)), ("fwd",(0,-1,0)) ]

faceAnchorName :: V3 -> String
faceAnchorName v = case [n | (n,u) <- [("top",(0,0,1)), ("bot",(0,0,-1)), ("rt",(1,0,0)), ("lft",(-1,0,0)), ("bak",(0,1,0)), ("fwd",(0,-1,0))], u == v] of
  (n:_) -> n
  [] -> show v

describeWhere :: Where -> String
describeWhere w = case w of
  AtBox v -> faceAnchorName v
  AtDatumFace d v -> "@" ++ d ++ " " ++ faceAnchorName v
  AtDatum d -> "@" ++ d
  Everywhere -> "everywhere"

-- | The directive line that declares a load, given how to print a number.
describeLoad :: (Double -> String) -> (Where, Load) -> String
describeLoad showD (w, l) = case l of
  Force (x,y,z) -> "load " ++ describeWhere w ++ " " ++ unwords (map showD [x,y,z])
  Water level density -> "water " ++ describeWhere w ++ " " ++ showD level ++ (if density == 1 then "" else " " ++ showD density)
  Gravity (x,y,z) -> "gravity " ++ unwords (map showD [x,y,z])

-- | The directive line that declares a thermal condition.
describeHeat :: (Double -> String) -> (Where, Heat) -> String
describeHeat showD (w, heat) = case heat of
  Hold t -> "hold " ++ describeWhere w ++ " " ++ showD t
  Power q -> "heat " ++ describeWhere w ++ " " ++ showD q
  Convect film ambient -> "convect " ++ describeWhere w ++ " " ++ showD film ++ " " ++ showD ambient
