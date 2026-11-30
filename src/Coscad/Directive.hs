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
-- Data only: the front end parses them into an 'Analysis' and hands it to
-- the stress command; the geometry paths ignore them. They live in this
-- neutral leaf so the parser does not depend on the stress feature.
module Coscad.Directive
  ( Where (..), Load (..), Analysis (..), emptyAnalysis, faceAnchor, faceAnchorName, describeWhere, describeLoad ) where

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

data Analysis = Analysis
  { aSupports :: [Where]
  , aLoads :: [(Where, Load)]        -- ^ with cases, the loads every case shares
  , aSettings :: [(String, String)]  -- ^ key=value pairs from `stress` lines, in order
  , aCases :: [(String, [(Where, Load)])]  -- ^ named load cases, in order, each with its own loads
  } deriving (Eq, Show)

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
