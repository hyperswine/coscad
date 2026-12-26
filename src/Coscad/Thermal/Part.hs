-- | `coscad thermal` on a part: resolve its hold/heat/convect lines against
-- the part's geometry, voxelize the rendered mesh, solve the conduction
-- problem (steady, or stepped in time when the model gives `time=`) and
-- compare the hottest point with the temperature the material softens at.
module Coscad.Thermal.Part
  ( ThermalSetup (..), Limit (..), ThermalReport (..), LineReport (..), Instant (..)
  , ThermalSurface (..)
  , thermalSetupFrom, analyseThermal, analyseThermalSurface, thermalJson, thermalSummary, thermalPasses, limitOf
  ) where

import Control.Monad (unless, when)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Text.Read (readMaybe)
import Coscad.Directive
import Coscad.Geometry (resolve)
import Coscad.Json (JValue (..))
import Coscad.Linalg (V3, vlen, vsub)
import Coscad.Mesh (Tri, meshVolume)
import Coscad.Shape (Shape)
import Coscad.Stress.Part (defaultCell)
import Coscad.Stress.Region
import Coscad.Stress.Voxel
import Coscad.Thermal.Material
import Coscad.Thermal.Transfer (gridIdentity, cornerIndex)
import Coscad.Thermal.Solve
import Coscad.Validate (finite)

-- | The temperature the hottest point is judged against.
data Limit = MaterialLimit | NoLimit | LimitAt Double deriving (Eq, Show)

data ThermalSetup = ThermalSetup
  { tsMaterial :: ThermalMaterial
  , tsCell :: Maybe Double
  , tsLimit :: Limit
  , tsStart :: Double          -- ^ uniform starting temperature of a transient run, C
  , tsTime :: Maybe Double     -- ^ seconds to step through; a steady solve without it
  , tsSteps :: Int
  } deriving (Eq, Show)

-- | One hold/heat/convect line as it landed on the mesh.
data LineReport = LineReport
  { lrWhere :: Where
  , lrHeat :: Heat
  , lrFaces :: Int       -- ^ exterior cell faces selected (0 for a point or the whole solid)
  , lrCorners :: Int
  , lrFlowW :: Double    -- ^ heat this line puts into the part, W (negative: it takes heat out)
  } deriving (Eq, Show)

-- | The field at one time, reduced to what a report prints.
data Instant = Instant
  { inTime :: Double
  , inMin :: (Double, V3)
  , inMax :: (Double, V3)
  , inProbes :: [(String, Double)]   -- ^ the temperature at each datum of the part
  , inLines :: [LineReport]
  } deriving (Eq, Show)

data ThermalReport = ThermalReport
  { rpSetup :: ThermalSetup
  , rpCell :: Double
  , rpGrid :: VoxelGrid
  , rpMeshVolume :: Double
  , rpFinal :: Instant
  , rpHistory :: [Instant]           -- ^ every step of a transient run, the start included; empty for a steady solve
  , rpField :: [(V3, Double)]        -- ^ every corner of the final field
  , rpUnknowns :: Int
  , rpIterations :: Int
  , rpResidual :: Double
  , rpNotes :: [String]
  }

-- | Material, cell size, limit and the transient settings from the `thermal` lines.
thermalSetupFrom :: Thermal -> Either String ThermalSetup
thermalSetupFrom a = do
  let latest key = lookup key (reverse (thSettings a))
      number key what ok = case latest key of
        Nothing -> Right Nothing
        Just raw -> case readMaybe raw :: Maybe Double of
          Just v | finite v && ok v -> Right (Just v)
          _ -> Left ("thermal: " ++ key ++ "= must be " ++ what ++ ", got '" ++ raw ++ "'")
  material <- thermalMaterialNamed (fromMaybe "pla" (latest "material"))
  cell <- number "cell" "a positive size in mm" (> 0)
  limit <- case latest "limit" of
    Nothing -> Right MaterialLimit
    Just "none" -> Right NoLimit
    Just _ -> maybe MaterialLimit LimitAt <$> number "limit" "a temperature in C, or none" (const True)
  start <- fromMaybe 25 <$> number "start" "a temperature in C" (const True)
  time <- number "time" "a positive number of seconds" (> 0)
  steps <- case latest "steps" of
    Nothing -> Right 60
    Just raw -> case readMaybe raw :: Maybe Int of
      Just v | v >= 1 && v <= 10000 -> Right v
      _ -> Left ("thermal: steps= must be a whole number from 1 to 10000, got '" ++ raw ++ "'")
  when (time == Nothing && (latest "steps" /= Nothing || latest "start" /= Nothing))
    (Left "thermal: steps= and start= belong to a transient run; give time= in seconds as well")
  return (ThermalSetup material cell limit start time steps)

-- | The limit in force: the model's, else the material's softening temperature.
limitOf :: ThermalSetup -> Maybe Double
limitOf setup = case tsLimit setup of
  LimitAt t -> Just t
  NoLimit -> Nothing
  MaterialLimit -> tmSoftensC (tsMaterial setup)

thermalPasses :: ThermalReport -> Bool
thermalPasses r = maybe True (\limit -> all (\i -> fst (inMax i) <= limit) (rpFinal r : rpHistory r)) (limitOf (rpSetup r))

-- | A line resolved onto the mesh: its faces and, per corner, its weight.
-- For a hold the weight is unused; for heat it is the corner's share of the
-- power (the shares sum to one); for convection it is the corner's
-- conductance to the surroundings in W/K.
type Placed = (Where, Heat, [Face], [(Corner, Double)])

-- | The final field as the surface viewer needs it, kept beside the report so
-- the report's record stays as 2.1.0.0 published it: the temperature at each
-- grid corner, and the exterior faces each line selected, in the order of
-- `inLines`.
data ThermalSurface = ThermalSurface
  { tsfCorners :: Map.Map Corner Double  -- ^ final temperature by grid corner, C
  , tsfLineFaces :: [[Face]]             -- ^ faces of each hold/heat/convect line (none for a point or the whole solid)
  } deriving (Eq, Show)

analyseThermal :: Thermal -> ThermalSetup -> Shape -> [Tri] -> Either String ThermalReport
analyseThermal thermal setup shape tris = fst <$> analyseThermalSurface thermal setup shape tris

-- | As `analyseThermal`, with the surface data for `thermal --view`.
analyseThermalSurface :: Thermal -> ThermalSetup -> Shape -> [Tri] -> Either String (ThermalReport, ThermalSurface)
analyseThermalSurface thermal setup shape tris = do
  let wanted = thLines thermal
  unless (not (null wanted)) (Left "thermal: the part declares no thermal line; add lines like `hold bot 60`, `heat top 2` and `convect everywhere 10 25`")
  let resolved = resolve shape
      cell = fromMaybe (defaultCell tris) (tsCell setup)
  unless (finite cell && cell > 0) (Left "thermal: the part has no extent")
  grid <- voxelize cell tris
  unless (voxelCount grid <= 250000) (Left ("thermal: " ++ show (voxelCount grid) ++ " solid cells exceeds the 250000-cell budget; use a larger cell"))
  let bodies = connectedCells grid
  unless (length bodies == 1) (Left ("thermal: the part voxelizes into " ++ show (length bodies) ++ " separate bodies at cell " ++ show cell ++ " mm (a wall or bridge thinner than a cell, or parts touching only along an edge); use a smaller cell"))
  let regions = regionsOf "thermal" resolved grid
      h = vgCell grid
      corners = Set.toList (allCorners grid)
      nearest p = case sortOn snd [ (c, vlen (vsub (cornerPosition grid c) p)) | c <- corners ] of
        ((c, _):_) -> c
        [] -> (0,0,0) -- the grid is never empty here
      faced w = do
        fs <- selectFaces regions w
        unless (not (null fs)) (Left ("thermal: " ++ describeWhere w ++ " selects no exterior face of the voxel mesh"))
        return fs
      -- Faces named by a line of their own; `convect everywhere` takes the rest.
      named = [ w | (w, _) <- wanted, w /= Everywhere, case w of AtDatum _ -> False; _ -> True ]
  claimed <- Set.fromList . concat <$> mapM (selectFaces regions) named
  let place :: (Where, Heat) -> Either String Placed
      place (w, heat) = case (heat, w) of
        (Hold _, AtDatum name) -> (\p -> (w, heat, [], [(nearest p, 1)])) <$> datumPoint regions name
        (Hold _, _) -> (\fs -> (w, heat, fs, [ (c, 1) | f <- fs, c <- faceCorners f ])) <$> faced w
        (Power _, AtDatum name) -> (\p -> (w, heat, [], [(nearest p, 1)])) <$> datumPoint regions name
        (Power _, Everywhere) ->
          let fill c = Map.findWithDefault 1 c (vgFill grid)
              total = sum (map fill (Set.toList (vgCells grid)))
          in Right (w, heat, [], [ (k, fill c / total / 8) | c <- Set.toList (vgCells grid), k <- cellCorners c ])
        (Power _, _) -> (\fs -> (w, heat, fs, [ (c, 1 / (4 * fromIntegral (length fs))) | f <- fs, c <- faceCorners f ])) <$> faced w
        (Convect film _, _) -> do
          fs <- if w == Everywhere then Right [ f | f <- rgFaces regions, not (Set.member f claimed) ] else faced w
          unless (not (null fs)) (Left "thermal: convect everywhere finds no exterior face left: every face is named by another line")
          return (w, heat, fs, [ (c, film * 1e-6 * h * h / 4) | f <- fs, c <- faceCorners f ])
  placed <- mapM place wanted
  -- A corner may be held by two lines only at one temperature.
  let holds = [ (c, (t, w)) | (w, Hold t, _, cs) <- placed, (c, _) <- cs ]
      fixed = Map.fromListWith (\_ first -> first) (reverse holds)
  case [ (w1, w2) | (c, (t, w2)) <- holds, Just (t1, w1) <- [Map.lookup c fixed], t1 /= t ] of
    (w1, w2) : _ -> Left ("thermal: hold " ++ describeWhere w1 ++ " and hold " ++ describeWhere w2 ++ " share a corner but ask for different temperatures; an edge cannot be at both")
    [] -> Right ()
  let material = tsMaterial setup
      power = Map.fromListWith (+) [ (c, q * share) | (_, Power q, _, cs) <- placed, (c, share) <- cs ]
      film = Map.fromListWith (\(a, b) (c, d) -> (a + c, b + d)) [ (c, (g, g * ambient)) | (_, Convect _ ambient, _, cs) <- placed, (c, g) <- cs ]
      problem = ThermalProblem
        { tpGrid = grid, tpConductivity = tmConductivity material * 1e-3
        , tpCapacity = tmDensity material * 1e-6 * tmSpecificHeat material
        , tpFixed = Map.map fst fixed, tpPower = power, tpFilm = film
        , tpTolerance = 1e-9, tpIterations = 20000 }
      probes = [ (name, nearest p) | (name, [p]) <- Map.toList (rgDatums regions) ]
      -- Each held corner belongs to the first line that names it.
      owner = Map.fromListWith (\_ first -> first) (reverse [ (c, i) | (i, (_, Hold _, _, cs)) <- zip [0 :: Int ..] placed, (c, _) <- cs ])
      instant time result =
        let temps = Map.fromList [ (c, t) | (c, _, t) <- trCorners result ]
            extreme pick = pick [ (t, p) | (_, p, t) <- trCorners result ]
            flow i (_, heat, _, cs) = case heat of
              Hold _ -> sum [ q | (c, q) <- Map.toList (trSupplied result), Map.lookup c owner == Just i ]
              Power q -> q
              Convect _ ambient -> negate (sum [ g * (temps Map.! c - ambient) | (c, g) <- cs ])
        in Instant time (extreme minimum) (extreme maximum) [ (name, temps Map.! c) | (name, c) <- probes ]
             [ LineReport w heat (length fs) (Set.size (Set.fromList (map fst cs))) (flow i line) | (i, line@(w, heat, fs, cs)) <- zip [0..] placed ]
  (final, history, lastResult) <- case tsTime setup of
    Nothing -> do
      result <- solveSteady problem
      return (instant 0 result, [], result)
    Just duration -> do
      steps <- solveTransient problem (tsStart setup) duration (tsSteps setup)
      let instants = [ instant (stTime s) (stResult s) | s <- steps ]
      return (last instants, instants, stResult (last steps))
  let meshVol = meshVolume tris
      ratio = voxelVolume grid / meshVol
      notes = [ "Voxel mesh holds " ++ show (round (100*ratio) :: Int) ++ "% of the rendered volume; walls thinner than two cells are poorly represented, use a smaller cell" | abs (ratio - 1) > 0.05 ]
           ++ [ "Heat at a datum enters at one corner, where the temperature grows without limit as the cell shrinks; judge the field away from it" | (AtDatum _, Power _, _, _) <- take 1 [ l | l@(AtDatum _, Power _, _, _) <- placed ] ]
           ++ [ "The time stepping is first-order: halve the step (double steps=) and compare before trusting a time" | tsTime setup /= Nothing ]
           ++ [ "No limit is judged: " ++ tmName material ++ " has no softening temperature in the table and the model gives no limit=" | limitOf setup == Nothing, tsLimit setup == MaterialLimit ]
  let surface = ThermalSurface
        { tsfCorners = Map.fromList [ (c, t) | (c, _, t) <- trCorners lastResult ]
        , tsfLineFaces = [ fs | (_, _, fs, _) <- placed ] }
  return $ flip (,) surface ThermalReport
    { rpSetup = setup, rpCell = h, rpGrid = grid, rpMeshVolume = meshVol
    , rpFinal = final, rpHistory = history
    , rpField = [ (p, t) | (_, p, t) <- trCorners lastResult ]
    , rpUnknowns = trUnknowns lastResult, rpIterations = trIterations lastResult, rpResidual = trResidual lastResult
    , rpNotes = notes }

-- | Heat in less heat out at one instant, W: zero for a steady field, the
-- rate the part stores heat during a transient.
netFlow :: Instant -> Double
netFlow = sum . map lrFlowW . inLines

thermalJson :: Bool -> FilePath -> String -> ThermalReport -> JValue
thermalJson full source backend r = JObject $
  [ ("schema", JString "coscad.thermal/1")
  , ("source", JString source)
  , ("geometry_backend", JString backend)
  , ("analysis", JString (maybe "steady" (const "transient") (tsTime setup)))
  , ("material", JObject [ ("name", JString (tmName m)), ("conductivity_w_per_m_k", JNumber (tmConductivity m)), ("specific_heat_j_per_kg_k", JNumber (tmSpecificHeat m))
                         , ("density_g_per_cm3", JNumber (tmDensity m)), ("softens_c", maybe JNull JNumber (tmSoftensC m)) ])
  , ("mesh", JObject $ gridIdentity g ++ [ ("cell_mm", JNumber (rpCell r)), ("grid_cells", JArray (map (JNumber . fromIntegral) [nx,ny,nz])), ("solid_cells", JNumber (fromIntegral (voxelCount g)))
                     , ("unknowns", JNumber (fromIntegral (rpUnknowns r))), ("voxel_volume_mm3", JNumber (voxelVolume g)), ("mesh_volume_mm3", JNumber (rpMeshVolume r)) ])
  , ("result", JObject (instantFields (rpFinal r) ++
      [ ("iterations", JNumber (fromIntegral (rpIterations r))), ("free_residual_relative", JNumber (rpResidual r)) ]))
  , ("limit", JObject [ ("temperature_c", maybe JNull JNumber (limitOf setup)), ("pass", JBool (thermalPasses r))
                      , ("first_exceeded_s", maybe JNull JNumber (firstExceeded r)) ])
  ] ++ [ ("transient", JObject [ ("start_c", JNumber (tsStart setup)), ("time_s", JNumber duration), ("steps", JNumber (fromIntegral (tsSteps setup)))
                               , ("history", JArray [ JObject (instantFields i) | i <- rpHistory r ]) ])
       | Just duration <- [tsTime setup] ] ++
  [ ("notes", JArray (map JString (rpNotes r)))
  , ("limitations", JArray (map JString
      [ "Linear heat conduction in a homogeneous isotropic solid with constant properties; infill, layer lines, radiation, contact resistance and moving air are not modelled."
      , "Convection is a film coefficient the model supplies; it is not computed from the air flow."
      , "Material values are table defaults for the solid material, not measurements of this spool or print."
      , "Geometry is a stair-stepped voxel grid; refine the cell and compare before trusting a peak." ]))
  ] ++ [ ("corners", JArray [ JObject [("index", cornerIndex (indexOf p)), ("position_mm", v3 p), ("temperature_c", JNumber t)] | (p, t) <- rpField r ]) | full ]
  where
    setup = rpSetup r; m = tsMaterial setup; g = rpGrid r
    indexOf p = let (x,y,z) = vsub p (vgOrigin g); ix a = round (a / vgCell g)
                in (ix x, ix y, ix z)
    (nx,ny,nz) = vgCounts g
    v3 (x,y,z) = JArray (map JNumber [x,y,z])
    instantFields i =
      [ ("time_s", JNumber (inTime i))
      , ("min_c", JNumber (fst (inMin i))), ("min_at_mm", v3 (snd (inMin i)))
      , ("max_c", JNumber (fst (inMax i))), ("max_at_mm", v3 (snd (inMax i)))
      , ("probes", JObject [ (name, JNumber t) | (name, t) <- inProbes i ])
      , ("lines", JArray [ JObject [ ("line", JString (describeHeat showN (lrWhere l, lrHeat l))), ("faces", JNumber (fromIntegral (lrFaces l)))
                                   , ("corners", JNumber (fromIntegral (lrCorners l))), ("heat_into_part_w", JNumber (lrFlowW l)) ] | l <- inLines i ])
      , ("net_heat_into_part_w", JNumber (netFlow i)) ]

-- | The first time of a transient run at which the hottest point is over the limit.
firstExceeded :: ThermalReport -> Maybe Double
firstExceeded r = case limitOf (rpSetup r) of
  Nothing -> Nothing
  Just limit -> case [ inTime i | i <- rpHistory r, fst (inMax i) > limit ] of
    (t:_) -> Just t
    [] -> Nothing

showN :: Double -> String
showN x = let s = show (fromIntegral (round (x * 1000) :: Integer) / 1000 :: Double)
          in if take 2 (reverse s) == "0." then reverse (drop 2 (reverse s)) else s

-- | The lines printed after a run.
thermalSummary :: ThermalReport -> [String]
thermalSummary r =
  [ "material " ++ tmName m ++ " (k " ++ showN (tmConductivity m) ++ " W/mK), cell " ++ showN (rpCell r) ++ " mm, " ++ show (voxelCount (rpGrid r)) ++ " cells, " ++ show (rpUnknowns r) ++ " unknowns"
    ++ maybe ", steady" (\t -> ", " ++ showN t ++ " s in " ++ show (tsSteps setup) ++ " steps from " ++ showN (tsStart setup) ++ " C") (tsTime setup)
  , "hottest " ++ showN (fst (inMax final)) ++ " C at " ++ showV (snd (inMax final)) ++ ", coldest " ++ showN (fst (inMin final)) ++ " C at " ++ showV (snd (inMin final)) ]
  ++ [ "@" ++ name ++ " " ++ showN t ++ " C" | (name, t) <- inProbes final ]
  ++ [ describeHeat showN (lrWhere l, lrHeat l) ++ ": " ++ showW (lrFlowW l) | l <- inLines final ]
  ++ [ "net heat into the part " ++ showW' (netFlow final) ++ (if tsTime setup == Nothing then " (zero when the solve has balanced)" else " (the part is still storing or giving up heat)") ]
  ++ (case limitOf setup of
        Nothing -> []
        Just limit -> [ "limit " ++ showN limit ++ " C" ++ (if tsLimit setup == MaterialLimit then " (where " ++ tmName m ++ " softens)" else "")
                        ++ (if thermalPasses r then ": ok, " ++ showN (limit - peak) ++ " C to spare" else ": EXCEEDED by " ++ showN (peak - limit) ++ " C"
                             ++ maybe "" (\t -> ", first at " ++ showN t ++ " s") (firstExceeded r)) ])
  ++ map ("note: " ++) (rpNotes r)
  where
    setup = rpSetup r; m = tsMaterial setup; final = rpFinal r
    peak = maximum (map (fst . inMax) (final : rpHistory r))
    showV (x,y,z) = "[" ++ unwords (map showN [x,y,z]) ++ "]"
    showW' q = showN q ++ " W"
    showW q | q >= 0 = showN q ++ " W into the part"
            | otherwise = showN (negate q) ++ " W out of the part"
