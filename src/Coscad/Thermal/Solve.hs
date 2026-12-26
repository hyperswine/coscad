{-# LANGUAGE BangPatterns #-}
-- | Heat conduction on a voxel grid with 8-node trilinear hexahedra: one
-- temperature per cell corner. Every cell has the same size, so one element
-- matrix serves the whole grid, scaled per cell by its sampled solid
-- fraction as the stress solver does. Convection is lumped onto the face
-- corners, which keeps every off-diagonal entry of the matrix non-positive
-- for a cube, so a solved temperature never overshoots its boundary values.
--
-- Units: mm, W, C, s. A conductivity in W/(m K) is 1e-3 W/(mm K); a film
-- coefficient in W/(m2 K) is 1e-6 W/(mm2 K).
module Coscad.Thermal.Solve
  ( Corner, ThermalProblem (..), ThermalResult (..), Step (..)
  , cornerPosition, cellCorners, faceCorners, allCorners
  , elementConductance, solveSteady, solveTransient
  ) where

import Control.Monad (unless)
import Data.Array.Unboxed (UArray, (!), listArray, accumArray)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Coscad.Linalg (V3)
import Coscad.Stress.Sparse
import Coscad.Stress.Voxel
import Coscad.Validate (finite)

-- | A cell corner in grid coordinates.
type Corner = (Int,Int,Int)

data ThermalProblem = ThermalProblem
  { tpGrid :: VoxelGrid
  , tpConductivity :: Double                 -- ^ W/(mm K)
  , tpCapacity :: Double                     -- ^ volumetric heat capacity, J/(mm3 K)
  , tpFixed :: Map.Map Corner Double         -- ^ corners held at a temperature
  , tpPower :: Map.Map Corner Double         -- ^ heat put in at corners, W
  , tpFilm :: Map.Map Corner (Double, Double) -- ^ lumped convection at corners: conductance to the surroundings in W/K, and that conductance times the surrounding temperature
  , tpTolerance :: Double
  , tpIterations :: Int
  }

data ThermalResult = ThermalResult
  { trCorners :: [(Corner, V3, Double)]      -- ^ corner, position, temperature
  , trSupplied :: Map.Map Corner Double      -- ^ heat each held corner supplies to the part, W (negative: it takes heat away)
  , trConvected :: Map.Map Corner Double     -- ^ heat each convecting corner loses to the surroundings, W
  , trIterations :: Int
  , trResidual :: Double
  , trUnknowns :: Int
  }

-- | One instant of a transient run: the time, and the field then.
data Step = Step { stTime :: Double, stResult :: ThermalResult }

cornerPosition :: VoxelGrid -> Corner -> V3
cornerPosition = cellCorner

-- | A cell's eight corners; corner n has bit 0 along x, bit 1 along y, bit 2 along z.
cellCorners :: (Int,Int,Int) -> [Corner]
cellCorners (i,j,k) = [ (i+a, j+b, k+c) | c <- [0,1], b <- [0,1], a <- [0,1] ]

-- | The four corners of an exterior face.
faceCorners :: Face -> [Corner]
faceCorners (Face (i,j,k) axis sgn) =
  let far = if sgn > 0 then 1 else 0
  in case axis of
       0 -> [ (i+far, j+b, k+c) | b <- [0,1], c <- [0,1] ]
       1 -> [ (i+a, j+far, k+c) | a <- [0,1], c <- [0,1] ]
       _ -> [ (i+a, j+b, k+far) | a <- [0,1], b <- [0,1] ]

allCorners :: VoxelGrid -> Set.Set Corner
allCorners g = Set.fromList (concatMap cellCorners (Set.toList (vgCells g)))

-- | The 8 by 8 matrix of a unit cube of unit conductivity, row-major: the
-- integral of grad Ni . grad Nj, by 2x2x2 Gauss points (exact for trilinear
-- shapes on a cube). A cube of edge h and conductivity k has k h times it.
elementConductance :: UArray Int Double
elementConductance = listArray (0, 63)
  [ sum [ dot (grad a p) (grad b p) / 8 | p <- points ] | a <- [0..7 :: Int], b <- [0..7 :: Int] ]
  where
    g = 0.5 / sqrt 3 :: Double
    points = [ (0.5+x, 0.5+y, 0.5+z) | x <- [-g, g], y <- [-g, g], z <- [-g, g] ]
    bitOf :: Int -> Int -> Int
    bitOf n s = if (n `div` (2 ^ s)) `mod` 2 == 1 then 1 else 0
    shape1 bit t = if bit == 1 then t else 1 - t
    slope bit = if bit == 1 then 1 else -1 :: Double
    grad n (x,y,z) =
      let (a,b,c) = (bitOf n 0, bitOf n 1, bitOf n 2)
      in (slope a * shape1 b y * shape1 c z, shape1 a x * slope b * shape1 c z, shape1 a x * shape1 b y * slope c)
    dot (a,b,c) (d,e,f) = a*d + b*e + c*f

-- | What both solves share: the numbering, the conduction-plus-film matrix,
-- the heat vector and the held temperatures.
data System = System
  { syN :: Int
  , syCorners :: [Corner]
  , syEntries :: IM.IntMap Double    -- ^ matrix entries keyed row * n + column
  , syHeat :: Vec                    -- ^ power plus film conductance times surrounding temperature
  , syFree :: UArray Int Bool
  , syHeld :: Vec                    -- ^ held temperatures, zero elsewhere
  , syIndex :: Map.Map Corner Int
  }

buildSystem :: ThermalProblem -> Either String System
buildSystem p = do
  let grid = tpGrid p
      h = vgCell grid
      corners = Set.toAscList (allCorners grid)
      n = length corners
      index = Map.fromDistinctAscList (zip corners [0..])
      at c = index Map.! c
      stray what m = unless (all (`Map.member` index) (Map.keys m)) (Left ("thermal: internal error: " ++ what ++ " on a corner outside the mesh"))
  unless (n > 0) (Left "thermal: the mesh has no cells")
  unless (finite (tpConductivity p) && tpConductivity p > 0) (Left "thermal: the conductivity must be positive")
  stray "a held temperature" (tpFixed p)
  stray "heat" (tpPower p)
  stray "convection" (tpFilm p)
  let scale c = tpConductivity p * h * Map.findWithDefault 1 c (vgFill grid)
      conduction = [ (at a * n + at b, scale c * elementConductance ! (ia*8 + ib))
                   | c <- Set.toList (vgCells grid), let cs = cellCorners c
                   , (ia, a) <- zip [0..] cs, (ib, b) <- zip [0 :: Int ..] cs ]
      film = [ (at c * n + at c, g) | (c, (g, _)) <- Map.toList (tpFilm p) ]
      entries = IM.fromListWith (+) (conduction ++ film)
      heat = accumArray (+) 0 (0, n-1)
               ([ (at c, q) | (c, q) <- Map.toList (tpPower p) ] ++ [ (at c, gt) | (c, (_, gt)) <- Map.toList (tpFilm p) ]) :: Vec
      free = listArray (0, n-1) [ not (Map.member c (tpFixed p)) | c <- corners ] :: UArray Int Bool
      held = listArray (0, n-1) [ Map.findWithDefault 0 c (tpFixed p) | c <- corners ] :: Vec
  return (System n corners entries heat free held index)

-- | Compressed rows from entries keyed row * n + column, with an optional
-- extra diagonal.
csrOf :: Int -> IM.IntMap Double -> CSR
csrOf n entries =
  let cells = IM.toAscList entries
      counts = accumArray (+) 0 (0, n-1) [ (key `div` n, 1) | (key, _) <- cells ] :: UArray Int Int
      ptr = listArray (0, n) (scanl (+) 0 [ counts ! i | i <- [0..n-1] ]) :: UArray Int Int
      nnz = length cells
  in CSR n ptr (listArray (0, nnz-1) [ fromIntegral (key `mod` n) | (key, _) <- cells ]) (listArray (0, nnz-1) (map snd cells))

-- | Solve A x = b on the free corners from a zero start. The right-hand
-- side is a difference of two vectors (heat put in, and what the present
-- temperatures conduct away); when it is no more than their rounding error
-- there is nothing to solve, and solving the noise would only amplify it.
solveFree :: (Vec -> Either String (Vec, Int, Double)) -> UArray Int Bool -> Vec -> Vec -> Either String (Vec, Int, Double)
solveFree solver free heat conducted
  | vecNorm (vecMask free rhs) <= 1e-12 * (vecNorm heat + vecNorm conducted) = Right (vecZero (vecSize rhs), 0, 0)
  | otherwise = solver rhs
  where rhs = vecLin 1 heat (-1) conducted

resultOf :: ThermalProblem -> System -> CSR -> Vec -> Int -> Double -> ThermalResult
resultOf p sy matrix temps iterations residual =
  let grid = tpGrid p
      -- What the matrix says flows out of each corner, less what is put in:
      -- at a held corner the difference is what the hold supplies.
      imbalance = vecLin 1 (csrApply matrix temps) (-1) (syHeat sy)
      supplied = Map.fromList [ (c, vecAt imbalance (syIndex sy Map.! c)) | c <- Map.keys (tpFixed p) ]
      convected = Map.fromList [ (c, g * vecAt temps (syIndex sy Map.! c) - gt) | (c, (g, gt)) <- Map.toList (tpFilm p) ]
  in ThermalResult
       { trCorners = [ (c, cornerPosition grid c, t) | (c, t) <- zip (syCorners sy) (vecToList temps) ]
       , trSupplied = supplied, trConvected = convected
       , trIterations = iterations, trResidual = residual
       , trUnknowns = length (filter id [ syFree sy ! i | i <- [0 .. syN sy - 1] ]) }

-- | The temperatures once nothing changes any more. Something must carry
-- heat away: a held corner or convection.
solveSteady :: ThermalProblem -> Either String ThermalResult
solveSteady p = do
  sy <- buildSystem p
  unless (not (Map.null (tpFixed p)) || not (Map.null (tpFilm p)))
    (Left "thermal: nothing holds a temperature and nothing convects, so the part has no steady temperature; add a line like `hold bot 25` or `convect everywhere 10 25`, or ask for a transient run with time=")
  let matrix = csrOf (syN sy) (syEntries sy)
  (x, iterations, residual) <- solveFree (pcgSolve (tpIterations p) (tpTolerance p) matrix (syFree sy)) (syFree sy) (syHeat sy) (csrApply matrix (syHeld sy))
  let temps = vecLin 1 (syHeld sy) 1 x
  return (resultOf p sy matrix temps iterations residual)

-- | The temperatures at equal steps from a uniform start, by implicit Euler
-- with the heat capacity lumped at the corners: unconditionally stable and
-- first-order in the step. Held corners jump to their temperature at time zero.
solveTransient :: ThermalProblem -> Double -> Double -> Int -> Either String [Step]
solveTransient p start duration steps = do
  sy <- buildSystem p
  unless (finite duration && duration > 0) (Left "thermal: time= must be a positive number of seconds")
  unless (steps >= 1) (Left "thermal: steps= must be at least 1")
  unless (finite (tpCapacity p) && tpCapacity p > 0) (Left "thermal: the heat capacity must be positive")
  let grid = tpGrid p
      h = vgCell grid
      n = syN sy
      dt = duration / fromIntegral steps
      share c = tpCapacity p * h * h * h * Map.findWithDefault 1 c (vgFill grid) / 8
      capacity = Map.fromListWith (+) [ (syIndex sy Map.! k, share c) | c <- Set.toList (vgCells grid), k <- cellCorners c ]
      matrix = csrOf n (syEntries sy)
      stepping = csrOf n (IM.unionWith (+) (syEntries sy) (IM.fromList [ (i * n + i, c / dt) | (i, c) <- Map.toList capacity ]))
      solver = pcgSolve (tpIterations p) (tpTolerance p) stepping (syFree sy)
      initial = listArray (0, n-1) [ maybe start id (Map.lookup c (tpFixed p)) | c <- syCorners sy ] :: Vec
      -- (C/dt + K) d = heat - K T for the change d over one step.
      advance (!temps, !its, _) = do
        (d, it, res) <- solveFree solver (syFree sy) (syHeat sy) (csrApply matrix temps)
        return (vecLin 1 temps 1 (vecMask (syFree sy) d), its + it, res)
      go _ _ 0 = Right []
      go state k remaining = do
        next@(temps, its, res) <- advance state
        rest <- go next (k + 1) (remaining - 1 :: Int)
        return (Step (dt * fromIntegral (k :: Int)) (resultOf p sy matrix temps its res) : rest)
  later <- go (initial, 0, 0) 1 steps
  return (Step 0 (resultOf p sy matrix initial 0 0) : later)
