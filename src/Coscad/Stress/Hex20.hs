{-# LANGUAGE BangPatterns #-}
-- | Small-strain isotropic elasticity on a voxel grid with 20-node serendipity
-- hexahedra (quadratic displacement, 3x3x3 Gauss integration). Every cell has
-- the same size, so one element matrix is computed per problem and assembled
-- into one CSR matrix, scaled per cell by the cell's sampled solid fraction so
-- partially filled boundary cells are softer rather than absent or whole.
-- Stresses are recovered with the full modulus, i.e. as material stress.
-- Nodes are vertices and edge midpoints, keyed in doubled grid coordinates:
-- all-even keys are vertices, one odd coordinate an edge.
module Coscad.Stress.Hex20
  ( Key, Hex20Problem (..), Hex20Result (..), CellStress (..)
  , Preconditioner (..), solveHex20, solveHex20Cases, solveHex20With, stalledTolerance, elementStiffness, elementSpectralBound, cellNodes, faceNodes, nodePosition, allNodes
  , assembleElements, elementForces, recoverCellStress
  , ThermalSupport (..), solveHex20Thermal
  , naturalOf, shapeGradients, vonMises
  ) where

import Control.Monad (forM_, unless, when)
import Control.Monad.ST (ST)
import Data.Array.ST (newArray, readArray, writeArray, runSTUArray)
import Data.Array.Unboxed (UArray, (!), listArray, elems, accumArray)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Int (Int32)
import Data.List (foldl')
import Coscad.Linalg (V3, vadd, cross, vlen, vsub, scale3)
import Coscad.Stress.Multigrid
import Coscad.Stress.Sparse
import Coscad.Stress.Timing (stamp, stampNote, timingsEnabled)
import Numeric (showFFloat)
import System.IO.Unsafe (unsafePerformIO)
import Coscad.Stress.Voxel
import Coscad.Validate (finite)

type Key = (Int,Int,Int)

-- | The relative residual up to which a solve that has stalled at the limit
-- of double precision is still accepted. A very slender part cannot reach
-- the requested tolerance (the condition number times machine epsilon is
-- above it); its answer at the stall is good to several digits. A result
-- accepted this way has `hrResidual` above `hpTolerance`, and the report
-- says so.
stalledTolerance :: Double
stalledTolerance = 1e-5

data Hex20Problem = Hex20Problem
  { hpGrid :: VoxelGrid
  , hpYoung :: Double
  , hpPoisson :: Double
  , hpClamped :: Set.Set Key          -- ^ nodes fixed in x, y and z
  , hpLoads :: Map.Map Key V3         -- ^ nodal forces in N
  , hpTolerance :: Double
  , hpIterations :: Int
  }

data CellStress = CellStress
  { csCentre :: [Double]        -- ^ xx yy zz xy yz zx at the cell centre, MPa
  , csCentreVonMises :: Double
  , csPeakVonMises :: Double    -- ^ largest von Mises over the 27 Gauss points
  , csPeakTensionZ :: Double    -- ^ largest tensile zz over the Gauss points (across printed layers)
  } deriving (Eq, Show)

data Hex20Result = Hex20Result
  { hrNodes :: [(Key, V3, V3)]            -- ^ key, position, displacement
  , hrCells :: [((Int,Int,Int), V3, CellStress)]
  , hrReaction :: V3
  , hrMoment :: V3                        -- ^ about the world origin
  , hrEnergy :: Double
  , hrIterations :: Int
  , hrResidual :: Double        -- ^ true relative residual reached; above the tolerance only for a stalled solve
  , hrFallback :: Maybe String  -- ^ why multigrid was given up for this solve, when symmetric Gauss-Seidel solved it instead
  , hrDofs :: Int
  }

-- | Natural coordinates of local node n (0..19): corners first, then edges.
naturalOf :: Int -> (Int,Int,Int)
naturalOf n = table !! n
  where table = [(-1,-1,-1),(1,-1,-1),(1,1,-1),(-1,1,-1),(-1,-1,1),(1,-1,1),(1,1,1),(-1,1,1)
                ,(0,-1,-1),(1,0,-1),(0,1,-1),(-1,0,-1),(-1,-1,0),(1,-1,0),(1,1,0),(-1,1,0),(0,-1,1),(1,0,1),(0,1,1),(-1,0,1)]

-- | Keys of a cell's 20 nodes in local order.
cellNodes :: (Int,Int,Int) -> [Key]
cellNodes (i,j,k) = [ (2*i+1+a, 2*j+1+b, 2*k+1+c) | n <- [0..19], let (a,b,c) = naturalOf n ]

allNodes :: VoxelGrid -> Set.Set Key
allNodes g = Set.fromList (concatMap cellNodes (Set.toList (vgCells g)))

nodePosition :: VoxelGrid -> Key -> V3
nodePosition g (a,b,c) = let (ox,oy,oz) = vgOrigin g; h = vgCell g / 2
                         in (ox + h*fromIntegral a, oy + h*fromIntegral b, oz + h*fromIntegral c)

-- | The eight nodes of an exterior face with the consistent weights of a
-- uniform traction on a quadratic quad: corners -1/12, edge midpoints 1/3.
faceNodes :: Face -> [(Key, Double)]
faceNodes (Face cell axis sgn) =
  [ (key, if corner then -1/12 else 1/3)
  | n <- [0..19], let nat@(a,b,c) = naturalOf n, select axis nat == sgn
  , let corner = a /= 0 && b /= 0 && c /= 0
  , let key = cellNodes cell !! n ]
  where select 0 (a,_,_) = a
        select 1 (_,b,_) = b
        select _ (_,_,c) = c

-- | Physical gradients (dN/dx, dN/dy, dN/dz) of the 20 shape functions at a
-- natural point, for a cube of edge h.
shapeGradients :: Double -> (Double,Double,Double) -> [(Double,Double,Double)]
shapeGradients h (x,y,z) = [ scale (grad (naturalOf n)) | n <- [0..19] ]
  where
    s = 2/h
    scale (a,b,c) = (s*a, s*b, s*c)
    grad (ai,bi,ci)
      | ai /= 0 && bi /= 0 && ci /= 0 =
          let a = fromIntegral ai; b = fromIntegral bi; c = fromIntegral ci
              px = 1+a*x; py = 1+b*y; pz = 1+c*z
          in ( a*py*pz*(2*a*x + b*y + c*z - 1)/8
             , b*px*pz*(a*x + 2*b*y + c*z - 1)/8
             , c*px*py*(a*x + b*y + 2*c*z - 1)/8 )
      | ai == 0 = let b = fromIntegral bi; c = fromIntegral ci; py = 1+b*y; pz = 1+c*z
                  in ( -2*x*py*pz/4, (1-x*x)*b*pz/4, (1-x*x)*py*c/4 )
      | bi == 0 = let a = fromIntegral ai; c = fromIntegral ci; px = 1+a*x; pz = 1+c*z
                  in ( a*(1-y*y)*pz/4, -2*y*px*pz/4, px*(1-y*y)*c/4 )
      | otherwise = let a = fromIntegral ai; b = fromIntegral bi; px = 1+a*x; py = 1+b*y
                    in ( a*py*(1-z*z)/4, px*b*(1-z*z)/4, -2*z*px*py/4 )

gaussPoints :: [((Double,Double,Double), Double)]
gaussPoints = [ ((x,y,z), wx*wy*wz) | (x,wx) <- g, (y,wy) <- g, (z,wz) <- g ]
  where q = sqrt 0.6
        g = [(-q, 5/9), (0, 8/9), (q, 5/9)]

-- | A proven upper bound on the largest eigenvalue of D^-1 K for any matrix K
-- assembled from copies of this element (scaled by any positive factors,
-- with any rows and columns removed for clamped nodes), D being the diagonal
-- of K. For every vector, x'Kx is the sum over elements of xe'Ke xe, which is
-- at most mu times the sum of xe'De xe = mu x'Dx, where mu is the largest
-- eigenvalue of De^-1 Ke for the one element. mu is estimated by power
-- iteration and then proved: a candidate c is accepted only when c I minus
-- the scaled element matrix has a Cholesky factor, so the bound does not
-- rest on the estimate.
elementSpectralBound :: UArray Int Double -> Either String Double
elementSpectralBound ke
  | not (all (\i -> finite (d i) && d i > 0) [0 .. n-1]) = Left "FEA: element stiffness has a nonpositive diagonal"
  | otherwise = case filter proved candidates of
      c : _ -> Right c
      [] -> Left "FEA: no spectral bound could be proved for the element stiffness"
  where
    n = 60 :: Int
    d i = ke ! (i*n + i)
    scaled = [ [ ke ! (i*n + j) / sqrt (d i * d j) | j <- [0 .. n-1] ] | i <- [0 .. n-1] ]
    apply v = [ sum (zipWith (*) row v) | row <- scaled ]
    norm v = sqrt (sum (map (\x -> x*x) v))
    power :: Int -> [Double] -> Double -> Double
    power 0 _ l = l
    power k v _ = let w = apply v; l = norm w in if l > 0 then power (k-1) (map (/ l) w) l else 0
    estimate = power 200 [ 1 + 0.3 * sin (fromIntegral i) | i <- [0 .. n-1] ] 0
    candidates = takeWhile (\c -> finite c && c < 1e6) (iterate (* 1.1) (1.02 * max estimate 1))
    proved c = positiveDefinite [ [ (if i == j then c else 0) - x | (j, x) <- zip [0 :: Int ..] row ] | (i, row) <- zip [0 :: Int ..] scaled ]
    -- row-by-row Cholesky; every pivot must be clearly positive
    positiveDefinite rows = go [] rows
      where
        go _ [] = True
        go done (row : rest) =
          let i = length done
              entries = foldl' (\acc (j, lj) -> acc ++ [ (row !! j - sum (zipWith (*) acc lj)) / (lj !! j) ]) [] (zip [0 ..] done)
              pivot = row !! i - sum (map (\x -> x*x) entries)
          in finite pivot && pivot > 1e-9 * c0 && go (done ++ [entries ++ [sqrt pivot]]) rest
        c0 = maximum (map (maximum . map abs) rows)

-- | The 60x60 element stiffness for edge h, row-major, indexed [(3a+i)*60 + 3b+j].
elementStiffness :: Double -> Double -> Double -> UArray Int Double
elementStiffness e nu h = accumArray (+) 0 (0, 3599)
  [ ((3*a+i)*60 + 3*b+j, w * detJ * (lam * gi a i * gj b j + mu * gi a j * gj b i + (if i == j then mu * dotg a b else 0)))
  | (pt, w) <- gaussPoints
  , let grads = shapeGradients h pt
        garr = listArray (0, 59) (concat [ [gx,gy,gz] | (gx,gy,gz) <- grads ]) :: UArray Int Double
        gi n d = garr ! (3*n+d)
        gj = gi
        dotg p q = sum [ garr!(3*p+d) * garr!(3*q+d) | d <- [0..2] ]
  , a <- [0..19], b <- [0..19], i <- [0..2], j <- [0..2] ]
  where
    lam = e*nu/((1+nu)*(1-2*nu)); mu = e/(2*(1+nu))
    detJ = (h/2)^(3::Int)

vonMises :: [Double] -> Double
vonMises [x,y,z,xy,yz,zx] = sqrt (((x-y)^two + (y-z)^two + (z-x)^two)/2 + 3*(xy^two + yz^two + zx^two)) where two = 2 :: Int
vonMises _ = 0

solveHex20 :: Hex20Problem -> Either String Hex20Result
solveHex20 problem = solveHex20Cases problem [hpLoads problem] >>= \results -> case results of
  [result] -> Right result
  _ -> Left "FEA: internal: one load case gave other than one result"

-- | Solve several load cases on one mesh: the nodes, the stiffness matrix and
-- the solver setup are built once and each case is one more right-hand side.
-- `hpLoads` of the problem is ignored; each case brings its own loads. Every
-- case is checked before any is solved.
solveHex20Cases :: Hex20Problem -> [Map.Map Key V3] -> Either String [Hex20Result]
solveHex20Cases = solveHex20With SymmetricGaussSeidel

-- | What preconditions the conjugate-gradient solve. Symmetric Gauss-Seidel
-- is this function's choice in `solveHex20Cases`; part analysis asks for
-- multigrid unless the model says `stress solver=ssor`.
data Preconditioner = SymmetricGaussSeidel | Multigrid deriving (Eq, Show)

solveHex20With :: Preconditioner -> Hex20Problem -> [Map.Map Key V3] -> Either String [Hex20Result]
solveHex20With = solveCases Nothing

-- | Fully clamped supports as in the mechanical solver, or a thermal-only
-- solve with rigid motion removed. AxialX models frictionless stops at both
-- X ends of a rectangular bar, leaving transverse expansion free.
data ThermalSupport = Clamps | FreeExpansion | AxialX deriving (Eq, Show)

-- | The field is isotropic linear strain alpha*(T-Tref) at integer voxel
-- corners (not doubled Hex20 keys). All mechanical cases share this field.
solveHex20Thermal :: ThermalSupport -> Map.Map Key Double -> Preconditioner
                  -> Hex20Problem -> [Map.Map Key V3] -> Either String [Hex20Result]
solveHex20Thermal mode field = solveCases (Just (mode, field))

-- Hex8 interpolation in natural coordinates. Keep corner order consistent
-- with the displacement element, including the reversed X order on +Y.
strainAt :: [Double] -> V3 -> Double
strainAt values (x,y,z) = sum
  [ v*(1+x*fromIntegral a)*(1+y*fromIntegral b)*(1+z*fromIntegral c)/8
  | (n,v) <- zip [0..] values, let (a,b,c) = naturalOf n ]

-- Equivalent load integral B^T D eps0, plus the constant part of the
-- elastic energy. Use exactly the stiffness quadrature and fill fraction.
thermalElement :: Double -> Double -> Double -> Double -> [Double] -> ([V3], Double)
thermalElement e nu h fill values =
  let sample (pt,w) =
        let eps = strainAt values pt
            q = fill*w*(h/2)^(3::Int)*e*eps/(1-2*nu)
        in (map (scale3 q) (shapeGradients h pt), 1.5*q*eps)
      add (fs,a) (gs,b) = (zipWith vadd fs gs,a+b)
  in foldl1 add (map sample gaussPoints)

solveCases :: Maybe (ThermalSupport, Map.Map Key Double) -> Preconditioner
           -> Hex20Problem -> [Map.Map Key V3] -> Either String [Hex20Result]
solveCases thermal preconditioner problem caseLoads = do
  let g = hpGrid problem; e = hpYoung problem; nu = hpPoisson problem; h = vgCell g
      cells = Set.toList (vgCells g)
      mode = maybe Clamps fst thermal
      corners c = [(i `div` 2,j `div` 2,k `div` 2) | (i,j,k) <- take 8 (cellNodes c)]
      strains c = maybe [] (\(_,field) -> map (field Map.!) (corners c)) thermal
  forM_ thermal $ \(_,field) -> do
    unless (Map.keysSet field == Set.fromList (concatMap corners cells) && all finite (Map.elems field))
      (Left "FEA: thermal strain requires one finite value per occupied grid corner")
    unless (mode == Clamps || (Set.null (hpClamped problem) && all Map.null caseLoads))
      (Left "FEA: free or axial expansion requires a purely thermal case without fixed supports")
  unless (finite e && e > 0 && e <= 1e9) (Left "FEA: Young's modulus must be positive and at most 1e9 MPa")
  unless (finite nu && nu >= 0 && nu <= 0.45) (Left "FEA: Poisson ratio must be in [0, 0.45]; nearly incompressible materials are unsupported")
  unless (not (null cells)) (Left "FEA: no cells")
  unless (length (connectedCells g) == 1) (Left ("FEA: the voxel mesh has " ++ show (length (connectedCells g)) ++ " separate bodies (features joined only diagonally or through thin walls below the cell size); use a smaller cell or analyse the bodies separately"))
  let nodeSet = allNodes g
      nodeList = Set.toAscList nodeSet
      clamped = hpClamped problem
      -- Free nodes are numbered first, clamped nodes after them, each group in
      -- key order. The free-free block of the stiffness matrix is then its
      -- leading block, and the solve runs on that block with no masks.
      freeNodes = filter (`Set.notMember` clamped) nodeList
      numbered = freeNodes ++ filter (`Set.member` clamped) nodeList
      index = Map.fromList (zip numbered [0..])
      nodeCount = Map.size index
      nd = 3*nodeCount
      nf = 3 * length freeNodes
      positions = listArray (0, 3*nodeCount-1) (concat [ let (x,y,z) = nodePosition g key in [x,y,z] | key <- numbered ]) :: UArray Int Double
      pos n = (positions!(3*n), positions!(3*n+1), positions!(3*n+2))
  unless (clamped `Set.isSubsetOf` nodeSet) (Left "FEA: a support refers to a node outside the mesh")
  unless (mode /= Clamps || Set.size clamped >= 3) (Left "FEA: supports must hold at least three nodes")
  let fixedPts = map (nodePosition g) (Set.toList clamped)
      noncollinear = case fixedPts of
        (a:rest) -> any (\(b,c) -> vlen (cross (vsub b a) (vsub c a)) > 1e-9 * h*h) [(b,c) | b <- rest, c <- rest]
        _ -> False
  unless (mode /= Clamps || noncollinear) (Left "FEA: supports clamp only collinear nodes, which leaves a free rotation; support a face or a second feature")
  -- Load on a clamped node goes straight into the support; it still counts in
  -- the reaction. Only a load that is entirely on clamped nodes is refused.
  forM_ caseLoads $ \loads -> do
    unless (all (`Set.member` nodeSet) (Map.keys loads)) (Left "FEA: a load refers to a node outside the mesh")
    unless (all (\(x,y,z) -> all finite [x,y,z]) (Map.elems loads)) (Left "FEA: nonfinite load")
    unless (thermal /= Nothing || any (\(k, v) -> Set.notMember k clamped && vlen v > 0) (Map.toList loads))
      (Left "FEA: every loaded node is clamped, so the load goes straight into the support; move the load or the support")
  let ke = elementStiffness e nu h
      fillOf c = Map.findWithDefault 1 c (vgFill g)
      element c = thermalElement e nu h (fillOf c) (strains c)
      (thermalRhs, constant) = case thermal of
        Nothing -> (Map.empty, 0)
        Just _ -> foldl' accumulate (Map.empty,0) cells
      accumulate (!acc,!u0) c =
        let (fs,w) = element c
            insert m (k,f) = Map.insertWith vadd k f m
        in (foldl' insert acc (zip (cellNodes c) fs),u0+w)
      cellGlobals = [ (c, map (index Map.!) (cellNodes c)) | c <- cells ]
      matrix = assembleElements nodeCount [(gs, fillOf c, ke) | (c, gs) <- cellGlobals]
      freeMatrix = csrLeading nf matrix
      rhsOf loads = vecFromList (concat [ maybe [0,0,0] (\(x,y,z) -> [x,y,z]) (Map.lookup key loads) | key <- numbered ])
      hierarchy = do
        bound <- elementSpectralBound ke
        buildHierarchy defaultMultigrid { moFineBound = Just bound } freeMatrix (rigidBodyModes (vecTake nf positions))
      solverFor precondition = pcgRun (hpIterations problem) (hpTolerance problem) (max (hpTolerance problem) stalledTolerance) nf (matApply freeMatrix) precondition
      describeLevel info = show (liUnknowns info) ++ " unknowns " ++ show (liNonzeros info) ++ " nonzeros " ++ show (liAggregates info) ++ " aggregates"
      clampedIdx = [ index Map.! key | key <- Set.toList clamped ]
  -- Timing stamps (FEA_TIMINGS) force each phase in order; see Coscad.Stress.Timing.
  let stage label x rest = stamp label x `seq` rest
      facts = "unknowns " ++ show nd ++ " (" ++ show nf ++ " free), nonzeros " ++ show (csrNonzeros matrix)
        ++ " (" ++ show (matNonzeros freeMatrix) ++ " free-free), matrix bytes " ++ show (12 * csrNonzeros matrix + 8 * nd)
      kernels = case caseLoads of
        loads : _ | timingsEnabled ->
          unsafePerformIO (pcgKernelProbe freeMatrix (vecTake nf (rhsOf loads)) >>= \rows -> return
            (foldr (\(name, t) rest -> stampNote ("kernel " ++ name ++ " " ++ showFFloat (Just 4) t "" ++ " s") rest) () rows))
        _ -> ()
      -- Pin 3, 2, 1 components of the origin, +X and +Y corners of
      -- the grid, as far apart as possible on their axes. These six
      -- independent conditions remove only rigid
      -- motion. With end stops remove the remaining Y,Z and roll modes.
      (i0,j0,k0) = Set.findMin (vgCells g)
      anchor0 = (2*i0,2*j0,2*k0)
      xPin = maximum [key | key@(_,y,z) <- numbered, y == 2*j0, z == 2*k0]
      yPin = maximum [key | key@(x,_,z) <- numbered, x == 2*i0, z == 2*k0]
      xmax = maximum [x | (x,_,_) <- numbered]
      constrained key@(x,_,_) axis =
        let roll = key == yPin && axis == 2
        in case mode of
          FreeExpansion -> key == anchor0 || (key == xPin && axis /= 0) || roll
          AxialX -> (axis == 0 && (x == 2*i0 || x == xmax)) || (key == anchor0 && axis /= 0) || roll
          Clamps -> Set.member key clamped
      mask = listArray (0,nd-1) [not (constrained key axis) | key <- numbered, axis <- [0::Int ..2]]
      solveCase solver fallback loads = do
        let rhs = rhsOf (Map.unionWith vadd loads thermalRhs)
            freeRhs = if mode == Clamps then vecTake nf rhs else vecMask mask rhs
        (u, iterations, residual) <-
          stage "load-vector" (vecSize rhs) $
          if thermal /= Nothing && all (==0) (elems freeRhs)
          then Right (vecZero nd,0,0)
          else stamp "solve" (either Left (\(x, it, res) -> let full = vecPad nd x in vecAt full 0 `seq` Right (full, it, res))
                           (solver freeRhs))
        let ku = stampNote ("iterations " ++ show iterations) (csrApply matrix u)
            reactionOf n = (ku!(3*n) - rhs!(3*n), ku!(3*n+1) - rhs!(3*n+1), ku!(3*n+2) - rhs!(3*n+2))
            reaction = foldl' vadd (0,0,0) (map reactionOf clampedIdx)
            moment = foldl' vadd (0,0,0) [ cross (pos n) (reactionOf n) | n <- clampedIdx ]
            energy = case thermal of
              Nothing -> vecDot u ku / 2
              Just _ -> max 0 (vecDot u ku / 2 - vecDot u (rhsOf thermalRhs) + constant)
            disp n = (u!(3*n), u!(3*n+1), u!(3*n+2))
            cellResult (c, gs) = (c, cellCentre g c, recoverWithStrain (strainAt (strains c)) e nu h (map disp gs))
            cellResults = map cellResult cellGlobals
            nodes = [ (key, pos n, disp n) | key <- nodeList, let n = index Map.! key ]
        unless (stamp "recover" (all finite (elems u) && all finite (concat [ csCentre s | (_,_,s) <- cellResults ]))) (Left "FEA: nonfinite result")
        return (Hex20Result nodes cellResults reaction moment energy iterations residual fallback nd)
  stage "node-index" nodeCount $ stage "assemble" (csrN matrix + matRows freeMatrix) $ stampNote facts $
    kernels `seq` stage "probe" () $ do
      -- Multigrid that cannot be set up, or whose cycle turns out not to be
      -- positive definite, is given up for symmetric Gauss-Seidel, and the
      -- result says why. Other failures (the iteration limit, a stall above
      -- the accepted residual) are the system's and are reported as they are.
      let plain = solverFor (ssorPreconditioner freeMatrix)
      -- Free and axial expansion hold single components, so the free
      -- unknowns are not a leading block. Multigrid is built on the whole
      -- matrix with those components cut loose; the cycle is masked on both
      -- sides, which keeps it symmetric and the held components at zero.
      let maskedPlain = pcgSolve (hpIterations problem) (hpTolerance problem) matrix mask
          cut = csrDecoupled mask matrix
          cutHierarchy = do
            bound <- elementSpectralBound ke
            buildHierarchy defaultMultigrid { moFineBound = Just bound } cut (rigidBodyModes positions)
          maskedCycle h' = pcgRun (hpIterations problem) (hpTolerance problem) (max (hpTolerance problem) stalledTolerance) nd
            (matApply cut) (vecMask mask . vcycle h' . vecMask mask)
      if mode /= Clamps then case preconditioner of
        SymmetricGaussSeidel -> mapM (solveCase maskedPlain Nothing) caseLoads
        Multigrid -> case cutHierarchy of
          Left why -> stampNote ("multigrid given up: " ++ why) (mapM (solveCase maskedPlain (Just why)) caseLoads)
          Right h' ->
            let attempt loads = case solveCase (maskedCycle h') Nothing loads of
                  Left why | why == curvatureLost -> stampNote ("multigrid given up: " ++ why) (solveCase maskedPlain (Just why) loads)
                  other -> other
            in mapM attempt caseLoads
      else case preconditioner of
        SymmetricGaussSeidel -> mapM (solveCase plain Nothing) caseLoads
        Multigrid -> case hierarchy of
          Left why -> stampNote ("multigrid given up: " ++ why) (mapM (solveCase plain (Just why)) caseLoads)
          Right h' ->
            let levels = hierarchyInfo h'
                noted = foldr (\(n, info) rest -> stampNote ("multigrid level " ++ show n ++ ": " ++ describeLevel info) rest) () (zip [0 :: Int ..] levels)
                cycled = solverFor (vcycle h')
                attempt loads = case solveCase cycled Nothing loads of
                  Left why | why == curvatureLost -> stampNote ("multigrid given up: " ++ why) (solveCase plain (Just why) loads)
                  other -> other
            in stage "multigrid-setup" (length levels) $ noted `seq` mapM attempt caseLoads

-- | Assemble checked 20-node elements into one matrix. Each tuple carries
-- global node indices, occupancy and a cached 60x60 stiffness matrix. Callers
-- validate connectivity/materials first; tied nodes may share global indices.
assembleElements :: Int -> [([Int], Double, UArray Int Double)] -> CSR
assembleElements nodeCount elements =
  let nd = 3 * nodeCount
      neighbours = IM.fromListWith IS.union [ (a, IS.fromList gs) | (gs, _, _) <- elements, a <- gs ]
      rowCols n = [ 3*m + j | m <- IS.toAscList (neighbours IM.! n), j <- [0..2] ]
      rowLengths = [ length (rowCols n) | n <- [0..nodeCount-1] ]
      ptrList = scanl (+) 0 (concatMap (replicate 3) rowLengths)
      ptr = listArray (0, nd) ptrList :: UArray Int Int
      nnz = last ptrList
      col = listArray (0, nnz-1) (map fromIntegral (concat [ rowCols n | n <- [0..nodeCount-1], _ <- [0::Int,1,2] ])) :: UArray Int Int32
      val = runSTUArray $ do
        arr <- newArray (0, nnz-1) 0
        forM_ elements $ \(gs, fraction, ke) -> do
          let lastNode = length gs - 1
              width = 3 * length gs
              garr = listArray (0,lastNode) gs :: UArray Int Int
          forM_ [0..lastNode] $ \a -> forM_ [0..lastNode] $ \b -> forM_ [0..2] $ \i -> forM_ [0..2] $ \j -> do
            let row = 3*(garr!a) + i; column = 3*(garr!b) + j
                v = fraction * ke ! ((3*a+i)*width + 3*b+j)
            when (v /= 0) $ do
              k <- find ptr col row column
              old <- readArray arr k
              writeArray arr k (old + v)
        return arr
  in CSR nd ptr col val


-- | Element nodal internal forces, before interface reduction. This uses the
-- same occupancy scaling as assembly, not a stress-times-area approximation.
elementForces :: Double -> UArray Int Double -> [V3] -> [V3]
elementForces fraction ke displacements =
  let u = listArray (0,59) (concatMap components displacements) :: UArray Int Double
      force i = fraction * sum [ke ! (i*60+j) * u!j | j <- [0..59]]
  in [(force (3*n), force (3*n+1), force (3*n+2)) | n <- [0..19]]

recoverCellStress :: Double -> Double -> Double -> [V3] -> CellStress
recoverCellStress = recoverWithStrain (const 0)

recoverWithStrain :: (V3 -> Double) -> Double -> Double -> Double -> [V3] -> CellStress
recoverWithStrain eigenstrain e nu h displacements =
  let lam = e*nu/((1+nu)*(1-2*nu)); mu = e/(2*(1+nu))
      stressAt pt =
        let grads = shapeGradients h pt
            du i j = sum [component d i * component gr j | (d,gr) <- zip displacements grads]
            tr = du 0 0 + du 1 1 + du 2 2
            normal i = lam*tr + 2*mu*du i i - e*eigenstrain pt/(1-2*nu)
            shear i j = mu*(du i j + du j i)
        in [normal 0, normal 1, normal 2, shear 0 1, shear 1 2, shear 2 0]
      centre = stressAt (0,0,0)
      samples = [stressAt pt | (pt,_) <- gaussPoints]
  in CellStress centre (vonMises centre) (maximum (map vonMises samples)) (max 0 (maximum (map (!! 2) samples)))

component :: V3 -> Int -> Double
component (x,_,_) 0 = x
component (_,y,_) 1 = y
component (_,_,z) _ = z

components :: V3 -> [Double]
components (x,y,z) = [x,y,z]

-- | Position of column c within row r of a CSR structure (binary search).
find :: UArray Int Int -> UArray Int Int32 -> Int -> Int -> ST s Int
find ptr col r c = go (ptr!r) (ptr!(r+1) - 1)
  where
    go lo hi
      | lo > hi = error "FEA: internal CSR structure mismatch"
      | otherwise = let mid = (lo+hi) `div` 2; v = fromIntegral (col!mid)
                    in if v == c then return mid else if v < c then go (mid+1) hi else go lo (mid-1)
