{-# LANGUAGE PatternSynonyms #-}
-- | Bounded experimental bonded Hex20 assemblies. Identity is per instance;
-- coincident nodes are merged only by explicit matching exterior-face ties.
-- No assembly placement constraint is interpreted as a mechanical constraint.
module Coscad.Stress.Bonded
  ( Body (..), Patch (..), Bond (Bond,Spring,bondName,bondA,bondB), BondedProblem (..), Printed (..), printedFractions
  , Wrench (..), InterfaceResult (..), BodyResult (..), BondedResult (..)
  , AssemblyBudget(StandardBudget, RefinementBudget), maxOccupiedCells, solveBondedWithBudget
  , solveBonded, parseBondedProblem, parseSolver, bondedJson
  ) where

import Control.Monad (unless, forM_)
import Data.Array.Unboxed ((!), UArray, accumArray, elems, listArray)
import Data.List (foldl', sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Coscad.Json
import Coscad.Linalg (V3, vadd, vsub, cross, vlen)
import Coscad.Stress.Hex20
import Coscad.Stress.Multigrid
import Coscad.Stress.Sparse
import Coscad.Stress.Voxel
import Coscad.Validate (finite)

data Body = Body { bodyName :: String, bodyGrid :: VoxelGrid, bodyYoung :: Double, bodyPoisson :: Double }
  deriving (Eq, Show)
data Patch = Patch { patchBody :: String, patchFaces :: [Face] } deriving (Eq, Show)
data Bond = Joint { bondName :: String, bondA :: Patch, bondB :: Patch, jointStiffness :: Maybe V3 }
  deriving (Eq, Show)

pattern Bond :: String -> Patch -> Patch -> Bond
pattern Bond name a b = Joint name a b Nothing
pattern Spring :: String -> Patch -> Patch -> V3 -> Bond
pattern Spring name a b k = Joint name a b (Just k)
{-# COMPLETE Bond, Spring #-}
data BondedProblem = BondedProblem
  { bpBodies :: [Body], bpBonds :: [Bond], bpSupports :: [Patch]
  , bpLoads :: [(Patch, V3)], bpTolerance :: Double, bpIterations :: Int
  , bpSolver :: Preconditioner   -- ^ multigrid unless the problem says `"solver":"ssor"`
  , bpBodyForces :: [(String, V3)]  -- ^ a uniform force per volume (N/mm3) on a named body: its weight
  , bpPrinted :: [(String, Printed)] -- ^ bodies printed as solid walls around infill; the others are solid
  , bpProbes :: [(String, Patch)]    -- ^ named patches whose mean displacement the result reports
  } deriving (Eq, Show)

-- | A printed body: solid material within `prShell` of its surface and infill
-- inside. The infill has `prDensity` of the solid's mass and `prStiffness` of
-- its stiffness (both fractions of the solid material).
data Printed = Printed { prShell :: Double, prDensity :: Double, prStiffness :: Double } deriving (Eq, Show)

-- | The solid (wall) fraction of each cell of a printed body. Along each axis
-- the wall reaches `prShell` in from the nearest surface on either side and
-- covers that share of the cell; the three axes combine as independent
-- coverings, 1 - (1-x)(1-y)(1-z). A cell deeper than the shell is all infill.
printedFractions :: Printed -> VoxelGrid -> Map.Map Key Double
printedFractions pr g = Map.fromSet solid (vgCells g)
  where
    h = vgCell g; t = prShell pr
    reach = max 1 (ceiling (t/h)) :: Int
    depth c step = length (takeWhile (`Set.member` vgCells g) (take reach (drop 1 (iterate step c))))
    cover n = max 0 (min 1 ((t - fromIntegral n*h)/h))
    along c (fwd,back) = min 1 (cover (depth c fwd) + cover (depth c back))
    solid c = 1 - product [1 - along c d | d <- directions]
    directions = [ (\(i,j,k) -> (i+1,j,k), \(i,j,k) -> (i-1,j,k))
                 , (\(i,j,k) -> (i,j+1,k), \(i,j,k) -> (i,j-1,k))
                 , (\(i,j,k) -> (i,j,k+1), \(i,j,k) -> (i,j,k-1)) ]

type Node = (String, Key)
data Wrench = Wrench { wrenchForce :: V3, wrenchMoment :: V3 } deriving (Eq, Show)
data InterfaceResult = InterfaceResult
  { irName :: String, irBodyA :: String, irBodyB :: String, irArea :: Double
  , irNodes :: Int, irOnA :: Wrench, irOnB :: Wrench
  , irRelative :: V3      -- ^ mean displacement of body B relative to body A across the joint (zero when bonded)
  , irLargest :: Double   -- ^ the largest relative displacement at any joint node, mm
  } deriving (Eq, Show)
data BodyResult = BodyResult
  { brSpecification :: Body, brName :: String, brNodes :: [(Key, V3, V3)], brCells :: [(Key, V3, CellStress)]
  , brSupport :: Wrench, brEnergy :: Double
  , brStiffness :: Map.Map Key Double  -- ^ each cell's stiffness as a fraction of the solid material's (walls and infill); empty when solid
  }
data BondedResult = BondedResult
  { baBodies :: [BodyResult], baInterfaces :: [InterfaceResult]
  , baSupport :: Wrench, baApplied :: Wrench, baEnergy :: Double
  , baIterations :: Int, baResidual :: Double, baDofs :: Int
  , baFallback :: Maybe String   -- ^ why multigrid was given up, when symmetric Gauss-Seidel solved it instead
  , baProbes :: [(String, V3)]   -- ^ the mean displacement of each probe patch
  }

check :: Bool -> String -> Either String ()
check ok msg = unless ok (Left ("FEA bonded: " ++ msg))
first :: String -> [a] -> Either String a
first _ (x:_) = Right x
first message [] = Left ("FEA bonded: " ++ message)

components :: V3 -> [Double]
components (x,y,z) = [x,y,z]
scale :: Double -> V3 -> V3
scale a (x,y,z) = (a*x,a*y,a*z)
zero :: V3
zero = (0,0,0)
addW :: Wrench -> Wrench -> Wrench
addW (Wrench f m) (Wrench g n) = Wrench (vadd f g) (vadd m n)
sumW :: [Wrench] -> Wrench
sumW = foldl' addW (Wrench zero zero)

-- Budgets follow memory, the thing that actually runs out. The multigrid
-- solve of a 774,705-unknown assembly (54,251 cells) measured 5.0 GB at its
-- peak, about 6.4 KB an unknown, so the standard budget is about 10 GB. The
-- larger budget is reserved for explicitly requested refinement experiments
-- on a machine with the memory for it; nothing has been run at that size.
data AssemblyBudget = StandardBudget | RefinementBudget

maxOccupiedCells :: AssemblyBudget -> Int
maxOccupiedCells StandardBudget = 100000
maxOccupiedCells RefinementBudget = 200000

maxDegreesOfFreedom :: AssemblyBudget -> Int
maxDegreesOfFreedom StandardBudget = 1500000
maxDegreesOfFreedom RefinementBudget = 3000000

solveBonded :: BondedProblem -> Either String BondedResult
solveBonded = solveBondedWithBudget StandardBudget

solveBondedWithBudget :: AssemblyBudget -> BondedProblem -> Either String BondedResult
solveBondedWithBudget budget p = do
  let bodies = bpBodies p; names = map bodyName bodies
  check (not (null bodies) && length bodies <= 32) "need 1..32 bodies"
  check (all (not . null) names && Set.size (Set.fromList names) == length names) "body names must be nonempty and unique"
  check (sum (map (toInteger . voxelCount . bodyGrid) bodies) <= toInteger (maxOccupiedCells budget))
    ("assembly exceeds the " ++ show (maxOccupiedCells budget) ++ "-cell budget; use a larger cell_mm")
  check (finite (bpTolerance p) && bpTolerance p >= 1e-12 && bpTolerance p <= 1e-4) "tolerance must be in [1e-12,1e-4]"
  check (bpIterations p >= 1 && bpIterations p <= 50000) "iterations must be in [1,50000]"
  -- A depth-varying pressure is one load per row of faces, so loads are many.
  check (length (bpBonds p) <= 64 && length (bpSupports p) <= 64 && length (bpLoads p) <= 8192 && length (bpProbes p) <= 64) "at most 64 bonds, supports and probes and 8192 loads"
  forM_ (bpPrinted p) $ \(name,pr) -> do
    check (name `elem` names) ("printed settings name an unknown body: " ++ name)
    check (finite (prShell pr) && prShell pr > 0 && prShell pr <= 1e4) (name ++ ": the printed shell must be positive")
    check (all (\x -> finite x && x > 0 && x <= 1) [prDensity pr,prStiffness pr]) (name ++ ": infill density and stiffness must be fractions in (0,1]")
  check (Set.size (Set.fromList (map fst (bpPrinted p))) == length (bpPrinted p)) "one printed setting per body"
  check (all (not . null . fst) (bpProbes p) && Set.size (Set.fromList (map fst (bpProbes p))) == length (bpProbes p)) "probe names must be nonempty and unique"
  forM_ (bpBodyForces p) $ \(name,q) -> check (name `elem` names && all finite (components q) && vlen q > 0) ("body force names an unknown body or is zero: " ++ name)
  check (Set.size (Set.fromList (map fst (bpBodyForces p))) == length (bpBodyForces p)) "one body force per body"
  firstBody <- first "no bodies" bodies
  let table = Map.fromList [(bodyName b,b) | b <- bodies]
      firstGrid = bodyGrid firstBody
      origin = vgOrigin firstGrid
      sizes = map (vgCell . bodyGrid) bodies
      -- Bodies may have different cell sizes. Every size is a whole multiple
      -- of the smallest, `h`, and every grid sits on the lattice of that size.
      h = minimum sizes
      aligned x = finite x && abs x <= 1e7 && abs (x - fromInteger (round x)) <= 1e-8
      lattice g = map (/h) (components (vsub (vgOrigin g) origin))
      mult g = round (vgCell g / h) :: Int
  check (all (\x -> finite x && x > 0) sizes) "cell size must be finite and positive"
  check (all (\x -> x/h <= 64 && abs (x/h - fromInteger (round (x/h))) <= 1e-8) sizes) "every body's cell size must be a whole multiple (at most 64) of the smallest"
  forM_ bodies $ \b -> do
    let g = bodyGrid b; (nx,ny,nz) = vgCounts g
        inside (i,j,k) = i>=0 && i<nx && j>=0 && j<ny && k>=0 && k<nz
    check (all finite (components (vgOrigin g)) && all aligned (lattice g))
      (bodyName b ++ ": grids must have aligned finite origins")
    check (all (\n -> n>0 && n<=4096) [nx,ny,nz] && not (Set.null (vgCells g)) && all inside (Set.toList (vgCells g)))
      (bodyName b ++ ": invalid or empty grid")
    check (Map.keysSet (vgFill g) `Set.isSubsetOf` vgCells g && all (\x -> finite x && x >= fillThreshold && x <= 1) (Map.elems (vgFill g)))
      (bodyName b ++ ": invalid sampled cell fill")
    check (length (connectedCells g) == 1) (bodyName b ++ ": body must be face-connected")
    check (finite (bodyYoung b) && bodyYoung b > 0 && bodyYoung b <= 1e9) (bodyName b ++ ": invalid Young's modulus")
    check (finite (bodyPoisson b) && bodyPoisson b >= 0 && bodyPoisson b <= 0.45) (bodyName b ++ ": Poisson ratio must be in [0,0.45]")
    check (all (all finite . components . nodePosition g) (Set.toList (allNodes g))) (bodyName b ++ ": nonfinite mesh coordinates")
  let offset g = case map (round :: Double -> Int) (lattice g) of [x,y,z] -> (x,y,z); _ -> (0,0,0)
      plus (a,b,c) (x,y,z) = (a+x,b+y,c+z)
      times m (x,y,z) = (m*x,m*y,m*z)
      occupied = [plus (offset (bodyGrid b)) (times (mult (bodyGrid b)) c) | b <- bodies, c <- Set.toList (vgCells (bodyGrid b))]
      -- With one cell size, overlap is a repeated lattice cell. With several,
      -- each cell is looked up in every other body's own grid.
      uniform = Set.size (Set.fromList (map (mult . bodyGrid) bodies)) == 1
      overlaps a b =
        let ga = bodyGrid a; gb = bodyGrid b; ma = mult ga; mb = mult gb
            (ox,oy,oz) = offset gb
            range lo o = [(lo - o) `div` mb .. (lo + ma - 1 - o) `div` mb]
        in or [Set.member (i,j,k) (vgCells gb)
              | c <- Set.toList (vgCells ga), let (x,y,z) = plus (offset ga) (times ma c)
              , i <- range x ox, j <- range y oy, k <- range z oz]
  check (if uniform then Set.size (Set.fromList occupied) == length occupied
         else not (or [overlaps a b | (i,a) <- zip [0 :: Int ..] bodies, (j,b) <- zip [0..] bodies, i < j]))
    "bodies overlap; a bond must join exterior faces, not overlapping solids"
  let getBody name = maybe (Left ("FEA bonded: unknown body '" ++ name ++ "'")) Right (Map.lookup name table)
      nodesOf (Patch n fs) = Set.fromList [(n,k) | f <- fs, (k,_) <- faceNodes f]
      gridOf n = bodyGrid (table Map.! n)
      pos :: Node -> V3
      pos (n,k) = nodePosition (gridOf n) k
      -- A node's place on the common lattice, in half cells of the smallest size.
      worldKey (n,(x,y,z)) = let g = gridOf n; m = mult g; (a,b,c) = offset g in (m*x+2*a,m*y+2*b,m*z+2*c)
      sizeOf n = vgCell (gridOf n)
      validatePatch patch = do
        b <- getBody (patchBody patch)
        let fs = patchFaces patch
        check (not (null fs)) (patchBody patch ++ ": empty interface/support/load patch")
        check (Set.size (Set.fromList fs) == length fs) "duplicate faces in patch"
        check (Set.fromList fs `Set.isSubsetOf` Set.fromList (exteriorFaces (bodyGrid b))) "patch contains a non-exterior or invalid face"
        f <- first "empty patch" fs
        let hb = vgCell (bodyGrid b)
            plane face = let c = components (cellCorner (bodyGrid b) (faceCell face))
                         in c !! faceAxis face + (if faceSign face > 0 then hb else 0)
        check (all (\q -> faceAxis q == faceAxis f && faceSign q == faceSign f && abs (plane q - plane f) <= 1e-8*hb) fs)
          "patch must be planar with one outward normal"
  -- A joint between bodies of different cell sizes. Each face of the finer
  -- side lies inside one face of the coarser side, and each fine node is tied
  -- to the coarse face's displacement at its own position, through that
  -- face's eight quadratic shape functions. Returns each fine node with the
  -- coarse nodes it follows and their weights.
  let interpolated name fine coarse = do
        let mismatch = name ++ ": the two sides must cover the same area, with each finer face inside one coarser face"
            gf = gridOf (patchBody fine); gc = gridOf (patchBody coarse)
            mf = mult gf; mc = mult gc
            at k (x,y,z) = [x,y,z] !! k
            centre g f = let m = mult g; (i,j,k) = faceCell f; (oa,ob,oc) = offset g
                         in (2*oa + m*(2*i+1), 2*ob + m*(2*j+1), 2*oc + m*(2*k+1))
        ff <- first "empty interface" (patchFaces fine)
        fc <- first "empty interface" (patchFaces coarse)
        let axis = faceAxis ff
            (u,v) = case filter (/= axis) [0,1,2] of [x,y] -> (x,y); _ -> (0,1)
            plane g f = at axis (centre g f) + faceSign f * mult g
            masters = Map.fromList [((at u c, at v c), f) | f <- patchFaces coarse, let c = centre gc f]
            snap k x = let o = at k (offset gc) in 2*o + mc*(2*((x - 2*o) `div` (2*mc)) + 1)
            owner f = let c = centre gf f; key = (snap u (at u c), snap v (at v c))
                      in case Map.lookup key masters of
                           Just m | abs (at u c - fst key) + mf <= mc && abs (at v c - snd key) + mf <= mc -> Right (f,m)
                           _ -> Left ("FEA bonded: " ++ mismatch)
            shape :: Double -> Double -> (Int,Int) -> Double
            shape xi eta (i,j)
              | i /= 0 && j /= 0 = (1+xi*a)*(1+eta*b)*(xi*a+eta*b-1)/4
              | i == 0 = (1-xi*xi)*(1+eta*b)/2
              | otherwise = (1+xi*a)*(1-eta*eta)/2
              where a = fromIntegral i; b = fromIntegral j
            masterNodes m = [((patchBody coarse, cellNodes (faceCell m) !! n), (at u nat, at v nat))
                            | n <- [0..19], let nat = naturalOf n, at axis nat == faceSign m]
        check (plane gf ff == plane gc fc) (name ++ ": the two sides are not in the same plane")
        check (length (patchFaces fine) * mf*mf == length (patchFaces coarse) * mc*mc) mismatch
        owners <- mapM owner (patchFaces fine)
        return (Map.toList (Map.fromList
          [ (node, [(mn,w) | (mn,nat) <- masterNodes m, let w = shape xi eta nat, abs w > 1e-12])
          | (f,m) <- owners, (k,_) <- faceNodes f
          , let node = (patchBody fine,k); q = worldKey node; c = centre gc m
                xi = fromIntegral (at u q - at u c) / fromIntegral mc
                eta = fromIntegral (at v q - at v c) / fromIntegral mc ]))
  mapM_ validatePatch (bpSupports p ++ map fst (bpLoads p) ++ map snd (bpProbes p) ++ concat [[bondA b,bondB b] | b <- bpBonds p])
  let bondNames = map bondName (bpBonds p)
  check (all (not . null) bondNames && Set.size (Set.fromList bondNames) == length bondNames) "bond names must be nonempty and unique"
  pairs <- mapM (\bond -> do
    case bond of
      Spring _ _ _ k -> check (all (\x -> finite x && x>0) (components k)) "connector stiffness must be positive in all three axes"
      Bond {} -> pure ()
    let a = bondA bond; b = bondB bond
        keyed patch = Map.fromList [(worldKey n,n) | n <- Set.toList (nodesOf patch)]
        na = keyed a; nb = keyed b
    fa <- first "empty interface" (patchFaces a)
    fb <- first "empty interface" (patchFaces b)
    check (patchBody a /= patchBody b) "a bond must join two different bodies"
    check (faceAxis fa == faceAxis fb && faceSign fa == negate (faceSign fb)) (bondName bond ++ ": interface normals must oppose")
    let matching = do
          check (Map.keysSet na == Map.keysSet nb && length (patchFaces a) == length (patchFaces b))
            (bondName bond ++ ": mismatched interface; matching coincident faces required (no gaps or interpolation)")
          -- Node equality plus equal face count is sufficient on this common grid:
          -- explicitly compare face-node sets as well, so holes cannot be filled in.
          let faceSets patch = Set.fromList [Set.fromList [worldKey (patchBody patch,k) | (k,_) <- faceNodes f] | f <- patchFaces patch]
          check (faceSets a == faceSets b) (bondName bond ++ ": mismatched interface faces")
          return (True,[(na Map.! k, [(nb Map.! k,1)]) | k <- Map.keys na])
        ma = mult (gridOf (patchBody a)); mb = mult (gridOf (patchBody b))
    if ma == mb then matching
      else if ma < mb then fmap ((,) True) (interpolated (bondName bond) a b)
      else fmap ((,) False) (interpolated (bondName bond) b a)) (bpBonds p)
  -- One set of joined nodes per bond: both sides, counted once each.
  let tieSets = [Set.fromList (concat [n : map fst partners | (n,partners) <- ties]) | (_,ties) <- pairs]
      tied = Set.unions tieSets
      fixed = Set.unions (map nodesOf (bpSupports p))
  check (Set.size tied == sum (map Set.size tieSets)) "shared interface nodes across bonds are unsupported (duplicate or multiway joint)"
  check (Set.null (Set.intersection fixed tied)) "supports on tied nodes make interface reaction attribution ambiguous"
  -- Every full-face bond removes all relative rigid modes. Each connected
  -- component therefore needs a noncollinear clamp; graph reachability alone
  -- would not suffice for springs, point ties or released connections.
  let neighbours n = [if a==n then b else a | bond <- bpBonds p, let a=patchBody (bondA bond); b=patchBody (bondB bond), a==n || b==n]
      reach seen [] = seen
      reach seen (n:ns) | Set.member n seen = reach seen ns
                        | otherwise = reach (Set.insert n seen) (neighbours n ++ ns)
      components' remaining | Set.null remaining = []
                            | otherwise = let group = reach Set.empty [Set.findMin remaining]
                                          in group : components' (Set.difference remaining group)
      noncollinear pts = case pts of
        a:rest -> case filter (\b -> vlen (vsub b a) > 1e-8*h) rest of
          b:_ -> any (\c -> vlen (cross (vsub b a) (vsub c a)) > 1e-9*h*h) rest
          [] -> False
        [] -> False
  forM_ (components' (Set.fromList names)) $ \group ->
    check (noncollinear [pos n | n@(name,_) <- Set.toList fixed, Set.member name group])
      ("floating or insufficiently supported component: " ++ unwords (Set.toList group))
  forM_ (bpLoads p) $ \(_,f) -> check (all finite (components f) && vlen f > 0) "load must be finite and nonzero"
  -- Aggregate each traction independently, then combine load cases. Equal
  -- and opposite tractions cancel exactly instead of leaving summation noise.
  -- A uniform body force is spread by the element's consistent weights:
  -- -1/8 at each corner, 1/6 at each edge midpoint, times the cell's fill.
  let share (a,b,c) = if even a && even b && even c then -1/8 else 1/6 :: Double
      -- Walls and infill: a printed cell's stiffness and mass as fractions of
      -- the solid's, from its wall fraction and the infill's own fractions.
      printed = Map.fromList
        [ (name, (Map.map (\w -> w + (1-w)*prStiffness pr) walls, Map.map (\w -> w + (1-w)*prDensity pr) walls))
        | (name,pr) <- bpPrinted p, b <- bodies, bodyName b == name, let walls = printedFractions pr (bodyGrid b) ]
      stiffnessOf name c = maybe 1 (Map.findWithDefault 1 c . fst) (Map.lookup name printed)
      massOf name c = maybe 1 (Map.findWithDefault 1 c . snd) (Map.lookup name printed)
      bodyLoads = Map.fromListWith vadd
        [((name,k), scale (share k * Map.findWithDefault 1 c (vgFill g) * massOf name c * vgCell g ^ (3::Int)) q)
        | (name,q) <- bpBodyForces p, b <- bodies, bodyName b == name, let g = bodyGrid b, c <- Set.toList (vgCells g), k <- cellNodes c]
      loads = Map.unionsWith vadd (bodyLoads :
        [Map.fromListWith vadd [((patchBody patch,k), scale (w / fromIntegral (length (patchFaces patch))) f)
                              | face <- patchFaces patch, (k,w) <- faceNodes face]
        | (patch,f) <- bpLoads p])
      -- A bonded node that coincides with one node of the other side shares
      -- its unknowns. One that falls inside a coarser face has none of its
      -- own: it follows that face's nodes (`followers`).
      aliases = Map.fromList [(n,min a b) | (Bond {},(_,ties)) <- zip (bpBonds p) pairs, (a,[(b,_)]) <- ties, n <- [a,b]]
      followers = Map.fromList [(a,partners) | (Bond {},(_,ties)) <- zip (bpBonds p) pairs, (a,partners@(_:_:_)) <- ties]
      representative n = Map.findWithDefault n n aliases
      nodeList = [n | b <- bodies, k <- Set.toList (allNodes (bodyGrid b)), let n = (bodyName b,k), Map.notMember n followers]
      -- Free nodes are numbered first and supported nodes after them, each in
      -- world order, so the free-free block is the leading block of the matrix
      -- and the solve runs on it with no masks. Supports never sit on tied
      -- nodes (checked above), so a supported node is its own representative.
      ordered = sortOn (\n -> (worldKey n,n)) (Set.toList (Set.fromList (map representative nodeList)))
      freeReps = filter (`Set.notMember` fixed) ordered
      reps = freeReps ++ filter (`Set.member` fixed) ordered
      nf = 3 * length freeReps
      indices = Map.fromList (zip reps [0..])
      index n = indices Map.! representative n
      nd = 3 * length reps
      expand n = maybe [(index n,1)] (map (\(m,w) -> (index m,w))) (Map.lookup n followers)
      reducedLoads = Map.fromListWith vadd [(i,scale w f) | (n,f) <- Map.toList loads, (i,w) <- expand n]
      fixedIndices = Set.map index fixed
  check (nd <= maxDegreesOfFreedom budget) ("assembly exceeds " ++ show (maxDegreesOfFreedom budget) ++ " degrees of freedom; use a larger cell_mm")
  check (any (\(n,f) -> Set.notMember n fixedIndices && vlen f > 0) (Map.toList reducedLoads)) "no nonzero free load after reduction"
  let stiffness = Map.fromSet (\(e,nu,size) -> elementStiffness e nu size)
                    (Set.fromList [(bodyYoung b,bodyPoisson b,vgCell (bodyGrid b)) | b <- bodies])
      ke b = stiffness Map.! (bodyYoung b,bodyPoisson b,vgCell (bodyGrid b))
      fill b c = Map.findWithDefault 1 c (vgFill (bodyGrid b)) * stiffnessOf (bodyName b) c
      elements = [(b,c,[(bodyName b,k) | k <- cellNodes c]) | b <- bodies, c <- Set.toList (vgCells (bodyGrid b))]
      -- A spring joins a node to the point facing it on the other body: one
      -- node there, or a coarser face's nodes with their weights. The joint's
      -- stiffness is shared equally among its nodes.
      springs = [(a,partners,map (/fromIntegral (length ties)) (components k),aFirst)
                | (Spring _ _ _ k,(aFirst,ties))<-zip (bpBonds p) pairs,(a,partners)<-ties]
      springMatrix partners ks =
        let c = 1 : map (negate . snd) partners; width = 3 * length c
        in listArray (0,width*width-1)
             [if i /= j then 0 else ks!!i * x * y | x <- c, i <- [0..2::Int], y <- c, j <- [0..2::Int]] :: UArray Int Double
      -- An element with nodes that follow a coarser face is condensed onto
      -- the nodes that carry unknowns: K' = T^t K T.
      condensed :: [[(Int,Double)]] -> UArray Int Double -> ([Int],UArray Int Double)
      condensed rows k =
        let gs = Set.toAscList (Set.fromList [i | row <- rows, (i,_) <- row])
            place = Map.fromList (zip gs [0 :: Int ..]); width = 3 * length gs
            ws = [(q,place Map.! i,x) | (q,row) <- zip [0 :: Int ..] rows, (i,x) <- row]
        in (gs, accumArray (+) 0 (0,width*width-1)
                  [ ((3*a+i)*width + 3*b+j, x*y*k ! ((3*q+i)*60 + 3*r+j))
                  | (q,a,x) <- ws, (r,b,y) <- ws, i <- [0..2], j <- [0..2] ] :: UArray Int Double)
      entry (b,c,ns)
        | any (`Map.member` followers) ns = let (gs,k) = condensed (map expand ns) (ke b) in (gs,fill b c,k)
        | otherwise = (map index ns,fill b c,ke b)
      matrix = assembleElements (length reps)
        (map entry elements ++
         [(index a : map (index . fst) partners,1,springMatrix partners ks) | (a,partners,ks,_)<-springs])
      -- The element-by-element bound does not cover condensed elements or
      -- springs to a coarser face; multigrid then estimates the spectrum.
      conforming = Map.null followers && and [length partners == 1 | (_,partners,_,_) <- springs]
      rhs = vecFromList (concat [components (Map.findWithDefault zero i reducedLoads) | i <- [0..length reps-1]])
      freeMatrix = csrLeading nf matrix
      -- The fine-level bound holds element by element (see elementSpectralBound):
      -- it does not depend on an element's modulus or fill, so one bound per
      -- Poisson ratio covers every body, and a spring's two-node element has
      -- the bound 2.
      hierarchy = do
        bounds <- mapM elementSpectralBound (Map.elems stiffness)
        buildHierarchy defaultMultigrid { moFineBound = if conforming then Just (maximum (bounds ++ [2 | not (null springs)])) else Nothing }
          freeMatrix (rigidBodyModes (vecFromList (concatMap (components . pos) freeReps)))
      run precondition = fmap (\(x,n,r) -> (vecPad nd x,n,r))
        (pcgRun (bpIterations p) (bpTolerance p) (bpTolerance p) nf (matApply freeMatrix) precondition (vecTake nf rhs))
      plain why = fmap (\r -> (r,why)) (run (ssorPreconditioner freeMatrix))
  check (all finite (elems (csrVal matrix)) && all (>0) (elems (csrDiagonal matrix))) "invalid stiffness matrix"
  -- Multigrid that cannot be set up, or whose cycle turns out not to be
  -- positive definite, is given up for symmetric Gauss-Seidel and the result
  -- says why; any other failure is the system's and is reported as it is.
  ((u,it,res),fallback) <- case bpSolver p of
    SymmetricGaussSeidel -> plain Nothing
    Multigrid -> case hierarchy of
      Left why -> plain (Just why)
      Right levels -> case run (vcycle levels) of
        Left why | why == curvatureLost -> plain (Just why)
        other -> fmap (\r -> (r,Nothing)) other
  let own n = let i = 3*index n in (u!i,u!(i+1),u!(i+2))
      weighted partners = foldl' vadd zero [scale w (own m) | (m,w) <- partners]
      displacement n = maybe (own n) weighted (Map.lookup n followers)
      -- Body B relative to body A at each joint node.
      relative bond (aFirst,ties) = case bond of
        Bond {} -> []
        Spring {} -> [if aFirst then vsub there here else vsub here there
                     | (n,partners) <- ties, let here = displacement n; there = weighted partners]
      contributions = [(n,f) | (b,c,ns) <- elements, (n,f) <- zip ns (elementForces (fill b c) (ke b) (map displacement ns))]
      internal = Map.fromListWith vadd contributions
      residual n = vsub (Map.findWithDefault zero n internal) (Map.findWithDefault zero n loads)
      resultant ns = sumW [let f=residual n in Wrench f (cross (pos n) f) | n <- Set.toList ns]
      bodyResult b =
        let name = bodyName b
            ns = [(name,k) | k <- Set.toList (allNodes (bodyGrid b))]
            bodyEnergy = sum [sum (zipWith (*) (components (displacement n)) (components (internal Map.! n))) | n <- ns] / 2
        in BodyResult b name [(k,pos n,displacement n) | n@(_,k) <- ns]
                         [(c,cellCentre (bodyGrid b) c,recoverCellStress (bodyYoung b) (bodyPoisson b) (vgCell (bodyGrid b)) (map displacement es)) | (b',c,es) <- elements, bodyName b' == name]
                         (resultant (Set.filter ((==name) . fst) fixed)) bodyEnergy
                         (maybe Map.empty fst (Map.lookup name printed))
      results = map bodyResult bodies
      interfaces = [InterfaceResult (bondName bond) (patchBody a) (patchBody b) (fromIntegral (length (patchFaces a))*sizeOf (patchBody a)^(2::Int))
                      (Set.size (nodesOf a)) (resultant (nodesOf a)) (resultant (nodesOf b))
                      (if null moves then zero else scale (1/fromIntegral (length moves)) (foldl' vadd zero moves))
                      (maximum (0 : map vlen moves))
                    | (bond,tie) <- zip (bpBonds p) pairs, let a=bondA bond; b=bondB bond; moves = relative bond tie]
      -- A probe's mean displacement over its faces (the quadratic field's
      -- average, by the faces' consistent weights).
      probes = [(name, scale (1/fromIntegral (length (patchFaces patch)))
                         (foldl' vadd zero [scale w (displacement (patchBody patch,k)) | f <- patchFaces patch, (k,w) <- faceNodes f]))
               | (name,patch) <- bpProbes p]
      applied = sumW [Wrench f (cross (pos n) f) | (n,f) <- Map.toList loads]
      support = resultant fixed
      energy = sum (map brEnergy results) + sum
        [sum (zipWith (\k x -> k*x*x/2) ks (components (vsub (displacement a) (weighted partners)))) | (a,partners,ks,_)<-springs]
      wrenchNumbers (Wrench f m) = components f ++ components m
  check (all finite (elems u ++ [energy] ++ concatMap brNumbers results ++ concatMap interfaceNumbers interfaces ++ wrenchNumbers applied ++ wrenchNumbers support ++ concatMap (components . snd) probes)) "nonfinite result"
  return (BondedResult results interfaces support applied energy it res nd fallback probes)
  where
    brNumbers b = brEnergy b : concat [csCentre s ++ [csCentreVonMises s,csPeakVonMises s,csPeakTensionZ s] | (_,_,s) <- brCells b]
    interfaceNumbers i = irLargest i : components (irRelative i) ++ concat [components f ++ components m | Wrench f m <- [irOnA i,irOnB i]]

-- | Strict, versioned scratch format. Rectangular grids and explicit local
-- cell faces avoid inventing .assemble region syntax before semantics settle.
-- | The optional `"solver"` field of a problem: multigrid (`"amg"`) when absent.
parseSolver :: Maybe JValue -> Either String Preconditioner
parseSolver Nothing = Right Multigrid
parseSolver (Just v) = string v >>= \name -> case name of
  "amg" -> Right Multigrid
  "ssor" -> Right SymmetricGaussSeidel
  _ -> Left ("FEA bonded: solver must be ssor or amg, got '" ++ name ++ "'")

parseBondedProblem :: String -> Either String BondedProblem
parseBondedProblem text = do
  value <- decode text
  object ["schema","bodies","bonds","supports","loads","tolerance","iterations","solver"] value
  schema <- field "schema" value >>= string
  check (schema == "coscad.bonded-problem/1") "expected schema coscad.bonded-problem/1"
  bodies <- field "bodies" value >>= array >>= mapM body
  bonds <- field "bonds" value >>= array >>= mapM bond
  supports <- field "supports" value >>= array >>= mapM patch
  loads <- field "loads" value >>= array >>= mapM load
  tol <- maybe (Right 1e-9) number (lookupKey "tolerance" value)
  iterations <- maybe (Right 20000) integer (lookupKey "iterations" value)
  solver <- parseSolver (lookupKey "solver" value)
  return (BondedProblem bodies bonds supports loads tol iterations solver [] [] [])
  where
    body v = do
      object ["name","origin_mm","cell_mm","counts","young_mpa","poisson"] v
      name <- field "name" v >>= string
      origin <- field "origin_mm" v >>= vector
      h <- field "cell_mm" v >>= number
      counts@(nx,ny,nz) <- field "counts" v >>= triple integer
      check (all (>0) [nx,ny,nz] && toInteger nx*toInteger ny*toInteger nz <= 1000) "body counts must be positive and within 1000 cells"
      e <- field "young_mpa" v >>= number
      nu <- field "poisson" v >>= number
      let cells = Set.fromList [(i,j,k) | i <- [0..nx-1], j <- [0..ny-1], k <- [0..nz-1]]
      return (Body name (VoxelGrid origin h counts cells Map.empty) e nu)
    patch v = do
      object ["body","faces"] v
      n <- field "body" v >>= string
      fs <- field "faces" v >>= array >>= mapM face
      return (Patch n fs)
    face (JArray [a,b,c,d,e]) = Face <$> ((,,) <$> integer a <*> integer b <*> integer c) <*> integer d <*> integer e
    face _ = Left "FEA bonded: face must be [cell_x,cell_y,cell_z,axis,sign]"
    bond v = do
      object ["name","a","b"] v
      Bond <$> (field "name" v >>= string) <*> (field "a" v >>= patch) <*> (field "b" v >>= patch)
    load v = do
      object ["patch","force_n"] v
      (,) <$> (field "patch" v >>= patch) <*> (field "force_n" v >>= vector)

object :: [String] -> JValue -> Either String ()
object allowed (JObject xs) = check (all (`elem` allowed) (map fst xs) && Set.size (Set.fromList (map fst xs)) == length xs) "unknown or duplicate JSON field"
object _ _ = Left "FEA bonded: expected object"
field :: String -> JValue -> Either String JValue
field k v = maybe (Left ("FEA bonded: missing field " ++ k)) Right (lookupKey k v)
string :: JValue -> Either String String
string (JString s) = Right s
string _ = Left "FEA bonded: expected string"
array :: JValue -> Either String [JValue]
array (JArray xs) = Right xs
array _ = Left "FEA bonded: expected array"
number :: JValue -> Either String Double
number (JNumber x) | finite x = Right x
number _ = Left "FEA bonded: expected finite number"
integer :: JValue -> Either String Int
integer v = do
  x <- number v
  check (abs x <= 10000000 && x == fromInteger (round x)) "expected bounded integer"
  return (round x)
triple :: (JValue -> Either String a) -> JValue -> Either String (a,a,a)
triple f (JArray [x,y,z]) = (,,) <$> f x <*> f y <*> f z
triple _ _ = Left "FEA bonded: expected three components"
vector :: JValue -> Either String V3
vector = triple number

bondedJson :: BondedProblem -> BondedResult -> JValue
bondedJson p r = JObject
  [("schema",JString "coscad.bonded-result/1"),("experimental",JBool True)
  ,("degrees_of_freedom",num (baDofs r)),("iterations",num (baIterations r)),("free_residual_relative",JNumber (baResidual r))
  ,("strain_energy_n_mm",JNumber (baEnergy r)),("support",wrench (baSupport r)),("applied",wrench (baApplied r))
  ,("equilibrium_residual",wrench (addW (baSupport r) (baApplied r)))
  ,("bodies",JArray (map body (baBodies r))), ("interfaces",JArray (map interface (baInterfaces r)))
  ,("supports",JArray (map patch (bpSupports p)))
  ,("loads",JArray [JObject [("patch",patch ps),("force_n",vec f)] | (ps,f) <- bpLoads p])
  ,("body_forces",JArray [JObject [("body",JString name),("force_n_per_mm3",vec q)] | (name,q) <- bpBodyForces p])
  ,("bonds",JArray [JObject [("name",JString (bondName b)),("stiffness_n_mm",maybe JNull vec (jointStiffness b)),("a",patch (bondA b)),("b",patch (bondB b))] | b <- bpBonds p])
  ,("probes",JArray [JObject [("name",JString name),("mean_displacement_mm",vec d)] | (name,d) <- baProbes r])
  ,("printed",JArray [JObject [("body",JString name),("shell_mm",JNumber (prShell pr)),("infill_density",JNumber (prDensity pr)),("infill_stiffness_fraction",JNumber (prStiffness pr))] | (name,pr) <- bpPrinted p])
  ,("solver",JObject ([("tolerance",JNumber (bpTolerance p)),("iteration_limit",num (bpIterations p))
                      ,("preconditioner",JString (if bpSolver p == Multigrid && baFallback r == Nothing then "multigrid" else "gauss-seidel"))]
                      ++ [("note",JString ("Multigrid was given up (" ++ why ++ "); solved with symmetric Gauss-Seidel instead")) | Just why <- [baFallback r]]))
  ,("limitations",JArray (map JString
    ["Experimental small-strain isotropic Hex20; common aligned grids and explicit matching planar patches."
    ,"No contact, bolt preload, print-layer stiffness model or strength verdict. A spring joint is linear and never opens or closes."
    ,"A printed body is solid walls around infill of one uniform stiffness, mixed by volume inside each cell; a cell's stress is that of solid material at the cell's strain."
    ,"Interface wrench is the force/moment applied to that body by the other body, after subtracting external loads; all moments about world origin."
    ,"Lengths mm, forces N, stresses MPa; peak stresses and geometry require refinement. No physical validation claimed."]))]
  where
    num = JNumber . fromIntegral
    vec = JArray . map JNumber . components
    wrench (Wrench f m) = JObject [("force_n",vec f),("moment_n_mm",vec m)]
    body b = let spec = brSpecification b
             in JObject [("name",JString (brName b)),("young_mpa",JNumber (bodyYoung spec)),("poisson",JNumber (bodyPoisson spec))
                        ,("origin_mm",vec (vgOrigin (bodyGrid spec))),("cell_mm",JNumber (vgCell (bodyGrid spec)))
                        ,("support",wrench (brSupport b)),("strain_energy_n_mm",JNumber (brEnergy b))
                        ,("nodes",JArray [JObject [("key",key k),("position_mm",vec x),("displacement_mm",vec u)] | (k,x,u) <- brNodes b])
                        ,("cells",JArray [JObject [("key",key k),("centre_mm",vec x),("solid_fraction",JNumber (Map.findWithDefault 1 k (vgFill (bodyGrid spec)))),("stiffness_fraction",JNumber (Map.findWithDefault 1 k (brStiffness b))),("stress_xx_yy_zz_xy_yz_zx_mpa",JArray (map JNumber (csCentre s))),("peak_von_mises_mpa",JNumber (csPeakVonMises s))] | (k,x,s) <- brCells b])]
    patch ps = JObject [("body",JString (patchBody ps)),("faces",JArray [JArray (map num [a,b,c,axis,sgn]) | Face (a,b,c) axis sgn <- patchFaces ps])]
    key (a,b,c) = JArray (map num [a,b,c])
    interface i = JObject [("name",JString (irName i)),("body_a",JString (irBodyA i)),("body_b",JString (irBodyB i))
                          ,("area_mm2",JNumber (irArea i)),("nodes_per_side",num (irNodes i))
                          ,("on_a",wrench (irOnA i)),("on_b",wrench (irOnB i)),("balance_residual",wrench (addW (irOnA i) (irOnB i)))
                          ,("b_relative_to_a_mean_mm",vec (irRelative i)),("largest_relative_mm",JNumber (irLargest i))]
