module Tier.Bonded (bondedTier) where

import Control.Monad (forM_)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Coscad.Json (JValue (..), encode, decode, lookupKey)
import Coscad.Linalg (V3, vadd, vsub, vlen, cross)
import Coscad.Assembly.Instances (loadInstances)
import Coscad.Report (silent, failLines)
import Coscad.Stress.Assembly (calibrate, assemblyProblem, processAssemblyStress)
import Coscad.Stress.Bonded
import Coscad.Stress.Hex20
import Coscad.Stress.Voxel
import Harness
import System.FilePath ((</>))

-- Fixtures in this file are non-empty; pattern-match instead of Prelude.head
-- so -Wx-partial does not fail the CI -Werror build.
the :: String -> [a] -> a
the label xs = case xs of
  x:_ -> x
  [] -> error ("bonded test expected a non-empty " ++ label)

bondedTier :: T -> IO ()
bondedTier t = do
  section "bonded assembly: split beam, interface equilibrium and distinct materials"
  source <- readFile "experiments/bonded/split-cantilever.json"
  case parseBondedProblem source of
    Left err -> failT t "bonded fixture parses" err
    Right p -> do
      case solveBonded p of
        Left err -> failT t "split cantilever solves" err
        Right r -> do
          let a = the "bodies" (bpBodies p); g = bodyGrid a
              cells = Set.fromList [(i,j,k) | i <- [0..9], j <- [0..1], k <- [0..1]]
              whole = g {vgCounts=(10,2,2),vgCells=cells}
              fixed = Set.fromList [k | f <- exteriorFaces whole, faceAxis f==0, faceSign f == -1, (k,_) <- faceNodes f]
              end = [f | f <- exteriorFaces whole, faceAxis f==0, faceSign f==1]
              loads = Map.fromListWith vadd [(k,(0,0,-w/4)) | f <- end, (k,w) <- faceNodes f]
              single = Hex20Problem whole 2000 0.3 fixed loads (bpTolerance p) (bpIterations p)
          case solveHex20 single of
            Left err -> failT t "single beam reference solves" err
            Right reference -> do
              let refNodes = Map.fromList [(x,u) | (_,x,u) <- hrNodes reference]
                  errors = [vlen (vsub u (refNodes Map.! x)) | b <- baBodies r, (_,x,u) <- brNodes b]
                  refCells = Map.fromList [(x,csCentre s) | (_,x,s) <- hrCells reference]
                  stressError = maximum [maximum (zipWith (\u v -> abs (u-v)) (csCentre s) (refCells Map.! x)) | b <- baBodies r, (_,x,s) <- brCells b]
              assertT t "split displacement matches all monolithic nodes" (maximum errors < 1e-9) (show (maximum errors))
              assertT t "split stress matches monolithic cells" (stressError < 1e-7) (show stressError)
              assertT t "split strain energy matches monolithic" (abs (baEnergy r / hrEnergy reference - 1) < 1e-8) (show (baEnergy r,hrEnergy reference))
              assertT t "same reduced degrees of freedom" (baDofs r == hrDofs reference) (show (baDofs r,hrDofs reference))
              closeV t "split support force matches" 1e-8 (wrenchForce (baSupport r)) (hrReaction reference)
              closeV t "split support moment matches" 1e-7 (wrenchMoment (baSupport r)) (hrMoment reference)
          balanced t "global" 1e-7 (baSupport r) (baApplied r)
          let joint = the "interfaces" (baInterfaces r)
          balanced t "interface" 1e-7 (irOnA joint) (irOnB joint)
          closeV t "force transferred to tip" 1e-7 (wrenchForce (irOnB joint)) (0,0,1)
          closeV t "moment transferred to tip about world origin" 1e-7 (wrenchMoment (irOnB joint)) (2,-20,0)
          assertT t "interface patch area and nodes" (irArea joint==16 && irNodes joint==21) (show joint)
          assertT t "body energy sums to assembly" (abs (sum (map brEnergy (baBodies r)) - baEnergy r) < 1e-12) ""
          assertT t "accepted true residual" (baResidual r <= bpTolerance p) (show (baResidual r))
          assertT t "report JSON round trips" (decode (encode (bondedJson p r)) == Right (bondedJson p r)) ""
          -- Translation tests catch frame/origin mistakes in interface moments.
          let shift=(3,-5,7)
              moved b = b {bodyGrid=(bodyGrid b) {vgOrigin=vadd shift (vgOrigin (bodyGrid b))}}
          case solveBonded p {bpBodies=map moved (bpBodies p)} of
            Left err -> failT t "translated assembly" err
            Right movedResult -> do
              closeV t "translation preserves interface force" 1e-8 (wrenchForce (irOnB (the "interfaces" (baInterfaces movedResult)))) (wrenchForce (irOnB joint))
              closeV t "moment translates by r cross F" 1e-7 (wrenchMoment (irOnB (the "interfaces" (baInterfaces movedResult)))) (vadd (wrenchMoment (irOnB joint)) (cross shift (wrenchForce (irOnB joint))))
          case solveBonded p {bpBodies=reverse (bpBodies p)} of
            Left err -> failT t "body order independent" err
            Right reversed -> assertT t "body order preserves energy" (abs (baEnergy reversed / baEnergy r - 1) < 1e-8) ""
      -- External traction at the tie must be subtracted from body residuals,
      -- otherwise the two recovered interface forces fail action/reaction.
      let atTie = bondB (the "bonds" (bpBonds p))
      case solveBonded p {bpLoads=bpLoads p ++ [(atTie,(0,0,-1))]} of
        Left err -> failT t "load on tied patch" err
        Right r -> do
          let joint = the "interfaces" (baInterfaces r)
          balanced t "loaded interface" 1e-7 (irOnA joint) (irOnB joint)
          balanced t "loaded interface global" 1e-7 (baSupport r) (baApplied r)
          closeV t "loaded tip receives two newtons" 1e-7 (wrenchForce (irOnB joint)) (0,0,2)
      failureCases t p
  barText <- readFile "experiments/bonded/two-material-bar.json"
  case parseBondedProblem barText >>= solveBonded of
    Left err -> failT t "two-material axial bar" err
    Right r -> do
      let tip = last (baBodies r)
          tipU = [x | (_, (px,_,_), (x,_,_)) <- brNodes tip, px==20]
          expected = 10/(2000*16) + 10/(1000*16)
      assertT t "two-material bar follows series compliance" (all (\u -> abs (u/expected-1)<1e-8) tipU && not (null tipU)) (show (tipU,expected))
      assertT t "bar energy equals half force times displacement" (abs (baEnergy r/(expected/2)-1)<1e-8) (show (baEnergy r))
      balanced t "two-material interface" 1e-8 (irOnA (the "interfaces" (baInterfaces r))) (irOnB (the "interfaces" (baInterfaces r)))
      forM_ (baBodies r) $ \b -> assertT t (brName b ++ " axial stress is force/area")
        (all (\(_,_,s) -> abs (the "stress components" (csCentre s)-1/16) < 1e-8) (brCells b)) ""

  case parseBondedProblem barText of
    Left err -> failT t "connector fixture parses" err
    Right p -> do
      let half body = body {bodyGrid=g {vgFill=Map.fromSet (const 0.5) (vgCells g)}}
            where g=bodyGrid body
      case (solveBonded p,solveBonded p {bpBodies=map half (bpBodies p)}) of
        (Right full,Right partial) -> do
          assertT t "half fill doubles compliance" (abs (baEnergy partial / baEnergy full - 2)<1e-8) ""
          balanced t "partial-fill reactions" 1e-7 (baSupport partial) (baApplied partial)
        _ -> failT t "partial-fill bar" "reference or sampled solve failed"
      let joint = the "joint" (bpBonds p)
          k = 100
          compliant = Spring (bondName joint) (bondA joint) (bondB joint) (k,k,k)
      case solveBonded p {bpBonds=[compliant]} of
        Left err -> failT t "compliant axial connector solves" err
        Right r -> do
          let openings side = [u | (_, (x,_,_), (u,_,_)) <- brNodes side, x==10]
              a=openings (the "root" (baBodies r)); b=openings (last (baBodies r))
              mean xs = sum xs / fromIntegral (length xs)
          assertT t "mean axial connector opening equals F/k" (abs (mean b - mean a - 1/k)<1e-8) ""
          balanced t "connector reactions" 1e-7 (baSupport r) (baApplied r)
          assertT t "connector contributes stored energy" (baEnergy r > sum (map brEnergy (baBodies r))) ""
  multigridTier t
  mixedTier t
  printedTier t
  calibrationTier t
  couponTier t
  assemblyJsonTier t
  shelfTier t

failureCases :: T -> BondedProblem -> IO ()
failureCases t p = do
  section "bonded assembly: unsupported inputs fail before solving"
  let joint = the "bonds" (bpBonds p); a=bondA joint; b=bondB joint
      modified j = p {bpBonds=[j]}
      err name problem parts = expectErr t name (solveBonded problem) parts []
      changeTip f = p {bpBodies=[the "bodies" (bpBodies p), f (last (bpBodies p))]}
  err "untied tip is floating, even when coincident" p {bpBonds=[]} ["floating","tip"]
  err "no support" p {bpSupports=[]} ["floating"]
  err "empty interface" (modified joint {bondA=a {patchFaces=[]}}) ["empty"]
  err "partial mismatch" (modified joint {bondB=b {patchFaces=take 1 (patchFaces b)}}) ["mismatched"]
  err "gap is not silently tied" (changeTip (\x -> x {bodyGrid=(bodyGrid x) {vgOrigin=(12,0,0)}})) ["mismatched"]
  err "a finer grid that covers less of the interface" (changeTip (\x -> x {bodyGrid=(bodyGrid x) {vgCell=1}})) ["same area"]
  err "misaligned origin" (changeTip (\x -> x {bodyGrid=(bodyGrid x) {vgOrigin=(10.1,0,0)}})) ["aligned"]
  err "overlap" (changeTip (\x -> x {bodyGrid=(bodyGrid x) {vgOrigin=(8,0,0)}})) ["overlap"]
  err "invalid face" (modified joint {bondA=a {patchFaces=[Face (0,0,0) 3 1]}}) ["invalid face"]
  err "interior face" (modified joint {bondA=a {patchFaces=[Face (1,0,0) 0 1]}}) ["non-exterior"]
  err "duplicate face" (modified joint {bondA=a {patchFaces=the "faces" (patchFaces a):patchFaces a}}) ["duplicate faces"]
  err "unknown body" (modified joint {bondA=a {patchBody="missing"}}) ["unknown body"]
  err "duplicate body identity" p {bpBodies=replicate 2 (the "bodies" (bpBodies p))} ["unique"]
  err "duplicate joint" p {bpBonds=[joint,joint]} ["unique"]
  err "shared joint nodes" p {bpBonds=[joint,joint {bondName="other"}]} ["shared interface"]
  err "support on joint" p {bpSupports=[a]} ["attribution"]
  err "out-of-range solid fraction" (changeTip (\x -> x {bodyGrid=(bodyGrid x) {vgFill=Map.singleton (0,0,0) 1.5}})) ["invalid sampled cell fill"]
  err "invalid material" (changeTip (\x -> x {bodyYoung=0})) ["modulus"]
  err "nonfinite load" p {bpLoads=[(fst (the "loads" (bpLoads p)),(0/0,0,0))]} ["finite"]
  err "no load" p {bpLoads=[]} ["free load"]
  err "loads cancel" p {bpLoads=[(fst (the "loads" (bpLoads p)),(0,0,1)),the "loads" (bpLoads p)]} ["free load"]
  -- A fixture this small is solved directly on the coarsest multigrid level,
  -- so the iteration limit is exercised with symmetric Gauss-Seidel.
  err "iteration failure" p {bpIterations=1, bpSolver=SymmetricGaussSeidel} ["did not converge"]
  expectErr t "JSON rejects an unknown solver" (parseSolver (Just (JString "direct"))) ["ssor or amg"] []
  err "invalid tolerance" p {bpTolerance=0/0} ["tolerance"]
  expectErr t "JSON rejects unknown fields" (parseBondedProblem "{\"schema\":\"coscad.bonded-problem/1\",\"typo\":1}") ["unknown"] []
  expectErr t "JSON rejects duplicate fields" (parseBondedProblem "{\"schema\":\"a\",\"schema\":\"b\"}") ["duplicate"] []
  -- Unconnected, separately supported bodies remain independent; touching
  -- geometry is not bonded by proximity.
  let root= the "bodies" (bpBodies p); tip=last (bpBodies p)
      supportTip = Patch "tip" [f | f <- exteriorFaces (bodyGrid tip),faceAxis f==0,faceSign f == -1]
      loadRoot = (Patch "root" (patchFaces a),(0,0,-1))
      separate=p {bpBonds=[],bpSupports=bpSupports p ++ [supportTip],bpLoads=[loadRoot,the "loads" (bpLoads p)]}
  case solveBonded separate of
    Left e -> failT t "separately supported touching bodies" e
    Right r -> do
      assertT t "no implicit ties" (null (baInterfaces r) && baDofs r==3*(Set.size (allNodes (bodyGrid root))+Set.size (allNodes (bodyGrid tip)))) ""
      forM_ (baBodies r) $ \body -> closeV t (brName body ++ " carries only its own load") 1e-7 (wrenchForce (brSupport body)) (0,0,1)

closeV :: T -> String -> Double -> V3 -> V3 -> IO ()
closeV t name tol a b = assertT t name (vlen (vsub a b)<tol) (show (a,b))
balanced :: T -> String -> Double -> Wrench -> Wrench -> IO ()
balanced t name tol a b = do
  closeV t (name ++ " force equilibrium") tol (vadd (wrenchForce a) (wrenchForce b)) (0,0,0)
  closeV t (name ++ " moment equilibrium") tol (vadd (wrenchMoment a) (wrenchMoment b)) (0,0,0)

-- Two separate supports make load sharing depend on component stiffness.
-- These coarse fixtures run in the ordinary suite without Python; the optional
-- reference script checks three refinements against independent elements.
shelfTier :: T -> IO ()
shelfTier t = do
  section "bonded shelf: symmetry and stiffness-dependent load sharing"
  symmetricText <- readFile "experiments/bonded/shelf-symmetric.json"
  softText <- readFile "experiments/bonded/shelf-soft-right.json"
  case do
    p <- parseBondedProblem symmetricText
    q <- parseBondedProblem softText
    a <- solveBonded p
    b <- solveBonded q
    return (p,q,a,b) of
    Left err -> failT t "shelf fixtures solve" err
    Right (p,q,a,b) -> do
      let reaction name r = [wrenchForce (brSupport x) | x <- baBodies r, brName x==name]
          vertical name r = sum [z | (_,_,z) <- reaction name r]
          probe r = [u | body <- baBodies r, brName body=="shelf", (_,x,u) <- brNodes body, x==(6,6,4)]
          magnitude r = maximum [vlen u | u <- probe r]
      forM_ [("symmetric",a),("soft-right",b)] $ \(label,r) -> do
        assertT t (label ++ " has three bodies and two interfaces") (length (baBodies r)==3 && length (baInterfaces r)==2) ""
        balanced t (label ++ " global") 1e-7 (baSupport r) (baApplied r)
        forM_ (baInterfaces r) $ \i -> balanced t (label ++ " " ++ irName i) 1e-7 (irOnA i) (irOnB i)
        assertT t (label ++ " has centre-front probe") (length (probe r)==1) ""
      assertT t "symmetric arms each carry half the vertical force"
        (abs (vertical "left" a-0.5)<1e-8 && abs (vertical "right" a-0.5)<1e-8) (show (reaction "left" a,reaction "right" a))
      assertT t "softening right shifts load to left"
        (vertical "left" b > vertical "left" a + 1e-3 && vertical "right" b < vertical "right" a - 1e-3) (show (reaction "left" b,reaction "right" b))
      assertT t "softening increases displacement and energy"
        (magnitude b > magnitude a && baEnergy b > baEnergy a) ""
      -- Mirror the material assignment while keeping symmetric geometry/load.
      let mirrored = q {bpBodies=[body {bodyYoung=if bodyName body=="left" then 500 else 2000} | body <- bpBodies q]}
      case solveBonded mirrored of
        Left err -> failT t "mirrored stiffness shelf" err
        Right r -> do
          assertT t "mirroring stiffness swaps vertical reactions"
            (abs (vertical "left" r - vertical "right" b)<1e-8 && abs (vertical "right" r - vertical "left" b)<1e-8) ""
          assertT t "mirroring preserves energy" (abs (baEnergy r/baEnergy b-1)<1e-8) ""
      case solveBonded p {bpLoads=[(patch,(2*x,2*y,2*z)) | (patch,(x,y,z)) <- bpLoads p]} of
        Left err -> failT t "shelf doubled load" err
        Right r -> do
          assertT t "linear displacement and quadratic energy scaling"
            (abs (magnitude r/magnitude a-2)<1e-8 && abs (baEnergy r/baEnergy a-4)<1e-8) ""
          assertT t "doubled load doubles reaction" (abs (vertical "left" r-1)<1e-8) ""

-- Two beams large enough for multigrid to build real levels (the small
-- fixtures above are solved directly on the coarsest level), end to end with
-- different moduli: once tied, once joined by springs. Multigrid must be
-- what solved it, and must agree with symmetric Gauss-Seidel.
multigridTier :: T -> IO ()
multigridTier t = do
  section "bonded assembly: multigrid agrees with symmetric Gauss-Seidel"
  let counts = (10,5,5)
      cells = Set.fromList [(i,j,k) | i <- [0..9], j <- [0..4], k <- [0..4]]
      grid x = VoxelGrid (x,0,0) 1 counts cells Map.empty
      root = Body "root" (grid 0) 2000 0.3
      tip = Body "tip" (grid 10) 700 0.35
      end body sign = Patch (bodyName body) [f | f <- exteriorFaces (bodyGrid body), faceAxis f == 0, faceSign f == sign]
      problem bond = BondedProblem [root,tip] [bond] [end root (-1)] [(end tip 1,(0.2,0,-1))] 1e-9 20000 Multigrid [] [] []
      named q r = case bondedJson q r of
        JObject fields -> case lookup "solver" fields of
          Just (JObject solver) -> lookup "preconditioner" solver
          _ -> Nothing
        _ -> Nothing
      moves r = Map.fromList [((brName b,k),u) | b <- baBodies r, (k,_,u) <- brNodes b]
      compare' name p = case (solveBonded p, solveBonded p {bpSolver=SymmetricGaussSeidel}) of
        (Right m, Right g) -> do
          let reference = moves g
              largest = maximum (map vlen (Map.elems reference))
              worst = maximum [vlen (vsub u (reference Map.! k)) | (k,u) <- Map.toList (moves m)]
          assertT t (name ++ ": multigrid solved it") (baFallback m == Nothing && baFallback g == Nothing) (show (baFallback m))
          assertT t (name ++ ": report names the preconditioner")
            (named p m == Just (JString "multigrid") && named p {bpSolver=SymmetricGaussSeidel} g == Just (JString "gauss-seidel")) ""
          assertT t (name ++ ": displacements agree") (worst <= 1e-6 * largest) (show (worst,largest))
          assertT t (name ++ ": energy agrees") (abs (baEnergy m / baEnergy g - 1) < 1e-7) (show (baEnergy m,baEnergy g))
          assertT t (name ++ ": fewer iterations") (baIterations m < baIterations g) (show (baIterations m,baIterations g))
          balanced t (name ++ " multigrid") 1e-6 (baSupport m) (baApplied m)
        (Left err, _) -> failT t (name ++ ": multigrid solve") err
        (_, Left err) -> failT t (name ++ ": Gauss-Seidel solve") err
  compare' "tied beams" (problem (Bond "joint" (end root 1) (end tip (-1))))
  compare' "sprung beams" (problem (Spring "joint" (end root 1) (end tip (-1)) (4000,4000,4000)))

-- A box of cells: origin, cell size, counts.
box :: V3 -> Double -> (Int,Int,Int) -> VoxelGrid
box origin h counts@(nx,ny,nz) = VoxelGrid origin h counts (Set.fromList [(i,j,k) | i <- [0..nx-1], j <- [0..ny-1], k <- [0..nz-1]]) Map.empty

endOf :: Body -> Int -> Patch
endOf body sign = Patch (bodyName body) [f | f <- exteriorFaces (bodyGrid body), faceAxis f == 0, faceSign f == sign]

probeOf :: String -> BondedResult -> V3
probeOf name r = maybe (0,0,0) id (lookup name (baProbes r))

-- Bodies with different cell sizes: an 8 x 4 x 4 mm root in 2 mm cells joined
-- end to end to an 8 x 4 x 4 mm tip in 1 mm cells.
mixedTier :: T -> IO ()
mixedTier t = do
  section "bonded assembly: bodies with different cell sizes"
  let young = 2000
      root nu = Body "root" (box (0,0,0) 2 (4,2,2)) young nu
      tip nu = Body "tip" (box (8,0,0) 1 (8,4,4)) young nu
      fineRoot nu = Body "root" (box (0,0,0) 1 (8,4,4)) young nu
      problem a b bond load = BondedProblem [a,b] [bond] [endOf a (-1)] [(endOf b 1,load)] 1e-10 20000 Multigrid [] [] [("end",endOf b 1)]
      tie a b = Bond "joint" (endOf a 1) (endOf b (-1))
  -- A uniform pull with no Poisson effect is a linear field, which both
  -- element sizes and the tie between them represent exactly: F L / (E A).
  case solveBonded (problem (root 0) (tip 0) (tie (root 0) (tip 0)) (16,0,0)) of
    Left err -> failT t "mixed sizes: uniform pull" err
    Right r -> do
      let (ux,uy,uz) = probeOf "end" r; expected = 16*16/(young*16)
      assertT t "mixed sizes: a uniform pull is exact across the tie" (abs (ux/expected-1) < 1e-7 && abs uy < 1e-9 && abs uz < 1e-9) (show (ux,uy,uz,expected))
      assertT t "mixed sizes: the coarse side is the first body" (map irBodyA (baInterfaces r) == ["root"]) ""
      balanced t "mixed sizes pull" 1e-7 (baSupport r) (baApplied r)
      forM_ (baInterfaces r) $ \i -> balanced t "mixed sizes interface" 1e-7 (irOnA i) (irOnB i)
  -- Bending: the mixed model lies between nothing and the all-fine model, close to it.
  case (solveBonded (problem (root 0.3) (tip 0.3) (tie (root 0.3) (tip 0.3)) (0,0,-1)), solveBonded (problem (fineRoot 0.3) (tip 0.3) (tie (fineRoot 0.3) (tip 0.3)) (0,0,-1))) of
    (Right mixed, Right fine) -> do
      let (_,_,a) = probeOf "end" mixed; (_,_,b) = probeOf "end" fine
      assertT t "mixed sizes: bending within 2% of the all-fine model, and no softer" (a/b > 0.98 && a/b <= 1.0000001) (show (a,b))
      assertT t "mixed sizes: fewer unknowns than all-fine" (baDofs mixed < baDofs fine) (show (baDofs mixed,baDofs fine))
      assertT t "mixed sizes: multigrid solved it" (baFallback mixed == Nothing) (show (baFallback mixed))
      balanced t "mixed sizes bending" 1e-6 (baSupport mixed) (baApplied mixed)
    (Left err,_) -> failT t "mixed sizes: bending" err
    (_,Left err) -> failT t "all-fine reference" err
  -- A spring across the two sizes: the joint's mean stretch is F / k.
  case solveBonded (problem (root 0) (tip 0) (Spring "joint" (endOf (root 0) 1) (endOf (tip 0) (-1)) (500,500,500)) (16,0,0)) of
    Left err -> failT t "mixed sizes: spring" err
    Right r -> do
      let (ux,_,_) = probeOf "end" r; bars = 16*16/(young*16)
      forM_ (baInterfaces r) $ \i -> do
        let (dx,_,_) = irRelative i
        assertT t "mixed sizes: spring stretch is force over stiffness, B relative to A" (abs (dx/(16/500)-1) < 1e-7) (show dx)
        assertT t "mixed sizes: largest stretch is at least the mean" (irLargest i >= dx*(1-1e-9)) (show (irLargest i,dx))
      assertT t "mixed sizes: the end moves by the bars' stretch plus the spring's, within 2%" (abs (ux/(bars+16/500)-1) < 0.02) (show (ux,bars+16/500))
  -- Refusals.
  let incompatibleTip = Body "tip" (box (8,0,0) 1.5 (4,2,2)) young 0.3
      shifted = Body "tip" (box (8,1,0) 1 (8,4,4)) young 0.3
      small = Body "tip" (box (8,0,0) 1 (8,2,4)) young 0.3
  expectErr t "a cell size that is not a multiple is refused" (solveBonded (problem (root 0.3) incompatibleTip (tie (root 0.3) incompatibleTip) (0,0,-1))) ["whole multiple"] []
  expectErr t "sides that do not cover the same area are refused" (solveBonded (problem (root 0.3) small (tie (root 0.3) small) (0,0,-1))) ["same area"] []
  expectErr t "a finer side that straddles the coarser faces' area is refused" (solveBonded (problem (root 0.3) shifted (tie (root 0.3) shifted) (0,0,-1))) ["same area"] []
  let inside = Body "tip" (box (6,0,0) 1 (8,4,4)) young 0.3
  expectErr t "overlap is found across different cell sizes" (solveBonded (problem (root 0.3) inside (tie (root 0.3) inside) (0,0,-1))) ["overlap"] []

-- Walls and infill.
printedTier :: T -> IO ()
printedTier t = do
  section "bonded assembly: printed walls and infill"
  let grid = box (0,0,0) 1 (8,4,4)
      walls shell = printedFractions (Printed shell 0.2 0.04) grid
      at shell c = Map.findWithDefault (-1) c (walls shell)
  assertT t "a one-cell shell: outer cells solid, the 6 x 2 x 2 core infill"
    (sum (Map.elems (walls 1)) == 104 && at 1 (1,1,1) == 0 && at 1 (0,1,1) == 1 && at 1 (3,0,2) == 1) (show (sum (Map.elems (walls 1))))
  assertT t "half a cell of shell: a face cell is half wall, an edge cell three quarters, a corner seven eighths, the core none"
    (at 0.5 (3,0,1) == 0.5 && at 0.5 (3,0,0) == 0.75 && at 0.5 (0,0,0) == 0.875 && at 0.5 (3,1,1) == 0) (show (at 0.5 (3,0,1),at 0.5 (3,0,0),at 0.5 (0,0,0)))
  -- (3,1,2) is one cell in from the y = 0 face and one in from the top: half
  -- covered along each of those axes, so 1 - (1/2)(1/2).
  assertT t "a shell and a half: a cell one in from two faces is three quarters wall" (at 1.5 (3,1,2) == 0.75 && at 1.5 (3,0,2) == 1) (show (at 1.5 (3,1,2)))
  assertT t "a shell thicker than the part is all wall" (all (== 1) (Map.elems (walls 10))) ""
  let body = Body "bar" grid 2000 0.3
      base = BondedProblem [body] [] [endOf body (-1)] [(endOf body 1,(0,0,-1))] 1e-10 20000 Multigrid [] [] [("end",endOf body 1)]
      sag q = fmap (\r -> let (_,_,z) = probeOf "end" r in z) (solveBonded q)
      printedAs shell rho phi = base {bpPrinted=[("bar",Printed shell rho phi)]}
  case (sag base, sag (printedAs 10 0.2 0.04), sag (printedAs 1 0.2 1), sag (printedAs 1 0.2 0.04), sag (printedAs 1 0.2 0.5)) of
    (Right solid, Right allWall, Right stiffCore, Right weakCore, Right halfCore) -> do
      assertT t "all wall equals solid" (abs (allWall/solid-1) < 1e-9) (show (allWall,solid))
      assertT t "infill as stiff as the solid equals solid" (abs (stiffCore/solid-1) < 1e-9) (show (stiffCore,solid))
      -- Bending stiffness of a 4 x 4 section with a 2 x 2 core of 4% stiffness:
      -- I = 4^4/12 - 0.96 * 2^4/12, a ratio of 1.0638 to solid. Shear through
      -- the weak core adds to it, so the sag is more than that and well under double.
      assertT t "a weak core sags more than the bending ratio alone and less than twice solid"
        (weakCore/solid > 1.0638 && weakCore/solid < 2) (show (weakCore/solid))
      assertT t "a stiffer core sags less" (abs halfCore < abs weakCore && abs halfCore > abs solid) (show (halfCore,weakCore,solid))
    other -> failT t "printed bar solves" (show (either id (const "") (case other of (a,_,_,_,_) -> a)))
  -- Weight: walls at full density, the core at the infill's.
  let heavy = (printedAs 1 0.2 0.04) {bpLoads=[], bpBodyForces=[("bar",(0,0,-1e-3))]}
  case solveBonded heavy of
    Left err -> failT t "printed weight" err
    Right r -> do
      let (_,_,fz) = wrenchForce (baSupport r)
      assertT t "a printed body weighs its walls plus its infill" (abs (fz/((104+24*0.2)*1e-3)-1) < 1e-8) (show fz)
      assertT t "the result carries each cell's stiffness fraction"
        ([Map.lookup (1,1,1) (brStiffness b) | b <- baBodies r] == [Just 0.04] && [Map.lookup (0,0,0) (brStiffness b) | b <- baBodies r] == [Just 1]
         && encode (bondedJson heavy r) `contains` "\"stiffness_fraction\"") ""
  expectErr t "a zero shell is refused" (solveBonded (printedAs 0 0.2 0.04)) ["shell"] []
  expectErr t "an infill density above one is refused" (solveBonded (printedAs 1 1.2 0.04)) ["fractions"] []
  expectErr t "printed settings for an unknown body are refused" (solveBonded base {bpPrinted=[("ghost",Printed 1 0.2 0.04)]}) ["unknown body"] []
  where contains text part = any (\k -> take (length part) (drop k text) == part) [0..length text - length part]

-- Fitting a joint to a measured deflection recovers the stiffness that made it.
calibrationTier :: T -> IO ()
calibrationTier t = do
  section "bonded assembly: joint calibration and probes"
  let root = Body "root" (box (0,0,0) 1 (6,3,3)) 2000 0.3
      tip = Body "tip" (box (6,0,0) 1 (6,3,3)) 2000 0.3
      problem k = BondedProblem [root,tip] [Spring "joint" (endOf root 1) (endOf tip (-1)) (k,k,k)] [endOf root (-1)] [(endOf tip 1,(0,0,-1))] 1e-11 20000 Multigrid [] [] [("end",endOf tip 1)]
      request target = JObject [("bond",JString "joint"),("probe",JString "end"),("axis",JString "z"),("target_mm",JNumber target)]
  case solveBonded (problem 900) of
    Left err -> failT t "calibration reference" err
    Right truth -> do
      let (_,_,measured) = probeOf "end" truth
      case calibrate StandardBudget (problem 300) (request measured) of
        Left err -> failT t "calibration" err
        Right (fitted,r,report) -> do
          let ks = [k | Spring _ _ _ (k,_,_) <- bpBonds fitted]
              (_,_,reached) = probeOf "end" r
          assertT t "the fit recovers the stiffness behind the measurement" (all (\k -> abs (k/900-1) < 1e-4) ks && not (null ks)) (show ks)
          assertT t "the fitted model reproduces the measurement" (abs (reached/measured-1) < 1e-6) (show (reached,measured))
          assertT t "the calibration report states the fitted stiffness" (case report of
            JObject fields -> all (`elem` map fst fields) ["stiffness_n_mm","stiffness_n_mm3","scale_from_start","solves"]
            _ -> False) ""
      case solveBonded (problem 900) {bpBonds=[Bond "joint" (endOf root 1) (endOf tip (-1))]} of
        Left err -> failT t "rigid reference" err
        Right rigid -> do
          let (_,_,stiffest) = probeOf "end" rigid
          expectErr t "a measurement stiffer than a rigid joint is refused" (calibrate StandardBudget (problem 300) (request (stiffest*0.9))) ["stiffer than a rigid joint"] []
  expectErr t "calibrating a joint that is not a spring is refused" (calibrate StandardBudget (problem 300) {bpBonds=[Bond "joint" (endOf root 1) (endOf tip (-1))]} (request (-0.1))) ["no spring joint"] []
  expectErr t "calibrating against an unknown probe is refused" (calibrate StandardBudget (problem 300) (JObject [("bond",JString "joint"),("probe",JString "nowhere"),("axis",JString "z"),("target_mm",JNumber (-0.1))])) ["no probe"] []

-- The two photos are of a single setup. This is a fit and a numerical
-- regression, not independent physical validation.
couponTier :: T -> IO ()
couponTier t = do
  section "PLA coupon: bending only, assumed 301 g"
  snap <- loadInstances silent "models/coupon-bending-test/coupon-fea.assemble"
  config <- decode <$> readFile "experiments/bonded/coupon-pla-fit.json"
  case (snap,config) of
    (Left e,_) -> failT t "load coupon" (unlines (failLines e))
    (Right snapshot,Right cfg@(JObject fields)) | Just req <- lookup "calibrate" fields -> do
      prepared <- assemblyProblem snapshot cfg
      case prepared of
        Left e -> failT t "prepare coupon" e
        Right problem -> do
          let fit = calibrate StandardBudget problem
          case fit req of
            Right (q,_,report) -> do
              let e = bodyYoung (the "coupon" (bpBodies q))
              putStrLn (encode report)
              assertT t "coupon falls in the photographed range" (e > 3100 && e < 3350) (show e)
            Left e -> failT t "fit coupon" e
          let edit key v = case req of
                JObject xs -> JObject ((key,v):filter ((/=key).fst) xs)
                _ -> req
          expectErr t "no unbounded modulus" (fit (edit "uncertainty_mm" (JNumber 2))) ["uncertainty"] []
          expectErr t "no missing probe" (fit (edit "probes" (JArray [JString "missing"]))) ["probe"] []
    _ -> failT t "read coupon fit request" "invalid fixture"

-- End-to-end tests through coscad.assembly-sampled/1 JSON files and processAssemblyStress:
-- multi-size bonded meshes, printed shell/infill, gravity_g, per-area stiffness_n_mm3,
-- spring calibration, and schema/input refusals.
assemblyJsonTier :: T -> IO ()
assemblyJsonTier t = do
  section "bonded assembly: end-to-end sampled JSON, printed shell, per-area springs and calibration"
  dir <- tempDir "bonded-json"
  let rootF = dir </> "root.coscad"
      tipF = dir </> "tip.coscad"
      asmF = dir </> "bars.assemble"
  writeFile rootF "main = box 8 4 4 |> move 4 2 2\n"
  writeFile tipF "main = box 8 4 4 |> move 12 2 2\n"
  writeFile asmF "root \8592 root.coscad \215\49\ntip \8592 tip.coscad \215\49\nfixed root 0 0 0 0 0 0\nfixed tip 0 0 0 0 0 0\n"
  let reg inst ax side plane (x0,y0,z0) (x1,y1,z1) = JObject
        [ ("instance", JString inst), ("axis", JString ax), ("side", JNumber side)
        , ("plane_mm", JNumber plane)
        , ("bounds_mm", JArray [JArray (map JNumber [x0,y0,z0]), JArray (map JNumber [x1,y1,z1])]) ]
      sup = reg "root" "x" (-1) 0 (0,0,0) (0,4,4)
      tieA = reg "root" "x" 1 8 (8,0,0) (8,4,4)
      tieB = reg "tip" "x" (-1) 8 (8,0,0) (8,4,4)
      endTip = reg "tip" "x" 1 16 (16,0,0) (16,4,4)
      probe = JObject [("name", JString "end"), ("region", endTip)]
      bodyObj inst h extra = JObject ([("instance", JString inst), ("young_mpa", JNumber 2000), ("poisson", JNumber 0.3), ("cell_mm", JNumber h)] ++ extra)
      baseCfg bodies bonds loads extra = JObject
        ([ ("schema", JString "coscad.assembly-sampled/1")
         , ("cell_mm", JNumber 2)
         , ("bodies", JArray bodies)
         , ("supports", JArray [sup])
         , ("loads", JArray loads)
         , ("bonds", JArray bonds)
         , ("probes", JArray [probe])
         ] ++ extra)
      printedSpec = JObject
        [ ("shell_mm", JNumber 1), ("infill_density", JNumber 0.2)
        , ("infill_stiffness_fraction", JNumber 0.04), ("source", JString "unit test") ]
      runReport label cfg = do
        let specF = dir </> (label ++ ".json")
            outF = dir </> (label ++ "_out.json")
        writeFile specF (encode cfg)
        res <- processAssemblyStress silent asmF specF (Just outF)
        case res of
          Left e -> pure (Left (unlines (failLines e)))
          Right () -> decode <$> readFile outF
      probeZ report = case lookupKey "result" report >>= lookupKey "probes" of
        Just (JArray ps) -> case [p | p <- ps, lookupKey "name" p == Just (JString "end")] of
          p : _ -> case lookupKey "mean_displacement_mm" p of
            Just (JArray [_, _, JNumber z]) -> Just z
            _ -> Nothing
          [] -> Nothing
        _ -> Nothing
  -- 1. Multi-size (2 mm root + 1 mm tip) + printed shell/infill + gravity_g + probes.
  let printedCfg = baseCfg
        [ bodyObj "root" 2 [("density_g_cm3", JNumber 1.2), ("printed", printedSpec)]
        , bodyObj "tip" 1 [("density_g_cm3", JNumber 1.2)] ]
        [ JObject [("name", JString "joint"), ("a", tieA), ("b", tieB)] ]
        [ JObject [("region", endTip), ("force_n", JArray [JNumber 0, JNumber 0, JNumber (-1)])] ]
        [ ("gravity_g", JArray [JNumber 0, JNumber 0, JNumber (-1)]) ]
  r1 <- runReport "mixed_printed" printedCfg
  case r1 of
    Left err -> failT t "assembly JSON: mixed-size printed + gravity solves" err
    Right rep -> do
      assertT t "assembly JSON: output schema is assembly-stress/1" (lookupKey "schema" rep == Just (JString "coscad.assembly-stress/1")) (show (lookupKey "schema" rep))
      assertT t "assembly JSON: end probe deflects downward" (maybe False (< (-1e-4)) (probeZ rep)) (show (probeZ rep))
      -- The 8x4x4 root has a 6x2x2 core. The shell fills 7/8 of
      -- each end cell and 3/4 of each inner cell. Infill adds 4% of
      -- the remaining stiffness and 20% of the remaining mass.
      let result = lookupKey "result" rep
          checkGrid name h expected = do
            JArray bs <- result >>= lookupKey "bodies"
            [body] <- pure [b | b <- bs, lookupKey "name" b == Just (JString name)]
            JNumber actual <- lookupKey "cell_mm" body
            JArray cells <- lookupKey "cells" body
            stiffness <- mapM (lookupKey "stiffness_fraction") cells
            let matches (JNumber x) y = abs (x-y) < 1e-9
                matches _ _ = False
            pure (actual == h && length cells == sum (map snd expected)
                  && all (\(k,n) -> length (filter (\v -> matches v k) stiffness) == n) expected)
          zForce key = do
            JArray [_,_,JNumber z] <- result >>= lookupKey key >>= lookupKey "force_n"
            pure z
          force = 1 + (128 - 24 + 0.2*24 + 128) * 1.2e-6 * 9.80665
      assertT t "assembly JSON: 2 mm root has the expected shell fractions"
        (checkGrid "root" 2 [(0.88,8),(0.76,8)] == Just True) "expected eight end and eight inner cells"
      assertT t "assembly JSON: 1 mm tip is fully solid"
        (checkGrid "tip" 1 [(1,128)] == Just True) "expected 128 solid cells"
      forM_ [("applied",-force),("support",force)] $ \(key,want) ->
        assertT t ("assembly JSON: " ++ key ++ " includes printed weight")
          (maybe False (\z -> abs (z-want) < 1e-7) (zForce key)) (show (zForce key,want))
  -- 2. Per-area stiffness_n_mm3 reference solve -> spring calibration recovers 3x scale.
  let springBond n s = JObject
        [ ("name", JString "joint"), ("a", tieA), ("b", tieB)
        , ("stiffness_n_mm3", JObject [("normal", JNumber n), ("shear", JNumber s)])
        , ("stiffness_source", JString "unit test") ]
      twoBars = [bodyObj "root" 2 [], bodyObj "tip" 1 []]
      tipLoad = [JObject [("region", endTip), ("force_n", JArray [JNumber 0, JNumber 0, JNumber (-1)])]]
  rTruth <- runReport "spring_truth" (baseCfg twoBars [springBond 60 30] tipLoad [])
  case rTruth >>= maybe (Left "missing probe z") Right . probeZ of
    Left err -> failT t "assembly JSON: per-area spring truth solves" err
    Right targetZ -> do
      let calReq = JObject [("bond", JString "joint"), ("probe", JString "end"), ("axis", JString "z"), ("target_mm", JNumber targetZ)]
      rCal <- runReport "spring_cal" (baseCfg twoBars [springBond 20 10] tipLoad [("calibrate", calReq)])
      case rCal of
        Left err -> failT t "assembly JSON: end-to-end spring calibration solves" err
        Right rep -> case lookupKey "calibration" rep of
          Just cal -> do
            let sc = case lookupKey "scale_from_start" cal of Just (JNumber x) -> x; _ -> 0
                reached = case lookupKey "reached_mm" cal of Just (JNumber x) -> x; _ -> 0
                ks = case lookupKey "stiffness_n_mm3" cal of Just (JArray [JNumber a, JNumber b, JNumber c]) -> [a,b,c]; _ -> []
            assertT t "assembly JSON: spring calibration recovers 3x scale" (abs (sc / 3 - 1) < 1e-4) (show sc)
            assertT t "assembly JSON: spring calibration recovers per-area [60,30,30]" (length ks == 3 && all (< 1e-3) (zipWith (\a b -> abs (a/b - 1)) ks [60,30,30])) (show ks)
            assertT t "assembly JSON: spring calibration matches target_mm" (abs (reached / targetZ - 1) < 1e-5) (show (reached, targetZ))
          Nothing -> failT t "assembly JSON: calibration section present" "missing calibration"
  -- 3. Schema and physics refusals through assemblyProblem / processAssemblyStress.
  snapE <- loadInstances silent asmF
  case snapE of
    Left e -> failT t "assembly JSON: load snapshot for refusals" (unlines (failLines e))
    Right snap -> do
      let refuse label cfg needles = do
            res <- assemblyProblem snap cfg
            expectErr t ("assembly JSON: " ++ label) res needles []
      refuse "rejects both stiffness_n_mm and stiffness_n_mm3"
        (baseCfg twoBars [JObject [("name", JString "joint"), ("a", tieA), ("b", tieB), ("stiffness_n_mm", JArray [JNumber 10, JNumber 10, JNumber 10]), ("stiffness_n_mm3", JObject [("normal", JNumber 10), ("shear", JNumber 10)])]] tipLoad [])
        ["not both"]
      refuse "rejects non-multiple per-body cell_mm"
        (baseCfg [bodyObj "root" 2 [], bodyObj "tip" 1.5 []] [] tipLoad [])
        ["whole multiple"]
      refuse "rejects gravity_g without density_g_cm3"
        (baseCfg twoBars [] tipLoad [("gravity_g", JArray [JNumber 0, JNumber 0, JNumber (-1)])])
        ["density_g_cm3"]
      refuse "rejects printed with zero shell_mm"
        (baseCfg [bodyObj "root" 2 [("printed", JObject [("shell_mm", JNumber 0), ("infill_density", JNumber 0.2)])], bodyObj "tip" 1 []] [] tipLoad [])
        ["shell_mm"]
      let badYoung = JObject [("fit", JString "young_mpa"), ("probes", JArray [JString "end"]), ("axis", JString "z"), ("target_mm", JNumber (-0.01)), ("uncertainty_mm", JNumber 0.001)]
      rBad <- runReport "bad_young" (baseCfg twoBars [JObject [("name", JString "joint"), ("a", tieA), ("b", tieB)]] tipLoad [("calibrate", badYoung)])
      expectErr t "assembly JSON: rejects young_mpa fit on multi-body assembly" rBad ["homogeneous solid body"] []
