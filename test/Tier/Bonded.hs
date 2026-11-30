module Tier.Bonded (bondedTier) where

import Control.Monad (forM_)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Coscad.Json (JValue (..), encode, decode)
import Coscad.Linalg (V3, vadd, vsub, vlen, cross)
import Coscad.Stress.Bonded
import Coscad.Stress.Hex20
import Coscad.Stress.Voxel
import Harness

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
  err "nonmatching grid" (changeTip (\x -> x {bodyGrid=(bodyGrid x) {vgCell=1}})) ["same cell size"]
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
      problem bond = BondedProblem [root,tip] [bond] [end root (-1)] [(end tip 1,(0.2,0,-1))] 1e-9 20000 Multigrid []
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
