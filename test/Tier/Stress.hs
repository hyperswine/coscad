-- | `coscad stress`: directive parsing, the Hex20 element, voxel meshing,
-- region selection and the command end to end on small fixtures.
module Tier.Stress (stressTier) where

import Coscad.Backend (nativeMesh, nativeCSGMesh)
import Coscad.Geometry (resolve)
import Coscad.Json (JValue (..), lookupKey, asNumber, asString)
import Coscad.Parser (parseProgramFull)
import Coscad.Report (Failure (..), silent)
import Coscad.Shape (Shape (..))
import Coscad.Stress.Command (processStress, processStressView)
import Coscad.Stress.Hex20
import Coscad.Stress.Material (materialNamed, materialTable, matName)
import Coscad.Stress.Part
import Coscad.Stress.Sparse (csrFromRows, csrLeading, matApply, ssorPreconditioner, pcgRun, vecFromList)
import Coscad.Directive
import Coscad.Stress.Voxel
import Data.Array.Unboxed ((!))
import Control.Exception (try, IOException)
import Control.Monad (forM_)
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Harness
import System.Directory (doesFileExist, createDirectory, listDirectory)
import System.FilePath ((</>))

stressTier :: T -> IO ()
stressTier t = do
  expansionTests t
  section "stress: directives"
  let prog body = parseProgramFull "<stress>" ("main = box 10 10 10 |> datum tip top 0 0 0\n" ++ body)
  case prog "support bot\nload @tip 0 0 -5\nload top 1 0 0\nsupport @tip lft\nstress material=petg safety=3 cell=0.5\n" of
    Left err -> failT t "directives parse" err
    Right (_, _, a, _) -> do
      assertT t "two supports" (aSupports a == [AtBox (0,0,-1), AtDatumFace "tip" (-1,0,0)]) (show (aSupports a))
      assertT t "two loads" (aLoads a == [(AtDatum "tip", Force (0,0,-5)), (AtBox (0,0,1), Force (1,0,0))]) (show (aLoads a))
      assertT t "settings in order" (aSettings a == [("material","petg"),("safety","3"),("cell","0.5")]) (show (aSettings a))
      case setupFrom a of
        Left err -> failT t "setup" err
        Right s -> assertT t "setup values" (matName (suMaterial s) == "petg" && suSafety s == 3 && suCell s == Just 0.5) (show s)
  expectErr t "corner is not a face" (prog "support top+rt\n") ["not a face anchor"] []
  expectErr t "zero load" (prog "load top 0 0 0\n") ["nonzero force"] []
  expectErr t "unknown setting" (prog "stress colour=red\n") ["unknown stress setting"] []
  case prog "support = box 1 1 1\nload = box 2 2 2\n" of
    Left err -> failT t "definitions named support/load still parse" err
    Right (_, _, a, _) -> assertT t "no directives from definitions" (a == emptyAnalysis) (show a)
  case prog "support bot\nstress cell=1\nload top 0 0 -1\ncase push\nload @tip 0 0 -5\ncase pull\nload @tip 0 0 5\nload top 1 0 0\n" of
    Left err -> failT t "load cases parse" err
    Right (_, _, a, _) -> do
      assertT t "loads before the first case are shared" (aLoads a == [(AtBox (0,0,1), Force (0,0,-1))]) (show (aLoads a))
      assertT t "each case keeps its own loads, in order"
        (aCases a == [("push", [(AtDatum "tip", Force (0,0,-5))]), ("pull", [(AtDatum "tip", Force (0,0,5)), (AtBox (0,0,1), Force (1,0,0))])]) (show (aCases a))
      assertT t "a settings line may be followed by other lines" (aSettings a == [("cell","1")]) (show (aSettings a))
  expectErr t "support after a case" (prog "case push\nload top 0 0 -1\nsupport bot\n") ["support line follows `case push`"] []
  expectErr t "duplicate case name" (prog "support bot\ncase a\nload top 0 0 -1\ncase a\nload top 0 0 1\n") ["'a' is declared twice"] []
  case prog "case = box 1 1 1\n" of
    Left err -> failT t "a definition named case still parses" err
    Right (_, _, a, _) -> assertT t "no case from a definition" (a == emptyAnalysis) (show a)
  expectErr t "unknown material" (setupFrom emptyAnalysis { aSettings = [("material","unobtainium")] }) ["unknown material"] []
  assertT t "solver=ssor selects symmetric Gauss-Seidel" (fmap suSolver (setupFrom emptyAnalysis { aSettings = [("solver","ssor")] }) == Right SymmetricGaussSeidel) ""
  assertT t "solver=amg selects multigrid" (fmap suSolver (setupFrom emptyAnalysis { aSettings = [("solver","amg")] }) == Right Multigrid) ""
  assertT t "the default solver is multigrid" (fmap suSolver (setupFrom emptyAnalysis) == Right Multigrid) ""
  expectErr t "unknown solver" (setupFrom emptyAnalysis { aSettings = [("solver","magic")] }) ["solver= must be ssor or amg"] []
  expectErr t "safety range" (setupFrom emptyAnalysis { aSettings = [("safety","0.5")] }) ["safety="] []
  assertT t "material table names are unique" (length (Set.toList (Set.fromList (map matName materialTable))) == length materialTable) ""
  assertT t "pla lookup is case-insensitive" (either (const False) ((== "pla") . matName) (materialNamed "PLA")) ""

  section "stress: Hex20 element"
  let ke = elementStiffness 2000 0.3 1.5
      rigid d = [ if i == d then 1 else 0 | _ <- [0..19 :: Int], i <- [0..2 :: Int] ]
      row r = [ ke ! (r*60 + c) | c <- [0..59] ]
      zeroForce u = maximum [ abs (sum (zipWith (*) (row r) u)) | r <- [0..59] ]
  assertT t "translations carry no force" (maximum [ zeroForce (rigid d) | d <- [0..2] ] < 1e-9) ""
  let sym = maximum [ abs (ke ! (r*60+c) - ke ! (c*60+r)) | r <- [0..59], c <- [0..59] ]
  assertT t "element matrix is symmetric" (sym < 1e-9) (show sym)
  -- patch test: a 2x2x2 block under uniform axial traction shows uniform stress
  let block = either error id (nativeMesh (resolve (Rectangle 2 2 2)))
  case voxelize 1 block of
    Left err -> failT t "voxelize block" err
    Right grid -> do
      assertT t "block has eight cells" (voxelCount grid == 8) (show (voxelCount grid))
      let faces = exteriorFaces grid
          atX0 = [f | f@(Face (i,_,_) 0 (-1)) <- faces, i == 0]
          atX1 = [f | f@(Face (i,_,_) 0 1) <- faces, i == 1]
          clamped = Set.fromList [k | f <- atX0, (k,_) <- faceNodes f]
          loads = Map.fromListWith (\(a,b,c) (d,e,g) -> (a+d,b+e,c+g)) [ (k, (w/4, 0, 0)) | f <- atX1, (k,w) <- faceNodes f ]
      case solveHex20 (Hex20Problem grid 1000 0 clamped loads 1e-10 1000) of
        Left err -> failT t "patch solve" err
        Right r -> do
          let sxx = [ x | (_,_,s) <- hrCells r, (x:_) <- [csCentre s] ]
              peaks = [ csPeakVonMises s | (_,_,s) <- hrCells r ]
          assertT t "uniform stress 0.25 MPa in every cell" (all (\v -> abs (v - 0.25) < 1e-9) sxx) (show sxx)
          assertT t "Gauss peaks equal the centre value" (all (\v -> abs (v - 0.25) < 1e-9) peaks) (show peaks)
          assertT t "reaction balances the load" (let (x,_,_) = hrReaction r in abs (x + 1) < 1e-9) (show (hrReaction r))
  -- cantilever against the beam formula, within the 3D elasticity margin
  let beam = either error id (nativeMesh (resolve (Rectangle 20 4 4)))
  case voxelize 2 beam of
    Left err -> failT t "voxelize beam" err
    Right grid -> do
      let faces = exteriorFaces grid
          atX0 = [f | f@(Face (i,_,_) 0 (-1)) <- faces, i == 0]
          atX1 = [f | f@(Face (i,_,_) 0 1) <- faces, i == 9]
          clamped = Set.fromList [k | f <- atX0, (k,_) <- faceNodes f]
          loads = Map.fromListWith (\(a,b,c) (d,e,g) -> (a+d,b+e,c+g)) [ (k, (0, 0, -w/4)) | f <- atX1, (k,w) <- faceNodes f ]
      case solveHex20 (Hex20Problem grid 2000 0.3 clamped loads 1e-9 5000) of
        Left err -> failT t "cantilever solve" err
        Right r -> do
          let tip = maximum [ negate z | (_, (x,_,_), (_,_,z)) <- hrNodes r, x > 19.9 ]
              theory = 20^(3::Int) / (3*2000*(4*4^(3::Int)/12))
          assertT t "cantilever tip within 3% of PL^3/3EI" (abs (tip/theory - 1) < 0.03) (show (tip, theory))
          assertT t "residual accepted below tolerance" (hrResidual r <= 1e-9) (show (hrResidual r))
  -- a tolerance double precision cannot reach: the solve stalls, and is
  -- accepted under the looser limit with the residual it reached, or refused
  -- when the caller allows nothing above the tolerance
  case voxelize 2 beam of
    Left err -> failT t "voxelize beam again" err
    Right grid -> do
      let faces = exteriorFaces grid
          atX0 = [f | f@(Face (i,_,_) 0 (-1)) <- faces, i == 0]
          atX1 = [f | f@(Face (i,_,_) 0 1) <- faces, i == 9]
          clamped = Set.fromList [k | f <- atX0, (k,_) <- faceNodes f]
          loads = Map.fromListWith (\(a,b,c) (d,e,g) -> (a+d,b+e,c+g)) [ (k, (0, 0, -w/4)) | f <- atX1, (k,w) <- faceNodes f ]
      case solveHex20 (Hex20Problem grid 2000 0.3 clamped loads 1e-19 5000) of
        Left err -> failT t "stalled solve is accepted" err
        Right r -> do
          let tip = maximum [ negate z | (_, (x,_,_), (_,_,z)) <- hrNodes r, x > 19.9 ]
              theory = 20^(3::Int) / (3*2000*(4*4^(3::Int)/12))
          assertT t "stalled solve reports the residual it reached" (hrResidual r > 1e-19 && hrResidual r <= stalledTolerance) (show (hrResidual r))
          assertT t "stalled solve still gives the beam answer" (abs (tip/theory - 1) < 0.03) (show (tip, theory))
  let size = 40 :: Int
      small = csrLeading size (csrFromRows size
        [ [ (i-1, -1) | i > 0 ] ++ [ (i, 2.1 + fromIntegral i / 7) ] ++ [ (i+1, -1) | i < size-1 ] | i <- [0 .. size-1] ])
      rhs = vecFromList [ 1 / fromIntegral (i+3) | i <- [0 .. size-1] ]
      run stalled = pcgRun 1000 1e-19 stalled size (matApply small) (ssorPreconditioner small) rhs
  expectErr t "a stalled solve is refused without a looser limit" (run 1e-19) ["limit of double precision"] []
  case run 1e-9 of
    Left err -> failT t "a stalled solve is accepted under the looser limit" err
    Right (_, _, rel) -> assertT t "accepted stall is above the tolerance and under the limit" (rel > 1e-19 && rel <= 1e-9) (show rel)
  -- the proven bound on the spectrum of D^-1 K: above the largest eigenvalue
  -- of the element's own D^-1 K (6.3099 at nu 0.3, by power iteration) and
  -- not far above it, whatever the stiffness and edge
  case (elementSpectralBound ke, elementSpectralBound (elementStiffness 3500 0.3 0.4)) of
    (Right bound, Right other) -> do
      assertT t "element spectral bound is above the eigenvalue" (bound > 6.3099 && bound < 6.3099 * 1.15) (show bound)
      assertT t "element spectral bound does not depend on stiffness or edge" (abs (bound - other) < 1e-9 * bound) (show (bound, other))
    (a, b) -> failT t "element spectral bound" (show (a, b))
  -- the multigrid preconditioner against symmetric Gauss-Seidel, on a mesh
  -- large enough (5,595 unknowns) to need a coarse level
  case voxelize 1 beam of
    Left err -> failT t "voxelize fine beam" err
    Right grid -> do
      let faces = exteriorFaces grid
          atX0 = [f | f@(Face (i,_,_) 0 (-1)) <- faces, i == 0]
          atX1 = [f | f@(Face (i,_,_) 0 1) <- faces, i == 19]
          clamped = Set.fromList [k | f <- atX0, (k,_) <- faceNodes f]
          loads = Map.fromListWith (\(a,b,c) (d,e,g) -> (a+d,b+e,c+g)) [ (k, (0, 0, -w/16)) | f <- atX1, (k,w) <- faceNodes f ]
          problem = Hex20Problem grid 2000 0.3 clamped Map.empty 1e-9 5000
      case (solveHex20With SymmetricGaussSeidel problem [loads], solveHex20With Multigrid problem [loads]) of
        (Right [plain], Right [multi]) -> do
          let scale = maximum [ abs z | (_, _, (_,_,z)) <- hrNodes plain ]
              apart = maximum [ maximum [abs (a-d), abs (b-e), abs (c-g)] | ((_, _, (a,b,c)), (_, _, (d,e,g))) <- zip (hrNodes plain) (hrNodes multi) ]
          assertT t "multigrid gives the same displacements" (apart < 1e-6 * scale) (show (apart, scale))
          assertT t "multigrid residual accepted below tolerance" (hrResidual multi <= 1e-9) (show (hrResidual multi))
          assertT t "multigrid takes a fraction of the iterations" (hrIterations multi * 4 < hrIterations plain) (show (hrIterations multi, hrIterations plain))
        (plain, multi) -> failT t "multigrid solve" (either id (const "") plain ++ either id (const "") multi)

  section "stress: voxelizer"
  case voxelize 0.7 (either error id (nativeMesh (resolve (Cylinder 3 5)))) of
    Left err -> failT t "voxelize cylinder" err
    Right grid -> do
      let ratio = voxelVolume grid / (pi*9*5)
      assertT t "cylinder volume within 15% at 0.7 mm cells" (abs (ratio - 1) < 0.15) (show ratio)
      assertT t "one body" (length (connectedCells grid) == 1) ""
  expectErr t "open mesh is refused" (voxelize 1 (drop 2 (either error id (nativeMesh (resolve (Rectangle 2 2 2)))))) ["not closed"] []

  planeSelectionTests t

  section "stress: command"
  dir <- tempDir "stress"
  let part = dir </> "bar.coscad"
  writeFile part (unlines
    [ "main = ▬ 20 4 4 |> datum tip ctr 10 0 2"
    , "support lft"
    , "load @tip top 0 0 -1"
    , "stress material=pla safety=2 cell=1" ])
  r' <- processStress silent False part Nothing
  case r' of
    Left (Failure code ls) -> failT t "stress command on a bar" (show code ++ " " ++ unlines ls)
    Right () -> do
      let out = dir </> "bar_stress.json"
      exists <- doesFileExist out
      assertT t "report written" exists out
      parsed <- readJson out
      case parsed of
        Left err -> failT t "report parses" err
        Right j -> do
          let num path = foldl (\acc k -> acc >>= lookupKey k) (Just j) path >>= asNumber
          assertT t "schema" (lookupKey "schema" j == Just (JString "coscad.stress/1")) ""
          -- 1 N spread along the whole 20 mm top face: a uniformly loaded cantilever, tip = qL^4/8EI = PL^3/8EI
          let uniform = 20^(3::Int) / (8 * 3500 * (4 * 4^(3::Int) / 12))
          assertT t "deflection near the uniform-load beam formula" (maybe False (\d -> abs (d / uniform - 1) < 0.05) (num ["result","max_displacement_mm"])) (show (num ["result","max_displacement_mm"], uniform))
          assertT t "safety reported" (maybe False (> 1) (num ["safety","in_plane"])) ""
  writeFile part (unlines [ "main = ▬ 20 4 4", "support lft", "load rt 0 0 -500", "stress material=pla safety=2 cell=1" ])
  r2 <- processStress silent False part Nothing
  case r2 of
    Left (Failure 2 ls) -> assertT t "exit 2 names the safety factor" (any ("safety factor" `isInfixOf`) ls) (unlines ls)
    other -> failT t "overloaded bar exits 2" (show (either failExit (const 0) other))
  -- load cases: one mesh and matrix, one result per case, each equal to the
  -- same loads run alone
  let single = dir </> "single.coscad"
      multi = dir </> "multi.coscad"
      bar = "main = ▬ 20 4 4 |> datum tip ctr 10 0 2"
  writeFile single (unlines [ bar, "support lft", "load rt 0 0 -2", "stress material=pla safety=2 cell=1" ])
  writeFile multi (unlines [ bar, "support lft", "stress material=pla safety=2 cell=1"
                           , "case down", "load rt 0 0 -2", "case side", "load rt 0 2 0", "case overload", "load rt 0 0 -500" ])
  rs <- processStress silent False single Nothing
  rm <- processStress silent False multi Nothing
  case (rs, rm) of
    (Right (), Left (Failure 2 ls)) -> do
      assertT t "the failing case is named" (any ("case overload: safety factor" `isInfixOf`) ls && not (any ("case down" `isInfixOf`) ls)) (unlines ls)
      js <- readJson (dir </> "single_stress.json")
      jm <- readJson (dir </> "multi_stress.json")
      case (js, jm) of
        (Right one, Right many) -> do
          let cases = case lookupKey "cases" many of
                Just (JArray cs) -> cs
                _ -> []
              named n = [ c | c <- cases, lookupKey "name" c == Just (JString n) ]
              at path j = foldl (\acc k -> acc >>= lookupKey k) (Just j) path
          assertT t "cases schema" (lookupKey "schema" many == Just (JString "coscad.stress-cases/1")) ""
          assertT t "three cases in order" (map (lookupKey "name") cases == map (Just . JString) ["down", "side", "overload"]) ""
          assertT t "shared mesh and supports are written once" (lookupKey "mesh" many == lookupKey "mesh" one && lookupKey "supports" many == lookupKey "supports" one) ""
          case named "down" of
            [c] -> do
              assertT t "a case equals the same loads run alone" (lookupKey "result" c == lookupKey "result" one && lookupKey "loads" c == lookupKey "loads" one) (show (at ["result","max_displacement_mm"] c, at ["result","max_displacement_mm"] one))
              assertT t "a passing case says so" (at ["safety","pass"] c == Just (JBool True)) ""
            _ -> failT t "case down present" ""
          assertT t "the report fails when any case fails" (at ["safety","pass"] many == Just (JBool False)) ""
        other -> failT t "case reports parse" (show (either id (const "") (fst other), either id (const "") (snd other)))
    (a, b) -> failT t "single run passes and the overloaded case exits 2" (show (either failExit (const 0) a, either failExit (const 0) b))
  -- --view: the surface field, the page and one picture per case, written even
  -- when a case misses its safety factor
  let viewed = dir </> "viewed.coscad"
  writeFile viewed (unlines [ bar, "support lft", "stress material=pla safety=2 cell=1"
                            , "case down", "load rt 0 0 -2", "case overload", "load rt 0 0 -500" ])
  rv <- processStressView silent False True viewed Nothing
  case rv of
    Left (Failure 2 _) -> do
      let base = dir </> "viewed_stress"
      present <- mapM doesFileExist [ base ++ ".html", base ++ "-field.json", base ++ "-down.png", base ++ "-overload.png" ]
      assertT t "view writes the page, the field and a picture per case" (and present) (show present)
      page <- readFile (base ++ ".html")
      assertT t "the page carries the field and no placeholder" ("coscad.stress-field/1" `isInfixOf` page && not ("/*DATA*/" `isInfixOf` page)) ""
      jf <- readJson (base ++ "-field.json")
      jr <- readJson (base ++ ".json")
      case (jf, jr) of
        (Right field, Right report) -> do
          let numbers k j = case lookupKey k j of
                Just (JArray xs) -> [ x | JNumber x <- xs ]
                _ -> []
              cases k j = case lookupKey k j of
                Just (JArray cs) -> cs
                _ -> []
              verts = numbers "vertices_mm" field
              quads = numbers "quads" field
              nVerts = length verts `div` 3
              at path j = foldl (\acc k -> acc >>= lookupKey k) (Just j) path >>= asNumber
              norms xs = case xs of
                (x : y : z : rest) -> sqrt (x*x + y*y + z*z) : norms rest
                _ -> []
          assertT t "field schema" (lookupKey "schema" field == Just (JString "coscad.stress-field/1")) ""
          -- a 20 x 4 x 4 bar at cell 1: 21*5*5 grid corners less the 19*3*3 inside, and 2*(80+80+16) faces
          assertT t "the bar's surface: 354 corners, 352 quads" (nVerts == 354 && length quads == 4 * 352) (show (nVerts, length quads))
          assertT t "quads index the corners" (all (\q -> q >= 0 && q < fromIntegral nVerts) quads) ""
          assertT t "the clamped end is marked: 16 faces" (length (numbers "supports" field) == 16) (show (length (numbers "supports" field)))
          case (cases "cases" field, cases "cases" report) of
            ([down, _], [rdown, _]) -> do
              let disp = numbers "displacement_mm" down
                  vm = numbers "von_mises_vertex_mpa" down
                  cellVm = numbers "von_mises_quad_mpa" down
                  loads = cases "loads" down
              assertT t "one displacement per corner, one value per corner and per quad"
                (length disp == 3 * nVerts && length vm == nVerts && length cellVm == 352) (show (length disp, length vm, length cellVm))
              assertT t "the largest corner movement is the report's, to 2 %"
                (maybe False (\d -> abs (maximum (norms disp) / d - 1) < 0.02) (at ["result","max_displacement_mm"] rdown)) (show (maximum (norms disp)))
              assertT t "cell values reach the report's peak; corner means do not exceed it"
                (maybe False (\pk -> maximum cellVm <= pk + 1e-3 && maximum vm <= maximum cellVm + 1e-9 && maximum cellVm > 0.5 * pk) (at ["result","peak_von_mises_mpa"] rdown))
                (show (maximum cellVm, maximum vm))
              assertT t "the loaded end is marked: 16 faces, force as given"
                (map (length . numbers "quads") loads == [16] && map (numbers "force_n") loads == [[0,0,-2]]) (show (map (numbers "force_n") loads))
              assertT t "the summary repeats the verdict" ((lookupKey "summary" down >>= lookupKey "pass") == Just (JBool True)) ""
            other -> failT t "two cases in the field and the report" (show (length (fst other), length (snd other)))
        other -> failT t "field and report parse" (show (either id (const "") (fst other), either id (const "") (snd other)))
    other -> failT t "view on an overloaded case still exits 2" (show (either failExit (const 0) other))
  writeFile multi (unlines [ bar, "support lft", "case down", "load rt 0 0 -2", "case empty" ])
  re <- processStress silent False multi Nothing
  case re of
    Left (Failure 1 ls) -> assertT t "a case without a load is an input error" (any ("load case 'empty' declares no load" `isInfixOf`) ls) (unlines ls)
    other -> failT t "empty case exits 1" (show (either failExit (const 0) other))
  writeFile part (unlines [ "main = ▬ 20 4 4", "load rt 0 0 -1" ])
  r3 <- processStress silent False part Nothing
  case r3 of
    Left (Failure 1 ls) -> assertT t "missing support is an input error" (any ("no support" `isInfixOf`) ls) (unlines ls)
    other -> failT t "missing support exits 1" (show (either failExit (const 0) other))

  publicationTests t

planeSelectionTests :: T -> IO ()
planeSelectionTests t = do
  waterTier t
  section "stress: exact and ambiguous stepped planes; tension-only recovery"
  let stepped = "main = block 2 2 2 |> add (block 2 2 2 |> x 2 |> z 1)"
      solve text = case parseProgramFull "<plane-test>" text of
        Left err -> return (Left err)
        Right (_,shape,a,_) -> case setupFrom a of
          Left err -> return (Left err)
          Right setup -> do
            mesh <- nativeCSGMesh shape
            return (mesh >>= analysePart a setup shape)
      program geometry support load = unlines [geometry,support,load,"stress material=pla cell=1"]
  exact <- solve (program stepped "support bot" "load top 0 0 -1")
  case exact of
    Left err -> failT t "stepped part solves" err
    Right r -> do
      assertT t "only lowest step is clamped" (map rrFaces (srSupports r)==[4]) (show (srSupports r))
      assertT t "only highest step is loaded" (map rrFaces (srLoads r)==[4]) (show (srLoads r))
  ambiguous <- solve (program (stepped ++ " |> datum mid bot 0 0 0.5") "support @mid bot" "load top 0 0 -1")
  expectErr t "midway datum refuses two equally near planes" ambiguous ["ambiguous face plane"] []
  snapped <- solve (program (stepped ++ " |> datum face top 0 0 0.2") "support bot" "load @face top 0 0 -1")
  case snapped of
    Left err -> failT t "nearby datum selects unique voxel plane" err
    Right r -> assertT t "nearby datum does not broaden patch" (map rrFaces (srLoads r)==[4]) ""
  missing <- solve (program (stepped ++ " |> datum far top 0 0 10") "support bot" "load @far top 0 0 -1")
  expectErr t "far datum refuses missing plane" missing ["selects no exterior face"] []
  forM_ [("compression",-1),("tension",1)] $ \(label,force) -> do
    result <- solve (program "main = block 2 2 2" "support bot" ("load top 0 0 " ++ show (force :: Int)))
    case result of
      Left err -> failT t label err
      Right r -> do
        if force < 0 then assertT t "zero tensile demand prints an infinite safety factor"
          (any ("inf across layers" `isInfixOf`) (reportSummary r)) (show (reportSummary r)) else pure ()
        assertT t (label ++ " has nonnegative tensile demand") (all (\(_,_,c) -> csPeakTensionZ c >= 0) (hrCells (srResult r))) ""
        assertT t (label ++ " tensile demand is correctly recovered")
          (if force<0 then fst (srAcrossLayers r)==0 else fst (srAcrossLayers r)>0.2) (show (srAcrossLayers r))

publicationTests :: T -> IO ()
publicationTests t = do
  section "stress: immutable artifacts and atomic report publication"
  dir <- tempDir "stress-publication"
  let input = dir </> "part.coscad"
      report = dir </> "result.json"
      source = "main = block 2 2 2\nsupport bot\nload top 0 0 -1\nstress cell=1\n"
  writeFile input source
  first <- processStress silent False input (Just report)
  case first of
    Left err -> failT t "initial publication" (show err)
    Right () -> do
      oldReport <- readFile report
      parsed <- readJson report
      case parsed of
        Left err -> failT t "artifact report parses" err
        Right j -> do
          let get role field = lookupKey "artifacts" j >>= lookupKey role >>= lookupKey field >>= asString
              files = [dir </> path | role <- ["source","mesh","scad"], Just path <- [get role "path"]]
          assertT t "three referenced generation artifacts" (length files==3) ""
          forM_ ["source","mesh","scad"] $ \role ->
            assertT t (role ++ " SHA-256 provenance") (maybe False ((==64) . length) (get role "sha256")) ""
          oldContents <- mapM readFile files
          assertT t "source snapshot matches parser input" (take 1 oldContents==[source]) ""
          before <- sort <$> listDirectory dir
          writeFile input "main = block 3 2 2\nsupport bot\nstress cell=1\n"
          failure <- processStress silent False input (Just report)
          assertT t "analysis failure exits 1" (either ((==1) . failExit) (const False) failure) ""
          stillReport <- readFile report
          stillContents <- mapM readFile files
          after <- sort <$> listDirectory dir
          assertT t "failed analysis preserves report and every artifact" (stillReport==oldReport && stillContents==oldContents) ""
          assertT t "failed analysis removes unpublished generation" (before==after) (show (before,after))
          writeFile input ("// next generation\n" ++ source)
          second <- processStress silent False input (Just report)
          assertT t "replacement publishes successfully" (either (const False) (const True) second) ""
          newReport <- readFile report
          retained <- mapM readFile files
          assertT t "replacement leaves old generation immutable" (newReport/=oldReport && retained==oldContents) ""
          -- A publication error must also clean its generation, without
          -- touching the already published report or any older artifacts.
          let blocked = dir </> "blocked.json"
          createDirectory blocked
          beforeFailure <- sort <$> listDirectory dir
          ioFailure <- try (processStress silent False input (Just blocked)) :: IO (Either IOException (Either Failure ()))
          afterFailure <- sort <$> listDirectory dir
          assertT t "rename error cleans unpublished artifacts" (either (const True) (const False) ioFailure && beforeFailure==afterFailure) ""
          saved <- readFile input
          overwrite <- processStress silent False input (Just input)
          untouched <- readFile input
          assertT t "source cannot be report destination" (either ((==1) . failExit) (const False) overwrite && saved==untouched) ""

-- Water against a face and the part's own weight, checked against the totals
-- they must add up to.
waterTier :: T -> IO ()
waterTier t = do
  section "stress: water pressure and self-weight"
  let prog body = parseProgramFull "<stress>" ("main = box 10 10 10 |> datum tip top 0 0 0\n" ++ body)
      solve text = case parseProgramFull "<water-test>" text of
        Left err -> return (Left err)
        Right (_,shape,a,_) -> case setupFrom a of
          Left err -> return (Left err)
          Right setup -> do
            mesh <- nativeCSGMesh shape
            return (mesh >>= analysePart a setup shape)
  case prog "support bot\nwater lft 70\nwater @tip rt 40 0.8\ncase own\ngravity\ncase side\ngravity 0 1 0\n" of
    Left err -> failT t "water and gravity parse" err
    Right (_, _, a, _) -> do
      assertT t "water lines" (aLoads a == [(AtBox (-1,0,0), Water 70 1), (AtDatumFace "tip" (1,0,0), Water 40 0.8)]) (show (aLoads a))
      assertT t "gravity lines" (aCases a == [("own", [(Everywhere, Gravity (0,0,-1))]), ("side", [(Everywhere, Gravity (0,1,0))])]) (show (aCases a))
  expectErr t "water needs a face" (prog "water @tip 5\n") ["water acts on a face"] []
  expectErr t "zero gravity" (prog "gravity 0 0 0\n") ["nonzero acceleration"] []
  expectErr t "liquid density" (prog "water lft 5 0\n") ["density must be positive"] []
  let wall load = unlines ["main = block 2 12 12", "support bot", load, "stress material=pla cell=1"]
      close a b = abs (a - b) <= 1e-6 * abs b
  wet <- solve (wall "water lft 9")
  case wet of
    Left err -> failT t "wall under water solves" err
    Right r -> do
      let g = srGrid r; (_, _, z0) = vgOrigin g; (_, ny, nz) = vgCounts g; h = vgCell g
          -- rho g (level - z) at each row's mid-height, over the wall's width
          expected = 9.80665e-6 * fromIntegral ny * h * h * sum [ max 0 (9 - (z0 + (fromIntegral k + 0.5) * h)) | k <- [0 .. nz - 1] ]
          (rx, ry, rz) = hrReaction (srResult r)
      assertT t "water pushes against the wetted face" (close (negate rx) expected && abs ry < 1e-8 && abs rz < 1e-8) (show (rx, ry, rz, expected))
      assertT t "water load is reported on the face" (map rrForce (srLoads r) == [Just (negate rx, 0, 0)] || close (negate rx) expected) (show (srLoads r))
  dry <- solve (wall "water lft -100")
  assertT t "a surface below the face is refused" (either ("not above any selected face" `isInfixOf`) (const False) dry) (either id (const "solved") dry)
  heavy <- solve (wall "gravity")
  case heavy of
    Left err -> failT t "wall under its own weight solves" err
    Right r -> do
      let (rx, ry, rz) = hrReaction (srResult r)
          weight = 1.24e-6 * 2 * 12 * 12 * 9.80665
      assertT t "the support carries the weight" (close rz weight && abs rx < 1e-8 && abs ry < 1e-8) (show (rx, ry, rz, weight))

-- Analytic thermoelastic patch tests. 8 x 2 x 2 mm bar, strain 0.001.
-- The gradient is compatible with a quadratic displacement field:
-- u_x = a*x*x/2 - a*(y*y+z*z)/2, u_y = a*x*y, u_z = a*x*z.
expansionTests :: T -> IO ()
expansionTests t = do
  section "stress: thermal strains at Hex20 quadrature points"
  let cells = Set.fromList [(i,j,k) | i <- [0..7], j <- [0,1], k <- [0,1]]
      grid = VoxelGrid (0,0,0) 1 (8,2,2) cells (Map.fromSet (const 1) cells)
      problem = Hex20Problem grid 200000 0.3 Set.empty Map.empty 1e-11 5000
      field = Map.fromList [((i,j,k),0.001) | i <- [0..8], j <- [0..2], k <- [0..2]]
      solve mode values = solveHex20Thermal mode values SymmetricGaussSeidel problem [Map.empty]
      close a b = abs (a-b) < 1e-6
      check name result ok = case result of
        Right [r] -> assertT t name (ok r) (show (hrEnergy r, take 1 (hrCells r), last (hrNodes r)))
        Left err -> failT t name err
        _ -> failT t name "expected one result"
      relaxed r = abs (hrEnergy r) < 1e-9 && all (\(_,_,s) -> csPeakVonMises s < 1e-5 && all (close 0) (csCentre s)) (hrCells r)
  check "free bar length increases by 8 microns at zero stress" (solve FreeExpansion field) $ \r ->
    relaxed r && and [close (0.001*x) u && close (0.001*y) v && close (0.001*z) w
                     | (_, (x,y,z), (u,v,w)) <- hrNodes r]
  check "axially restrained bar has -E alpha dT stress and 3.2 N mm energy" (solve AxialX field) $ \r ->
    close 3.2 (hrEnergy r) && and [and (zipWith close [-200,0,0,0,0,0] (csCentre s)) && close 200 (csPeakVonMises s)
                               | (_,_,s) <- hrCells r]
  check "free linear gradient has compatible bending" (solve FreeExpansion
    (Map.mapWithKey (\(i,_,_) v -> fromIntegral i*v) field)) relaxed
  check "zero temperature change permits zero load" (solve FreeExpansion (Map.map (const 0) field)) relaxed
  case solve FreeExpansion (Map.delete (1,1,1) field) of
    Left err -> assertT t "missing thermal corner rejected" ("corner" `isInfixOf` err) err
    Right _ -> failT t "missing thermal corner rejected" "accepted"
