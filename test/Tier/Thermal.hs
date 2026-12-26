-- | `coscad thermal`: the directive lines, the trilinear element, and the
-- solver against conduction problems with known answers (a slab, a slab
-- cooled by convection, a pin fin, a lump cooling in air), then the command
-- end to end.
module Tier.Thermal (thermalTier) where

import Codec.Picture (PixelRGB8 (..), imageHeight, imageWidth, pixelAt)
import Coscad.Backend (nativeMesh)
import Coscad.Directive
import Coscad.Geometry (resolve)
import Coscad.Json (JValue (..), asNumber, asString, encode, lookupKey)
import Coscad.Parser (parseProgramFull, parseProgramThermal)
import Coscad.Report (Diag (..), Failure (..), collecting, silent)
import Coscad.Stress.Field (heat, thermalFieldJson, thermalPicture)
import Coscad.Stress.Command (processStressCoupled)
import Coscad.Stress.View (viewHtml)
import Coscad.Thermal.Command (processThermal, processThermalView)
import Coscad.Thermal.Material
import Coscad.Thermal.Part
import Coscad.Thermal.Solve (elementConductance)
import Coscad.Words (renderWords)
import Data.Array.Unboxed ((!))
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Harness
import System.Directory (doesFileExist)
import System.FilePath ((</>))

-- | Parse a part with thermal lines and solve it.
solve :: String -> Either String ThermalReport
solve text = do
  (_, shape, _, thermal, _) <- parseProgramThermal "<thermal>" text
  setup <- thermalSetupFrom thermal
  tris <- nativeMesh (resolve shape)
  analyseThermal thermal setup shape tris

-- | As `solve`, with the surface data `thermal --view` draws.
solveSurface :: String -> Either String (ThermalReport, ThermalSurface)
solveSurface text = do
  (_, shape, _, thermal, _) <- parseProgramThermal "<thermal>" text
  setup <- thermalSetupFrom thermal
  tris <- nativeMesh (resolve shape)
  analyseThermalSurface thermal setup shape tris

near :: Double -> Double -> Double -> Bool
near tolerance expected got = abs (got - expected) <= tolerance

flowOf :: Int -> ThermalReport -> Double
flowOf n r = lrFlowW (inLines (rpFinal r) !! n)

thermalTier :: T -> IO ()
thermalTier t = do
  section "thermal: directives"
  let prog body = parseProgramThermal "<thermal>" ("main = box 10 10 10 |> datum chip top 0 0 0\n" ++ body)
  case prog "hold bot 60\nheat @chip 2\nheat everywhere 3\nheat top -1\nconvect everywhere 10 25\nconvect @chip lft 30 20\nthermal material=petg cell=0.5 limit=70\n" of
    Left err -> failT t "thermal lines parse" err
    Right (_, _, stress, a, _) -> do
      assertT t "lines in order" (thLines a ==
        [ (AtBox (0,0,-1), Hold 60), (AtDatum "chip", Power 2), (Everywhere, Power 3), (AtBox (0,0,1), Power (-1))
        , (Everywhere, Convect 10 25), (AtDatumFace "chip" (-1,0,0), Convect 30 20) ]) (show (thLines a))
      assertT t "settings in order" (thSettings a == [("material","petg"),("cell","0.5"),("limit","70")]) (show (thSettings a))
      assertT t "stress lines untouched" (stress == emptyAnalysis) (show stress)
      case thermalSetupFrom a of
        Left err -> failT t "setup" err
        Right s -> assertT t "setup values" (tmName (tsMaterial s) == "petg" && tsCell s == Just 0.5 && tsLimit s == LimitAt 70 && tsTime s == Nothing) (show s)
  expectErr t "hold everywhere" (prog "hold everywhere 20\n") ["hold needs a face or a datum"] []
  expectErr t "zero heat" (prog "heat top 0\n") ["nonzero power"] []
  expectErr t "convection at a point" (prog "convect @chip 10 25\n") ["convect acts on a face"] []
  expectErr t "film coefficient sign" (prog "convect top -1 25\n") ["film coefficient must be positive"] []
  expectErr t "unknown setting" (prog "thermal colour=red\n") ["unknown thermal setting"] []
  expectErr t "steps without time" (prog "thermal steps=10\n" >>= \(_, _, _, a, _) -> thermalSetupFrom a) ["give time="] []
  expectErr t "limit is a number or none" (prog "thermal limit=hot\n" >>= \(_, _, _, a, _) -> thermalSetupFrom a) ["limit= must be"] []
  case prog "hold = box 1 1 1\nheat = box 2 2 2\nconvect = box 1 1 1\nthermal = box 1 1 1\n" of
    Left err -> failT t "definitions named hold/heat/convect/thermal still parse" err
    Right (_, _, _, a, _) -> assertT t "no thermal lines from definitions" (a == emptyThermal) (show a)
  case parseProgramFull "<thermal>" "main = box 10 10 10\nsupport bot\nload top 0 0 -1\nhold bot 60\nconvect top 10 25\n" of
    Left err -> failT t "stress and thermal lines in one file" err
    Right (_, _, a, _) -> assertT t "the stress parser still sees only stress lines" (aSupports a == [AtBox (0,0,-1)] && length (aLoads a) == 1) (show a)
  case renderWords "<thermal>" "main = box 10 10 10\nhold bot 60\nconvect everywhere 10 25\nthermal material=pla\n" of
    Left err -> failT t "words" err
    Right text -> assertT t "words keeps the thermal lines" (all (`isInfixOf` text) ["hold bot 60", "convect everywhere 10 25", "thermal material=pla"]) text

  section "thermal: element and materials"
  let rowSums = [ sum [ elementConductance ! (a*8 + b) | b <- [0..7] ] | a <- [0..7 :: Int] ]
  assertT t "a uniform temperature conducts nothing" (all (near 1e-12 0) rowSums) (show rowSums)
  assertT t "element diagonal is 1/3" (all (\a -> near 1e-12 (1/3) (elementConductance ! (a*9))) [0..7 :: Int]) ""
  assertT t "element is symmetric" (and [ near 1e-12 (elementConductance ! (a*8+b)) (elementConductance ! (b*8+a)) | a <- [0..7], b <- [0..7 :: Int] ]) ""
  assertT t "every stress material has thermal values" (all (\(name, _, _, _) -> either (const False) (const True) (thermalMaterialNamed name)) thermalTable) ""
  expectErr t "unknown material" (thermalMaterialNamed "unobtainium") ["unknown material"] []

  section "thermal: known answers"
  -- A 10 x 10 x 20 mm PETG slab between 100 C and 0 C: q = k A dT / L = 0.2e-3 * 100 * 100 / 20 = 0.1 W.
  case solve "main = box 10 10 20 |> datum mid ctr 0 0 0\nhold bot 100\nhold top 0\nthermal material=petg cell=2 limit=none\n" of
    Left err -> failT t "slab" err
    Right r -> do
      assertT t "slab: 0.1 W in at the hot face" (near 1e-6 0.1 (flowOf 0 r)) (show (flowOf 0 r))
      assertT t "slab: 0.1 W out at the cold face" (near 1e-6 (-0.1) (flowOf 1 r)) (show (flowOf 1 r))
      assertT t "slab: the middle is at 50 C" (map snd (inProbes (rpFinal r)) `closeTo` [50]) (show (inProbes (rpFinal r)))
      assertT t "slab: no limit, so it passes" (thermalPasses r) ""
  -- 1 W into the bottom, the top convecting at 10 W/m2K to 25 C:
  -- top = 25 + q / (h A) = 1025 C, bottom = top + q L / (k A) = 2025 C.
  case solve "main = box 10 10 20\nheat bot 1\nconvect top 10 25\nthermal material=petg cell=2 limit=none\n" of
    Left err -> failT t "convecting slab" err
    Right r -> do
      assertT t "convecting slab: hottest 2025 C" (near 1e-4 2025 (fst (inMax (rpFinal r)))) (show (inMax (rpFinal r)))
      assertT t "convecting slab: coldest 1025 C" (near 1e-4 1025 (fst (inMin (rpFinal r)))) (show (inMin (rpFinal r)))
      assertT t "convecting slab: the heat leaves by convection" (near 1e-6 (-1) (flowOf 1 r)) (show (flowOf 1 r))
  -- The same heat spread through the solid leaves the same way.
  case solve "main = box 10 10 20\nheat everywhere 1\nconvect top 10 25\nthermal material=petg cell=2 limit=none\n" of
    Left err -> failT t "generated heat" err
    Right r -> assertT t "generated heat: top 1025 C, bottom 500 C hotter" (near 1e-4 1025 (fst (inMin (rpFinal r))) && near 1e-3 1525 (fst (inMax (rpFinal r)))) (show (rpFinal r))
  -- A 4 x 4 x 40 mm steel pin fin, root at 100 C, 50 W/m2K to 25 C on every
  -- other face. m = sqrt(h P / k A) = 31.62 /m, m L = 1.2649, h / (m k) = 0.03162:
  -- tip = 25 + 75 / (cosh mL + 0.03162 sinh mL) = 63.18 C and
  -- q = sqrt(h P k A) 75 (sinh mL + 0.03162 cosh mL) / (cosh mL + 0.03162 sinh mL) = 1.633 W.
  case solve "main = box 40 4 4\nhold lft 100\nconvect everywhere 50 25\nthermal material=steel cell=1\n" of
    Left err -> failT t "fin" err
    Right r -> do
      assertT t "fin: tip within 0.2 C of 63.18 C" (near 0.2 63.18 (fst (inMin (rpFinal r)))) (show (inMin (rpFinal r)))
      assertT t "fin: root heat within 1% of 1.633 W" (near 0.016 1.633 (flowOf 0 r)) (show (flowOf 0 r))
      assertT t "fin: heat balances" (near 1e-6 0 (flowOf 0 r + flowOf 1 r)) (show (inLines (rpFinal r)))
      assertT t "fin: steel has no limit, with a note" (thermalPasses r && any ("No limit is judged" `isInfixOf`) (rpNotes r)) (show (rpNotes r))
  -- A 10 mm aluminium cube cooling from 100 C in 25 C air at 50 W/m2K is a
  -- lump (Biot number 5e-4): time constant rho V cp / (h A) = 80.64 s, so after
  -- one time constant it is at 25 + 75 / e = 52.59 C. Implicit Euler in 80
  -- steps gives 25 + 75 (1 + 1/80)^-80 = 52.76 C; in 320 steps 52.63 C. The
  -- probe is the centre, which runs about 0.04 C above the lump's mean.
  let cooling steps = solve ("main = box 10 10 10 |> datum mid ctr 0 0 0\nconvect everywhere 50 25\nthermal material=aluminium cell=2.5 start=100 time=80.64 steps=" ++ show (steps :: Int) ++ "\n")
  case (cooling 80, cooling 320) of
    (Right coarse, Right fine) -> do
      let at r = firstOr 0 (map snd (inProbes (rpFinal r)))
      assertT t "cooling: 80 steps within 0.06 C of the stepped answer" (near 0.06 52.76 (at coarse)) (show (at coarse))
      assertT t "cooling: 320 steps within 0.1 C of the exact answer" (near 0.1 52.59 (at fine)) (show (at fine))
      assertT t "cooling: history holds the start and every step" (length (rpHistory coarse) == 81 && near 1e-9 100 (firstOr 0 (map (fst . inMax) (rpHistory coarse)))) (show (length (rpHistory coarse)))
      assertT t "cooling: temperatures fall monotonically" (let ts = map (fst . inMax) (rpHistory coarse) in and (zipWith (>=) ts (drop 1 ts))) ""
    (Left err, _) -> failT t "cooling" err
    (_, Left err) -> failT t "cooling" err
  -- A transient run to a long time reaches the steady field.
  case ( solve "main = box 10 10 20\nhold bot 100\nconvect top 10 25\nthermal material=aluminium cell=2 limit=none\n"
       , solve "main = box 10 10 20\nhold bot 100\nconvect top 10 25\nthermal material=aluminium cell=2 limit=none start=25 time=2000 steps=40\n" ) of
    (Right steady, Right late) -> assertT t "transient settles on the steady field" (near 1e-3 (fst (inMin (rpFinal steady))) (fst (inMin (rpFinal late)))) (show (inMin (rpFinal steady), inMin (rpFinal late)))
    (Left err, _) -> failT t "steady reference" err
    (_, Left err) -> failT t "long transient" err

  section "thermal: refusals and the limit"
  expectErr t "no thermal line" (solve "main = box 10 10 10\n") ["declares no thermal line"] []
  expectErr t "nothing carries heat away" (solve "main = box 10 10 10\nheat top 1\n") ["no steady temperature"] []
  expectErr t "two temperatures on one edge" (solve "main = box 10 10 10\nhold bot 20\nhold lft 30\n") ["share a corner"] []
  expectErr t "unknown datum" (solve "main = box 10 10 10\nheat @nowhere 1\nhold bot 20\n") ["unknown datum '@nowhere'"] []
  case solve "main = box 10 10 10\nhold bot 20\nhold lft 20\nthermal material=pla\n" of
    Left err -> failT t "two holds at one temperature may share an edge" err
    Right r -> assertT t "a held part sits at the held temperature" (near 1e-6 20 (fst (inMax (rpFinal r))) && thermalPasses r) (show (inMax (rpFinal r)))
  case solve "main = box 10 10 20\nhold bot 70\nconvect top 10 25\nthermal material=pla cell=2\n" of
    Left err -> failT t "pla over its softening temperature" err
    Right r -> assertT t "pla at 70 C is over its 60 C limit" (not (thermalPasses r) && limitOf (rpSetup r) == Just 60) (show (limitOf (rpSetup r)))
  case solve "main = box 10 10 20\nconvect everywhere 10 70\nthermal material=pla cell=2 start=25 time=3600 steps=60\n" of
    Left err -> failT t "pla warming in a hot car" err
    Right r -> assertT t "a transient that crosses the limit fails" (not (thermalPasses r)) (show (inMax (rpFinal r)))

  section "thermal: command"
  dir <- tempDir "thermal"
  let bar = dir </> "expansion.coscad"
      fieldPath = dir </> "expansion_thermal.json"
      resultPath = dir </> "expansion_stress.json"
      body = "main = box 20 4 4\nhold lft 70\nhold rt 70\nthermal material=steel cell=1\n"
      run ref = processStressCoupled (Just fieldPath) ref silent True False bar Nothing
      rejected label reason action = do
        outcome <- action
        case outcome of
          Left (Failure 1 ls) -> assertT t label (any (reason `isInfixOf`) ls) (unlines ls)
          _ -> failT t label "expected input failure"
  writeFile bar (body ++ "stress material=steel cell=1\n")
  _ <- processThermal silent True bar Nothing
  solved <- run (Just "20")
  case solved of
    Left (Failure _ ls) -> failT t "coupled solve" (unlines ls)
    Right () -> do
      saved <- readJson resultPath
      case saved of
        Left err -> failT t "coupled stress report" err
        Right j -> do
          let val k = lookupKey "result" j >>= lookupKey k >>= asNumber
          assertT t "free steel diagonal expansion" (maybe False (near 1e-8 (sqrt 432 * 0.0006)) (val "max_displacement_mm")) ""
          assertT t "free steel has negligible stress" (maybe False (<1e-5) (val "peak_von_mises_mpa")) ""
          assertT t "reference temperature saved" ((lookupKey "thermal" j >>= lookupKey "reference_c") == Just (JNumber 20)) ""
          -- steel has no softening temperature, so no limit was judged
          assertT t "no thermal verdict where none was judged" ((lookupKey "thermal" j >>= lookupKey "thermal_limit_pass") == Just JNull) ""
          assertT t "free expansion keeps multigrid" ((lookupKey "result" j >>= lookupKey "preconditioner" >>= asString) == Just "multigrid") (take 400 (encode j))
  rejected "explicit reference required" "--ref-temp" (run Nothing)
  writeFile bar (body ++ "stress material=steel cell=2\n")
  rejected "reject different grid" "grid mismatch" (run (Just "20"))
  writeFile bar ("main = box 20 4 4 |> x 1\nstress material=steel cell=1\n")
  rejected "same dimensions but shifted origin" "grid mismatch" (run (Just "20"))
  writeFile bar ("main = box 20 4 4 ⊖ zcyl 1 6\nstress material=steel cell=1\n")
  rejected "same bounds but a different occupied grid" "grid mismatch" (run (Just "20"))
  writeFile bar (body ++ "support lft\nsupport rt\nstress material=steel cell=1\n")
  clamped <- run (Just "20")
  assertT t "fully clamped thermal load can fail design safety" (either failExit (const 0) clamped == 2) (show clamped)
  writeFile bar (body ++ "stress material=pla cell=1\n")
  rejected "reject different material" "materials must match" (run (Just "20"))
  writeFile bar (body ++ "stress material=steel cell=1\n")
  _ <- processThermal silent False bar Nothing
  rejected "reject summary-only report" "thermal --full" (run (Just "20"))
  -- Over-limit thermal report emits an explicit softening warning and note when coupled.
  let hotPla = dir </> "hot_pla.coscad"
      hotPlaThermal = dir </> "hot_pla_thermal.json"
      hotPlaStress = dir </> "hot_pla_stress.json"
  writeFile hotPla "main = box 20 4 4\nhold lft 70\nhold rt 70\nthermal material=pla cell=1\nstress material=pla cell=1\n"
  _ <- processThermal silent True hotPla Nothing
  (emitCap, readDiags) <- collecting
  overOut <- processStressCoupled (Just hotPlaThermal) (Just "20") emitCap False False hotPla Nothing
  diags <- readDiags
  assertT t "over-limit thermal coupling still solves free expansion" (either (const False) (const True) overOut) (show overOut)
  assertT t "over-limit thermal coupling emits explicit softening warning"
    (any (\d -> case d of Warning m -> "exceeded its temperature limit" `isInfixOf` m; _ -> False) diags) (show diags)
  overJson <- readJson hotPlaStress
  case overJson of
    Left err -> failT t "over-limit stress report" err
    Right j -> do
      let notes = case lookupKey "notes" j of Just (JArray xs) -> [ s | JString s <- xs ]; _ -> []
      assertT t "over-limit verdict is carried over" ((lookupKey "thermal" j >>= lookupKey "thermal_limit_pass") == Just (JBool False)) ""
      assertT t "over-limit stress report records softening note" (any ("exceeded its temperature limit" `isInfixOf`) notes) (show notes)
  let part = dir </> "sink.coscad"
  writeFile part "main = box 20 20 4 |> datum chip bot 0 0 0\nheat bot 1\nconvect top 50 25\nthermal material=aluminium cell=2 limit=90\n"
  r <- processThermal silent True part Nothing
  case r of
    Left (Failure code ls) -> failT t "thermal command" (show code ++ " " ++ unlines ls)
    Right () -> do
      report <- readJson (dir </> "sink_thermal.json")
      case report of
        Left err -> failT t "thermal report parses" err
        Right j -> do
          assertT t "report schema" ((lookupKey "schema" j >>= asString) == Just "coscad.thermal/1") ""
          assertT t "report says steady" ((lookupKey "analysis" j >>= asString) == Just "steady") ""
          let result = lookupKey "result" j
          -- top = 25 + 1 / (50e-6 * 400) = 75 C; bottom = top + 1 * 4 / (0.167 * 400) = 75.06 C
          assertT t "report peak 75.06 C" (maybe False (near 0.001 75.0599) (result >>= lookupKey "max_c" >>= asNumber)) (show (result >>= lookupKey "max_c" >>= asNumber))
          assertT t "report carries the probe" (maybe False (near 0.001 75.0599) (result >>= lookupKey "probes" >>= lookupKey "chip" >>= asNumber)) ""
          assertT t "report passes its limit" (case lookupKey "limit" j >>= lookupKey "pass" of Just (JBool True) -> True; _ -> False) ""
          assertT t "--full lists the corners" (case lookupKey "corners" j of Just (JArray cs) -> length cs == 11 * 11 * 3; _ -> False) ""
  let hot = dir </> "hot.coscad"
  writeFile hot "main = box 20 20 4\nheat bot 1\nconvect top 50 25\nthermal material=aluminium cell=2 limit=60\n"
  r2 <- processThermalView silent False True hot Nothing
  case r2 of
    Left (Failure 2 ls) -> assertT t "over the limit is exit 2" (any ("over the limit" `isInfixOf`) ls) (unlines ls)
    other -> failT t "over the limit is exit 2" (either (\(Failure c ls) -> show c ++ unlines ls) (const "passed") other)
  wrote <- doesFileExist (dir </> "hot_thermal.json")
  assertT t "the report is written even over the limit" wrote ""
  wroteHotHtml <- doesFileExist (dir </> "hot_thermal.html")
  wroteHotField <- doesFileExist (dir </> "hot_thermal-field.json")
  wroteHotPng <- doesFileExist (dir </> "hot_thermal.png")
  assertT t "--view writes html, field json and png even over the limit" (wroteHotHtml && wroteHotField && wroteHotPng) ""

  section "thermal: view, colour scale and slab probes"
  -- Analytical 10 x 10 x 20 mm PETG slab: T(z) = 100 * (1 - z / 20). Check surface
  -- field vertex/quad temperatures, probe values, colour bar endpoints and HTML.
  let slabText = "main = box 10 10 20 |> datum mid ctr 0 0 0\nhold bot 100\nhold top 0\nthermal material=petg cell=2 limit=none\n"
  assertT t "the report is the same with and without the surface data" (fmap (\rep -> (rpFinal rep, rpField rep)) (solve slabText) == fmap (\(rep, _) -> (rpFinal rep, rpField rep)) (solveSurface slabText)) ""
  case solveSurface slabText >>= \(rep, sf) -> (,,) rep sf <$> thermalFieldJson "slab.coscad" rep sf of
    Left err -> failT t "slab view solve" err
    Right (rSlab, sfSlab, fj) -> do
      assertT t "a surface corner with no solved temperature is an error, not a colour"
        (either ("no solved temperature" `isInfixOf`) (const False) (thermalFieldJson "slab.coscad" rSlab sfSlab { tsfCorners = Map.empty })) ""
      let numsOf key = case lookupKey key fj of
            Just (JArray xs) -> [ x | JNumber x <- xs ]
            _ -> []
          vs = numsOf "vertices_mm"
          tv = numsOf "temperature_vertex_c"
          tq = numsOf "temperature_quad_c"
          qs = map round (numsOf "quads") :: [Int]
          zs = [ vs !! (3*i + 2) | i <- [0 .. length tv - 1] ]
          slabT z = 100 * (10 - z) / 20
      assertT t "field schema is coscad.thermal-field/1" ((lookupKey "schema" fj >>= asString) == Just "coscad.thermal-field/1") ""
      assertT t "vertex and quad arrays match" (length vs == 3 * length tv && length qs == 4 * length tq && not (null tv)) ""
      assertT t "every surface vertex matches slab T(z)" (and (zipWith (\z got -> near 0.01 (slabT z) got) zs tv)) ""
      assertT t "every surface quad matches mean of its 4 corners"
        (and [ near 0.01 (sum [ tv !! (qs !! (4*q + k)) | k <- [0..3] ] / 4) (tq !! q) | q <- [0 .. length tq - 1] ]) ""
      assertT t "hold faces are recorded for the viewer" (not (null (numsOf "holds"))) ""
      let probeMid = case lookupKey "summary" fj >>= lookupKey "probes" of
            Just (JArray (JObject ps : _)) -> lookup "temperature_c" ps >>= asNumber
            _ -> Nothing
      assertT t "field summary carries mid probe at 50 C" (maybe False (near 1e-4 50) probeMid) (show probeMid)
      let html = viewHtml (encode fj)
      assertT t "viewHtml embeds thermal field schema" ("coscad.thermal-field/1" `isInfixOf` html && "<script id='data'" `isInfixOf` html) ""
      case thermalPicture rSlab sfSlab of
        Left err -> failT t "thermalPicture" err
        Right (img, tMin, tMax) -> do
          assertT t "picture scale is 0 to 100 C" (near 1e-6 0 tMin && near 1e-6 100 tMax) (show (tMin, tMax))
          assertT t "picture is 1200x900" (imageWidth img == 1200 && imageHeight img == 900) (show (imageWidth img, imageHeight img))
          let rgb (r8, g8, b8) = PixelRGB8 r8 g8 b8
          assertT t "colour bar top is hot (heat 1)" (pixelAt img 50 120 == rgb (heat 1)) (show (pixelAt img 50 120))
          assertT t "colour bar bottom is cold (heat 0)" (pixelAt img 50 539 == rgb (heat 0)) (show (pixelAt img 50 539))

  section "thermal: view of a part heated from below, a stepped run, convection faces"
  -- 1 W into the underside of a PETG plate, convection off the top: 12.5 C
  -- across the 4 mm. The hot face is underneath, so the picture must look up
  -- at it: warm pixels outnumber cold ones.
  case solveSurface "main = box 40 40 4\nheat bot 1\nconvect top 50 25\nthermal material=petg cell=2 limit=none\n" of
    Left err -> failT t "plate heated from below" err
    Right (rep, sf) -> do
      case thermalPicture rep sf of
        Left err -> failT t "plate picture" err
        Right (img, _, _) -> do
          let px = [ pixelAt img x y | x <- [300, 310 .. 1190], y <- [10, 20 .. 890] ]
              wide v = fromIntegral v :: Int   -- a byte would wrap in the sums below
              warm = length [ () | PixelRGB8 r8 _ b8 <- px, wide r8 > wide b8 + 40 ]
              cold = length [ () | PixelRGB8 r8 _ b8 <- px, wide b8 > wide r8 + 40 ]
          assertT t "the picture looks at the hot underside" (warm > 2 * cold && warm > 500) (show (warm, cold))
      case thermalFieldJson "plate.coscad" rep sf of
        Left err -> failT t "plate field" err
        Right fj -> do
          let count key = case lookupKey key fj of Just (JArray xs) -> length xs; _ -> -1
          assertT t "heat and convection faces are both exported" (count "heats" == 400 && count "convects" == 400) (show (count "heats", count "convects"))
          assertT t "the page offers to mark convection faces" ("Mark convection faces" `isInfixOf` viewHtml (encode fj)) ""
  -- A hot aluminium cube cooling in air: it starts over the limit and ends
  -- under it. The verdict is for the start; the field says so.
  case solveSurface "main = box 10 10 10\nconvect everywhere 50 25\nthermal material=aluminium cell=2.5 start=100 time=80.64 steps=40 limit=60\n" of
    Left err -> failT t "cooling cube" err
    Right (rep, sf) -> case thermalFieldJson "cube.coscad" rep sf of
      Left err -> failT t "cooling cube field" err
      Right fj -> do
        let num key = lookupKey "summary" fj >>= lookupKey key >>= asNumber
            passed = lookupKey "summary" fj >>= lookupKey "pass"
        assertT t "the final field is under the limit" (maybe False (< 60) (num "max_c")) (show (num "max_c"))
        assertT t "the run's peak is the 100 C start" (maybe False (near 1e-6 100) (num "peak_c") && num "peak_time_s" == Just 0) (show (num "peak_c", num "peak_time_s"))
        assertT t "the verdict is for the peak" (passed == Just (JBool False)) ""
        assertT t "the page names the hottest of the run" ("Hottest of the run" `isInfixOf` viewHtml (encode fj)) ""
  rView <- processThermalView silent False True part Nothing
  case rView of
    Left (Failure code ls) -> failT t "thermal --view command" (show code ++ " " ++ unlines ls)
    Right () -> do
      hasHtml <- doesFileExist (dir </> "sink_thermal.html")
      hasPng <- doesFileExist (dir </> "sink_thermal.png")
      assertT t "--view writes html and png" (hasHtml && hasPng) ""
      fjRead <- readJson (dir </> "sink_thermal-field.json")
      case fjRead of
        Left err -> failT t "field json parses" err
        Right j -> assertT t "written field json has thermal schema" ((lookupKey "schema" j >>= asString) == Just "coscad.thermal-field/1") ""
  where
    closeTo got want = length got == length want && and (zipWith (near 1e-6) want got)
