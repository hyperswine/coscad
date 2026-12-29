module Tier.Motion (motionTier) where

import Control.Monad (forM_)
import Coscad.Assemble (AsmResult(..),loadAssemblyText,mechanismFrom)
import Coscad.Constraint (defaultTolerance)
import Coscad.Json
import Coscad.Mechanism
import Coscad.Mechanism.Command (processMotion)
import Coscad.Variants (printVariants)
import Coscad.Report
import Coscad.Site (processSite)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M
import Harness
import System.Directory (doesFileExist,copyFile,createDirectoryIfMissing)
import System.FilePath ((</>))

motionTier :: T -> IO ()
motionTier t = do
  section "motion: closed loops, effort, clearance and diagnostics"
  dir <- tempDir "motion"
  let folder = "examples/motion/pump"
      pump = folder </> "pump.assemble"
      four = folder </> "four-bar.assemble"
      close a b = abs (a-b) < 2e-6
      verify path n check = do
        text <- readFile path
        loaded <- loadAssemblyText silent path text
        case loaded of
          Left err -> failT t path (show err)
          Right ar -> case mechanismFrom ar text >>= sequence . sweep of
            Left err -> failT t path err
            Right samples -> do
              assertT t (path ++ " includes endpoints") (length samples == n) (show (length samples))
              assertT t (path ++ " position and derivative") (all check samples) (show (take 1 (filter (not . check) samples)))
  verify pump 73 $ \s ->
    let a = drivePosition s*pi/180
        root = sqrt (900-(8*sin a)^(2::Int))
        dx = -8*sin a-64*sin a*cos a/root
    in close (coordinates s M.! "travel") (8*cos a+root)
       && close (ratios s M.! "travel") dx && close (effort s) (dx*0.02)
       && null (exceeded s)
  verify four 61 $ \s -> close (coordinates s M.! "rightAxis") (drivePosition s)
                        && close (ratios s M.! "rightAxis") 1
                        && close (coordinates s M.! "leftPin") (negate (drivePosition s))
  -- Repeat with the throw, rod length and prescribed full-vacuum
  -- force from models/piston-vacuum-pump. No fluid model is implied.
  let vacuum = dir </> "vacuum"
      mechanism = vacuum </> "vacuum.assemble"
  createDirectoryIfMissing True vacuum
  forM_ ["base.coscad","piston.coscad"] $ \name -> copyFile (folder </> name) (vacuum </> name)
  writeFile (vacuum </> "crank.coscad")
    "main = box 8 3 2 |> frame axle bot bot bak -2.5 0 0 |> frame pin top top bak 2.5 0 0.2\n"
  writeFile (vacuum </> "rod.coscad")
    "main = box 43 2 2 |> frame pin bot bot bak -20 0 0 |> frame wrist bot bot bak 20 0 0\n"
  pumpText <- readFile pump
  writeFile mechanism (unlines (takeWhile ((/= ["slide"]) . take 1 . words) (lines pumpText) ++
    ["slide travel piston @guide base @guide initial=45 min=35 max=45",
     "drive axle 0 360 steps=360","resist piston @wrist -32 0 0"]))
  verify mechanism 361 $ \s ->
    let a = drivePosition s*pi/180
        dx = -5*sin a-25*sin a*cos a/sqrt (1600-(5*sin a)^(2::Int))
    in close (effort s) (0.032*dx) && abs (effort s) < 0.162
       && (drivePosition s /= 90 || close (effort s) (-0.16))
  let out = dir </> "result.json"
      run file expected = do
        outcome <- processMotion silent True file (Just out)
        assertT t (file ++ " exits " ++ show expected) (either failExit (const 0) outcome == expected) (show outcome)
      inspect label check = do
        value <- readJson out
        case value of
          Left msg -> failT t label msg
          Right j -> assertT t label (check j) (take 300 (encode j))
  run pump 0
  inspect "minimum gap and peak torque" $ \j ->
    maybe False (close 0.2) (lookupKey "minimum_sampled_clearance" j >>= lookupKey "gap_mm" >>= asNumber)
    && maybe False (close 0.16558729) (lookupKey "peak_abs_effort" j >>= asNumber)
  html <- doesFileExist (dir </> "result.html")
  assertT t "animation written" html ""
  -- Reuse the original geometry and compare every sample, including
  -- transforms, rates, work, contact classification and measured gaps.
  copyFile out (dir </> "inline.json")
  original <- readJson (dir </> "inline.json")
  let caseDir = dir </> "study"
      staticFile = caseDir </> "static.assemble"
      kin = caseDir </> "parts.kinematics"
      study = caseDir </> "test.analysis"
      report file expected = do
        result <- processMotion silent False file (Just out)
        assertT t ("study exit " ++ show expected) (either failExit (const 0) result == expected) (show result)
  createDirectoryIfMissing True caseDir
  forM_ ["base","crank","rod","piston"] $ \name ->
    copyFile (folder </> (name ++ ".coscad")) (caseDir </> (name ++ ".coscad"))
  src <- readFile pump
  writeFile staticFile (unlines (takeWhile (/="fixed base") (lines src) ++
    ["fixed base","mate crank @axle base @axle","mate rod @pin crank @pin",
     "mate rod @wrist piston @wrist","mate piston @guide base @guide gap=38"]))
  writeFile kin (unlines ("model static.assemble":take 4 (drop 1 (dropWhile (/="fixed base") (lines src)))))
  writeFile study "mechanism parts.kinematics\ndrive axle 0 360 steps=72\nresist piston @wrist -20 0 0\n"
  run study 0
  inspect "all 73 sidecar pump samples equal inline" $ \j ->
    case original of
      Right before -> lookupKey "samples" before == lookupKey "samples" j
      _ -> False
  writeFile kin "model static.assemble\nhinge axle crank @pin base @axle\n"
  report study 1
  -- The hinge must retain its axial gap, even with a nonzero rest roll.
  writeFile staticFile "base ← base.coscad\ncrank ← crank.coscad\nfixed base\nmate crank @axle base @axle roll=30 gap=2\n"
  writeFile kin "model static.assemble\nhinge axle crank @axle base @axle\n"
  writeFile study "model parts.kinematics\ndrive axle 0 10 steps=1\n"
  report study 0
  inspect "hinge keeps the fixed gap" $ \j ->
    maybe False (close 2.2) (lookupKey "minimum_sampled_clearance" j >>= lookupKey "gap_mm" >>= asNumber)
  writeFile (caseDir </> "both.coscad") "lead_ratio = -0.3183098861837907\ngap_size = 9\nprofile = ⭘ 2\npiece = box 1 1 1\nmain = box 30 30 30\n"
  let two key = writeFile staticFile ("a ← both.coscad:" ++ key ++ "\nb ← both.coscad:piece\nfixed a\nfixed b 10 0 0 0 0 0\n")
      fit err = writeFile study ("model static.assemble\nfit a b sliding radial a.gap_size " ++ err ++ " 8.9 9.1\n")
  two "piece"
  let variantSrc = "a ← both.coscad:piece\nb ← both.coscad\nfixed a\nfixed b 50 0 0 0 0 0\n"
  variants <- loadAssemblyText silent staticFile variantSrc
  assertT t "two named shapes from one source remain distinct on the plate"
    (either (const False) ((==2) . length . printVariants . arFlat) variants) ""
  fit "0.1"
  report study 0
  fit "0.2"
  report study 2
  inspect "overlapping fit bands are indeterminate" (isInfixOf "INDETERMINATE" . encode)
  -- The two boxes stand 9 mm apart, which is what gap_size says. The meshes are
  -- measured too, and a fit they cannot be reconciled with is refused.
  inspect "the measured gap is reported beside the band" $ \j ->
    case lookupKey "fits" j >>= asArray of
      Just [f] -> maybe False (close 9) (lookupKey "measured_gap_mm" f >>= asNumber)
      _ -> False
  writeFile study "model static.assemble\nfit a b sliding radial 9 0.005 0.1 0.2\n"
  report study 2
  inspect "a band outside the requirement fails" (isInfixOf "\"FAIL\"" . encode)
  writeFile study "model static.assemble\nfit a b sliding radial 0.15 0.05 0.05 0.25\n"
  report study 2
  inspect "a clearance tighter than the parts ever come is contradicted" (isInfixOf "never closer" . encode)
  writeFile study "model static.assemble\nfit a b retention diametral 0.01 0.005 0.001 0.02\n"
  report study 2
  inspect "an interference fit on parts that do not touch is contradicted" (isInfixOf "do not touch" . encode)
  writeFile staticFile "a ← both.coscad\nb ← both.coscad:piece\nfixed a\nfixed b\n"
  writeFile study "model static.assemble\nfit a b sliding radial 0.15 0.05 0.05 0.25\n"
  report study 2
  inspect "a sliding fit on overlapping parts is contradicted" (isInfixOf "overlap by" . encode)
  two "piece"
  fit "-1"
  report study 1
  fit "0"
  forM_ ["missing","gap_size","profile"] $ \key -> two key >> report study 1
  two "piece"
  let screw axis = writeFile kin ("model static.assemble\nworld-hinge turn a 0 0 1 0 0 0\nworld-slide rise b "
                                 ++ axis ++ "\ncouple turn rise a.lead_ratio 1\n")
  writeFile study "mechanism parts.kinematics\ndrive turn 0 360 steps=4\n"
  screw "0 0 2"
  report study 0
  inspect "negative 2 mm lead with 1 mm phase" $ \j ->
    case lookupKey "travel" j >>= lookupKey "rise" >>= asArray of
      Just [JNumber lo,JNumber hi] -> close lo (-1) && close hi 1
      _ -> False
  screw "0 0 0"
  report study 1
  screw "0 0 1"
  appendFile kin "couple turn rise 2 0\n"
  report study 1
  -- Move the right bearing 2 mm farther away. At 136 degrees the
  -- centre distance is 38.162 mm, beyond the 30+8 mm reach.
  forM_ ["four-bar.assemble","crank.coscad","rod.coscad"] $ \name -> copyFile (folder </> name) (dir </> name)
  writeFile (dir </> "base.coscad") "main = box 64 24 2 |> frame axle top top bak -15 0 0.2 |> frame other top top bak 17 0 0.2\n"
  run (dir </> "four-bar.assemble") 2
  inspect "proven lock-up preserves 53 poses" $ \j ->
    (lookupKey "failed_step" j >>= lookupKey "confirmed_lock") == Just (JBool True)
    && maybe False ((==53) . length) (lookupKey "samples" j >>= asArray)
  -- In contrast, a collinear parallelogram has a singular tangent.
  -- Reaching it is not evidence that no pose exists there.
  copyFile (folder </> "base.coscad") (dir </> "base.coscad")
  text <- readFile four
  writeFile (dir </> "toggle.assemble") (unlines (init (lines text) ++ ["drive leftAxis 30 0 steps=3"]))
  run (dir </> "toggle.assemble") 1
  inspect "numerical failure remains distinct" $ \j ->
    (lookupKey "failed_step" j >>= lookupKey "confirmed_lock") == Just (JBool False)
  -- A start on the toggle has a pose but no velocity. Static commands
  -- need only the pose, so the assembly still loads; the sweep does not run.
  let onToggle = unlines (map (unwords . map (\w -> if w `elem` ["initial=30","initial=-30"] then "initial=0" else w) . words) (init (lines text))
                          ++ ["drive leftAxis 0 150 steps=30"])
  writeFile (dir </> "start.assemble") onToggle
  loadedToggle <- loadAssemblyText silent (dir </> "start.assemble") onToggle
  assertT t "a toggle start still loads for static commands" (either (const False) (const True) loadedToggle) (either show (const "") loadedToggle)
  run (dir </> "start.assemble") 1
  -- A sweep that passes a limit does not cost the build page: the site
  -- warns, keeps the steps and links the playback that was written.
  let siteSrc = dir </> "site-src"
      siteOut = dir </> "site-out"
  createDirectoryIfMissing True siteSrc
  forM_ ["base.coscad","crank.coscad","rod.coscad","piston.coscad"] $ \name -> copyFile (folder </> name) (siteSrc </> name)
  writeFile (siteSrc </> "pump.assemble") (unlines (map (\l -> if take 1 (words l) == ["slide"] then "slide travel piston @guide base @guide initial=38 min=30 max=38" else l) (lines pumpText)))
  (siteEmit, siteDiags) <- collecting
  built <- processSite siteEmit siteOut [siteSrc </> "pump.assemble"]
  warned <- siteDiags
  assertT t "site survives a motion limit" (either (const False) (const True) built) (show built)
  assertT t "site warns about the limit" (any (\d -> case d of Warning m -> "limits exceeded" `isInfixOf` m; _ -> False) warned) (show warned)
  page <- readFile (siteOut </> "pump" </> "index.html")
  linked <- doesFileExist (siteOut </> "pump" </> "motion.html")
  assertT t "site links the playback it wrote" (linked && "motion.html" `isInfixOf` page) ""
  -- A slide starts clear of its own parent and then penetrates it.
  -- Connected parts, even with allow-contact, must still be checked.
  writeFile (dir </> "a.coscad") "main = box 4 4 4 |> frame topFace top top bak 0 0 0\n"
  writeFile (dir </> "b.coscad") "main = box 2 2 2 |> frame foot bot bot bak 0 0 0\n"
  let model = dir </> "test.assemble"
      setup = "a ← a.coscad\nb ← b.coscad\nfixed a\nslide lift b @foot a @topFace"
      trial suffix code = writeFile model (setup ++ suffix) >> run model code
  trial "\ndrive lift 2 -1 steps=3\nallow-contact a b\n" 2
  inspect "connected pair collision" $ \j -> case lookupKey "samples" j >>= asArray of
    Just rows -> any (\r -> case lookupKey "pairs" r >>= asArray of
      Just [pair] -> lookupKey "collision" pair == Just (JBool True)
      _ -> False) rows
    _ -> False
  trial " min=1\ndrive lift 2 0 steps=2\n" 2
  inspect "travel limit violation" $ \j -> case lookupKey "samples" j >>= asArray of
    Just [_,_,final] -> lookupKey "limits_exceeded" final == Just (JArray [JString "lift"])
    _ -> False
  trial "\ndrive lift 1 2 steps=2\nresist b @foot 0 0 -10\n" 0
  inspect "slider drive effort in N" $ \j -> maybe False (close 10) (lookupKey "peak_abs_effort" j >>= asNumber)
  forM_ ["\ndrive b 0 1 steps=2\n","\ndrive lift 0 2 steps=0\n"," min=2 max=1\ndrive lift 0 2 steps=2\n",
         "\nslide free b @foot a @topFace\ndrive missing 0 1 steps=3\n"] $ \bad -> trial bad 1
  -- Non-finite resist vectors are rejected in prepare, before sweeping.
  loadedA <- loadAssemblyText silent (dir </> "test.assemble") (setup ++ "\ndrive lift 1 2 steps=2\n")
  case loadedA of
    Left err -> failT t "nonfinite resist setup" (show err)
    Right ar -> case prepare defaultTolerance (arParts ar) (arConstraints ar)
                      [Moving (Link "lift" Slide "b" "foot" "a" "topFace" 1 Nothing Nothing),
                       Drive "lift" 1 2 2,
                       Resist "b" "foot" (0, 0, 1/0)] of
      Left msg -> assertT t "nonfinite resist rejected in prepare" ("nonfinite resist" `isInfixOf` msg) msg
      Right _ -> failT t "nonfinite resist rejected in prepare" "accepted Infinity resist force"
