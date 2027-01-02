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
  report "models/pascal-press/travel.analysis" 0
  inspect "Pascal press clears both bores throughout the stroke" $ \j ->
    lookupKey "pass" j == Just (JBool True)
    && fmap length (lookupKey "samples" j >>= asArray) == Just 11
    && fmap (map (lookupKey "status")) (lookupKey "fits" j >>= asArray) == Just (replicate 2 (Just (JString "PASS")))
  let preloadValue label key j = do
        rows <- lookupKey "preloads" j >>= asArray
        [row] <- pure [r | r <- rows, lookupKey "name" r == Just (JString label)]
        lookupKey key row >>= asNumber
      matches label key expected j = maybe False (close expected) (preloadValue label key j)
  report "models/rail-quick-lock/preload.analysis" 0
  inspect "quick lock takes up the gap before loading the rail" $ \j ->
    matches "open" "force_n" 3.75 j && matches "open" "additional_n" 0 j
    && matches "open" "contact_n" 0 j && matches "locked" "contact_n" 156.37454982 j
    && matches "locked" "travel_mm" 1.452 j
    && matches "locked" "contact_at_mm" 0.94117647 j
    && matches "locked" "takeup_n" 23.52941176 j
    && matches "locked" "additional_n" 156.37454982 j
    && matches "locked" "force_n" 179.90396158 j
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
  -- Friction from declared loads. The screw turns 1 rad for 0.3183 mm of rise, so a
  -- drag of F newtons on the slide costs 0.3183 F N mm at the hinge, and a bearing
  -- load of 10 N at 5 mm costs 50 mu N mm. PLA on PLA along the layers is estimated
  -- at 0.15..0.40 sliding and 0.20..0.45 static.
  let sweepLine = "mechanism parts.kinematics\ndrive turn 0 360 steps=4\n"
      rubbing = "friction rise pla-pla along normal=10\nfriction turn PLA-pla along normal=10 radius=5\n"
      rate = 0.3183098861837907
      effortRange key j = case lookupKey "friction" j >>= lookupKey "drive_effort" >>= lookupKey key >>= asArray of
        Just [JNumber lo,JNumber hi] -> Just (lo,hi)
        _ -> Nothing
      near (lo,hi) (a,b) = abs (lo-a) < 1e-6 && abs (hi-b) < 1e-6
      checked name j = [st | c <- maybe [] id (lookupKey "friction" j >>= lookupKey "checks" >>= asArray)
                           , lookupKey "check" c == Just (JString name), Just (JString st) <- [lookupKey "status" c]]
  writeFile study (sweepLine ++ rubbing ++ "available 1\n")
  report study 0
  inspect "drag is carried to the drive through the joint ratios" $ \j ->
    maybe False (near ((7.5 + 1.5*rate)/1000,(20 + 4*rate)/1000)) (effortRange "sliding" j)
    && maybe False (near ((10 + 2*rate)/1000,(22.5 + 4.5*rate)/1000)) (effortRange "breakaway" j)
  inspect "an estimate is reported as one" (isInfixOf "\"basis\":\"estimate\"" . filter (/= ' ') . encode)
  writeFile study (sweepLine ++ rubbing ++ "available 0.015\n")
  report study 2
  inspect "a drive inside the friction range is indeterminate" ((== ["INDETERMINATE"]) . checked "available")
  writeFile study (sweepLine ++ rubbing ++ "available 0.001\nreturn rise 1\n")
  report study 2
  inspect "a drive below the range fails" ((== ["FAIL"]) . checked "available")
  inspect "a return force under the chain's static friction fails" ((== ["FAIL"]) . checked "return")
  -- A measured table replaces the estimate for its pair and lay, and nothing else changes.
  writeFile (caseDir </> "measured.json")
    "{\"schema\": \"coscad.friction/1\", \"entries\": [{\"pair\": \"pla-pla\", \"lay\": \"along\", \"static\": [0.1, 0.1], \"kinetic\": [0.1, 0.1], \"source\": \"coupon\"}]}"
  writeFile study (sweepLine ++ "friction-table measured.json\n" ++ rubbing ++ "available 0.006\n")
  report study 0
  inspect "measured entries narrow the range to a verdict" $ \j ->
    maybe False (near ((5 + rate)/1000,(5 + rate)/1000)) (effortRange "sliding" j)
    && isInfixOf "\"basis\":\"measured\"" (filter (/= ' ') (encode j))
  -- Use a single slide so the demand reads directly in newtons.
  writeFile kin "model static.assemble\nworld-slide move b 1 0 0\n"
  writeFile (caseDir </> "crossing.json")
    "{\"schema\":\"coscad.friction/1\",\"entries\":[{\"pair\":\"pla-pla\",\"lay\":\"along\",\"static\":[0.2,0.3],\"kinetic\":[0.15,0.45]}]}"
  forM_ [("1.8",2,"FAIL"),("3.1",2,"INDETERMINATE"),("4.5",0,"PASS")] $ \(supply,code,verdict) -> do
    writeFile study (unlines ["mechanism parts.kinematics","drive move 0 1 steps=1","friction-table crossing.json",
                              "friction move pla-pla along normal=10","available " ++ supply])
    report study code
    inspect ("drive must cover starting and sliding at " ++ supply ++ " N") $ \j ->
      checked "available" j == [verdict]
      && isInfixOf "\"required\":[2,4.5]" (filter (/= ' ') (encode j))
  let slideStudy rows = writeFile study (unlines (["mechanism parts.kinematics","drive move 0 1 steps=1"] ++ rows))
      squeeze = "preload seal interference=0.3 stiffness=100 mate=200 retained=0.5"
  slideStudy ["friction move pla-pla along preload=seal",squeeze,"available 4.5",
              "preload rigid interference=0.3 stiffness=100",
              "preload gap interference=-1 stiffness=100",
              "preload seat closure=1.5 takeup=1 free=10 stiffness=100 mate=20",
              "preload past closure=2.1 takeup=1 free=10 stiffness=100 mate=20"]
  report study 0
  inspect "series members share displacement, relaxation scales the normal load" $ \j ->
    matches "seal" "initial_n" 20 j && matches "seal" "force_n" 10 j
    && matches "rigid" "force_n" 30 j && matches "gap" "force_n" 0 j
    && matches "seat" "force_n" 10 j && matches "past" "force_n" 20 j
    && maybe False (near (2,4.5)) (effortRange "breakaway" j)
  -- Before seating the take-up load bends the member and presses on nothing.
  slideStudy ["preload clamp closure=0.15 takeup=0.941 free=25 stiffness=306",
              "friction move pla-pla along preload=clamp"]
  report study 0
  inspect "a preload that has not seated gives friction no normal load" $ \j ->
    matches "clamp" "force_n" 3.75 j && maybe False (near (0,0)) (effortRange "breakaway" j)
  slideStudy ["preload clamp closure=1.141 takeup=0.941 free=25 stiffness=50 retained=0.5",
              "friction move pla-pla along preload=clamp"]
  report study 0
  inspect "after seating friction takes the retained load past the take-up" $ \j ->
    matches "clamp" "contact_n" 5 j && maybe False (near (1,2.25)) (effortRange "breakaway" j)
  writeFile (caseDir </> "anyway.json")
    "{\"schema\":\"coscad.friction/1\",\"entries\":[{\"pair\":\"pla-pla\",\"lay\":\"any\",\"static\":[0.1,0.1],\"kinetic\":[0.09,0.09]}]}"
  slideStudy ["friction-table anyway.json","friction move pla-pla along normal=10"]
  report study 0
  inspect "a measured any row answers a direction that has only an estimate" $ \j ->
    maybe False (near (1,1)) (effortRange "breakaway" j)
  forM_ [[squeeze,squeeze],["friction move pla-pla along preload=unknown"],
         [squeeze,"friction move pla-pla along normal=5 preload=seal"],
         ["preload x closure=1 stiffness=100"],["preload x interference=1 stiffness=0"],
         ["preload x interference=1 stiffness=1 mate=-1"],["preload x interference=1 stiffness=1 retained=1.1"],
         ["preload x interference=1e200 stiffness=1e200"]] $ \rows ->
    slideStudy rows >> report study 1
  screw "0 0 2"
  forM_ [ rubbing ++ "available 0\n", "friction rise pla-glass along normal=1\n", "friction turn pla-pla along normal=1\n"
        , "friction rise pla-pla along normal=1 radius=2\n", "friction nowhere pla-pla along normal=1\n"
        , "available 1\n", "friction rise pla-pla sideways normal=1\n" ] $ \line ->
    writeFile study (sweepLine ++ line) >> report study 1
  -- Binding and play need no motion. A slide 10 mm long pushed 4 mm off its axis
  -- binds for a static coefficient of 1.25 or more; PLA across the layers is 0.30..0.65.
  let fitLine = "model static.assemble\nfit a b sliding radial a.gap_size 0.1 8.9 9.1\n"
  let firstFit = "fit a b sliding linear 9 0 9 9"
      otherFit = "fit b a sliding linear 12 0 12 12"
  forM_ [[firstFit,otherFit],[otherFit,firstFit]] $ \rows -> do
    writeFile study (unlines (["model static.assemble"] ++ rows ++ ["play stack limit=10 a b"]))
    report study 1
  let coupon lay = "{\"pair\":\"pla-pla\",\"lay\":\"" ++ lay ++ "\",\"static\":[0.1,0.1],\"kinetic\":[0.09,0.09]}"
  writeFile (caseDir </> "directions.json")
    ("{\"schema\":\"coscad.friction/1\",\"entries\":[" ++ coupon "along" ++ "," ++ coupon "across" ++ "]}")
  let guideStudy table = writeFile study (fitLine ++ "friction-table " ++ table ++ "\nguide pin pla-pla any length=10 arm=10\n")
  guideStudy "directions.json"
  report study 0
  inspect "any spans the two calibrated directions" $ \j ->
    checked "guide" j == ["PASS"] && isInfixOf "\"basis\":\"measured\"" (filter (/= ' ') (encode j))
  guideStudy "measured.json"
  report study 2
  inspect "any keeps the other direction's estimate" ((== ["INDETERMINATE"]) . checked "guide")
  writeFile study (fitLine ++ "guide stem pla-pla across length=10 arm=4 gap=0.4\nplay stack limit=20 a b\n")
  report study 0
  inspect "a guide pushed near its axis passes, and the chain's play is twice the radial band" $ \j ->
    checked "guide" j == ["PASS"] && checked "play" j == ["PASS"]
    && isInfixOf "\"worst_case_mm\":[17.8,18.2]" (filter (/= ' ') (encode j))
  writeFile study (fitLine ++ "guide stem pla-pla across length=10 arm=10\n")
  report study 2
  inspect "an arm inside the binding range is indeterminate" ((== ["INDETERMINATE"]) . checked "guide")
  writeFile study (fitLine ++ "guide stem pla-pla across length=10 arm=20\nplay stack limit=18 a b\n")
  report study 2
  inspect "a long arm binds, and play astride its limit is indeterminate" $ \j ->
    checked "guide" j == ["FAIL"] && checked "play" j == ["INDETERMINATE"]
  forM_ ["friction rise pla-pla along normal=1\n", "play stack limit=1 a c\n", "play stack limit=1 a\n"] $ \line ->
    writeFile study (fitLine ++ line) >> report study 1
  writeFile study sweepLine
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
