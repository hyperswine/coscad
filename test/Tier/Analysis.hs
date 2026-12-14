module Tier.Analysis (analysisTier) where
import Harness
import Coscad.Belt
import Coscad.Flight
import Coscad.Gear
import Coscad.Hydro
import Coscad.Json
import Data.Functor.Identity (Identity (..))
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe)
import System.Directory (makeAbsolute)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

analysisTier :: T -> IO ()
analysisTier t = do
  section "float: hydrostatics against closed-form boxes"
  let cube = [((0,0,0),(0,1,0),(1,1,0)),((0,0,0),(1,1,0),(1,0,0)),((0,0,1),(1,0,1),(1,1,1)),((0,0,1),(1,1,1),(0,1,1))
             ,((0,0,0),(1,0,0),(1,0,1)),((0,0,0),(1,0,1),(0,0,1)),((0,1,0),(0,1,1),(1,1,1)),((0,1,0),(1,1,1),(1,1,0))
             ,((0,0,0),(0,0,1),(0,1,1)),((0,0,0),(0,1,1),(0,1,0)),((1,0,0),(1,1,0),(1,1,1)),((1,0,0),(1,1,1),(1,0,1))]
      close a b = abs (a-b) < 1e-9
  case submerged 0.25 cube of
    (v, Just (x,y,z)) -> assertT t "clipped cube volume and centre" (close v 0.25 && close x 0.5 && close y 0.5 && close z 0.125) (show (v,x,y,z))
    other -> failT t "clipped cube volume and centre" (show other)
  assertT t "nothing below the bottom" (fst (submerged (-1) cube) == 0) "volume"
  dir <- tempDir "analysis"
  let boxFile = dir </> "box.coscad"
      voidFile = dir </> "void.coscad"
      spec name extra = do
        let f = dir </> (name ++ ".json")
        writeFile f (encode (JObject (("schema",JString "coscad.float/1") : extra)))
        pure f
  writeFile boxFile "main = box 40 20 10 |> move 0 0 5\n"
  writeFile voidFile "main = (box 40 20 10 |> move 0 0 5) ⊖ (box 30 10 6 |> move 0 0 5)\n"
  half <- spec "half" [("body",JString boxFile),("density_g_cm3",JNumber 0.5),("heel_deg",JArray (map JNumber [0,10]))]
  result <- processFloat half
  let num path v = foldl (\acc k -> acc >>= lookupKey k) (Just v) path >>= asNumber
      heel10 v = case lookupKey "righting_curve" v >>= asArray of
        Just [_, r] -> lookupKey "righting_arm_mm" r >>= asNumber
        _ -> Nothing
      -- wall-sided box: T = 5, KB = 2.5, KG = 5, BM = W^2/(12 T)
      bm = 400 / 60; gm = 2.5 + bm - 5; phi = 10 * pi / 180
      gz = sin phi * (gm + bm / 2 * tan phi ^ (2::Int))
  case result of
    Left e -> failT t "half-density box" (show e)
    Right v -> do
      assertT t "half-density box drafts half its height" (maybe False (\d -> abs (d-5) < 1e-6) (num ["upright","draft_mm"] v)) (show v)
      assertT t "wall-sided righting arm at 10 degrees" (maybe False (\g -> abs (g-gz) < 1e-6) (heel10 v)) (show (heel10 v, gz))
      assertT t "symmetric box needs no trim" (maybe False (\a -> abs a < 1e-6) (num ["upright","static_trim_deg_bow_up"] v)) (show v)
  sealed <- processFloat voidFile
  case sealed of
    Left e -> failT t "sealed void floats the box" (show e)
    Right v -> assertT t "sealed void floats the box"
      (maybe False (\d -> abs (d - 6200*1.24/800) < 1e-6) (num ["upright","draft_mm"] v)) (show (num ["upright","draft_mm"] v))
  flooded <- spec "flooded" [("body",JString voidFile),("displacer",JString voidFile),("heel_deg",JArray [JNumber 0])]
  sinks <- processFloat flooded
  assertT t "plastic alone sinks" (either (const False) (\v -> (lookupKey "upright" v >>= lookupKey "floats") == Just (JBool False)) sinks) (show sinks)
  badKey <- spec "bad" [("body",JString boxFile),("densty",JNumber 1)]
  rejected <- processFloat badKey
  assertT t "unknown spec key rejected" (either (const True) (const False) rejected) (show rejected)

  section "gears: SG90 rack and pinion sweep"
  pinion <- makeAbsolute ("test" </> "fixtures" </> "gears" </> "pinion.coscad")
  rack <- makeAbsolute ("test" </> "fixtures" </> "gears" </> "rack.coscad")
  let gearSpecFile name sign = do
        let f = dir </> (name ++ ".json")
        writeFile f (encode (JObject
          [ ("schema",JString "coscad.gear-mesh/1")
          , ("driver",JObject [("part",JString pinion),("rotate",JObject [("axis",JArray (map JNumber [0,0,1]))])])
          , ("driven",JObject [("part",JString rack),("translate",JArray (map JNumber [sign,0,0]))])
          , ("teeth",JNumber 22),("driven_teeth",JNumber 0),("module_mm",JNumber 1.5),("face_mm",JNumber 4)
          , ("torque_n_mm",JNumber 176),("steps",JNumber 6) ]))
        pure f
  good <- gearSpecFile "mesh" (-1)
  report <- processGears good
  case report of
    Left e -> failT t "rack and pinion sweep" (show e)
    Right v -> do
      let at path = foldl (\acc k -> acc >>= lookupKey k) (Just v) path
          lewisDriver = at ["lewis","teeth"] >>= asArray >>= \rows -> case rows of
            r:_ -> lookupKey "root_stress_mpa" r >>= asNumber
            [] -> Nothing
      assertT t "meshes without interference" (at ["verdict"] == Just (JString "ok")) (show (at ["verdict"]))
      assertT t "backlash matches the designed 0.37 mm"
        (maybe False (\b -> b > 0.35 && b < 0.39) (at ["backlash","driver_pitch_mm","min"] >>= asNumber)) (show (at ["backlash"]))
      assertT t "at least one tooth pair always in contact"
        (maybe False (>= 1) (at ["contact_pairs","forward","min"] >>= asNumber)) (show (at ["contact_pairs"]))
      assertT t "Lewis root stress for 22 teeth"
        (maybe False (\s -> abs (s - (176/16.5) / (4*1.5*0.331)) < 1e-9) lewisDriver) (show lewisDriver)
  wrong <- gearSpecFile "reversed" 1
  (code,_,_) <- readProcessWithExitCode "coscad" ["analyze","gears",wrong,"-o",dir </> "reversed-report.json"] ""
  assertT t "reversed rack interferes and exits 2" (code == ExitFailure 2) (show code)
  assertT t "Lewis factor for a rack" (lewisFormFactor 0 == 0.485) "rack"

  section "gears: pressure angle, free play search, contact and notices"
  assertT t "20 degree Lewis Y for 22 teeth (Shigley 14-2)" (lewisFormFactorAt 20 22 == Right 0.331) (show (lewisFormFactorAt 20 22))
  assertT t "14.5 degree Lewis Y for 22 teeth" (lewisFormFactorAt 14.5 22 == Right 0.292) (show (lewisFormFactorAt 14.5 22))
  assertT t "14.5 degree Lewis Y for 12 teeth and a rack" (lewisFormFactorAt 14.5 12 == Right 0.210 && lewisFormFactorAt 14.5 0 == Right 0.390) "14.5"
  assertT t "14.5 degree teeth are weaker than 20 degree at every count"
    (and [either (const False) id ((<) <$> lewisFormFactorAt 14.5 z <*> lewisFormFactorAt 20 z) | z <- [0, 12, 17, 25, 40, 99, 250, 1000]]) "14.5 < 20"
  assertT t "20 degree Lewis Y at 400 teeth (Shigley 14-2)" (abs (lewisFormFactor 400 - 0.480) < 1e-12) (show (lewisFormFactor 400))
  assertT t "under 12 teeth takes the 12 tooth figure" (lewisFormFactor 9 == 0.245) (show (lewisFormFactor 9))
  assertT t "Lewis Y rises with tooth count" (let ys = map lewisFormFactor [12 .. 1000] in and (zipWith (<=) ys (drop 1 ys))) "monotone"
  assertT t "an unsupported pressure angle is refused" (either ("pressure_deg" `isInfixOf`) (const False) (lewisFormFactorAt 25 22)) (show (lewisFormFactorAt 25 22))
  -- a loose mesh: contact only from 0.55 to 0.9 of a tooth, periodic. Doubling
  -- from 1/256 probes 0.5 then 1.0 (the start again) and would miss it.
  let loose s = let f = s - fromIntegral (floor s :: Int) in f >= 0.55 && f < 0.9
  case runIdentity (freePlaySearch 1 (Identity . loose)) of
    Just s -> assertT t "free play search does not step over a tooth in a loose mesh" (abs (s - 0.55) < 1e-5) (show s)
    Nothing -> failT t "free play search does not step over a tooth in a loose mesh" "no contact found"
  case runIdentity (freePlaySearch 1 (\s -> Identity (s >= 0.003))) of
    Just s -> assertT t "free play search finds a tight contact" (abs (s - 0.003) < 1e-6) (show s)
    Nothing -> failT t "free play search finds a tight contact" "no contact found"
  assertT t "free play search reports no contact within a tooth" (runIdentity (freePlaySearch 1 (const (Identity False))) == Nothing) "none"
  let gearSpecWith name extra = do
        let f = dir </> (name ++ ".json")
        writeFile f (encode (JObject (
          [ ("schema",JString "coscad.gear-mesh/1")
          , ("driver",JObject [("part",JString pinion),("rotate",JObject [("axis",JArray (map JNumber [0,0,1]))])])
          , ("driven",JObject [("part",JString rack),("translate",JArray (map JNumber [-1,0,0]))])
          , ("teeth",JNumber 22),("driven_teeth",JNumber 0),("module_mm",JNumber 1.5),("face_mm",JNumber 4)
          , ("torque_n_mm",JNumber 176),("steps",JNumber 2) ] ++ extra)))
        pure f
  p25 <- gearSpecWith "pressure-25" [("pressure_deg",JNumber 25)]
  r25 <- processGears p25
  assertT t "pressure_deg 25 is refused before any meshing" (either (\e -> "pressure_deg" `isInfixOf` show e) (const False) r25) (show r25)
  p145 <- gearSpecWith "pressure-14-5" [("pressure_deg",JNumber 14.5)]
  r145 <- processGears p145
  case r145 of
    Left e -> failT t "14.5 degree rack and pinion" (show e)
    Right v -> do
      let at path = foldl (\acc k -> acc >>= lookupKey k) (Just v) path
          driverRow = at ["lewis","teeth"] >>= asArray >>= \rows -> case rows of
            r:_ -> Just r
            [] -> Nothing
      assertT t "14.5 degree Lewis stress uses the 14.5 degree Y"
        (maybe False (\s -> abs (s - (176/16.5) / (4*1.5*0.292)) < 1e-9) (driverRow >>= lookupKey "root_stress_mpa" >>= asNumber)) (show driverRow)
      assertT t "the pressure angle is reported" ((at ["lewis","pressure_deg"] >>= asNumber) == Just 14.5) (show (at ["lewis"]))
      assertT t "the mesh still sweeps ok" (at ["verdict"] == Just (JString "ok")) (show (at ["verdict"]))
      assertT t "contact was checked" (at ["contact_checked"] == Just (JBool True)) (show (at ["contact_checked"]))
      assertT t "backlash with no limit given is a notice"
        (maybe False (any (\n -> maybe False ("max_backlash_deg" `isInfixOf`) (asString n))) (at ["notices"] >>= asArray)) (show (at ["notices"]))
  noPlay <- gearSpecWith "no-backlash" [("backlash",JBool False)]
  rNoPlay <- processGears noPlay
  case rNoPlay of
    Left e -> failT t "backlash false" (show e)
    Right v -> do
      let at path = foldl (\acc k -> acc >>= lookupKey k) (Just v) path
      assertT t "backlash false says contact was not checked"
        (at ["contact_checked"] == Just (JBool False)
          && maybe False (any (\n -> maybe False ("not checked" `isInfixOf`) (asString n))) (at ["notices"] >>= asArray)) (show (at ["notices"]))
  -- two blocks that never meet within a "tooth": every step loses contact
  let farDriver = dir </> "far-driver.coscad"
      farDriven = dir </> "far-driven.coscad"
  writeFile farDriver "main = box 10 10 10\n"
  writeFile farDriven "main = box 10 10 10 |> move 50 0 0\n"
  let farFile = dir </> "far.json"
  writeFile farFile (encode (JObject
    [ ("schema",JString "coscad.gear-mesh/1")
    , ("driver",JObject [("part",JString farDriver),("rotate",JObject [("axis",JArray (map JNumber [0,0,1]))])])
    , ("driven",JObject [("part",JString farDriven),("translate",JArray (map JNumber [0,1,0]))])
    , ("ratio",JNumber 0.01),("sweep_deg",JNumber 10),("steps",JNumber 2) ]))
  rFar <- processGears farFile
  case rFar of
    Left e -> failT t "parts out of reach" (show e)
    Right v -> do
      let at path = foldl (\acc k -> acc >>= lookupKey k) (Just v) path
      assertT t "parts out of reach lose contact" (at ["verdict"] == Just (JString "loses contact")) (show (at ["verdict"]))
      assertT t "a step with no contact counts 0 pairs, not 1"
        ((at ["contact_pairs","forward","min"] >>= asNumber) == Just 0 && (at ["contact_pairs","backward","min"] >>= asNumber) == Just 0) (show (at ["contact_pairs"]))

  section "belt: path, screw torque and holding tension against hand arithmetic"
  let rB = 20 / pi
  case beltGeometry [((0,0),rB,1),((50,0),rB,1)] of
    Right g -> do
      assertT t "two equal pulleys: path is two spans and one circumference" (abs (bgLength g - 140) < 1e-9) (show (bgLength g))
      assertT t "two equal pulleys: half a turn of wrap each" (all (\w -> abs (w - pi) < 1e-9) (bgWraps g)) (show (bgWraps g))
    Left e -> failT t "two equal pulleys" e
  case beltGeometry [((0,0),10,1),((40,0),10,-1)] of
    Right g -> assertT t "crossed belt: spans are the inner tangents" (all (\l -> abs (l - sqrt (1600 - 400)) < 1e-9) (bgSpans g)) (show (bgSpans g))
    Left e -> failT t "crossed belt" e
  assertT t "pulleys that overlap are refused" (either (const True) (const False) (beltGeometry [((0,0),10,1),((5,0),10,-1)])) "overlap"
  assertT t "frictionless screw torque is load x lead / 2 pi"
    (case screwTorques 12 3.525 0 0 1 of (Just up, down) -> abs (up - 12 / (2*pi)) < 1e-9 && abs (down + 12 / (2*pi)) < 1e-9; _ -> False) "screw"
  assertT t "a steep enough friction locks the thread" (fst (screwTorques 12 1 0.6 0 1) == Nothing) "lock"
  let beltFile name extra = do
        let f = dir </> (name ++ ".json")
            pulleyB nm x more = JObject ([("name",JString nm),("at",JArray [JNumber x,JNumber 0]),("teeth",JNumber 20)] ++ more)
        writeFile f (encode (JObject ([("schema",JString "coscad.belt-drive/1")
          ,("belt",JObject [("pitch_mm",JNumber 2),("teeth",JNumber 70)])
          ,("pulleys",JArray [pulleyB "motor" 0 [("drive",JObject [])], pulleyB "load" 50 [("drag_n_mm",JNumber 20)]])] ++ extra)))
        pure f
  beltOk <- beltFile "belt" []
  beltRep <- processBelt beltOk
  case beltRep of
    Left e -> failT t "two-pulley belt drive" (show e)
    Right v -> do
      let at path = foldl (\acc k -> acc >>= lookupKey k) (Just v) path
      assertT t "belt fits its path" (maybe False (\x -> abs x < 1e-9) (at ["belt","belt_minus_path_mm"] >>= asNumber)) (show (at ["belt"]))
      assertT t "holding tension is half the pull: the slack span governs"
        (maybe False (\x -> abs (x - pi / 2) < 1e-6) (at ["tension","min_holding_n"] >>= asNumber)) (show (at ["tension"]))
      assertT t "drive torque equals the drag at equal pulleys"
        (maybe False (\x -> abs (x - 20) < 1e-9) (at ["drive","torque_needed_n_mm"] >>= asNumber)) (show (at ["drive"]))
      assertT t "no warnings" (at ["verdict"] == Just (JString "ok")) (show (at ["warnings"]))
  beltSlack <- beltFile "belt-slack" [("tension_n",JNumber 1)]
  (beltCode,_,beltErr) <- readProcessWithExitCode "coscad" ["analyze","belt",beltSlack,"-o",dir </> "belt-slack-report.json"] ""
  assertT t "a tension under the holding tension warns and exits 2" (beltCode == ExitFailure 2 && "goes slack" `isInfixOf` beltErr) (show (beltCode, beltErr))
  slackText <- readFile (dir </> "belt-slack-report.json")
  assertT t "a span pushed below zero tension is flagged goes_slack"
    (either (const False) (\v -> maybe False (any (\s -> lookupKey "goes_slack" s == Just (JBool True))) (lookupKey "spans" v >>= asArray)) (decode slackText)) (take 300 slackText)

  section "belt: geometry checks"
  let deg x = x * 180 / pi
      alpha = asin (20 / 100)
  case beltGeometry [((0,0),10,1),((100,0),30,1)] of
    Right g -> do
      assertT t "unequal open drive: the large pulley wraps over 180 degrees"
        (case bgWraps g of [a, b] -> abs (a - (pi - 2 * alpha)) < 1e-9 && abs (b - (pi + 2 * alpha)) < 1e-9; _ -> False) (show (map deg (bgWraps g)))
      assertT t "unequal open drive: closed-form length"
        (abs (bgLength g - (2 * sqrt (100 * 100 - 400) + 10 * (pi - 2 * alpha) + 30 * (pi + 2 * alpha))) < 1e-9) (show (bgLength g))
    Left e -> failT t "unequal open drive" e
  let beta = asin (40 / 45)
  case beltGeometry [((0,0),10,1),((45,0),30,-1)] of
    Right g -> assertT t "close crossed drive: both wrap about 304 degrees and the length is closed-form"
      (all (\w -> abs (w - (pi + 2 * beta)) < 1e-9) (bgWraps g) && abs (bgLength g - (2 * sqrt (45 * 45 - 1600) + 40 * (pi + 2 * beta))) < 1e-9)
      (show (map deg (bgWraps g), bgLength g))
    Left e -> failT t "close crossed drive" e
  let r20 = 20 / pi
      refused name needle r = assertT t name (either (needle `isInfixOf`) (const False) r) (either id (const "accepted") r)
  refused "an idler inside the loop on the wrong side is refused, not wrapped 357 degrees" "wrong way round"
    (beltGeometryNamed ["a","b","idler"] [((0,0),r20,1),((100,0),r20,1),((50,2),3,1)])
  case beltGeometryNamed ["a","b","idler"] [((0,0),r20,1),((100,0),r20,1),((50,2),3,-1)] of
    Right g -> assertT t "the same idler on the back of the belt wraps a little"
      (case bgWraps g of [_, _, w] -> w > 0 && w < pi / 2; _ -> False) (show (map deg (bgWraps g)))
    Left e -> failT t "the same idler on the back of the belt wraps a little" e
  refused "same-side pulleys that overlap are refused" "overlap" (beltGeometry [((0,0),10,1),((15,0),10,1)])
  refused "pulleys that only touch are refused" "overlap" (beltGeometry [((0,0),10,1),((20,0),10,1)])
  refused "non-neighbouring pulleys that overlap are refused" "overlap"
    (beltGeometry [((0,0),10,1),((100,0),10,1),((100,100),10,1),((0,100),10,1),((95,8),5,1)])
  refused "a span through a pulley it does not join is refused" "runs through"
    (beltGeometryNamed ["a","b","c","d"] [((0,0),30 / pi,1),((100,0),30 / pi,1),((100,100),30 / pi,1),((50,-9.5),3,1)])
  lift <- makeAbsolute ("models" </> "gt2-screw-lift" </> "belt-crank.json")
  liftRep <- processBelt lift
  case liftRep of
    Left e -> failT t "gt2-screw-lift belt crank" (show e)
    Right v -> do
      let at path = foldl (\acc k -> acc >>= lookupKey k) (Just v) path
          ws = [w | Just ls <- [at ["warnings"] >>= asArray], JString w <- ls]
      assertT t "gt2-screw-lift: the only warning is the screw with 5.2 teeth in mesh"
        (length ws == 1 && all ("teeth in mesh" `isInfixOf`) ws) (show ws)
      assertT t "gt2-screw-lift: path over the tensioner's travel is 534.45 to 546.88 mm"
        (case at ["tensioner","path_at_travel_mm"] >>= asArray >>= mapM asNumber of
           Just [lo, hi] -> abs (lo - 534.45) < 0.005 && abs (hi - 546.88) < 0.005
           _ -> False) (show (at ["tensioner"]))
      assertT t "gt2-screw-lift: the belt fits at a tensioner position" (maybe False (const True) (at ["tensioner","fit_at_mm"] >>= asNumber)) (show (at ["tensioner"]))
      assertT t "gt2-screw-lift: wraps add to one turn"
        (maybe False (\ws' -> abs (sum ws' - 360) < 1e-6) (at ["pulleys"] >>= asArray >>= mapM (\p -> lookupKey "wrap_deg" p >>= asNumber))) "wraps"
      assertT t "gt2-screw-lift: hold margin is the worse direction's own hold over its own pull"
        (maybe False and (at ["pulleys"] >>= asArray >>= mapM (\p -> do
            dirs <- lookupKey "by_direction" p >>= asArray
            let ms = [m | d <- dirs, Just m <- [lookupKey "hold_margin" d >>= asNumber]]
            pure (case lookupKey "hold_margin" p >>= asNumber of
                    Just m -> not (null ms) && abs (m - minimum ms) < 1e-12
                    Nothing -> null ms)))) "margins"

  section "belt: loads, tensioner, screws and spec checks"
  let pb nm x y more = JObject ([("name",JString nm),("at",JArray [JNumber x,JNumber y])] ++ more)
      beltSpecFile name beltObj pulleys extra = do
        let f = dir </> (name ++ ".json")
        writeFile f (encode (JObject ([("schema",JString "coscad.belt-drive/1"),("belt",JObject beltObj),("pulleys",JArray pulleys)] ++ extra)))
        pure f
      fieldAt v path = foldl (\acc k -> acc >>= lookupKey k) (Just v) path
      warningsOf v = [w | Just ls <- [fieldAt v ["warnings"] >>= asArray], JString w <- ls]
      teeth20 = ("teeth",JNumber 20)
  -- a three-pulley drive with a smooth tensioner, the belt cut to its path at travel 0
  triPath <- either (\e -> failT t "triangle path" e >> pure 0) (pure . bgLength)
    (beltGeometry [((0,0),r20,1),((80,0),r20,1),((40,30),8,1)])
  tri <- beltSpecFile "triangle" [("pitch_mm",JNumber 2),("length_mm",JNumber triPath)]
    [ pb "motor" 0 0 [teeth20,("drive",JObject [])], pb "load" 80 0 [teeth20,("drag_n_mm",JNumber 10)]
    , pb "idler" 40 30 [("pitch_radius_mm",JNumber 8),("tensioner",JObject [("along",JArray [JNumber 0,JNumber 1]),("from",JNumber (-5)),("to",JNumber 5)])] ] []
  triRep <- processBelt tri
  case triRep of
    Left e -> failT t "three pulleys with a tensioner" (show e)
    Right v -> assertT t "three pulleys with a tensioner: the belt fits at travel 0 and nothing warns"
      (maybe False (\x -> abs x < 1e-6) (fieldAt v ["tensioner","fit_at_mm"] >>= asNumber) && null (warningsOf v)) (show (fieldAt v ["tensioner"], warningsOf v))
  short <- beltSpecFile "short" [("pitch_mm",JNumber 2),("teeth",JNumber 68)]
    [pb "motor" 0 0 [teeth20,("drive",JObject [])], pb "load" 50 0 [teeth20,("drag_n_mm",JNumber 20)]] []
  shortRep <- processBelt short
  assertT t "a belt shorter than its path with no tensioner warns"
    (either (const False) (\v -> fieldAt v ["verdict"] == Just (JString "warnings") && any ("shorter than the path" `isInfixOf`) (warningsOf v)) shortRep) (show (fmap warningsOf shortRep))
  (shortCode,_,shortErr) <- readProcessWithExitCode "coscad" ["analyze","belt",short,"-o",dir </> "short-report.json"] ""
  assertT t "a belt shorter than its path exits 2" (shortCode == ExitFailure 2 && "shorter" `isInfixOf` shortErr) (show (shortCode, shortErr))
  halfTooth <- beltSpecFile "half-tooth" [("pitch_mm",JNumber 2),("teeth",JNumber 70.5)]
    [pb "motor" 0 0 [teeth20,("drive",JObject [])], pb "load" 50 0 [teeth20]] []
  halfRep <- processBelt halfTooth
  assertT t "a belt of 70.5 teeth is refused" (either (\e -> "whole number" `isInfixOf` show e) (const False) halfRep) (show halfRep)
  halfPulley <- beltSpecFile "half-pulley" [("pitch_mm",JNumber 2),("teeth",JNumber 70)]
    [pb "motor" 0 0 [("teeth",JNumber 20.5),("drive",JObject [])], pb "load" 50 0 [teeth20]] []
  halfPulleyRep <- processBelt halfPulley
  assertT t "a pulley of 20.5 teeth is refused" (either (\e -> "whole number" `isInfixOf` show e) (const False) halfPulleyRep) (show halfPulleyRep)
  wrongSide <- beltSpecFile "wrong-side" [("pitch_mm",JNumber 2),("length_mm",JNumber 300)]
    [pb "a" 0 0 [teeth20,("drive",JObject [])], pb "b" 100 0 [teeth20], pb "idler" 50 2 [("pitch_radius_mm",JNumber 3)]] []
  wrongRep <- processBelt wrongSide
  assertT t "a wrong-side idler is an input error naming the idler"
    (either (\e -> "idler" `isInfixOf` show e && "wrong way round" `isInfixOf` show e) (const False) wrongRep) (show wrongRep)
  -- journal friction this large against these pulleys feeds back without limit
  let rough = ("bearing",JObject [("radius_mm",JNumber 40),("friction",JNumber 0.3)])
  stuck <- beltSpecFile "stuck" [("pitch_mm",JNumber 2),("length_mm",JNumber 200)]
    [pb "a" 0 0 [teeth20,("drive",JObject [])], pb "b" 60 0 [teeth20,("drag_n_mm",JNumber 5),rough], pb "c" 30 40 [teeth20,rough]]
    [("tension_n",JNumber 5)]
  stuckRep <- processBelt stuck
  case stuckRep of
    Left e -> failT t "tensions that do not settle" (show e)
    Right v -> do
      assertT t "tensions that do not settle warn instead of reporting runaway figures"
        (any ("do not settle" `isInfixOf`) (warningsOf v)) (show (warningsOf v))
      assertT t "no runaway torque or tension is reported"
        (fieldAt v ["drive","torque_needed_n_mm"] == Just JNull
          && maybe False (all (\s -> lookupKey "tension_max_n" s == Just JNull)) (fieldAt v ["spans"] >>= asArray)) (show (fieldAt v ["drive"]))
  let lift12 raises = ("screw",JObject ([("lead_mm",JNumber 12),("radius_mm",JNumber 3.525),("friction",JNumber 0),("axial_n",JNumber 10)]
                                        ++ maybe [] (\r -> [("raises",JString r)]) raises))
      screwPulls raises = do
        f <- beltSpecFile ("screw-" ++ fromMaybe "default" raises) [("pitch_mm",JNumber 2),("teeth",JNumber 70)]
          [pb "motor" 0 0 [teeth20,("drive",JObject [])], pb "screw" 50 0 [teeth20,lift12 raises]] [("tension_n",JNumber 20)]
        rep <- processBelt f
        pure (either (const Nothing) (\v -> do
          rows <- fieldAt v ["pulleys"] >>= asArray
          dirs <- case rows of
            [_, s] -> lookupKey "by_direction" s >>= asArray
            _ -> Nothing
          ps <- mapM (\d -> lookupKey "belt_pull_n" d >>= asNumber) dirs
          tq <- fieldAt v ["drive","torque_needed_n_mm"] >>= asNumber
          pure (ps, tq)) rep)
      liftPull = 10 * 12 / (2 * pi) / r20
      near a b' = abs (a - b') < 1e-9
  forwardRaise <- screwPulls Nothing
  assertT t "screw: forward raises, reverse lowers (the load drives the belt back)"
    (case forwardRaise of Just ([f, r], tq) -> near f liftPull && near r (negate liftPull) && near tq (10 * 12 / (2 * pi)); _ -> False) (show forwardRaise)
  reverseRaise <- screwPulls (Just "reverse")
  assertT t "screw: raises reverse swaps the directions"
    (case reverseRaise of Just ([f, r], _) -> near f (negate liftPull) && near r liftPull; _ -> False) (show reverseRaise)
  bothRaise <- screwPulls (Just "both")
  assertT t "screw: raises both charges the raising torque each way"
    (case bothRaise of Just ([f, r], _) -> near f liftPull && near r liftPull; _ -> False) (show bothRaise)
  let (upF, downF) = screwTorques 12 3.525 0.3 46.5 1
      tanL = 12 / (2 * pi * 3.525)
      mu' = 0.3 / cos (46.5 * pi / 180)
  assertT t "screw lowering torque is W r (mu sec b - tan l) / (1 + mu sec b tan l)"
    (near downF (3.525 * (mu' - tanL) / (1 + mu' * tanL)) && maybe False (\u -> near u (3.525 * (tanL + mu') / (1 - mu' * tanL))) upF) (show (upF, downF))
  -- the teeth and spans carry an overhauling load as much as a resisting one:
  -- frictionless, the load lowering is as hard to hold as the load rising
  let heavyHolding raises = do
        f <- beltSpecFile ("overhaul-" ++ raises) [("pitch_mm",JNumber 2),("teeth",JNumber 70)]
          [ pb "motor" 0 0 [teeth20,("drive",JObject [])]
          , pb "screw" 50 0 [teeth20,("screw",JObject [("lead_mm",JNumber 12),("radius_mm",JNumber 3.525),("friction",JNumber 0),("axial_n",JNumber 300),("raises",JString raises)])] ]
          [("tension_n",JNumber 5)]
        rep <- processBelt f
        pure (either (const Nothing) (\v -> fieldAt v ["tension","min_holding_n"] >>= asNumber) rep)
  heavyForward <- heavyHolding "forward"
  heavyBoth <- heavyHolding "both"
  assertT t "an overhauling screw needs the same holding tension as a lifting one"
    (case (heavyForward, heavyBoth) of (Just a, Just b') -> a > 0 && abs (a - b') < 1e-6 * b'; _ -> False) (show (heavyForward, heavyBoth))

  section "flight: vortex lattice against wing theory"
  assertT t "LU solve with pivoting" (luSolve 2 [0,1,2,3] [[1,8]] == Right [[2.5,1]]) (show (luSolve 2 [0,1,2,3] [[1,8]]))
  let rectWing = JObject [("name",JString "wing"),("mirror",JBool True),("cl_max",JNumber 2),("sections",JArray
        [ JObject [("le",JArray (map JNumber [0,0,0])),("chord",JNumber 100)]
        , JObject [("le",JArray (map JNumber [0,300,0])),("chord",JNumber 100)] ])]
      tail' inc = JObject [("name",JString "stab"),("mirror",JBool True),("sections",JArray
        [ JObject [("le",JArray (map JNumber [300,0,0])),("chord",JNumber 60),("incidence_deg",JNumber inc)]
        , JObject [("le",JArray (map JNumber [300,100,0])),("chord",JNumber 60),("incidence_deg",JNumber inc)] ])]
      flightFile name cgX surfaces = do
        let f = dir </> (name ++ ".json")
        writeFile f (encode (JObject [("schema",JString "coscad.flight/1"),("mass_g",JNumber 150)
          ,("cg_mm",JArray (map JNumber [cgX,0,0])),("surfaces",JArray surfaces)]))
        pure f
      field path v = foldl (\acc k -> acc >>= lookupKey k) (Just v) path >>= asNumber
  rectFile <- flightFile "rect" 20 [rectWing]
  rectReport <- processFlight rectFile
  case rectReport of
    Left e -> failT t "rectangular AR 6 wing" (show e)
    Right v -> do
      -- Helmbold 4.53, lifting line about 4.3, vortex-lattice references about 4.2-4.3
      assertT t "AR 6 rectangular lift slope" (maybe False (\a -> a > 4.15 && a < 4.4) (field ["stability","cl_alpha_per_rad"] v)) (show (field ["stability","cl_alpha_per_rad"] v))
      assertT t "rectangular wing neutral point near quarter chord"
        (maybe False (\x -> x > 0.22 && x < 0.26) (field ["stability","neutral_point_fraction_mac"] v)) (show (field ["stability","neutral_point_fraction_mac"] v))
      assertT t "MAC of a rectangle is its chord" (maybe False (\c -> abs (c - 100) < 1e-9) (field ["reference","mac_mm"] v)) "mac"
  stable <- flightFile "stable" 30 [rectWing, tail' (-3)]
  stableReport <- processFlight stable
  case stableReport of
    Left e -> failT t "wing and tail trim" (show e)
    Right v -> do
      assertT t "wing and tail trim with positive lift" ((lookupKey "verdict" v >>= asString) == Just "ok") (show (lookupKey "verdict" v, lookupKey "trim" v))
      -- tail volume 0.55: NP about 25 + 0.55 x 100 x (a_t/a_w)(1 - de/da), near 48 mm
      assertT t "tail moves the neutral point aft of the wing's"
        (maybe False (\x -> x > 40 && x < 58) (field ["stability","neutral_point_x_mm"] v)) (show (field ["stability","neutral_point_x_mm"] v))
  tailHeavy <- flightFile "tail-heavy" 200 [rectWing, tail' (-3)]
  (flightExit,_,_) <- readProcessWithExitCode "coscad" ["analyze","flight",tailHeavy,"-o",dir </> "tail-heavy-report.json"] ""
  assertT t "CG behind the neutral point is unstable and exits 2" (flightExit == ExitFailure 2) (show flightExit)
  heavyText <- readFile (dir </> "tail-heavy-report.json")
  assertT t "non-finite results are written as null" (either (const False) (const True) (decode heavyText)) (take 200 heavyText)
