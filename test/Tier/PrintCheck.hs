-- | `coscad printcheck`: sections, feet, the tip index, shallow starts and
-- overhang bands on shapes whose numbers can be worked out by hand.
module Tier.PrintCheck (printCheckTier) where

import Control.Monad (forM_)
import Data.List (isSuffixOf)
import Coscad.Backend (nativeCSGMesh)
import Coscad.Json (JValue (..), decode, lookupKey)
import Coscad.Mesh (Tri, meshMap)
import Coscad.Next (defaultNextOptions, processNext)
import Coscad.Parser (parseProgram)
import Coscad.PrintCheck
import qualified Coscad.PrintCheck.Gcode as G
import qualified Data.ByteString.Char8 as B
import Coscad.Report (Failure (..), silent)
import Data.Char (chr)
import System.IO (IOMode (..), hPutStr, withBinaryFile)
import Harness
import System.FilePath ((</>))

-- | The mesh of a source line `main = ...`, moved so its lowest point is at z = 3
-- (the check must find the bed itself).
meshOf :: String -> IO (Either String [Tri])
meshOf source = case parseProgram ("main = " ++ source) of
  Left e -> pure (Left e)
  Right (_, shape) -> fmap (meshMap (\(x, y, z) -> (x, y, z + 3))) <$> nativeCSGMesh shape

printCheckTier :: T -> IO ()
printCheckTier t = do
  section "sliced circular extrusions"
  let sliced feature command = G.parseSliced (B.pack (unlines
        ["; CHANGE_LAYER", "; Z_HEIGHT: 0.2", "; LINE_WIDTH: 1", "; FEATURE: " ++ feature,
         "G0 X10 Y0", command ++ " I-10 J0 E1"]))
  forM_ [("G3 X0 Y10", pi/2, (7,7)), ("G2 X0 Y-10", pi/2, (7,-7)),
         ("G2 X0 Y10", 3*pi/2, (-10,0)), ("G3 X0 Y-10", 3*pi/2, (-10,0)),
         ("G2", 2*pi, (-10,0)), ("G3", 2*pi, (-10,0))] $ \(cmd, sweep, witness@(wx,wy)) -> do
    let brim = G.slBrim (sliced "Brim" cmd)
    assertT t (cmd ++ " brim length and position")
      (abs (sum (map snd brim) - 10*sweep) < 1e-8 &&
       all (\((x,y),_) -> abs (x*x + y*y - 100) < 1e-8) brim) (show brim)
    assertT t (cmd ++ " deposits along the curve")
      (G.firstLayerNear (sliced "Outer wall" cmd) witness &&
       G.supportedAt (sliced "Support" cmd) (wx,wy,0.2) &&
       not (G.firstLayerNear (sliced "Outer wall" cmd) (5,5))) ""
  section "printcheck: what a mesh stands on"
  let near tol a b = abs (a - b) <= tol
      bodiesOf label source k = do
        mesh <- meshOf source
        case mesh >>= checkBodies of
          Left e -> failT t label e
          Right bs -> k bs
  -- a 10 x 10 x 20 post: contact 100, the same a millimetre up, tip index 100 * 5 / 20
  bodiesOf "post" "block 10 10 20" $ \bs -> case bs of
    [b] -> do
      assertT t "a post is one body with one foot" (length (bodyFeet b) == 1) (show (length (bodyFeet b)))
      assertT t "post: contact 100 mm2, 10 wide, 20 tall" (near 1e-6 (bodyContact b) 100 && near 1e-6 (bodyWidth b) 10 && near 1e-6 (bodyHeight b) 20) (show (bodyContact b, bodyWidth b, bodyHeight b))
      assertT t "post: section a millimetre up is the same" (map (fmap (near 1e-6 100) . footUp) (bodyFeet b) == [Just True]) (show (map footUp (bodyFeet b)))
      assertT t "post: no overhang, no shallow start" (all (near 1e-9 0) (bodyShallow b : bodyOverhang b)) (show (bodyShallow b, bodyOverhang b))
      case printCheckReport bs of
        report -> do
          let tip = case lookupKey "bodies" report of
                Just (JArray [body]) -> lookupKey "tip_index_mm2" body
                _ -> Nothing
          assertT t "post: tip index 25 mm2 in the report" (tip == Just (JNumber 25)) (show tip)
          assertT t "post: under the watch level, so flagged as a weak hold and nothing else" (kinds bs == ["weak-hold"]) (show (kinds bs))
          assertT t "post: one suggestion, naming a mouse ear" (case lookupKey "suggestions" report of Just (JArray [sug]) -> (case lookupKey "do" sug of Just (JString d) -> "mouse ear" `isIn` d; _ -> False); _ -> False) (show (lookupKey "suggestions" report))
    other -> failT t "a post is one body" (show (length other))
  -- an arch: two 4 x 4 legs under a 20 x 4 x 2 beam; the legs are two feet of one body
  bodiesOf "arch" "(box 4 4 10 |> move -8 0 5) ⊕ (box 4 4 10 |> move 8 0 5) ⊕ (box 20 4 2 |> move 0 0 11)" $ \bs -> case bs of
    [b] -> do
      assertT t "arch: two feet of 16 mm2, each 16 mm2 a millimetre up" (map (near 1e-6 16 . footContact) (bodyFeet b) == [True, True] && map (fmap (near 1e-6 16) . footUp) (bodyFeet b) == [Just True, Just True]) (show (bodyFeet b))
      assertT t "arch: footprint is the hull of both legs, 4 mm wide" (near 1e-6 (bodyWidth b) 4 && near 1e-6 (bodyContact b) 32) (show (bodyWidth b, bodyContact b))
      -- the beam's underside between the legs: 12 x 4 flat, 10 mm up
      assertT t "arch: 48 mm2 of flat overhang, none steeper" (case bodyOverhang b of [flat, mid, steep] -> near 1e-6 flat 48 && mid == 0 && steep == 0; _ -> False) (show (bodyOverhang b))
    other -> failT t "an arch is one body" (show (length other))
  -- a cone on its small end: it starts on a 1 mm radius and is 1.45 mm in radius a millimetre up
  bodiesOf "cone on its tip" "frustum 1 5 10" $ \bs -> case bs of
    [b] -> case bodyFeet b of
      [f] -> do
        let ratio = fmap (footContact f /) (footUp f)
        assertT t "cone: the foot grows as the radius squared (ratio about 0.5)" (maybe False (near 0.03 ((1.04 / 1.44) ^ (2 :: Int))) ratio) (show (footContact f, footUp f))
        assertT t "cone: not flagged for its start at a ratio above a third" ("small-start" `notElem` kinds bs) (show (kinds bs))
      fs -> failT t "cone: one foot" (show (length fs))
    other -> failT t "a cone is one body" (show (length other))
  bodiesOf "sharp cone" "frustum 0.3 6 6" $ \bs ->
    assertT t "a cone that starts on a point is flagged for its start" ("small-start" `elem` kinds bs && any (("starts on" `isIn`) . flagText) (bodyFlags bs)) (show (kinds bs))
  -- a wedge lying on its sloping side would need a rotation; a prism on an edge does the same:
  -- a square bar turned 15 degrees about its length rests on one edge, its underside 15 degrees from flat
  bodiesOf "tilted bar" "box 30 10 10 |> rotx 15" $ \bs -> case bs of
    [b] -> do
      assertT t "tilted bar: almost no contact, a shallow underside rising from the bed" (bodyContact b < 30 && bodyShallow b > 200) (show (bodyContact b, bodyShallow b))
      assertT t "tilted bar: flagged as a shallow start, with a flat foot suggested" (any (\f -> flagKind f == "shallow-start" && "rises from the bed" `isIn` flagText f && "flat foot" `isIn` flagSuggest f) (bodyFlags bs)) (show (kinds bs))
    other -> failT t "a bar is one body" (show (length other))
  -- two posts and a bead in the air: three bodies, the slender post first, the bead last
  bodiesOf "three bodies" "block 4 4 30 ⊕ (block 10 10 10 |> x 20) ⊕ (sphere 2 |> move 40 0 8)" $ \bs -> do
    assertT t "three bodies, weakest hold first, the one in the air last" (map (round . bodyHeight) bs == [30, 10, 10 :: Int] && map (null . bodyFeet) bs == [False, False, True]) (show (map bodyHeight bs))
    assertT t "the bead starts 6 mm up and is flagged" (case reverse bs of (b : _) -> near 0.05 (bodyStart b) 6; [] -> False) (show (map bodyStart bs))
    assertT t "the slender post is a weak hold, the cube is not, the bead is off the bed" (map (\f -> (flagBody f, flagKind f)) (bodyFlags bs) == [(1, "weak-hold"), (3, "off-bed")]) (show (kinds bs))
    assertT t "one line per body and two per flag" (length (printCheckLines bs) == 7) (unlines (printCheckLines bs))
  -- the command: an ASCII and a binary STL of one triangle-pair box give the same report
  dir <- tempDir "printcheck"
  let part = dir </> "post.coscad"
  writeFile part "main = block 10 10 20\n"
  r <- processPrintCheck part
  case r of
    Right report -> assertT t "command: schema and summary" (lookupKey "schema" report == Just (JString "coscad.printcheck/1") && (case lookupKey "summary" report of Just (JArray (JString l : _)) -> "tip index 25 mm2" `isIn` l; _ -> False)) (show (lookupKey "summary" report))
    Left (Failure code ls) -> failT t "command on a part" (show code ++ unlines ls)
  -- The slot can be open lengthwise and still catch an intact plug
  -- behind both lips. A straight-sided bridge is a negative control.
  let slot = "box 20 40 10 |> z 5 |> cut (box 6 42 4 |> z 1) |> cut (box 11 42 4 |> z 4)"
      checkSlot label source = checkSource label ("main = " ++ source ++ "\n")
      checkSource label source check = do
        let path = dir </> "slot.coscad"
        writeFile path source
        result <- processPrintCheck path
        case result of
          Right report -> case lookupKey "support_pockets" report of
            Just (JArray ps) -> assertT t label (check ps) (show ps)
            other -> failT t label (show other)
          Left (Failure _ ls) -> failT t label (unlines ls)
      trapped = pocket 6
      pocket opening n [p] = lookupKey "width_mm" p == Just (JNumber 11)
        && lookupKey "opening_mm" p == Just (JNumber opening)
        && case lookupKey "possible_exit_directions" p of
             Just (JArray dirs) -> length dirs == n
             _ -> False
      pocket _ _ _ = False
  checkSlot "T slot open at both ends" slot (trapped 2)
  checkSlot "diagonal T slot" (slot ++ " |> rotz 37 |> z 3") (trapped 2)
  checkSlot "T slot capped at both ends" "box 20 40 10 |> z 5 |> cut (box 6 36 4 |> z 1) |> cut (box 11 36 4 |> z 4)" (trapped 0)
  checkSlot "sealed cavity still has zero opening" "box 20 40 12 |> z 6 |> cut (box 11 30 6 |> z 6)" (pocket 0 0)
  checkSlot "straight clearance" "box 20 40 10 |> z 5 |> cut (box 11 42 7 |> z 2.5)" null
  checkSlot "slot opens up" (slot ++ " |> rotx 180") null
  checkSlot "unobstructed eave" "block 10 10 10 |> add (block 20 20 2 |> z 9)" null
  -- A narrow mouth can sit between all triangle centroids. Capping the
  -- ends must remove the exits without changing the downward opening.
  let slope :: Double -> Int -> Int -> String
      slope half len angle =
        "box 20 40 12 |> z 6 |> cut (poly " ++ show (-half) ++ " 0 " ++ show half
        ++ " 0 " ++ show half ++ " 2 5.5 2 5.5 5 0 7.75 -5.5 5 -5.5 2 " ++ show (-half)
        ++ " 2 |> extrude " ++ show len ++ " |> rotx 90 |> move 0 " ++ show (len `div` 2)
        ++ " -0.1) |> rotz " ++ show angle
  forM_ [36,42::Int] $ \len ->
    forM_ [1,1.5,2,3,4,4.8] $ \half ->
      forM_ [0,37,90::Int] $ \angle ->
        checkSlot ("sloped slot " ++ show (len,half,angle)) (slope half len angle)
          (pocket (2*half) (if len == 42 then 2 else 0))
  checkSlot "sloped-roof straight clearance"
    "box 20 40 12 |> z 6 |> cut (poly -5.5 0 5.5 0 5.5 5 0 7.75 -5.5 5 |> extrude 42 |> rotx 90 |> move 0 21 -0.1)" null
  checkSlot "sloped slot opens up" (slope 3 42 0 ++ " |> rotx 180") null
  -- The diamond bore on this actual rail used to produce a second
  -- pocket inside the web at z=6.1 depending on the bed rotation.
  let railDir = "models/extrusion-bending-test"
      rotation = " |> rotz -45"
  rail <- lines <$> readFile (railDir </> "pla-x2d/x2d/rail.coscad")
  assertT t "one rail orientation to vary" (length (filter (rotation `isSuffixOf`) rail) == 1) ""
  forM_ [-90,-60,-45,-30,-5,0,10,15,25,30,40,45,50,90,135::Int] $ \a -> do
    let turn line | rotation `isSuffixOf` line = take (length line - length rotation) line ++ " |> rotz " ++ show a
                  | otherwise = line
    checkSource ("250 mm rail, rotation " ++ show a) (unlines (map turn rail)) (pocket 6.2 1)
  standing <- readFile (railDir </> "span200/pla-x2d-standing/x2d/rail.coscad")
  checkSource "standing 200 mm rail" standing null
  -- A straight recess opposite the T-slot ties the earlier face scores.
  -- Without the pocket penalty the first candidate (bot) wins the tie.
  let railPart = dir </> "rail_orient.coscad"
      railAsm = dir </> "rail_orient.assemble"
  writeFile railPart ("main = " ++ slot ++ " |> cut (box 6 42 4 |> z 10)\n")
  -- A 20x40x10 box has 2800 mm² of surface. Each through cut
  -- replaces its opening with its perimeter, less the two end voids.
  -- The T-section adds 768 mm² and the top recess adds 136 mm².
  let checkOrientation hint mode face area = do
        writeFile railAsm ("rail ← rail_orient.coscad ×1" ++ hint ++ "\nfixed rail 0 0 0 0 0 0\n")
        rn <- processNext silent defaultNextOptions railAsm
        case rn of
          Left (Failure _ ls) -> failT t ("next " ++ mode) (unlines ls)
          Right () -> do
            mText <- readFile (dir </> "rail_orient_manifest.json")
            case decode mText of
              Right rep -> case lookupKey "variants" rep of
                Just (JArray [v]) -> do
                  let penalty = 2 * area / 3704
                      numeric key expected tol = case lookupKey key v of
                        Just (JNumber x) -> near tol x expected
                        _ -> False
                  assertT t ("next " ++ mode ++ " face " ++ face)
                    (lookupKey "down" v == Just (JString face) &&
                     lookupKey "orientation_mode" v == Just (JString mode)) (show v)
                  assertT t ("next " ++ mode ++ " pocket area and penalty")
                    (numeric "support_pocket_mm2" area 1e-6 &&
                     numeric "support_pocket_penalty" penalty 1e-8 &&
                     numeric "fff_score" ((560 - 3*440)/3704 - 0.075 - penalty) 0.00051) (show v)
                other -> failT t "next manifest variant" (show other)
              Left e -> failT t "next manifest parses" e
  checkOrientation "" "auto" "top" 0
  checkOrientation " ▽bot" "declared" "bot" 440
  -- a binary STL: one tetrahedron, corners (0,0,0) (4,0,0) (0,4,0) (0,0,4), normals left zero
  let f32 x = case (x :: Int) of
        0 -> [0, 0, 0, 0]
        _ -> [0, 0, 128, 64] -- 4.0, little-endian
      corner (x, y, z) = concatMap f32 [x, y, z]
      face (a, b, c) = replicate 12 0 ++ corner a ++ corner b ++ corner c ++ [0, 0]
      o = (0, 0, 0); px = (4, 0, 0); py = (0, 4, 0); pz = (0, 0, 4)
      tetra = replicate 80 0 ++ [4, 0, 0, 0] ++ concatMap face [(o, py, px), (o, px, pz), (o, pz, py), (px, py, pz)]
      binary = dir </> "tetra.stl"
  withBinaryFile binary WriteMode (\h -> hPutStr h (map chr tetra))
  rb <- processPrintCheck binary
  case rb of
    Right report -> case lookupKey "bodies" report of
      Just (JArray [body]) -> assertT t "binary STL: a tetrahedron 4 tall on about 7.6 mm2" (lookupKey "height_mm" body == Just (JNumber 4) && (case lookupKey "contact_mm2" body of Just (JNumber c) -> near 0.01 c (3.9 * 3.9 / 2); _ -> False)) (show (lookupKey "contact_mm2" body))
      other -> failT t "binary STL: one body" (show other)
    Left (Failure code ls) -> failT t "command on a binary STL" (show code ++ unlines ls)
  -- the sliced plate: the post's first layer at (100, 100), a brim line 2 mm outside each side
  let gcodeAt ox oy = unlines
        [ "; CHANGE_LAYER", "; Z_HEIGHT: 0.2", "; FEATURE: Outer wall", "; LINE_WIDTH: 0.5"
        , g "G1" ox oy False, g "G1" (ox + 10) oy True, g "G1" (ox + 10) (oy + 10) True, g "G1" ox (oy + 10) True, g "G1" ox oy True
        , "; FEATURE: Brim"
        , g "G1" (ox - 2) (oy - 2) False, g "G1" (ox + 12) (oy - 2) True, g "G1" (ox + 12) (oy + 12) True, g "G1" (ox - 2) (oy + 12) True, g "G1" (ox - 2) (oy - 2) True
        , "; CHANGE_LAYER", "; Z_HEIGHT: 0.4", "; FEATURE: Brim", g "G1" (ox + 30) oy False, g "G1" (ox + 60) oy True ]
      g code x y e = code ++ " X" ++ show (x :: Double) ++ " Y" ++ show (y :: Double) ++ (if e then " E.5" else "")
      plate = dir </> "post.gcode"
      field k v = lookupKey k v
      firstBody report = case field "bodies" report of
        Just (JArray (b : _)) -> Just b
        _ -> Nothing
  writeFile plate (gcodeAt 100 100)
  rg <- processPrintCheckWith (Just (plate, (100, 100))) part
  case rg of
    Right report -> do
      assertT t "G-code: lined up and used" ((field "gcode" report >>= field "used") == Just (JBool True)) (show (field "gcode" report))
      -- four lines of 14 mm at 0.5 mm wide; the second layer's brim line is not counted
      assertT t "G-code: 28 mm2 of first-layer brim goes to the post" ((firstBody report >>= field "brim_mm2") == Just (JNumber 28)) (show (firstBody report >>= field "brim_mm2"))
      -- contact 128, hull of the square and the four brim midpoints 13 wide: 128 * 13 / 2 / 20
      assertT t "G-code: the tip index with the brim is 41.6, over the watch level" ((firstBody report >>= field "tip_index_with_brim_mm2") == Just (JNumber 41.6) && field "flags" report == Just (JArray [])) (show (firstBody report >>= field "tip_index_with_brim_mm2", field "flags" report))
    Left (Failure code ls) -> failT t "command with G-code" (show code ++ unlines ls)
  rw <- processPrintCheckWith (Just (plate, (140, 100))) part
  case rw of
    Right report -> assertT t "G-code at the wrong position is not used, and the report says so" ((field "gcode" report >>= field "used") == Just (JBool False) && (firstBody report >>= field "brim_mm2") == Nothing && (case field "summary" report of Just (JArray ls) -> any (\l -> case l of JString m -> "was not used" `isIn` m; _ -> False) ls; _ -> False)) (show (field "gcode" report))
    Left (Failure code ls) -> failT t "command with misplaced G-code" (show code ++ unlines ls)
  -- supports: the arch, with a support line printed 0.2 mm under the middle of the beam
  let archPart = dir </> "arch.coscad"
      archPlate = dir </> "arch.gcode"
      leg x = [g "G1" (x - 2) 48 False, g "G1" (x + 2) 48 True, g "G1" (x + 2) 52 True, g "G1" (x - 2) 52 True, g "G1" (x - 2) 48 True]
  writeFile archPart "main = (box 4 4 10 |> move -8 0 5) ⊕ (box 4 4 10 |> move 8 0 5) ⊕ (box 20 4 2 |> move 0 0 11)\n"
  let supportPath cmd = unlines (["; CHANGE_LAYER", "; Z_HEIGHT: 0.2", "; FEATURE: Outer wall", "; LINE_WIDTH: 0.42"] ++ leg 42 ++ leg 58
        ++ ["; CHANGE_LAYER", "; Z_HEIGHT: 9.8", "; FEATURE: Support interface", g "G1" 44 50 False, cmd])
  writeFile archPlate (supportPath (g "G1" 56 50 True))
  ra <- processPrintCheckWith (Just (archPlate, (50, 50))) archPart
  case ra of
    Right report -> do
      let supported = firstBody report >>= field "overhang_supported_mm2" >>= field "0_15_deg"
      assertT t "supports: all 48 mm2 under the beam has support printed under it" (supported == Just (JNumber 48)) (show supported)
      assertT t "supports: the summary says how much overhang is supported" (case field "summary" report of Just (JArray (JString l : _)) -> "overhang 48 mm2 of which 48 supported" `isIn` l; _ -> False) (show (field "summary" report))
    Left (Failure code ls) -> failT t "command with supports" (show code ++ unlines ls)
  writeFile archPlate (supportPath "G2 X56 Y50 I6 J0 E1")
  curved <- processPrintCheckWith (Just (archPlate, (50, 50))) archPart
  case curved of
    Left (Failure code ls) -> failT t "command with curved support" (show code ++ unlines ls)
    Right report -> do
      let supported = firstBody report >>= field "overhang_supported_mm2" >>= field "0_15_deg"
      assertT t "a semicircle bending away from the beam supports only part of it"
        (case supported of Just (JNumber area) -> area > 0 && area < 48; _ -> False) (show supported)
  writeFile (dir </> "low.gcode") (unlines (["; CHANGE_LAYER", "; Z_HEIGHT: 0.2", "; FEATURE: Outer wall"] ++ leg 42 ++ leg 58
    ++ ["; CHANGE_LAYER", "; Z_HEIGHT: 5", "; FEATURE: Support", g "G1" 44 50 False, g "G1" 56 50 True]))
  rl <- processPrintCheckWith (Just (dir </> "low.gcode", (50, 50))) archPart
  case rl of
    Right report -> assertT t "supports that stop 5 mm below the beam do not count" ((firstBody report >>= field "overhang_supported_mm2" >>= field "0_15_deg") == Just (JNumber 0)) (show (firstBody report >>= field "overhang_supported_mm2"))
    Left (Failure code ls) -> failT t "command with low supports" (show code ++ unlines ls)
  writeFile (dir </> "x.txt") "nothing"
  rx <- processPrintCheck (dir </> "x.txt")
  case rx of
    Left (Failure 1 _) -> assertT t "another kind of file is an input error" True ""
    other -> failT t "another kind of file exits 1" (either (show . failExit) (const "ok") other)
  where
    kinds = map flagKind . bodyFlags
    isIn needle hay = any (\i -> take (length needle) (drop i hay) == needle) [0 .. length hay - length needle]
