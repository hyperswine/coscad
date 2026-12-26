-- | DXF export tier: arc recovery on polygons made here, the file read back,
-- the router notes, and `coscad export --dxf` end to end on plates whose
-- areas are worked out by hand. An area that matches the true circle (not the
-- inscribed polygon) is the evidence that a curve was recovered.
module Tier.Dxf
  ( dxfTier
  )
where

import Coscad.Dxf
import Data.List (isInfixOf)
import Harness
import System.Directory (doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

dxfTier :: T -> IO ()
dxfTier t = do
  section "dxf"
  pureDxfTests t
  cliDxfTests t

near :: Double -> Double -> Double -> Bool
near tol a b = abs (a - b) <= tol

-- | A regular polygon inscribed in a circle, counter-clockwise from angle 0.
ngon :: Int -> Double -> P2 -> [P2]
ngon n r (cx, cy) = [(cx + r * cos a, cy + r * sin a) | k <- [0 .. n - 1], let a = 2 * pi * fromIntegral k / fromIntegral n]

rotations :: [a] -> [[a]]
rotations xs = [drop k xs ++ take k xs | k <- [0 .. length xs - 1]]

pureDxfTests :: T -> IO ()
pureDxfTests t = do
  -- a whole inscribed polygon is a circle of the radius its vertices lie on
  case recoverArcs (ngon 50 7.5 (3, -2)) of
    Circle (cx, cy) r True -> assertT t "a 50-gon is one counter-clockwise circle of its own radius"
      (near 1e-9 cx 3 && near 1e-9 cy (-2) && near 1e-9 r 7.5) (show (cx, cy, r))
    other -> failT t "a 50-gon is one counter-clockwise circle of its own radius" (show (loopCounts other))
  case recoverArcs (reverse (ngon 100 4 (0, 0))) of
    Circle _ r False -> assertT t "a clockwise 100-gon is a clockwise circle" (near 1e-9 r 4) (show r)
    other -> failT t "a clockwise 100-gon is a clockwise circle" (show (loopCounts other))

  -- a polygon the author drew stays a polygon
  assertT t "a hexagon keeps its six straight edges" (loopCounts (recoverArcs (ngon 6 20 (0, 0))) == (0, 0, 6)) ""
  assertT t "a 24-gon is too coarse to be a curve" (loopCounts (recoverArcs (ngon 24 20 (0, 0))) == (0, 0, 24)) ""

  -- a slot as a hull leaves it: half of each 50-gon, joined vertex to vertex.
  -- Wherever the polygon starts, the answer is the true slot.
  let right = [p | p@(x, _) <- ngon 50 3 (10, 0), x > 10]
      left = [p | p@(x, _) <- ngon 50 3 (-10, 0), x < -10]
      -- counter-clockwise: the right half from its lowest point, then the left half
      slot = [p | p@(_, y) <- right, y < 0] ++ [p | p@(_, y) <- right, y >= 0] ++ [p | p@(_, y) <- left, y >= 0] ++ [p | p@(_, y) <- left, y < 0]
      trueSlot = 20 * 6 + pi * 9
      results = map recoverArcs (rotations slot)
      slotLoop = recoverArcs slot
      -- the same outline the other way round, as a hole in a plate
      slotHole = recoverArcs (reverse slot)
  assertT t "a hulled slot is two arcs and two tangent lines from every starting vertex"
    (all ((== (0, 2, 2)) . loopCounts) results) (show (map loopCounts (take 3 results)))
  assertT t "the slot has the area of true semicircles 6 mm apart, not of the facets"
    (all (near 1e-6 trueSlot . loopArea) results) (show (map loopArea (take 3 results), trueSlot))

  -- the file, read back
  let plate = Plate 0 6 (-30, -15) (30, 15)
        [ Layer "THROUGH" 6 True [polygonLoop [(-30, -15), (30, -15), (30, 15), (-30, 15)], Circle (0, 0) 4 False, slotLoop]
        , Layer "POCKET_2.50" 2.5 False [polygonLoop [(-25, 5), (-15, 5), (-15, 10), (-25, 10)]]
        ]
      text = renderDxf plate
  assertT t "the DXF is release 12 in millimetres" ("AC1009" `isInfixOf` text && "$INSUNITS" `isInfixOf` text) ""
  assertT t "rendering twice gives the same bytes" (text == renderDxf plate) ""
  case parseDxf text of
    Left err -> failT t "the DXF reads back" err
    Right loops -> do
      assertT t "the DXF reads back with each loop on its layer"
        (map fst loops == ["THROUGH", "THROUGH", "THROUGH", "POCKET_2.50"]) (show (map fst loops))
      assertT t "a read-back slot keeps its area through the bulges"
        (near 1e-4 trueSlot (loopArea (snd (loops !! 2)))) (show (loopArea (snd (loops !! 2))))
      assertT t "a read-back circle keeps its radius"
        (case snd (loops !! 1) of Circle _ r _ -> near 1e-6 r 4; _ -> False) ""

  -- router notes: which side the bit runs on decides what a corner is
  let square = polygonLoop [(0, 0), (10, 0), (10, 10), (0, 10)]
      through = Layer "THROUGH" 3 True [square, Circle (5, 5) 1 False]
      pocket = Layer "POCKET_1.00" 1 False [square, Circle (5, 5) 1 False]
  assertT t "the outside corners of a plate are no trouble, a hole under the bit's width is"
    (case routerNotes 3 through of [n] -> "1 hole is narrower" `isInfixOf` n; _ -> False) (show (routerNotes 3 through))
  assertT t "the corners of a pocket are inside corners, an island in it is not a hole"
    (case routerNotes 3 pocket of [n] -> "4 inside corners" `isInfixOf` n; _ -> False) (show (routerNotes 3 pocket))
  assertT t "a slot wider than the bit draws no note" (null (routerNotes 3 (Layer "THROUGH" 3 True [Circle (0, 0) 50 True, slotHole]))) ""
  assertT t "a slot narrower than the bit is an inside arc too tight"
    (any ("inside arcs are tighter" `isInfixOf`) (routerNotes 8 (Layer "THROUGH" 3 True [slotHole]))) ""

cliDxfTests :: T -> IO ()
cliDxfTests t = do
  exe <- findExecutable "coscad"
  case exe of
    Nothing -> failT t "coscad executable on PATH for DXF CLI tests" "run with `cabal test`"
    Just bin -> do
      dir <- tempDir "dxf"
      let run args = readProcessWithExitCode bin args ""
          export name src extra = do
            writeFile (dir </> name ++ ".coscad") src
            run (["export", "--dxf", dir </> name ++ ".coscad"] ++ extra)
          -- the loops of a written file, by layer
          layers name = either (const []) id . parseDxf <$> readFile (dir </> name ++ ".dxf")
          areaOf layer loops = sum [signed l | (n, l) <- loops, n == layer]
            where
              -- a CIRCLE reads back without its direction: beside an outline it is a hole
              signed l@(Circle {}) | length [() | (n, _) <- loops, n == layer] > 1 = negate (loopArea l)
              signed l = loopArea l
          circles layer loops = length [() | (n, Circle {}) <- loops, n == layer]

      -- a plate with two holes and a pocket
      (c1, o1, e1) <- export "plate"
        "plate = box 120 80 6\nmain = plate\n  |> cutat lft+fwd 10 10 0 (zcyl 2.75 20)\n  |> cutat rt+bak -10 -10 0 (zcyl 2.75 20)\n  |> cutat top 0 0 -1.5 (box 40 20 3)\n" []
      assertT t "export --dxf writes a plate and names its two layers"
        (c1 == ExitSuccess && "THROUGH" `isInfixOf` o1 && "POCKET_3.00" `isInfixOf` o1 && "6.00 mm thick" `isInfixOf` o1) (o1 ++ e1)
      defExists <- doesFileExist (dir </> "plate.dxf")
      assertT t "export --dxf without -o writes <name>.dxf beside the part" defExists ""
      p <- layers "plate"
      assertT t "the two drilled holes are DXF circles" (circles "THROUGH" p == 2) (show (circles "THROUGH" p))
      assertT t "the through layer has the plate's area less two true circles"
        (near 1e-3 (areaOf "THROUGH" p) (9600 - 2 * pi * 2.75 * 2.75)) (show (areaOf "THROUGH" p))
      assertT t "the pocket layer is the 40 x 20 floor" (near 1e-6 (areaOf "POCKET_3.00" p) 800) (show (areaOf "POCKET_3.00" p))

      -- curves a boolean cut: the corner is carried to the true circle
      (c2, o2, e2) <- export "notch" "main = box 60 30 4 |> cut (zcyl 8 10 |> y 15)\n" []
      n <- layers "notch"
      assertT t "a circle biting an edge leaves one arc and the area of a true half disc"
        (c2 == ExitSuccess && near 1e-3 (areaOf "THROUGH" n) (1800 - pi * 32)) (o2 ++ e2)
      (c3, o3, e3) <- export "twocirc" "main = (zcyl 10 4 |> x -6) |> add (zcyl 10 4 |> x 6)\n" ["--tool", "3.175"]
      tc <- layers "twocirc"
      assertT t "two overlapping discs meet where the true circles cross"
        (c3 == ExitSuccess && near 1e-3 (areaOf "THROUGH" tc) (200 * pi - (200 * acos 0.6 - 96))) (o3 ++ e3)
      assertT t "--tool reports the two inside corners where the discs meet" ("2 inside corners" `isInfixOf` o3) o3

      -- a hulled slot and a link between unequal circles take the tangent lines
      (c4, o4, e4) <- export "slot" "main = box 60 30 4 |> cut ((zcyl 3 10 |> x -10) |> hull (zcyl 3 10 |> x 10))\n" []
      s <- layers "slot"
      assertT t "a slot from two cylinders is 6 mm wide with true ends"
        (c4 == ExitSuccess && near 1e-3 (areaOf "THROUGH" s) (1800 - 120 - 9 * pi)) (o4 ++ e4)
      (c5, o5, e5) <- export "link" "main = (zcyl 6 4 |> x -10) |> hull (zcyl 3 4 |> x 10) |> cut (zcyl 2 9 |> x -10)\n" []
      l <- layers "link"
      let alpha = asin (3 / 20)
          hullArea = 36 * (pi + 2 * alpha) / 2 + 9 * (pi - 2 * alpha) / 2 + 9 * sqrt (400 - 9)
      assertT t "a link between a 6 and a 3 mm circle has their common tangents"
        (c5 == ExitSuccess && near 1e-3 (areaOf "THROUGH" l) (hullArea - 4 * pi)) (o5 ++ e5 ++ show (areaOf "THROUGH" l, hullArea - 4 * pi))

      -- rounded corners from a 2D offset
      (c6, o6, e6) <- export "rounded" "main = (poly -30 -15 30 -15 30 15 -30 15 \8623 \9679 4) |> extrude 5\n" []
      r <- layers "rounded"
      assertT t "an offset rectangle has four arcs and the area of true quarter circles"
        (c6 == ExitSuccess && "4 arc(s)" `isInfixOf` o6 && near 1e-3 (areaOf "THROUGH" r) (1800 + 180 * 4 + 16 * pi)) (o6 ++ e6)

      -- a drawn polygon stays one; --no-arcs keeps the facets
      (c7, o7, e7) <- export "hex" "main = prism 6 20 5 |> cut (zcyl 4 20)\n" []
      assertT t "a hexagonal plate keeps six straight edges around a circle"
        (c7 == ExitSuccess && "1 circle(s), 0 arc(s), 6 straight edge(s)" `isInfixOf` o7) (o7 ++ e7)
      (c8, o8, e8) <- export "hex" "main = prism 6 20 5 |> cut (zcyl 4 20)\n" ["--no-arcs"]
      assertT t "--no-arcs writes the hole as its 50 facets"
        (c8 == ExitSuccess && "0 circle(s), 0 arc(s), 56 straight edge(s)" `isInfixOf` o8) (o8 ++ e8)

      -- a step on top is a pocket layer with an island
      (c9, o9, e9) <- export "tee" "main = box 40 40 3 |> at top (box 20 20 3)\n" ["--stock", "5"]
      assertT t "a raised boss is a pocket around an island, and --stock notes the thickness"
        (c9 == ExitSuccess && "POCKET_3.00: 3.00 mm deep, 2 loop(s)" `isInfixOf` o9 && "the part is 6.00 mm thick, the sheet 5.00 mm" `isInfixOf` o9) (o9 ++ e9)

      -- what is not a plate is a design error, and nothing is written
      (c10, _, e10) <- export "ball" "main = box 20 20 5 |> add (sphere 6)\n" []
      ballWritten <- doesFileExist (dir </> "ball.dxf")
      assertT t "a part with sloped faces is refused with exit 2 and no file"
        (c10 == ExitFailure 2 && "not a flat plate" `isInfixOf` e10 && not ballWritten) e10
      (c11, _, e11) <- export "under" "main = box 40 40 3 |> at bot (box 20 20 3)\n" []
      assertT t "an undercut is refused with exit 2 and the advice to turn the part over"
        (c11 == ExitFailure 2 && "undercut" `isInfixOf` e11 && "rotx 180" `isInfixOf` e11) e11

      -- the options belong to --dxf
      (c12, _, e12) <- run ["export", "--openscad", dir </> "plate.coscad", "--tool", "3"]
      assertT t "--tool without --dxf is a usage error" (c12 == ExitFailure 1 && "goes with --dxf" `isInfixOf` e12) e12
      (c13, _, e13) <- run ["export", "--dxf", dir </> "plate.coscad", "--tool", "0"]
      assertT t "--tool must be a positive length" (c13 == ExitFailure 1 && "positive number of mm" `isInfixOf` e13) e13
      (c14, _, e14) <- run ["export", "--dxf", "--3mf", dir </> "plate.coscad"]
      assertT t "two formats at once are refused" (c14 == ExitFailure 1 && "choose one of" `isInfixOf` e14) e14
