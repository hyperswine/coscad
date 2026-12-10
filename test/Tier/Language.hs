-- | Shape definitions (`NAME = shape (a, b) ...`) and `sweep`.
module Tier.Language
  ( languageTier
  )
where

import Coscad.Backend (nativeCSGMesh, nativeMesh)
import Coscad.Codegen (renderScad)
import Coscad.Geometry (bbox, datumPoints, resolve)
import Coscad.Mesh (meshBounds, meshVolume)
import Coscad.Parser (parseProgramNamed)
import Coscad.Shape
import Coscad.Sweep (sweepStations)
import Coscad.Words (renderWords)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import Harness

languageTier :: T -> IO ()
languageTier t = do
  section "shape definitions and sweep"
  let p = parseProgramNamed "t.coscad"
      near a b = abs (a - b) <= 1e-6 * max 1 (abs b)
      near3 (a, b, c) (x, y, z) = near a x && near b y && near c z
      solid name src check = case p src of
        Left e -> failT t name e
        Right (_, m) -> nativeCSGMesh m >>= \r -> case r of
          Left e -> failT t name e
          Right tris -> assertT t name (check (meshVolume tris) (meshBounds tris)) (show (meshVolume tris, meshBounds tris))

  -- shape definitions -------------------------------------------------
  solid "a shape definition is its body with the arguments bound"
    "bar = shape (w, h) box w 2 h\nmain = bar 10 3\n"
    (\v (lo, hi) -> near v 60 && near3 lo (-5, -1, -1.5) && near3 hi (5, 1, 1.5))
  solid "arguments are full arithmetic, read where the call is written"
    "t = 2\nbar = shape (w, h) box w 2 h\nmain = bar (4 + 3 * t) (t / 2 + 2)\n"
    (\v _ -> near v 60)
  solid "two calls are independent; a call composes with pipes and booleans"
    "bar = shape (w) box w 2 2\nmain = bar 10 |> add (bar 4 |> y 5) |> cut (bar 2)\n"
    (\v _ -> near v (40 + 16 - 8))
  solid "a definition may call another, in either order of definition"
    "outer = shape (w) inner (w * 2) |> x 1\ninner = shape (w) box w 1 1\nmain = outer 3\n"
    (\v (lo, hi) -> near v 6 && near3 lo (-2, -0.5, -0.5) && near3 hi (4, 0.5, 0.5))
  solid "a body sees the file's numbers and shapes, defined before or after"
    "on = shape (dx) base |> x (dx + gap)\nmain = on 5\nbase = box 2 2 2\ngap = 1\n"
    (\v (lo, _) -> near v 8 && near3 lo (5, -1, -1))
  solid "a call inside repeat and let takes their values as arguments"
    "bar = shape (w) box w 1 1\nmain = repeat i 3 (let k (i + 1) (bar k |> y (i * 3)))\n"
    (\v _ -> near v 6)
  solid "no parameters"
    "unit = shape () box 1 2 3\nmain = unit\n" (\v _ -> near v 6)
  solid "a binding named shape still parses"
    "shape = box 1 2 3\nmain = shape\n" (\v _ -> near v 6)
  case p "hole = shape (r) zcyl r 10 |> datum mid ctr\nmain = hole 2\n" of
    Left e -> failT t "a body's datum comes through the call" e
    Right (_, m) -> assertT t "a body's datum comes through the call" (Map.member "mid" (datumPoints m)) (show (Map.keys (datumPoints m)))

  expectErr t "a definition needs a body"
    (p "bar = shape (w)\nmain = bar 1\n") ["t.coscad:1:", "missing body", "bar = shape (w) <shape>"] []
  expectErr t "one argument too many names the definition's form"
    (p "bar = shape (w) box w 2 2\nmain = bar 1 2\n") ["t.coscad:2:", "takes 1 argument", "bar w", "another number follows"] []
  expectErr t "a missing argument is named"
    (p "bar = shape (w, h) box w 2 h\nmain = bar 3\n") ["t.coscad:2:", "shape 'bar' (bar w h)", "'h' argument"] []
  expectErr t "a call with parentheses and commas is explained"
    (p "bar = shape (w, h) box w 2 h\nmain = bar(3, 4)\n") ["t.coscad:2:", "without commas", "bar w h"] []
  solid "an argument in parentheses is arithmetic, a negative one touches its sign"
    "bar = shape (w, dx) box w 2 2 |> x dx\nmain = bar (2 + 2) -3\n"
    (\v (lo, _) -> near v 16 && near3 lo (-5, -1, -1))
  solid "a call takes its arguments before a pipe stage's own"
    "bar = shape (w) box w 2 2\nmain = box 1 1 1 |> add bar 6 |> x 3\n"
    (\v (lo, hi) -> near v 24 && near3 lo (0, -1, -1) && near3 hi (6, 1, 1))
  expectErr t "a body cannot read the caller's index"
    (p "bar = shape (w) box w i 2\nmain = repeat i 3 bar 1\n") ["undefined variable 'i'", "in shape 'bar'", "t.coscad:1:17"] []
  expectErr t "an undefined name in a body is reported with the body's position"
    (p "bar = shape (w) box w 2 nope\nmain = bar 1\n") ["t.coscad:2:8:", "undefined variable 'nope'", "in shape 'bar'", "t.coscad:1:17"] ["circular"]
  expectErr t "a syntax error in a body is reported with the body's position"
    (p "bar = shape (w) box w 2 |> x 1\nmain = bar 1\n") ["in shape 'bar'", "t.coscad:1:"] ["circular"]
  expectErr t "a definition that calls itself is refused, once"
    (p "bar = shape (w) box w 2 2 |> add bar w\nmain = bar 1\n") ["cannot call itself"] ["in shape 'bar': t.coscad:1:33: in shape 'bar'"]
  expectErr t "a parameter cannot reuse a name of the file"
    (p "w = 3\nbar = shape (w) box w 2 2\nmain = bar 1\n") ["t.coscad:2:", "parameter 'w'", "already a name"] []
  expectErr t "a parameter listed twice"
    (p "bar = shape (w, w) box w 2 2\nmain = bar 1 2\n") ["parameter 'w'", "twice"] []
  expectErr t "a definition and a binding cannot share a name"
    (p "bar = box 1 1 1\nbar = shape (w) box w 2 2\nmain = bar\n") ["duplicate definition of 'bar'"] []
  expectErr t "a reserved word cannot name a definition"
    (p "box = shape (w) cube w\nmain = box(1)\n") ["reserved word 'box'"] []
  expectErr t "a dimension error inside a call is reported at the definition that uses it"
    (p "bar = shape (w) box w 2 2 |> extrude 3\nmain = bar 1\n") ["in 'main'", "extrude"] []

  -- sweep -------------------------------------------------------------
  solid "a sweep straight up is the extrusion"
    "main = sweep (poly 0 0 10 0 10 5 0 5) 0 0 0 0 0 20\n"
    (\v (lo, hi) -> near v 1000 && near3 lo (0, 0, 0) && near3 hi (10, 5, 20))
  solid "a right-angle corner is mitred: the section holds on both legs"
    "main = sweep (poly -2 -2 2 -2 2 2 -2 2) 0 0 0 30 0 0 30 40 0\n"
    (\v (lo, hi) -> near v (16 * 70) && near3 lo (0, -2, -2) && near3 hi (32, 40, 2))
  solid "the pipeline form, with the path from a formula"
    "r = 15\nmain = poly -1 -1 1 -1 1 1 -1 1 |> sweep each i 37 { (r * cos (i * 10)) (r * sin (i * 10)) 0 }\n"
    -- a square section round a 36-gon: area x the polygon's perimeter
    (\v _ -> near v (4 * 36 * 2 * 15 * sin (5 * pi / 180)))
  solid "a clockwise outline (the circle) is swept the right way out"
    "main = sweep (⭘ 2) 0 0 0 10 0 0\n"
    (\v _ -> near v (10 * 0.5 * 100 * 4 * sin (2 * pi / 100)))
  solid "a sweep is a solid like any other"
    "main = sweep (poly -2 -2 2 -2 2 2 -2 2) 0 0 0 0 0 10 |> cut (box 2 2 20) |> x 5\n"
    (\v (lo, _) -> near v (160 - 40) && near3 lo (3, -2, 0))
  case sweepStations [(0, 0, 0), (0, 0, 5)] of
    place : _ -> assertT t "along Z the profile's axes are the world's" (near3 (place (1, 0)) (1, 0, 0) && near3 (place (0, 1)) (0, 1, 0)) ""
    [] -> failT t "along Z the profile's axes are the world's" "no stations"
  case sweepStations [(0, 0, 0), (5, 0, 0)] of
    place : _ -> assertT t "along a level path the profile's +Y is up" (near3 (place (0, 1)) (0, 0, 1)) (show (place (0, 1)))
    [] -> failT t "along a level path the profile's +Y is up" "no stations"
  case sweepStations [(0, 0, 0), (10, 0, 0), (10, 10, 0), (10, 10, 10)] of
    stations@(_ : _) -> assertT t "the profile does not twist about a path that turns twice"
      (near3 (last stations (1, 0)) (11, 10, 10) || near3 (last stations (1, 0)) (9, 10, 10) || near3 (last stations (1, 0)) (10, 11, 10) || near3 (last stations (1, 0)) (10, 9, 10))
      (show (last stations (1, 0)))
    [] -> failT t "the profile does not twist about a path that turns twice" "no stations"
  case p "main = sweep (poly -2 -1 2 -1 2 1 -2 1) 0 0 0 30 0 0 30 40 0\n" of
    Left e -> failT t "the bounding box follows the path" e
    Right (_, m) ->
      let (lo, hi) = bbox (resolve m)
       in assertT t "the bounding box follows the path" (near3 lo (0, -2, -1) && near3 hi (32, 40, 1)) (show (lo, hi))
  case p "main = (⭘ 2 |> datum c ctr) |> sweep 5 5 5 5 5 9\n" of
    Left e -> failT t "a profile's datum sits at the start of the path" e
    Right (_, m) -> assertT t "a profile's datum sits at the start of the path" (fmap (all (`near3` (5, 5, 5))) (Map.lookup "c" (datumPoints m)) == Just True) (show (datumPoints m))
  expectGen t "the .scad export is a polyhedron" (p "main = sweep (⭘ 2) 0 0 0 10 0 0\n") "polyhedron(points = ["
  case renderWords "t.coscad" "main = sweep (poly 0 0 4 0 4 4) 0 0 0 0 0 5 1 0 9\n" of
    Left e -> failT t "words writes a sweep that reads back the same" e
    Right out -> case (p out, p "main = sweep (poly 0 0 4 0 4 4) 0 0 0 0 0 5 1 0 9\n") of
      (Right (_, a), Right (_, b)) -> assertT t "words writes a sweep that reads back the same" (fmap meshVolume (nativeMesh a) == fmap meshVolume (nativeMesh b) && "sweep" `isInfixOf` out) out
      (Left e, _) -> failT t "words writes a sweep that reads back the same" (e ++ "\n" ++ out)
      (_, Left e) -> failT t "words writes a sweep that reads back the same" e

  expectErr t "a path needs two points"
    (p "main = sweep (⭘ 2) 0 0 0\n") ["t.coscad:1:", "at least two points", "3 numbers"] []
  expectErr t "a path is x y z triples"
    (p "main = sweep (⭘ 2) 0 0 0 1 1\n") ["x y z triples", "5 numbers"] []
  expectErr t "a repeated path point"
    (p "main = sweep (⭘ 2) 0 0 0 0 0 0 1 0 0\n") ["points 1 and 2 are the same point"] []
  expectErr t "a path that doubles back"
    (p "main = sweep (⭘ 2) 0 0 0 10 0 0 0 0 0\n") ["doubles back", "point 2"] []
  expectErr t "a solid cannot be swept"
    (p "main = sweep (box 1 2 3) 0 0 0 0 0 5\n") ["sweep needs a 2D profile"] []
  expectErr t "a profile must be one outline"
    (p "main = sweep (⭘ 2 ⊕ ⭘ 3) 0 0 0 0 0 5\n") ["in sweep profile", "a sweep profile must be a single closed outline"] ["loft"]
  expectErr t "sweep is a reserved word"
    (p "sweep = box 1 1 1\nmain = sweep\n") ["reserved word 'sweep'"] []
  expectErr t "a path that folds its profile over is refused where it is written, with the segment"
    (p "main = sweep (poly -5 -5 5 -5 5 5 -5 5) 0 0 0 1 0 0 1 1 0 0 1 0 0 2 0\n") ["t.coscad:1:8", "in 'main'", "folds over itself", "path points 1 and 2"] []
  case p "main = sweep (poly -1 -1 1 -1 1 1 -1 1) each i 10 { (3 * cos (i * 10)) (3 * sin (i * 10)) 0 }\n" of
    Left e -> failT t "a turn wider than the profile is accepted" e
    Right (_, m) -> assertT t "a turn wider than the profile is accepted" (either (const False) (not . null) (nativeMesh m)) (either id (const "") (nativeMesh m))
