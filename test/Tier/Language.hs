-- | Shape definitions (`NAME = shape (a, b) ...`), `sweep`, and 2D sections
-- (booleans, holes and offsets under an offset, a revolve or a loft), edge
-- chamfers and fillets, rim chamfers, and stages run in a frame.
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

  -- a local name for a shape: let NAME SHAPE BODY ---------------------
  solid "a let can name a shape built from the index, used twice"
    "main = repeat i 3 ((let s (box (i + 1) 2 2) (s |> add (s |> y 5))) |> x (i * 10))\n"
    (\v _ -> near v 48)
  solid "a let can name a file's shape, and a let of a number still reads as a number"
    "base = box 2 2 2\nmain = let s base (let d 5 (s |> add (s |> x d)))\n"
    (\v _ -> near v 16)
  solid "local shapes nest, and a later one reads an earlier one"
    "main = let a (box 1 1 1) (let b (a |> x 3) (a |> add b))\n"
    (\v _ -> near v 2)
  solid "a shape definition can be called inside a let body"
    "bar = shape (w) box w 1 1\nmain = let s (box 1 1 1) (s |> add (bar 3 |> y 4))\n"
    (\v _ -> near v 4)
  case renderWords "t.coscad" "main = repeat i 2 ((let s (box (i + 1) 2 2) (s |> add (s |> y 5))) |> x (i * 10))\n" of
    Left e -> failT t "words writes a local shape out expanded" e
    Right out -> case p out of
      Left e -> failT t "words writes a local shape out expanded" (e ++ "\n" ++ out)
      -- nativeCSGMesh, not nativeMesh: the pure tessellator has no case for
      -- unions, and this output is a union of moved boxes, so nativeMesh
      -- would return "unsupported" and fail a correct expansion.
      Right (_, m) -> do
        r <- nativeCSGMesh m
        assertT t "words writes a local shape out expanded" (either (const False) (near 24 . meshVolume) r && not ("let" `isInfixOf` out)) (either id (const "") r ++ "\n" ++ out)
  expectErr t "a definition's body cannot see the caller's local shape"
    (p "bad = shape () s |> x 1\nmain = let s (box 1 1 1) (bad)\n") ["undefined variable 's'", "in shape 'bad'"] []
  expectErr t "a local shape is only in scope in its body"
    (p "main = (let s (box 1 1 1) s) |> add s\n") ["undefined variable 's'"] []
  expectErr t "a local shape cannot reuse a name the file defines"
    (p "base = box 1 1 1\nmain = let base (box 2 2 2) base\n") ["let name 'base' is already a name"] []
  expectErr t "a local shape cannot shadow an enclosing local"
    (p "main = let s (box 1 1 1) (let s (box 2 2 2) s)\n") ["let name 's' is already a name"] []
  expectErr t "a local shape is not a number"
    (p "main = let s (box 1 1 1) (box s 1 1)\n") ["'s' is a shape, not a number"] []
  expectErr t "a let value that is neither a number nor a shape names what is missing"
    (p "main = let s nope s\n") ["undefined variable 'nope'"] []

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
  let square = "poly -1 -1 1 -1 1 1 -1 1"
      ring = "0 0 0 30 0 0 30 20 0 0 20 0"
      swept opts path = "main = " ++ square ++ " |> sweep { " ++ opts ++ " } " ++ path ++ "\n"
      bore = "(poly -2 -2 2 -2 2 2 -2 2 ⊖ " ++ square ++ ")"
  solid "a closed sweep has no end caps" (swept "closed" ring)
    (\v (lo,hi) -> near v 400 && near3 lo (-1,-1,-1) && near3 hi (31,21,1))
  solid "closed hollow rail with explicit seam"
    ("main = sweep " ++ bore ++ " { closed } " ++ ring ++ " 0 0 0\n") (\v _ -> near v 1200)
  solid "hollow tapered section leaves both ends open"
    ("main = " ++ bore ++ " |> sweep { taper 0.5 } 0 0 0 0 0 30\n") (\v _ -> near v 210)
  solid "linear taper volume" (swept "taper 2" "0 0 0 0 0 3 0 0 30") (\v _ -> near v 280)
  solid "twist subdivides a two-point path" (swept "twist 180" "0 0 0 0 0 30")
    (\v ((x,_,_),_) -> x < -1.38 && abs (v-120) < 0.7)
  let twistVolume a = meshVolume <$> (p (swept ("twist " ++ a) "0 0 0 0 0 30") >>= nativeMesh . snd)
  case (twistVolume "180",twistVolume "-180") of
    (Right l,Right r) -> assertT t "twist handedness preserves volume" (near l r) (show (l,r))
    result -> failT t "twist handedness" (show result)
  solid "closed nonplanar path with roll compensation" (swept "closed twist 360" (ring ++ " -20 10 10"))
    (\v _ -> v > 0)
  let varied = swept "taper 0.8 twist -90" "0 0 0 0 0 30"
  case renderWords "t.coscad" varied >>= p of
    Left e -> failT t "words retains sweep controls" e
    Right (_,m) -> assertT t "words retains sweep controls"
      ((p varied >>= nativeMesh . snd) == nativeMesh m) "mesh changed"
  expectErr t "no zero taper" (p (swept "taper 0" ring)) ["positive"] []
  expectErr t "no half-turn seam" (p (swept "closed twist 180" ring)) ["whole number"] []
  expectErr t "no open taper seam" (p (swept "closed taper 2" ring)) ["scale 1"] []
  expectErr t "no two-point loop" (p (swept "closed" "0 0 0 10 0 0")) ["three points"] []
  expectErr t "no unbounded twist" (p (swept "twist 4000" ring)) ["ten turns"] []
  expectErr t "no reversal at the seam" (p (swept "closed" "0 0 0 10 0 0 10 10 0 5 0 0")) ["doubles back"] []
  case p "main = (⭘ 1 ⊕ (⭘ 1 |> x 10)) |> sweep 0 0 0 0 0 20\n" of
    Left e -> failT t "disconnected sweep profile reaches section evaluation" e
    Right (_,m) -> nativeCSGMesh m >>= \r -> case r of
      Left e -> assertT t "disconnected sweep rejected" ("one connected piece" `isInfixOf` e) e
      Right _ -> failT t "disconnected sweep rejected" "accepted"
  expectErr t "sweep is a reserved word"
    (p "sweep = box 1 1 1\nmain = sweep\n") ["reserved word 'sweep'"] []
  expectErr t "a path that folds its profile over is refused where it is written, with the segment"
    (p "main = sweep (poly -5 -5 5 -5 5 5 -5 5) 0 0 0 1 0 0 1 1 0 0 1 0 0 2 0\n") ["t.coscad:1:8", "in 'main'", "folds over itself", "path points 1 and 2"] []
  case p "main = sweep (poly -1 -1 1 -1 1 1 -1 1) each i 10 { (3 * cos (i * 10)) (3 * sin (i * 10)) 0 }\n" of
    Left e -> failT t "a turn wider than the profile is accepted" e
    Right (_, m) -> assertT t "a turn wider than the profile is accepted" (either (const False) (not . null) (nativeMesh m)) (either id (const "") (nativeMesh m))

  -- 2D sections -------------------------------------------------------
  section "2D sections: booleans, holes and offsets in a profile"
  let about a b = abs (a - b) <= 1e-3 * abs b
      sq = "sq = poly -10 -10 10 -10 10 10 -10 10\n"
      disc = 0.5 * 100 * sin (2 * pi / 100) -- area of the 100-sided circle over r^2
      built name shape check = nativeCSGMesh shape >>= \r -> case r of
        Left e -> failT t name e
        Right tris -> assertT t name (check (meshVolume tris) (meshBounds tris)) (show (meshVolume tris, meshBounds tris))
      refused name src frags = case p src of
        Left e -> failT t name e
        Right (_, m) -> nativeCSGMesh m >>= \r -> expectErr t name r frags []
  solid "an offset of a frame grows the outside round and shrinks the hole square"
    (sq ++ "main = (sq ⊖ (poly -5 -5 5 -5 5 5 -5 5)) ↯ ● 1 |> extrude 2\n")
    (\v (lo, hi) -> about v (2 * (400 + 80 + pi - 64)) && near3 lo (-11, -11, 0) && near3 hi (11, 11, 2))
  solid "a negative offset shrinks the outside and grows the hole"
    "main = ((poly 0 0 10 0 10 10 0 10) ⊖ (poly 4 4 6 4 6 6 4 6)) ↯ ● -1.5 |> extrude 1\n"
    (\v _ -> about v (49 - (4 + 12 + pi * 2.25)))
  solid "an offset of an offset"
    "main = ((poly 0 0 10 0 10 10 0 10) ↯ ● 2) ↯ ● 1 |> extrude 1\n"
    (\v (lo, hi) -> about v (100 + 120 + 9 * pi) && near3 lo (-3, -3, 0) && near3 hi (13, 13, 1))
  solid "an offset joins two outlines that it makes touch"
    "a = poly 0 0 10 0 10 10 0 10\nmain = (a ⊕ (a |> x 20)) ↯ ● 6 |> extrude 1\n"
    (\v (lo, hi) -> v > 0 && near3 lo (-6, -6, 0) && near3 hi (36, 16, 1))
  solid "transforms above a boolean under an offset move the whole section"
    (sq ++ "main = ((sq ⊖ ⭘ 4) |> rotz 90 |> x 30) ↯ ● 1 |> extrude 1\n")
    (\_ (lo, hi) -> near3 lo (19, -11, 0) && near3 hi (41, 11, 1))
  built "a polygon given with a hole path extrudes with the hole"
    (Extrude 3 (Poly (PD [(-10, -10), (10, -10), (10, 10), (-10, 10), (-4, -4), (4, -4), (4, 4), (-4, 4)] [[0, 1, 2, 3], [4, 5, 6, 7]])))
    (\v _ -> near v (3 * (400 - 64)))
  solid "an offset frame revolves"
    "main = ((poly 5 0 10 0 10 4 5 4) ⊖ (poly 6 1 9 1 9 3 6 3)) ↯ ● 0.5 |> revolve 360 48\n"
    (\v (lo, hi) -> v > 0 && near3 lo (-10.5, -10.5, -0.5) && near3 hi (10.5, 10.5, 4.5))
  built "a 2D hull revolves"
    (RevolveSeg 360 48 (Hull [Tx 6 (Shape2D 32 2), Translate (9, 5, 0) (Shape2D 32 1)]))
    (\v (lo, hi) -> v > 0 && near3 lo (-10, -10, -2) && near3 hi (10, 10, 6))
  refused "a minkowski sum under an offset is refused"
    "main = ((⭘ 3 ⊞ ⭘ 1) ↯ ● 1) |> extrude 1\n" ["an offset", "minkowski"]
  refused "an offset that removes the whole profile is an error"
    "main = (⭘ 3 ⊖ ⭘ 1) ↯ ● -2 |> extrude 1\n" ["profile is empty"]
  solid "a loft between profiles with a hole keeps the hole"
    (sq ++ "h = poly -4 -4 4 -4 4 4 -4 4\nmain = loft 0 (sq ⊖ h) 10 (sq ⊖ h)\n")
    (\v (lo, hi) -> near v 3360 && near3 lo (-10, -10, 0) && near3 hi (10, 10, 10))
  solid "a tapered loft tapers its hole with it"
    (sq ++ "main = loft 0 (sq ⊖ ⭘ 4) 10 ((sq |> scale 0.5 0.5 1) ⊖ ⭘ 2)\n")
    (\v _ -> about v (10 / 3 * (400 + 100 + 200) - disc * 10 / 3 * (16 + 4 + 8)))
  solid "two holes are followed by nearest centre"
    (sq ++ "h = ⭘ 2\nmain = loft 0 (sq ⊖ (h |> x 5) ⊖ (h |> x -5)) 10 (sq ⊖ (h |> x -6) ⊖ (h |> x 6))\n")
    (\v _ -> about v (4000 - 2 * disc * 4 * 10))
  solid "a union that leaves one outline lofts as one"
    "main = loft 0 (⭘ 3 ⊕ χ 5 (⭘ 3)) 10 (⭘ 5)\n"
    (\v (lo, hi) -> v > 0 && near3 lo (-5, -5, 0) && near3 hi (8, 5, 10))
  solid "an offset profile lofts"
    "main = loft 0 (⭘ 10) 30 (χ 5 (⭘ 10 ↯ ⭘ 1))\n"
    (\v ((_, _, z0), (x1, _, z1)) -> v > 0 && near z0 0 && near z1 30 && abs (x1 - 16) < 0.01)
  refused "a hole that is not at every height is refused"
    (sq ++ "main = loft 0 (sq ⊖ ⭘ 4) 10 sq\n") ["same number of holes", "1 0"]
  refused "a loft profile in two pieces is refused"
    "main = loft 0 (⭘ 3 ⊕ χ 15 (⭘ 3)) 10 (⭘ 5)\n" ["must be one piece", "z = 0.0", "2 separate pieces"]
  case p (sq ++ "main = loft 0 (sq ⊖ ⭘ 4) 10 (sq ⊖ ⭘ 2)\n") of
    Left e -> failT t "a loft with holes says so in its .scad export" e
    Right (_, m) -> assertT t "a loft with holes says so in its .scad export" ("no OpenSCAD export" `isInfixOf` renderScad m) (renderScad m)

  -- chamfers, fillets, frames -----------------------------------------
  section "edge chamfers, rim chamfers and stages in a frame"
  let arcArea = 4 - 13 * 0.5 * 4 * sin (pi / 26) -- the corner square less thirteen slices of the quarter disc
      plate = "p = box 20 10 6 |> frame f top top bak\n"
  solid "a chamfer takes a triangle off the named edge, along its whole length"
    "main = box 20 10 6 |> chamfer top+rt 2\n"
    (\v (lo, hi) -> near v (1200 - 20) && near3 lo (-10, -5, -3) && near3 hi (10, 5, 3))
  solid "each of the twelve edges has its own length"
    "main = box 20 10 6 |> chamfer bot+fwd 2 |> chamfer lft+bak 1\n"
    (\v _ -> near v (1200 - 2 * 20 - 0.5 * 6))
  case p "main = box 20 10 6 |> chamfer top+rt 2\n" of
    Left e -> failT t "a chamfered edge is where it was asked" e
    Right (_, m) -> nativeCSGMesh (Intersection [m, Translate (9.5, 0, 2.5) (Rectangle 0.9 4 0.9)]) >>= \r ->
      assertT t "a chamfered edge is where it was asked" (either (== "native: empty mesh") (const False) r) (either id (show . meshVolume) r)
  solid "a fillet takes the corner outside a quarter circle"
    "main = box 20 10 6 |> fillet top+rt 2\n"
    (\v _ -> near v (1200 - 10 * arcArea) && about v (1200 - 10 * (4 - pi)))
  solid "an edge is taken on the part as built so far"
    "main = box 20 10 6 |> at top (box 4 10 4) |> chamfer top+rt 1\n"
    (\v _ -> near v 1360)
  expectErr t "a face is not an edge"
    (p "main = box 20 10 6 |> chamfer top 2\n") ["t.coscad:1:31", "takes an edge", "top+rt"] []
  expectErr t "a corner is not an edge"
    (p "main = box 20 10 6 |> fillet top+rt+fwd 2\n") ["takes an edge"] []
  expectErr t "a chamfer larger than the part is refused"
    (p "main = box 20 10 6 |> chamfer top+rt 7\n") ["t.coscad:1:23", "7.0 mm", "6.0 mm"] []
  expectErr t "a chamfer needs a solid"
    (p "main = ⭘ 5 |> chamfer top+rt 1 |> extrude 2\n") ["chamfer needs a 3D solid"] []
  solid "extrude with a rim chamfer is two frustums and a prism"
    "main = (poly -10 -10 10 -10 10 10 -10 10) |> extrude 10 2\n"
    (\v (lo, hi) -> near v (2 * (2 / 3 * (256 + 400 + 320)) + 6 * 400) && near3 lo (-10, -10, 0) && near3 hi (10, 10, 10))
  solid "a rim chamfer widens a hole at both ends"
    "main = ((poly -10 -10 10 -10 10 10 -10 10) ⊖ ⭘ 4) |> extrude 10 1\n"
    (\v _ -> about v ((2 * (1 / 3 * (324 + 400 + 360)) + 8 * 400) - pi * (2 * (1 / 3 * (25 + 16 + 20)) + 8 * 16)))
  solid "extrude with one number is unchanged"
    "main = (poly -10 -10 10 -10 10 10 -10 10) |> extrude 10\n" (\v _ -> near v 4000)
  expectErr t "a rim chamfer must leave some height"
    (p "main = ⭘ 5 |> extrude 2 1\n") ["rim chamfer of 1.0 mm", "taller than 2.0 mm"] []
  solid "stages in a frame turn about the frame, not the origin"
    (plate ++ "main = p |> rotz 30 |> in @f (rotz -30)\n")
    (\v (lo, hi) -> near v 1200 && near3 lo (-10, -5, -3) && near3 hi (10, 5, 3))
  solid "anchors in a frame are on the part's own box, though it was turned and moved"
    (plate ++ "main = p |> rotz 30 |> x 7 |> in @f (chamfer top+rt 2 |> cutat top+lft 3 -2 0 (zcyl 1 20))\n")
    (\v _ -> about v (1200 - 20 - pi * 6))
  solid "a frame on a side face makes that face the top"
    "p = box 20 10 6 |> frame f rt rt top\nmain = p |> in @f (at top (zcyl 2 5))\n"
    (\v (lo, hi) -> v > 1200 && near3 lo (-10, -5, -3) && near3 hi (15, 5, 3))
  solid "a move in a frame is along the frame's axes"
    (plate ++ "main = p |> rotz 90 |> in @f (x 5)\n")
    (\_ (lo, hi) -> near3 lo (-5, -5, -3) && near3 hi (5, 15, 3))
  expectErr t "an unknown frame is named"
    (p "main = box 20 10 6 |> in @nope (x 1)\n") ["unknown frame '@nope'"] []
  expectErr t "the stages of a frame go in parentheses"
    (p (plate ++ "main = p |> in @f x 1\n")) ["in parentheses"] []
