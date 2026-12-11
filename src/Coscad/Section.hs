-- | 2D sections: a whole 2D expression (outlines, in-plane transforms,
-- booleans, hulls and round offsets) as a program for the kernel's 2D
-- evaluator. 'Coscad.Profile.contour' covers one outline, which is all a
-- sweep takes and the fast path for the rest; this covers what an offset,
-- an extrusion, a revolve or a loft may be given beyond that.
--
-- The compiling is pure, so the front end can say at the definition whether
-- a profile is a 2D section at all. What the booleans leave (one piece or
-- several, how many holes) is known only once the kernel has run.
module Coscad.Section
  ( sectionProgram
  , circleOutline
  ) where

import Coscad.Geometry (resolve)
import Coscad.Manifold (SectionOp (..))
import Coscad.Profile (cosD, sinD)
import Coscad.Shape

-- | OpenSCAD's circle(): counter-clockwise from angle 0 (the linear_extrude
-- profile order; lofts use BOSL2's clockwise path order instead).
circleOutline :: Int -> Double -> [(Double, Double)]
circleOutline n r = [(r * cos a, r * sin a) | j <- [0 .. n - 1], let a = 2 * pi * fromIntegral j / fromIntegral n]

-- | Arc segments a turn of a round offset: OpenSCAD's count at @$fn = 50@,
-- the same as the single-outline offset.
offsetSegments :: Int
offsetSegments = 50

-- | The program of a 2D shape, or why it is not one. @what@ names the
-- consumer in the messages ("an offset", "a loft profile", ...).
sectionProgram :: String -> Shape -> Either String [SectionOp]
sectionProgram what = go
  where
    no reason = Left (what ++ " " ++ reason)
    under f p = (++ [STransform f]) <$> go p
    many op xs = do
      parts <- mapM go xs
      if null parts then no "has an empty boolean" else Right (concat parts ++ [op (length parts)])
    go s = case s of
      Shape2D n r
        | n < 3 -> no "needs outlines of at least three sides"
        | n > 4096 -> no "may have at most 4096 sides to an outline"
        | otherwise -> Right [SPush [circleOutline n r]]
      Poly (PD pts []) -> Right [SPush [unclose pts]]
      Poly (PD pts paths) -> do
        let count = length pts
            contourOf path = mapM (\i -> let k = round i :: Int in if k >= 0 && k < count && fromIntegral k == i then Right (pts !! k) else no "has a polygon path that names a missing point") path
        contours <- mapM contourOf paths
        Right [SPush contours]
      Tx d p -> under (1, 0, d, 0, 1, 0) p
      Ty d p -> under (1, 0, 0, 0, 1, d) p
      Translate (_, _, z) _ | z /= 0 -> no "cannot be moved in Z"
      Translate (dx, dy, _) p -> under (1, 0, dx, 0, 1, dy) p
      Tz 0 p -> go p
      Tz _ _ -> no "cannot be moved in Z"
      Rz a p -> under (turn a) p
      RotAxis a (0, 0, az) p | az /= 0 -> under (turn (if az > 0 then a else -a)) p
      RotAxis {} -> no "must stay in the XY plane (rotate only about Z)"
      Rx _ _ -> no "must stay in the XY plane (no rotation about X)"
      Ry _ _ -> no "must stay in the XY plane (no rotation about Y)"
      Scale (sx, sy, _) p -> under (sx, 0, 0, 0, sy, 0) p
      Mirror (0, 0, 0) _ -> no "has a mirror with a zero normal"
      Mirror (0, 0, _) p -> go p
      Mirror (_, _, nz) _ | nz /= 0 -> no "must stay in the XY plane (mirror normal must be in XY or along Z)"
      Mirror (nx, ny, _) p ->
        let l2 = nx * nx + ny * ny
         in under (1 - 2 * nx * nx / l2, -2 * nx * ny / l2, 0, -2 * nx * ny / l2, 1 - 2 * ny * ny / l2, 0) p
      Offset r p -> (++ [SOffset r offsetSegments]) <$> go p
      Union xs -> many SUnion xs
      Intersection xs -> many SIntersection xs
      Hull xs -> many SHull xs
      Diff a b -> do
        x <- go a
        y <- go b
        Right (x ++ y ++ [SDifference])
      Minkowski _ -> no "cannot hold a 2D minkowski sum; use an offset for a round one"
      Tag _ p -> go p
      Datum _ _ p -> go p
      Frame _ _ _ p -> go p
      Anchor {} -> go (resolve s)
      Position {} -> go (resolve s)
      AttachTo {} -> go (resolve s)
      CutAt {} -> go (resolve s)
      Empty -> no "cannot hold an empty shape"
      _ -> no ("must be 2D throughout, and holds a " ++ takeWhile (/= ' ') (show s))
    turn a = let c = cosD a; sn = sinD a in (c, -sn, 0, sn, c, 0)
    unclose [] = []
    unclose points@(x : _) = case reverse points of
      y : rest | x == y && not (null rest) -> reverse rest
      _ -> points
