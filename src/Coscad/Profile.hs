-- | 2D contours: one primitive outline under in-plane transforms, evaluated
-- here once for every consumer (lofts, 2D offsets, revolves). Before
-- 2026-12-06 the loft and the offset/revolve paths each walked the shape
-- themselves, with their own rotation and mirror arithmetic and their own
-- idea of which transforms stay in the plane.
--
-- The consumer keeps what is genuinely its own: it turns a primitive into
-- points (its vertex order and start, its limits, whether holes are
-- allowed) and words each 'Refusal' in its own diagnostics. The transforms
-- are applied here, one way for all: degree trigonometry with exact
-- quarter turns ('cosD', 'sinD'), a mirror through a line by the origin,
-- and a mirror along Z as the identity on an outline in the XY plane.
module Coscad.Profile
  ( Path2
  , Primitive (..)
  , Refusal (..)
  , contour
  , refusalName
  , sinD
  , cosD
  ) where

import Coscad.Geometry (resolve)
import Coscad.Shape

type Path2 = [(Double, Double)]

-- | The outline at the bottom of a contour, before any transform.
data Primitive
  = -- | A regular n-gon of radius r about the origin.
    PrimCircle Int Double
  | -- | A polygon's points, and its paths (none for a plain outline).
    PrimPolygon [(Double, Double)] [[D]]
  deriving (Eq, Show)

-- | Why a shape is not a single outline in the XY plane. Each carries what a
-- consumer needs to word it the way it always has.
data Refusal
  = -- | Moved off the plane: by ζ (@"Tz"@, even by 0) or a translate with a
    -- z part (@"Translate"@).
    MovedInZ String
  | -- | Turned or mirrored out of the plane: @"Rx"@, @"Ry"@, @"RotAxis"@
    -- (an axis other than Z) or @"Mirror"@ (a normal neither in XY nor
    -- along Z).
    LeavesPlane String
  | -- | A mirror with a zero normal.
    ZeroNormal
  | -- | A 2D offset inside the contour.
    NestedOffset
  | -- | A boolean between outlines (its constructor name).
    Boolean String
  | EmptyContour
  | -- | Anything else, by constructor name: a solid, a 3D transform, ...
    NotContour String
  deriving (Eq, Show)

-- | The constructor a refusal stopped at, as the offset and revolve
-- diagnostics name it.
refusalName :: Refusal -> String
refusalName r = case r of
  MovedInZ n -> n
  LeavesPlane n -> n
  ZeroNormal -> "Mirror"
  NestedOffset -> "Offset"
  Boolean n -> n
  EmptyContour -> "Empty"
  NotContour n -> n

-- | The points of a contour: the consumer's primitive points with every
-- in-plane transform above them applied, innermost first. Nothing is
-- reordered (a negative scale or a mirror reverses the winding, as in
-- OpenSCAD and BOSL2). Metadata wrappers are transparent, and anchoring
-- forms are resolved to the translations they stand for.
contour :: (Primitive -> Either e Path2) -> (Refusal -> e) -> Shape -> Either e Path2
contour prim refuse = go
  where
    no = Left . refuse
    go s = case s of
      Shape2D n r -> prim (PrimCircle n r)
      Poly (PD pts paths) -> prim (PrimPolygon pts paths)
      Tx d p -> map (\(x, y) -> (x + d, y)) <$> go p
      Ty d p -> map (\(x, y) -> (x, y + d)) <$> go p
      Translate (_, _, z) _ | z /= 0 -> no (MovedInZ "Translate")
      Translate (dx, dy, _) p -> map (\(x, y) -> (x + dx, y + dy)) <$> go p
      Tz _ _ -> no (MovedInZ "Tz")
      Rz a p -> map (rotD a) <$> go p
      RotAxis a (0, 0, az) p | az /= 0 -> map (rotD (if az > 0 then a else -a)) <$> go p
      RotAxis {} -> no (LeavesPlane "RotAxis")
      Rx _ _ -> no (LeavesPlane "Rx")
      Ry _ _ -> no (LeavesPlane "Ry")
      Scale (sx, sy, _) p -> map (\(x, y) -> (x * sx, y * sy)) <$> go p
      Mirror (0, 0, 0) _ -> no ZeroNormal
      -- a reflection through the outline's own plane leaves every point
      Mirror (0, 0, _) p -> go p
      Mirror (_, _, nz) _ | nz /= 0 -> no (LeavesPlane "Mirror")
      Mirror (nx, ny, _) p -> map (mirror2 nx ny) <$> go p
      Offset _ _ -> no NestedOffset
      Tag _ p -> go p
      Datum _ _ p -> go p
      Frame _ _ _ p -> go p
      Anchor {} -> go (resolve s)
      Position {} -> go (resolve s)
      AttachTo {} -> go (resolve s)
      CutAt {} -> go (resolve s)
      Union _ -> no (Boolean "Union")
      Diff _ _ -> no (Boolean "Diff")
      Intersection _ -> no (Boolean "Intersection")
      Hull _ -> no (Boolean "Hull")
      Minkowski _ -> no (Boolean "Minkowski")
      Empty -> no EmptyContour
      _ -> no (NotContour (takeWhile (/= ' ') (show s)))

-- | A turn about the origin by @a@ degrees.
rotD :: Double -> (Double, Double) -> (Double, Double)
rotD a (x, y) = let c = cosD a; sn = sinD a in (x * c - y * sn, x * sn + y * c)

-- | A reflection through the line by the origin normal to (nx, ny).
mirror2 :: Double -> Double -> (Double, Double) -> (Double, Double)
mirror2 nx ny (x, y) =
  let l = sqrt (nx * nx + ny * ny)
      ux = nx / l
      uy = ny / l
      d = 2 * (x * ux + y * uy)
   in (x - d * ux, y - d * uy)

-- | Degree trigonometry with OpenSCAD's exact quarter-turn values, so a
-- vertex at 90 degrees lands on the axis exactly, as it does in OpenSCAD.
sinD, cosD :: Double -> Double
sinD a = case reduce a of
  0 -> 0
  90 -> 1
  180 -> 0
  270 -> -1
  r -> sin (r * pi / 180)
cosD a = case reduce a of
  0 -> 1
  90 -> 0
  180 -> -1
  270 -> 0
  r -> cos (r * pi / 180)

reduce :: Double -> Double
reduce a = let r = a - 360 * fromIntegral (floor (a / 360) :: Integer) in if r < 0 then r + 360 else r
