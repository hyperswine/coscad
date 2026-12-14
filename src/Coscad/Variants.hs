-- | Print variants: the parts of an assembly as the design stage and
-- @coscad next@ print them. A variant is one source in one orientation;
-- this module names variants and instances, orients a part for the bed
-- and packs instances onto plates. Both stages build their own variant
-- record (a Shape for the design stage, a mesh for @next@) and look it up
-- here by 'VKey'.
module Coscad.Variants
  ( -- * Parts
    FlatPart (..),
    brimHint,
    orientForBed,

    -- * Variants and instances
    VKey,
    vkey,
    sanitize,
    printVariants,
    variantNames,
    instId,
    printInstances,
    variantMap,
    lookupVariant,
    placedVariants,
    orInternal,

    -- * Packing
    Placement (..),
    turnZ,
    packBeds,
    packBedsBrim,

    -- * Layout presets
    Layout (..),
    layoutName,
    layoutNames,
    parseLayout,
    packLayout,
    packLayoutFacts,
    PartFacts (..),
    footprintFacts,
    removalClearance,
  )
where

import Control.Monad (unless)
import Coscad.Geometry (bbox, bcenter)
import Coscad.Linalg (downRot, vneg)
import Coscad.Shape
import Coscad.Validate (finite, readFinite)
import Data.Char (isAlphaNum)
import Data.List (foldl', intercalate, sortBy)
import qualified Data.Map as Map
import Coscad.Report (abort, inputFailure)

-- | One part of a flattened assembly: where it sits in the assembly
-- (its trail of subassembly aliases), its print count and orientation,
-- hints, and shape.
data FlatPart = FlatPart
  { fpTrail :: [String]
  , fpName :: String
  , fpSource :: FilePath
  , fpCount :: Int
  , fpDown :: Maybe ((Double, Double, Double), String)
  , fpHints :: [(String, String)]
  , fpShape :: Shape
  }


-- | The brim an instance asks for with its own @brim=N@ hint. The
-- outermost reference wins, as hints from an enclosing @.assemble@ come
-- after the subassembly's own.
brimHint :: FlatPart -> Maybe Double
brimHint fp = case [v | ("brim", v) <- reverse (fpHints fp)] of
  v : _ -> readFinite v
  [] -> Nothing

-- | Rotate a shape so the declared anchor faces the bed (-Z),
-- rotating about its own bbox center. Nothing = already print-ready.
orientForBed :: Maybe ((Double, Double, Double), String) -> Shape -> Shape
orientForBed Nothing s = s
orientForBed (Just (v, _)) s = case downRot v of
  Nothing -> s
  Just (ang, ax) ->
    let c = bcenter (bbox s)
     in Translate c (RotAxis ang ax (Translate (vneg c) s))

type VKey = (FilePath, String)

vkey :: FlatPart -> VKey
vkey fp = (fpSource fp, maybe "asis" snd (fpDown fp))

sanitize :: String -> String
sanitize = map (\c -> if isAlphaNum c then c else '_')

-- | One file-safe name per print variant (distinct source and orientation),
-- in first-seen order, with the first part of that variant. Both stages
-- name their per-variant artefacts and manifest ids with these. The
-- historical `part_down` name is kept when it is unique. Colliding names
-- (the same part name from two sources, e.g. a `base` in two
-- subassemblies, or names equal after sanitizing) are qualified by the
-- assembly trail, then numbered; the result is unique.
printVariants :: [FlatPart] -> [(VKey, String, FlatPart)]
printVariants printable = zip3 (map vkey firsts) (unique (zipWith pick plain qualified)) firsts
  where
    firsts = reverse (foldl' (\acc fp -> if any ((== vkey fp) . vkey) acc then acc else fp : acc) [] printable)
    downOf = maybe "asis" snd . fpDown
    plain = [sanitize (fpName fp ++ "_" ++ downOf fp) | fp <- firsts]
    qualified = [sanitize (intercalate "_" (fpTrail fp ++ [fpName fp, downOf fp])) | fp <- firsts]
    occurrences xs x = length (filter (== x) xs)
    pick p q = if occurrences plain p > 1 then q else p
    -- Number whatever still collides, skipping numbered names that are taken.
    unique names = reverse (foldl' step [] names)
      where
        step used n
          | occurrences names n == 1 = n : used
          | otherwise = free (1 :: Int) : used
          where
            free i =
              let c = n ++ "_" ++ show i
               in if c `elem` used || c `elem` names then free (i + 1) else c

-- | 'printVariants' without the parts: (key, name) in first-seen order.
variantNames :: [FlatPart] -> [(VKey, String)]
variantNames printable = [(k, n) | (k, n, _) <- printVariants printable]

-- | Every printable instance, counts expanded: its id, variant and part.
printInstances :: [FlatPart] -> [(String, VKey, FlatPart)]
printInstances printable = [(instId fp i, vkey fp, fp) | fp <- printable, i <- [1 .. fpCount fp]]

-- | Index variants by key.
variantMap :: (v -> VKey) -> [v] -> Map.Map VKey v
variantMap key vs = Map.fromList [(key v, v) | v <- vs]

-- | The variant a key names. Every key of a printable part has a variant,
-- so a miss is an internal error, reported rather than crashing.
lookupVariant :: Map.Map VKey v -> VKey -> Either String v
lookupVariant m k = maybe (Left ("internal error: no print variant for " ++ fst k ++ " ▽" ++ snd k)) Right (Map.lookup k m)

-- | Every placement on every bed with its variant.
placedVariants :: Map.Map VKey v -> [[Placement]] -> Either String [[(Placement, v)]]
placedVariants m = mapM (mapM (\p -> (,) p <$> lookupVariant m (plKey p)))

instId :: FlatPart -> Int -> String
instId fp i = intercalate "/" (fpTrail fp ++ [fpName fp]) ++ "_" ++ show i

-- | One packed instance: its id and variant, its footprint as placed
-- (width and depth swapped when turned), the corner of the part itself
-- (inside any reserved brim), the brim reserved around it, and its turn
-- about Z: 0, or 90 degrees counter-clockwise about the variant's
-- origin followed by a shift of its original depth along +X, so the
-- turned part still starts at its local (0, 0) (see 'turnZ').
data Placement = Placement
  { plInstance :: String
  , plKey :: VKey
  , plSize :: (Double, Double)
  , plAt :: (Double, Double)
  , plBrim :: Double
  , plRotZ :: Int
  }
  deriving (Eq, Show)

-- | The point a variant-local point (at the origin, footprint @w × d@)
-- moves to when its placement is turned 90° about Z: @(d - y, x)@.
turnZ :: Double -> (Double, Double, Double) -> (Double, Double, Double)
turnZ d (x, y, z) = (d - y, x, z)

-- | One instance to place: its id and variant, its footprint, and the
-- brim reserved around it.
type PackItem = (String, VKey, (Double, Double), Double)

-- | Shelf-pack footprints onto as many plates as needed, with the margin
-- around and between them. Shared by the design stage
-- (`coscad design foo.assemble`) and the manufacturing stage (`coscad next`).
packBeds ::
  (Double, Double, Double) ->
  [(String, VKey, (Double, Double))] ->
  Either String [[Placement]]
packBeds plate items = packBedsBrim plate [(iid, k, wd, 0) | (iid, k, wd) <- items]

-- | 'packBeds' with a brim width reserved around each footprint: the
-- packer places the footprint grown by the brim on every side, so the
-- part keeps the margin to its neighbours and the plate edge *outside*
-- its brim. Placements are the part's own corner and size (the brim is
-- returned alongside), so meshes are stamped exactly as before.
--
-- First-fit decreasing over shelves, deterministic: items go largest
-- reserved area first (ties in input order). A plate stays open until
-- every remaining item has been tried; an item that fits nowhere waits
-- for the next plate. Each item takes the first of
--
--   1. the open (last) shelf, as declared;
--   2. a gap at the end of an earlier shelf, as declared;
--   3. any shelf, turned 90° about Z;
--   4. a new shelf, as declared;
--   5. a new shelf, turned.
--
-- so a layout the old next-fit packer could finish is kept unless a
-- later, smaller item can fill a gap it left. Square cells never turn.
packBedsBrim ::
  (Double, Double, Double) ->
  [(String, VKey, (Double, Double), Double)] ->
  Either String [[Placement]]
packBedsBrim = packShelvesBy bigger
  where
    bigger (_, _, (w1, d1), b1) (_, _, (w2, d2), b2) =
      compare ((w2 + 2 * b2) * (d2 + 2 * b2)) ((w1 + 2 * b1) * (d1 + 2 * b1))

-- | The shelf packer of 'packBedsBrim' with the order items are taken in.
packShelvesBy ::
  (PackItem -> PackItem -> Ordering) ->
  (Double, Double, Double) ->
  [PackItem] ->
  Either String [[Placement]]
packShelvesBy order plate@(pw, pd, m) items0 = do
  checkPackable plate items0
  Right (go (sortBy order items0))
  where
    eps = 1e-9
    cell (w, d) b = (w + 2 * b, d + 2 * b)
    -- every item fits an empty plate (checked above), so each plate
    -- takes at least one and this terminates
    go [] = []
    go xs = let (placed, rest) = fillPlate xs in placed : go rest
    -- shelves are (y, depth, next free x), bottom first
    fillPlate = loop [] [] []
      where
        loop _ acc deferred [] = (reverse acc, reverse deferred)
        loop shelves acc deferred (item : rest) = case place shelves item of
          Just (shelves', p) -> loop shelves' (p : acc) deferred rest
          Nothing -> loop shelves acc (item : deferred) rest
    place shelves (iid, k, (w, d), b) =
      firstJust (map try (candidates shelves))
      where
        turnable = abs (w - d) > eps
        try (Left i, turned)
          | turned && not turnable = Nothing
          | otherwise =
              let (y, depth, x) = shelves !! i
                  isOpen = i == length shelves - 1
                  (cw, cd) = orient turned
               in if x + cw <= pw - m + eps && (if isOpen then y + cd <= pd - m + eps else cd <= depth + eps)
                    then Just (update i (y, max depth cd, x + cw + m), mk x y turned)
                    else Nothing
        try (Right (), turned)
          | turned && not turnable = Nothing
          | otherwise =
              let y = case reverse shelves of
                    (ly, ld, _) : _ -> ly + ld + m
                    [] -> m
                  (cw, cd) = orient turned
               in if m + cw <= pw - m + eps && y + cd <= pd - m + eps
                    then Just (shelves ++ [(y, cd, m + cw + m)], mk m y turned)
                    else Nothing
        orient turned = let (cw, cd) = cell (w, d) b in if turned then (cd, cw) else (cw, cd)
        mk x y turned =
          Placement iid k (if turned then (d, w) else (w, d)) (x + b, y + b) b (if turned then 90 else 0)
        update i sh = [if j == i then sh else s0 | (j, s0) <- zip [0 ..] shelves]
    -- preference order documented above
    candidates shelves =
      let n = length shelves
          open = [n - 1 | n > 0]
          earlier = [0 .. n - 2]
       in [(Left i, False) | i <- open]
            ++ [(Left i, False) | i <- earlier]
            ++ [(Left i, True) | i <- open ++ earlier]
            ++ [(Right (), False), (Right (), True)]
    firstJust xs = case [x | Just x <- xs] of
      x : _ -> Just x
      [] -> Nothing

-- | How instances are arranged on plates. 'LayoutShelf' is the packer
-- every stage has always used and stays the default; the others are
-- chosen with @plate … layout=NAME@ or @--layout=NAME@.
data Layout
  = LayoutShelf
  | LayoutCompact
  | LayoutRemovable
  | LayoutElegant
  deriving (Eq, Show, Enum, Bounded)

layoutName :: Layout -> String
layoutName LayoutShelf = "shelf"
layoutName LayoutCompact = "compact"
layoutName LayoutRemovable = "removable"
layoutName LayoutElegant = "elegant"

layoutNames :: [String]
layoutNames = map layoutName [minBound .. maxBound]

parseLayout :: String -> Either String Layout
parseLayout n = case [l | l <- [minBound .. maxBound], layoutName l == n] of
  l : _ -> Right l
  [] -> Left ("unknown layout '" ++ n ++ "'; choose one of " ++ intercalate ", " layoutNames)

-- | What a layout may know about a part beyond its footprint: the area
-- touching the bed, its height as printed, and whether it is fragile
-- (a small first layer, or tall and narrow).
data PartFacts = PartFacts
  { pfContactMm2 :: Double
  , pfHeightMm :: Double
  , pfFragile :: Bool
  }
  deriving (Eq, Show)

-- | Facts estimated from the bounding box alone, for the design stage
-- (which has no mesh): the whole footprint touches the bed, and a part
-- is fragile past the height-to-width limit the printability check uses
-- for its @tall_narrow@ warning.
footprintFacts :: (Double, Double) -> Double -> PartFacts
footprintFacts (w, d) h =
  PartFacts {pfContactMm2 = w * d, pfHeightMm = h, pfFragile = h > 0 && h / min w d > 2.5 + 10 / h}

-- | The room the @removable@ layout keeps around a part, and why.
--
--   * fragile: 12 mm, room for fingers, so it is lifted rather than
--     knocked over while its neighbours are taken off;
--   * bed contact of 2500 mm² or more: 15 mm, room for a scraper under
--     an edge;
--   * otherwise 8 mm.
--
-- The widths are defaults, not measurements.
removalClearance :: PartFacts -> (Double, String)
removalClearance f
  | pfFragile f = (12, "fragile")
  | pfContactMm2 f >= 2500 = (15, "large_contact")
  | otherwise = (8, "ordinary")

-- | Pack with a layout preset. Every preset takes the same items as
-- 'packBedsBrim', refuses the same inputs, and keeps the margin around
-- the plate and between reserved footprints. Facts are taken from the
-- footprint ('footprintFacts' with no height).
packLayout ::
  Layout ->
  (Double, Double, Double) ->
  [PackItem] ->
  Either String [[Placement]]
packLayout layout plate items = packLayoutFacts layout plate [(it, footprintFacts wd 0) | it@(_, _, wd, _) <- items]

-- | 'packLayout' with what is known about each part.
packLayoutFacts ::
  Layout ->
  (Double, Double, Double) ->
  [(PackItem, PartFacts)] ->
  Either String [[Placement]]
packLayoutFacts LayoutShelf plate = packBedsBrim plate . map fst
packLayoutFacts LayoutCompact plate = packCompact plate . map fst
packLayoutFacts LayoutElegant plate = packElegant plate . map fst
packLayoutFacts LayoutRemovable plate = packRemovable plate

-- | As few plates as these packers manage, then as little plate as
-- possible: the shelf packer (largest area first, as always, and deepest
-- first) and a skyline packer (largest area, longest side and deepest
-- first) each lay the parts out, and the layout with the fewest plates
-- wins; among those, the one whose parts span the smallest boxes, summed
-- over plates. A tie keeps the earlier packer, so the shelf layout
-- stands unless another is strictly better. Never more plates than
-- 'packBedsBrim'.
packCompact :: (Double, Double, Double) -> [PackItem] -> Either String [[Placement]]
packCompact plate items = do
  checkPackable plate items
  layouts <- sequence ([packShelvesBy o plate items | o <- [byArea, byDepth]] ++ [Right (packSkyline o plate items) | o <- [byArea, bySide, byDepth]])
  Right (foldl1 (\best l -> if score l < score best then l else best) layouts)
  where
    cellOf (_, _, (w, d), b) = (w + 2 * b, d + 2 * b)
    byArea a b = let ((w1, d1), (w2, d2)) = (cellOf a, cellOf b) in compare (w2 * d2) (w1 * d1)
    byDepth a b = compare (snd (cellOf b)) (snd (cellOf a))
    bySide a b = let ((w1, d1), (w2, d2)) = (cellOf a, cellOf b) in compare (max w2 d2) (max w1 d1)
    score beds = (length beds, roundTo (sum (map spanArea beds)))
    roundTo x = fromIntegral (round (x * 1000) :: Integer) / 1000 :: Double
    spanArea bed =
      let x0 = minimum [x - b | Placement _ _ _ (x, _) b _ <- bed]
          y0 = minimum [y - b | Placement _ _ _ (_, y) b _ <- bed]
          x1 = maximum [x + w + b | Placement _ _ (w, _) (x, _) b _ <- bed]
          y1 = maximum [y + d + b | Placement _ _ (_, d) (_, y) b _ <- bed]
       in (x1 - x0) * (y1 - y0)

-- | Skyline bottom-left: each item, in the given order, goes where its
-- top edge ends lowest (then furthest left), as declared or turned 90°.
-- An item that fits nowhere waits for the next plate. Inputs are assumed
-- checked ('checkPackable').
packSkyline :: (PackItem -> PackItem -> Ordering) -> (Double, Double, Double) -> [PackItem] -> [[Placement]]
packSkyline order (pw, pd, m) items0 = go (sortBy order items0)
  where
    eps = 1e-9
    -- cells grown by the margin on two sides pack edge to edge into the
    -- usable area grown the same way
    bigW = pw - m
    bigD = pd - m
    go [] = []
    go xs = let (placed, rest) = fill [(m, bigW + m, m)] [] [] xs in placed : go rest
    fill _ acc deferred [] = (reverse acc, reverse deferred)
    fill sky acc deferred (it : rest) = case best sky it of
      Just (x, y, cw, cd, turned) -> fill (raise sky x (x + cw + m) (y + cd + m)) (mk it x y turned : acc) deferred rest
      Nothing -> fill sky acc (it : deferred) rest
    mk (iid, k, (w, d), b) x y turned = Placement iid k (if turned then (d, w) else (w, d)) (x + b, y + b) b (if turned then 90 else 0)
    best sky (_, _, (w, d), b) =
      let (cw, cd) = (w + 2 * b, d + 2 * b)
          shapes = (cw, cd, False) : [(cd, cw, True) | abs (cw - cd) > eps]
          spots =
            [ ((y + c, x, turned), (x, y, a, c, turned))
              | (a, c, turned) <- shapes
              , (x, _, _) <- sky
              , x + a <= bigW + eps
              , let y = maximum [sy | (sx0, sx1, sy) <- sky, sx1 > x + eps, sx0 < x + a + m - eps]
              , y + c <= bigD + eps
            ]
       in case spots of
            [] -> Nothing
            _ -> Just (snd (foldl1 (\p q -> if fst q < fst p then q else p) spots))
    -- the skyline is (from x, to x, height), left to right
    raise sky x0 x1 y =
      let left = [(a, min b x0, h) | (a, b, h) <- sky, a < x0 - eps]
          right = [(max a x1, b, h) | (a, b, h) <- sky, b > x1 + eps]
       in left ++ [(x0, x1, y)] ++ right

-- | Room to take parts off the plate. Each part has a clearance
-- ('removalClearance'); two neighbours stand apart by the larger of
-- theirs (never less than the plate margin), measured outside any brim.
--
--   * Parts lie with their long side across the plate, in rows.
--   * A row holds one kind of part. Large-contact rows come first, at
--     the front edge (y = 0), where a scraper reaches them from outside
--     the plate; ordinary rows follow; fragile rows are last, at the
--     back, together and never between taller parts.
--   * Within a kind, deeper parts go first; a later part fills the end
--     of an earlier row of its kind when it fits.
--
-- It uses more plate than the shelf packer.
packRemovable :: (Double, Double, Double) -> [(PackItem, PartFacts)] -> Either String [[Placement]]
packRemovable plate@(pw, pd, m) items0 = do
  checkPackable plate (map fst items0)
  Right (go (sortBy order (map prep items0)))
  where
    eps = 1e-9
    uw = pw - 2 * m
    ud = pd - 2 * m
    kind f = case snd (removalClearance f) of
      "large_contact" -> 0 :: Int
      "fragile" -> 2
      _ -> 1
    -- (kind, clearance, cell width, cell depth, turned, item), long side across when it fits
    prep (it@(_, _, (w, d), b), f) =
      let (cw, cd) = (w + 2 * b, d + 2 * b)
          flat = if cw >= cd then (cw, cd, False) else (cd, cw, True)
          (a, c, turned) = case flat of
            (x, y, t) | x <= uw + eps && y <= ud + eps -> (x, y, t)
            (x, y, t) -> (y, x, not t)
       in (kind f, max m (fst (removalClearance f)), a, c, turned, it)
    order (k1, _, _, c1, _, _) (k2, _, _, c2, _, _) = compare (k1, c2) (k2, c1)
    go [] = []
    go xs = let (rows, rest) = fill [] [] xs in finish rows : go rest
    -- rows oldest first: (kind, depth, clearance, cells newest first as (x, cell))
    fill rows deferred [] = (rows, reverse deferred)
    fill rows deferred (c : rest) = case place rows c of
      Just rows' -> fill rows' deferred rest
      Nothing -> fill rows (c : deferred) rest
    place rows c@(k, clr, cw, cd, _, _) =
      let joins =
            [ before ++ (rk, rd, max rc clr, (x, c) : cells) : after
              | (before, (rk, rd, rc, cells@((px, (_, pc, pcw, _, _, _)) : _)) : after) <- splits rows
              , rk == k
              , cd <= rd + eps
              , let x = px + pcw + max pc clr
              , x + cw <= m + uw + eps
              -- a wider clearance may push the rows apart
              , depthOf (before ++ (rk, rd, max rc clr, cells) : after) <= ud + eps
            ]
          fresh = rows ++ [(k, cd, clr, [(m, c)])]
       in case joins of
            r : _ -> Just r
            [] -> if depthOf fresh <= ud + eps then Just fresh else Nothing
    splits xs = [splitAt i xs | i <- [0 .. length xs - 1]]
    gaps rows = [max c1 c2 | ((_, _, c1, _), (_, _, c2, _)) <- zip rows (drop 1 rows)]
    depthOf rows = sum [d | (_, d, _, _) <- rows] + sum (gaps rows)
    finish rows =
      let ys = scanl (+) m (zipWith (\(_, d, _, _) g -> d + g) rows (gaps rows ++ [0]))
       in concat
            [ [ Placement iid k (if turned then (d, w) else (w, d)) (x + b, y + b) b (if turned then 90 else 0)
                | (x, (_, _, _, _, turned, (iid, k, (w, d), b))) <- reverse cells
              ]
              | (y, (_, _, _, cells)) <- zip ys rows
            ]

-- | Orderly rows, for reading a plate at a glance.
--
--   * Instances of one variant (same footprint and brim) form a group
--     and stay side by side, all turned the same way. A group of two or
--     more is turned 90° when that takes fewer rows; a single part is
--     turned only when it does not fit as declared.
--   * Groups are set deepest first (ties in input order) into rows,
--     like words on a line. A group too long for one row starts its own
--     rows as a grid with aligned columns.
--   * A group is not split over two plates unless it is larger than one.
--   * Each row is centred across the plate, each part is centred in the
--     depth of its row, and the rows together are centred on the plate.
--
-- It uses more plate than the shelf packer: no gap is back-filled.
packElegant ::
  (Double, Double, Double) ->
  [PackItem] ->
  Either String [[Placement]]
packElegant plate@(pw, pd, m) items0 = do
  checkPackable plate items0
  Right (map finish (reverse (map reverse (foldl' addGroup [] (sortBy deeper (map orient groups))))))
  where
    eps = 1e-9
    uw = pw - 2 * m
    ud = pd - 2 * m
    -- groups in first-seen order
    groups = reverse (map reverse (foldl' join [] items0))
    join acc it = case break (any (same it) . take 1) acc of
      (before, g : after) -> before ++ (it : g) : after
      (_, []) -> [it] : acc
    same (_, k1, f1, b1) (_, k2, f2, b2) = k1 == k2 && f1 == f2 && b1 == b2
    -- a group as (cell width, cell depth, turned, items)
    orient g@((_, _, (w, d), b) : _) =
      let (cw, cd) = (w + 2 * b, d + 2 * b)
          n = length g
          cols a = if a <= uw + eps then max 1 (floor ((uw + m + eps) / (a + m)) :: Int) else 0
          rowsFor (a, c)
            | cols a == 0 || c > ud + eps = Nothing
            | otherwise = Just ((n + cols a - 1) `div` cols a)
          asIs = (cw, cd, False, g)
          turned = (cd, cw, True, g)
       in case (rowsFor (cw, cd), rowsFor (cd, cw)) of
            (Nothing, _) -> turned
            (Just _, Nothing) -> asIs
            (Just r1, Just r2)
              | n > 1 && abs (cw - cd) > eps && r2 < r1 -> turned
              | otherwise -> asIs
    orient [] = (0, 0, False, [])
    deeper (_, c1, _, _) (_, c2, _, _) = compare c2 c1
    -- a plate is its rows, newest first; a row is (cells newest first,
    -- the width it is centred as, whether another group may join it)
    rowWidth cells = sum [cw | (cw, _, _, _) <- cells] + m * fromIntegral (length cells - 1)
    rowDepth cells = maximum [cd | (_, cd, _, _) <- cells]
    bedDepth rows = sum [rowDepth cs | (cs, _, _) <- rows] + m * fromIntegral (length rows - 1)
    fitsBed rows = bedDepth rows <= ud + eps
    addGroup beds (cw, cd, turned, g) =
      let cells = [(cw, cd, turned, it) | it <- g]
          perRow = max 1 (floor ((uw + m + eps) / (cw + m)) :: Int)
          chunks = chunksOf perRow cells
          gridW = rowWidth (take perRow cells)
          ownRows = case chunks of
            [one] -> [(reverse one, rowWidth one, True)]
            _ -> [(reverse c, gridW, False) | c <- chunks]
          joined rows = case (chunks, rows) of
            ([one], (cs, _, True) : older)
              | rowWidth cs + m + rowWidth one <= uw + eps ->
                  let cs' = reverse one ++ cs in Just ((cs', rowWidth cs', True) : older)
            _ -> Nothing
          onBed rows = case joined rows of
            Just rows' | fitsBed rows' -> Just rows'
            _ -> let rows' = reverse ownRows ++ rows in if fitsBed rows' then Just rows' else Nothing
          -- larger than a plate: row after row, a new plate when one is full
          pour bs [] = bs
          pour (rows : older) (r : rest) | fitsBed (r : rows) = pour ((r : rows) : older) rest
          pour bs (r : rest) = pour ([r] : bs) rest
       in case beds of
            [] -> maybe (pour [] ownRows) (: []) (onBed [])
            rows : older -> case onBed rows of
              Just rows' -> rows' : older
              Nothing -> case onBed [] of
                Just fresh -> fresh : rows : older
                Nothing -> pour beds ownRows
    chunksOf n xs = case splitAt n xs of
      (a, []) -> [a]
      (a, rest) -> a : chunksOf n rest
    finish rows =
      let y0 = m + (ud - bedDepth rows) / 2
          ys = scanl (\y (cs, _, _) -> y + rowDepth cs + m) y0 rows
       in concat
            [ [ Placement iid k (if turned then (d, w) else (w, d)) (x + b, y + (depth - cd) / 2 + b) b (if turned then 90 else 0)
                | (x, (_, cd, turned, (iid, k, (w, d), b))) <- zip xs cells
              ]
              | (y, (cellsRev, alignW, _)) <- zip ys rows
              , let cells = reverse cellsRev
                    depth = rowDepth cellsRev
                    xs = scanl (\x (cw, _, _, _) -> x + cw + m) (m + (uw - alignW) / 2) cells
            ]

-- | What every layout refuses: a plate or footprint that is not finite
-- and positive, a negative brim, and a part that fits the plate neither
-- as declared nor turned.
checkPackable ::
  (Double, Double, Double) ->
  [(String, VKey, (Double, Double), Double)] ->
  Either String ()
checkPackable (pw, pd, m) items0 = do
  unless (all finite [pw, pd, m] && pw > 0 && pd > 0 && m >= 0 && m < pw / 2 && m < pd / 2) $
    Left "plate dimensions must be finite and positive; margin must be non-negative and leave usable space"
  mapM_ (\(iid, _, (w, d), b) -> do
    unless (finite w && finite d && w > 0 && d > 0) (Left (iid ++ " footprint must be finite and positive"))
    unless (finite b && b >= 0) (Left (iid ++ " brim must be a finite, non-negative width"))
    let (cw, cd) = cell (w, d) b
        fits (a, c) = m + a <= pw - m + eps && m + c <= pd - m + eps
    unless (fits (cw, cd) || fits (cd, cw)) $
      Left (iid ++ " footprint " ++ show w ++ "x" ++ show d ++ (if b > 0 then " with a " ++ show b ++ " mm brim" else "")
        ++ " exceeds the " ++ show pw ++ "x" ++ show pd ++ " plate with " ++ show m ++ " margin, even turned 90 degrees")) items0
  where
    eps = 1e-9
    cell (w, d) b = (w + 2 * b, d + 2 * b)

-- | Unwrap a result that can only fail through an internal inconsistency
-- (a variant missing for a key): abort the command (exit 1) instead of
-- crashing.
orInternal :: Either String a -> IO a
orInternal = either (abort . inputFailure) return
