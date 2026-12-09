-- | The solved field on the part's surface, for looking at: the exterior faces
-- of the voxel mesh as quads, each corner's displacement, and stress per face
-- (the face's own cell) and per corner (the mean of the solid cells around
-- it). `fieldJson` is the export a viewer reads; `casePicture` draws one case
-- headlessly. Nothing here changes a result: the report's peaks and safety
-- factors stay the authority, and corner means are lower than cell peaks.
module Coscad.Stress.Field
  ( fieldJson, casePicture, deformFactor, heat
  ) where

import Codec.Picture (Image, PixelRGB8 (..), generateImage, imageHeight, imageWidth, pixelAt)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Word (Word8)
import Numeric (showFFloat)
import Coscad.Image (MeshObject (..), renderImage)
import Coscad.Json (JValue (..))
import Coscad.Linalg (V3, vadd, vlen, vsub)
import Coscad.Stress.Hex20
import Coscad.Stress.Material
import Coscad.Stress.Part
import Coscad.Stress.Voxel

-- | Exterior quads with corner keys counter-clockwise seen from outside.
quadKeys :: Face -> [Key]
quadKeys (Face (i,j,k) axis sgn) =
  let p = if sgn > 0 then 2 else 0
      ring = [(0,0),(2,0),(2,2),(0,2)]
      order = if sgn > 0 then ring else reverse ring
  in [ case axis of
         0 -> (2*i+p, 2*j+a, 2*k+b)
         1 -> (2*i+b, 2*j+p, 2*k+a)
         _ -> (2*i+a, 2*j+b, 2*k+p)
     | (a,b) <- order ]

data Skin = Skin
  { skKeys :: [Key]
  , skIndex :: Map.Map Key Int
  , skFaces :: [Face]
  , skFaceIndex :: Map.Map Face Int
  }

skinOf :: VoxelGrid -> Skin
skinOf g =
  let faces = exteriorFaces g
      keys = Set.toAscList (Set.fromList (concatMap quadKeys faces))
  in Skin keys (Map.fromList (zip keys [0..])) faces (Map.fromList (zip faces [0..]))

-- | Solid cells that share a corner.
cellsAround :: VoxelGrid -> Key -> [(Int,Int,Int)]
cellsAround g (a,b,c) =
  [ cell | dx <- [0,1], dy <- [0,1], dz <- [0,1]
  , let cell = (a `div` 2 - dx, b `div` 2 - dy, c `div` 2 - dz), Set.member cell (vgCells g) ]

data CaseField = CaseField
  { cfDisp :: Map.Map Key V3
  , cfCell :: Map.Map (Int,Int,Int) CellStress
  }

caseField :: StressReport -> CaseField
caseField r = CaseField (Map.fromList [ (k, d) | (k, _, d) <- hrNodes (srResult r) ])
                        (Map.fromList [ (c, s) | (c, _, s) <- hrCells (srResult r) ])

cornerMean :: VoxelGrid -> CaseField -> (CellStress -> Double) -> Key -> Double
cornerMean g f pick key = case mapMaybe (\c -> pick <$> Map.lookup c (cfCell f)) (cellsAround g key) of
  [] -> 0
  xs -> sum xs / fromIntegral (length xs)

cellValue :: CaseField -> (CellStress -> Double) -> Face -> Double
cellValue f pick face = maybe 0 pick (Map.lookup (faceCell face) (cfCell f))

places :: Int -> Double -> Double
places n x = let m = 10 ^^ n in fromIntegral (round (x * m) :: Integer) / m

nums :: [Double] -> JValue
nums = JArray . map JNumber

ints :: [Int] -> JValue
ints = JArray . map (JNumber . fromIntegral)

vec :: V3 -> [Double]
vec (x,y,z) = [x,y,z]

-- | Everything a viewer needs for every load case of one part. Lengths in mm,
-- stresses in MPa, forces in N. `quads` index `vertices`; per-vertex arrays
-- are in vertex order and per-quad arrays in quad order.
fieldJson :: FilePath -> [(String, StressReport)] -> JValue
fieldJson source reports = case reports of
  [] -> JObject [("schema", JString "coscad.stress-field/1"), ("cases", JArray [])]
  (_, first) : _ ->
    let g = srGrid first
        skin = skinOf g
        material = suMaterial (srSetup first)
        quadIndex fs = [ i | f <- fs, Just i <- [Map.lookup f (skFaceIndex skin)] ]
        normalCode (Face _ axis sgn) = axis * 2 + (if sgn > 0 then 1 else 0)
        oneCase (name, r) =
          let f = caseField r
              disp = [ places 5 x | k <- skKeys skin, x <- vec (Map.findWithDefault (0,0,0) k (cfDisp f)) ]
          in JObject
            [ ("name", JString name)
            , ("displacement_mm", nums disp)
            , ("von_mises_vertex_mpa", nums [ places 3 (cornerMean g f csPeakVonMises k) | k <- skKeys skin ])
            , ("tension_z_vertex_mpa", nums [ places 3 (cornerMean g f csPeakTensionZ k) | k <- skKeys skin ])
            , ("von_mises_quad_mpa", nums [ places 3 (cellValue f csPeakVonMises q) | q <- skFaces skin ])
            , ("tension_z_quad_mpa", nums [ places 3 (cellValue f csPeakTensionZ q) | q <- skFaces skin ])
            , ("loads", JArray [ JObject [ ("force_n", nums (maybe [0,0,0] vec (rrForce l))), ("quads", ints (quadIndex (rrFaceList l))) ] | l <- srLoads r ])
            , ("summary", JObject
                [ ("max_displacement_mm", JNumber (fst (srMaxDisplacement r))), ("max_displacement_at_mm", nums (vec (snd (srMaxDisplacement r))))
                , ("peak_von_mises_mpa", JNumber (fst (srPeakVonMises r))), ("peak_von_mises_at_mm", nums (vec (snd (srPeakVonMises r))))
                , ("max_across_layer_tension_mpa", JNumber (fst (srAcrossLayers r))), ("max_across_layer_tension_at_mm", nums (vec (snd (srAcrossLayers r))))
                , ("safety_in_plane", JNumber (srSafetyInPlane r)), ("safety_across_layers", JNumber (srSafetyAcross r))
                , ("pass", JBool (passes r)) ])
            ]
    in JObject
      [ ("schema", JString "coscad.stress-field/1")
      , ("source", JString source)
      , ("material", JObject [ ("name", JString (matName material)), ("strength_mpa", JNumber (matStrengthMPa material))
                             , ("across_layers_mpa", JNumber (matAcrossLayersMPa material)), ("printed", JBool (matPrinted material)) ])
      , ("safety_requested", JNumber (suSafety (srSetup first)))
      , ("cell_mm", JNumber (vgCell g))
      , ("vertices_mm", nums [ places 4 x | k <- skKeys skin, x <- vec (nodePosition g k) ])
      , ("quads", ints [ fromMaybe 0 (Map.lookup k (skIndex skin)) | q <- skFaces skin, k <- quadKeys q ])
      , ("quad_normal", ints (map normalCode (skFaces skin)))
      , ("supports", ints (quadIndex (concatMap rrFaceList (srSupports first))))
      , ("notes", JArray (map JString
          [ "Vertex values are the mean of the solid cells around a corner and are lower than the cell peaks; quad values are the face's own cell."
          , "von Mises and tension_z are each cell's largest Gauss-point value, the same quantities the report's peaks and safety factors use."
          , "Displacements are real; a viewer that exaggerates them must say by how much." ]))
      , ("cases", JArray (map oneCase reports))
      ]

-- | Blue to red through cyan, green and yellow; t outside 0..1 is clamped.
heat :: Double -> (Word8, Word8, Word8)
heat t0 =
  let t = max 0 (min 1 t0)
      stops = [(0, (40,70,200)), (0.25, (40,180,220)), (0.5, (70,190,90)), (0.75, (240,210,50)), (1, (220,50,40))] :: [(Double, (Double,Double,Double))]
      go ((ta, ca) : rest@((tb, cb) : _)) | t <= tb || length rest == 1 = mix ((t - ta) / (tb - ta)) ca cb
                                          | otherwise = go rest
      go _ = (0,0,0)
      mix u (r1,g1,b1) (r2,g2,b2) = let w = max 0 (min 1 u) in (r1 + (r2-r1)*w, g1 + (g2-g1)*w, b1 + (b2-b1)*w)
      (r, gg, b) = go stops
  in (round r, round gg, round b)

-- | A round exaggeration (1, 2 or 5 times a power of ten) that makes the
-- largest movement about 6 % of the part's diagonal; never below 1.
deformFactor :: Double -> Double -> Double
deformFactor diagonal maxDisp
  | maxDisp <= 0 || diagonal <= 0 = 1
  | otherwise =
      let want = 0.06 * diagonal / maxDisp
          decade = 10 ^^ (floor (logBase 10 want) :: Int)
          m = want / decade
          step = if m >= 5 then 5 else if m >= 2 then 2 else 1
      in max 1 (step * decade)

-- | One load case as a picture: the surface coloured by corner-mean von Mises
-- stress, drawn in its deformed shape with the movement multiplied by the
-- returned factor, seen from the side the peak is on, with a legend. The
-- colours run from 0 to the largest corner mean, which is what the legend
-- prints; the report's cell peak is higher.
casePicture :: StressReport -> Either String (Image PixelRGB8, Double, Double)
casePicture r = do
  let g = srGrid r
      skin = skinOf g
      f = caseField r
      positions = Map.fromList [ (k, nodePosition g k) | k <- skKeys skin ]
      pts = Map.elems positions
      lo = foldr1 (\(a,b,c) (x,y,z) -> (min a x, min b y, min c z)) pts
      hi = foldr1 (\(a,b,c) (x,y,z) -> (max a x, max b y, max c z)) pts
      centre = let (a,b,c) = vadd lo hi in (a/2, b/2, c/2)
      factor = deformFactor (vlen (vsub hi lo)) (fst (srMaxDisplacement r))
      moved k = let (x,y,z) = Map.findWithDefault (0,0,0) k positions
                    (u,v,w) = Map.findWithDefault (0,0,0) k (cfDisp f)
                in (x + factor*u, y + factor*v, z + factor*w)
      stress = Map.fromList [ (k, cornerMean g f csPeakVonMises k) | k <- skKeys skin ]
      top = maximum (1e-9 : Map.elems stress)
      objects = [ MeshObject tris (heat (mean / top))
                | q <- skFaces skin
                , let ks = quadKeys q
                , let tris = case map moved ks of
                        [a, b, c, d] -> [(a, b, c), (a, c, d)]
                        _ -> []
                , let mean = sum [ Map.findWithDefault 0 k stress | k <- ks ] / 4 ]
      (px, py, _) = vsub (snd (srPeakVonMises r)) centre
      view = ((if px < 0 then -1 else 1), (if py > 0 then 1.5 else -1.5), 1.2)
  image <- renderImage 1200 900 view objects
  Right (legend top factor (fst (srMaxDisplacement r)) image, top, factor)

-- | A colour bar with its ends in MPa and a line saying how far the shape is
-- exaggerated, drawn over the picture's left edge.
legend :: Double -> Double -> Double -> Image PixelRGB8 -> Image PixelRGB8
legend top factor maxDisp image = generateImage pixel (imageWidth image) (imageHeight image)
  where
    barX = 40; barY = 120; barW = 26; barH = 420 :: Int
    scale = 3 :: Int
    fmt x = showFFloat (Just (if x >= 100 then 0 else if x >= 10 then 1 else 2)) x ""
    labels = [ (barX + barW + 12, barY - 4, fmt top ++ " MPa")
             , (barX + barW + 12, barY + barH - 7 * scale + 4, "0 MPa")
             , (barX, barY + barH + 24, "deformed x" ++ showFFloat (Just 0) factor "")
             , (barX, barY + barH + 24 + 10 * scale, "max " ++ fmt maxDisp ++ " mm") ]
    ink = Set.fromList [ (x0 + (col * 6 + cx) * scale + sx, y0 + cy * scale + sy)
                       | (x0, y0, text) <- labels, (col, ch) <- zip [0..] text
                       , (cy, row) <- zip [0..] (glyph ch), (cx, bit) <- zip [0..] row, bit == '#'
                       , sx <- [0 .. scale - 1], sy <- [0 .. scale - 1] ]
    pixel x y
      | Set.member (x, y) ink = PixelRGB8 40 46 44
      | x >= barX && x < barX + barW && y >= barY && y < barY + barH =
          let (r, gg, b) = heat (1 - fromIntegral (y - barY) / fromIntegral (barH - 1)) in PixelRGB8 r gg b
      | otherwise = pixelAt image x y

-- | A 5x7 face for the few characters the legend prints.
glyph :: Char -> [String]
glyph ch = case ch of
  '0' -> [".###.","#...#","#..##","#.#.#","##..#","#...#",".###."]
  '1' -> ["..#..",".##..","..#..","..#..","..#..","..#..",".###."]
  '2' -> [".###.","#...#","....#","...#.","..#..",".#...","#####"]
  '3' -> ["####.","....#","....#",".###.","....#","....#","####."]
  '4' -> ["...#.","..##.",".#.#.","#..#.","#####","...#.","...#."]
  '5' -> ["#####","#....","####.","....#","....#","#...#",".###."]
  '6' -> [".###.","#....","#....","####.","#...#","#...#",".###."]
  '7' -> ["#####","....#","...#.","..#..",".#...",".#...",".#..."]
  '8' -> [".###.","#...#","#...#",".###.","#...#","#...#",".###."]
  '9' -> [".###.","#...#","#...#",".####","....#","....#",".###."]
  '.' -> [".....",".....",".....",".....",".....",".##..",".##.."]
  '-' -> [".....",".....",".....","#####",".....",".....","....."]
  'M' -> ["#...#","##.##","#.#.#","#.#.#","#...#","#...#","#...#"]
  'P' -> ["####.","#...#","#...#","####.","#....","#....","#...."]
  'a' -> [".....",".....",".###.","....#",".####","#...#",".####"]
  'm' -> [".....",".....","##.#.","#.#.#","#.#.#","#.#.#","#.#.#"]
  'd' -> ["....#","....#",".####","#...#","#...#","#...#",".####"]
  'e' -> [".....",".....",".###.","#...#","#####","#....",".###."]
  'f' -> ["..##.",".#...","###..",".#...",".#...",".#...",".#..."]
  'o' -> [".....",".....",".###.","#...#","#...#","#...#",".###."]
  'r' -> [".....",".....","#.##.","##...","#....","#....","#...."]
  'x' -> [".....",".....","#...#",".#.#.","..#..",".#.#.","#...#"]
  _   -> replicate 7 "....."
