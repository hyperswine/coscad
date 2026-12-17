{-# LANGUAGE FlexibleContexts #-}
-- | Headless, deterministic triangle rendering. Geometry is meshed once per
-- distinct local shape; poses, colours and the view belong to the scene.
-- Orthographic framing fits every vertex, including hardware and the bench.
module Coscad.Image
  ( RGB, Scene (..), SceneObject (..), MeshObject (..)
  , defaultView, renderImage, renderScenes, renderFocusedScenes, bestView, viewCandidates
  ) where

import Codec.Picture (Image, PixelRGB8 (..), generateImage, imageHeight, imageWidth, pixelAt, writePng)
import Control.Exception (IOException, try)
import Control.Monad (forM, forM_)
import Control.Monad.ST (ST)
import Data.Array.ST (STUArray, newArray, readArray, runSTUArray, writeArray)
import Data.Array.Unboxed (UArray, (!))
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.IORef (newIORef, readIORef, modifyIORef')
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word32)
import Coscad.Backend (nativeCSGMeshAllowEmpty)
import Coscad.Geometry (fromCorners)
import Coscad.Linalg
import Coscad.Mesh (Tri, meshMap)
import Coscad.Shape (Shape)

type RGB = (Word8, Word8, Word8)

data SceneObject = SceneObject
  { soName :: String
  , soShape :: Shape
  , soPose :: (M3, V3)
  , soColor :: RGB
  } deriving (Show)

data Scene = Scene
  { sceneObjects :: [SceneObject]
  , sceneView :: V3 -- target-to-eye direction; +Z is world up
  } deriving (Show)

data MeshObject = MeshObject
  { moTriangles :: [Tri]
  , moColor :: RGB
  } deriving (Show)

defaultView :: V3
defaultView = (1, -1.5, 1.2)

-- | Render all steps with a shared local-mesh cache. No shell, OpenSCAD, GPU,
-- display server or browser is involved. Native errors are never hidden by a
-- renderer fallback. The caller reports failures through its normal contract.
renderScenes :: [(FilePath, Scene)] -> IO (Either String ())
renderScenes scenes = renderFocusedScenes [(path, scene, []) | (path, scene) <- scenes]

-- | 'renderScenes' with, for each scene, which of its objects the picture is
-- about (a step's new parts and screws), in object order; objects past the
-- end of the list are not. When the preferred view shows too little of them,
-- 'bestView' picks a second direction and both views are drawn side by side.
-- Kept apart from 'SceneObject' so that record is unchanged since 2.0.0.0.
renderFocusedScenes :: [(FilePath, Scene, [Bool])] -> IO (Either String ())
renderFocusedScenes scenes = do
  cache <- newIORef Map.empty
  let meshObject obj = do
        let key = show (soShape obj)
        old <- Map.lookup key <$> readIORef cache
        result <- case old of
          Just mesh -> return (Right mesh)
          Nothing -> do
            r <- nativeCSGMeshAllowEmpty (soShape obj)
            case r of
              Right mesh -> modifyIORef' cache (Map.insert key mesh)
              Left _ -> return ()
            return r
        return $ case result of
          Left e -> Left (soName obj ++ ": " ++ e)
          Right mesh -> let (rot, pos) = soPose obj
                         in Right (MeshObject (meshMap (vadd pos . mApply rot) mesh) (soColor obj))
      go [] = return (Right ())
      go ((path, scene, focus):rest) = do
        objects <- sequence <$> forM (sceneObjects scene) meshObject
        let picture os = case bestView (sceneView scene) (zip os (focus ++ repeat False)) of
              Nothing -> renderImage 1200 900 (sceneView scene) os
              Just other -> sideBySide <$> renderImage 1200 900 (sceneView scene) os
                                       <*> renderImage 1200 900 other os
        case objects >>= picture of
          Left e -> return (Left (path ++ ": " ++ e))
          Right image -> do
            written <- try (writePng path image) :: IO (Either IOException ())
            case written of
              Left e -> return (Left (path ++ ": cannot write PNG: " ++ show e))
              Right () -> go rest
  go scenes

-- | Main view on the left, the view that shows the step on the right, with
-- a grey rule between.
sideBySide :: Image PixelRGB8 -> Image PixelRGB8 -> Image PixelRGB8
sideBySide a b = generateImage pixel (wa + gap + imageWidth b) (max (imageHeight a) (imageHeight b))
  where
    wa = imageWidth a
    gap = 6
    blank = PixelRGB8 250 249 246
    pixel x y
      | x < wa = if y < imageHeight a then pixelAt a x y else blank
      | x < wa + gap = if x == wa + 2 || x == wa + 3 then PixelRGB8 190 190 190 else blank
      | y < imageHeight b = pixelAt b (x - wa - gap) y
      | otherwise = blank

-- | Directions tried for a step picture: the preferred one, then eight
-- around the vertical at two heights. Never from below: the bench is there.
viewCandidates :: V3 -> [V3]
viewCandidates preferred = preferred :
  [ (cos a * cos e, sin a * cos e, sin e)
  | e <- map rad [30, 60], a <- map rad [0, 45 .. 315] ]
  where rad d = d * pi / 180

-- | When less than half of the focus objects shows from the preferred direction,
-- the candidate direction that shows the most of each of them, if it shows
-- clearly more. Each focus object counts equally, so a screw head behind a
-- panel matters as much as the panel. Scored on small id-buffer renders: a
-- focus object's visible share is its samples with everything drawn over its
-- samples with only the focus objects drawn, in the same framing.
bestView :: V3 -> [(MeshObject, Bool)] -> Maybe V3
bestView preferred objects
  | not (or (map snd objects)) = Nothing
  | otherwise = case [(score v, v) | v <- viewCandidates preferred] of
      [] -> Nothing
      scored@((base, _):_) ->
        let (best, v) = foldl1 (\a b -> if fst b > fst a + 1e-9 then b else a) scored
         in if base < 0.5 && best > base + 0.3 then Just v else Nothing
  where
    w = 192; h = 144
    tris = [(tri, i) | (i, (obj, _)) <- zip [0 :: Int ..] objects, tri <- moTriangles obj]
    focused = [i | (i, (_, True)) <- zip [0 :: Int ..] objects]
    points = concatMap (\((a,b,c),_) -> [a,b,c]) tris
    score v = case framing w h v points of
      Nothing -> 0
      Just project ->
        let painted keep = [((project a, project b, project c), fromIntegral i) | ((a,b,c), i) <- tris, keep i]
            count img = Map.fromListWith (+) [(c, 1 :: Int) | k <- [0 .. w*h-1], let c = img ! k]
            full = count (raster w h (painted (const True)))
            alone = count (raster w h (painted (`elem` focused)))
            share i = let n = Map.findWithDefault 0 (fromIntegral i) alone
                          seen = Map.findWithDefault 0 (fromIntegral i) full
                       in if n < 4 then 0 else fromIntegral seen / fromIntegral n :: Double
         in sum (map share focused) / fromIntegral (length focused)

-- | Orthographic projection of the scene onto a width x height raster,
-- fitting every point with a margin; depth is along the view.
framing :: Int -> Int -> V3 -> [V3] -> Maybe (V3 -> V3)
framing width height view points
  | null points || vlen view < 1e-12 = Nothing
  | otherwise = Just project
  where
    (right, up, forward) = cameraBasis view
    centre = mid (fromCorners points)
    mid ((ax,ay,az),(bx,by,bz)) = (ax/2+bx/2, ay/2+by/2, az/2+bz/2)
    camera p = let q = vsub p centre in (dot3 q right, dot3 q up, dot3 q forward)
    ((x0,y0,_),(x1,y1,_)) = fromCorners (map camera points)
    zoom = min (fromIntegral width*0.84 / max 1e-9 (x1-x0)) (fromIntegral height*0.84 / max 1e-9 (y1-y0))
    project p = let (x,y,z) = camera p in
      ((x-(x0/2+x1/2))*zoom + fromIntegral width/2,
       fromIntegral height/2-(y-(y0/2+y1/2))*zoom,z)

cameraBasis :: V3 -> (V3, V3, V3)
cameraBasis view = (right, cross right forward, forward)
  where
    forward = vneg (vnormed view)
    worldUp = if abs (dot3 forward (0,0,1)) > 0.99 then (0,1,0) else (0,0,1)
    right = vnormed (cross forward worldUp)

-- | The key light stays where it is for the default view relative to the
-- camera (above, left, in front), so a scene seen from behind is lit as well
-- as one seen from the front.
lightFor :: V3 -> V3
lightFor view = vnormed (vadd (vscaleL lr r) (vadd (vscaleL lu u) (vscaleL lf f)))
  where
    world = vnormed (-0.4,-0.7,1)
    (r0, u0, f0) = cameraBasis defaultView
    (lr, lu, lf) = (dot3 world r0, dot3 world u0, dot3 world f0)
    (r, u, f) = cameraBasis view
    vscaleL k (x,y,z) = (k*x, k*y, k*z)

-- | Two samples per axis, flat Lambert lighting and a per-sample depth buffer.
-- Draw order cannot reveal hidden triangles. Equal-depth ties keep the first
-- surface, deterministically; physically coincident surfaces remain ambiguous.
renderImage :: Int -> Int -> V3 -> [MeshObject] -> Either String (Image PixelRGB8)
renderImage width height view objects
  | width < 1 || height < 1 || width > 2048 || height > 2048 = Left "image size must be 1..2048 pixels on each axis"
  | null triangles = Left "image scene has no triangles"
  | not (all finitePoint points) = Left "image scene contains non-finite coordinates"
  | not (finitePoint view) || vlen view < 1e-12 = Left "image view direction must be finite and nonzero"
  | not (finitePoint centre) || not (all finite [extentX, extentY]) = Left "image scene bounds overflow"
  | not (all finitePoint projected) = Left "image scene projection overflow"
  | otherwise = Right (generateImage sample width height)
  where
    triangles = [(tri, moColor obj) | obj <- objects, tri <- moTriangles obj]
    points = concatMap (\((a,b,c),_) -> [a,b,c]) triangles
    finite x = not (isNaN x || isInfinite x)
    finitePoint (x,y,z) = all finite [x,y,z]
    bounds = fromCorners points
    centre = mid bounds
    mid ((ax,ay,az),(bx,by,bz)) = (ax/2+bx/2, ay/2+by/2, az/2+bz/2)
    forward = vneg (vnormed view)
    worldUp = if abs (dot3 forward (0,0,1)) > 0.99 then (0,1,0) else (0,0,1)
    right = vnormed (cross forward worldUp)
    up = cross right forward
    camera p = let q = vsub p centre in (dot3 q right, dot3 q up, dot3 q forward)
    projected = map camera points
    ((x0,y0,_),(x1,y1,_)) = fromCorners projected
    extentX = x1-x0
    extentY = y1-y0
    sw = width*2
    sh = height*2
    zoom = min (fromIntegral sw*0.84 / max 1e-9 extentX) (fromIntegral sh*0.84 / max 1e-9 extentY)
    project p = let (x,y,z) = camera p in
      ((x-(x0/2+x1/2))*zoom + fromIntegral sw/2,
       fromIntegral sh/2-(y-(y0/2+y1/2))*zoom,z)
    painted = [( (project a,project b,project c), lit color a b c ) | ((a,b,c),color) <- triangles]
    pixels = raster sw sh painted
    light = lightFor view
    sample x y =
      let cs = [pixels ! ((y*2+dy)*sw+x*2+dx) | dy <- [0,1], dx <- [0,1]]
          channel shift = fromIntegral (sum [fromIntegral ((c `shiftR` shift) .&. 255) :: Int | c <- cs] `div` 4)
       in PixelRGB8 (channel 16) (channel 8) (channel 0)
    lit (r,g,blue) a b c =
      let n0 = vnormed (cross (vnormed (vsub b a)) (vnormed (vsub c a)))
          n = if dot3 n0 (vnormed view) < 0 then vneg n0 else n0
          shade = 0.42 + 0.58*max 0 (dot3 n light)
          scale v = fromIntegral (max 0 (min 255 (round (fromIntegral v * shade) :: Int)))
       in pack (scale r,scale g,scale blue)

pack :: RGB -> Word32
pack (r,g,b) = fromIntegral r `shiftL` 16 .|. fromIntegral g `shiftL` 8 .|. fromIntegral b

raster :: Int -> Int -> [(Tri,Word32)] -> UArray Int Word32
raster width height triangles = runSTUArray $ do
  colors <- newArray (0,width*height-1) (pack (250,249,246))
  depth <- newArray (0,width*height-1) (1/0) :: ST s (STUArray s Int Double)
  forM_ triangles $ \((a@(ax,ay,az),b@(bx,by,bz),c@(cx,cy,cz)),color) -> do
    let area = edge a b c
        xmin = max 0 (floor (minimum [ax,bx,cx]))
        xmax = min (width-1) (ceiling (maximum [ax,bx,cx]))
        ymin = max 0 (floor (minimum [ay,by,cy]))
        ymax = min (height-1) (ceiling (maximum [ay,by,cy]))
    if abs area < 1e-12 then return () else
      forM_ [ymin..ymax] $ \y -> forM_ [xmin..xmax] $ \x -> do
        let p = (fromIntegral x+0.5,fromIntegral y+0.5,0)
            wa = edge b c p / area
            wb = edge c a p / area
            wc = 1-wa-wb
        if minimum [wa,wb,wc] < -1e-10 then return () else do
          let z = wa*az+wb*bz+wc*cz
              index = y*width+x
          previous <- readArray depth index
          if z >= previous then return () else do
            writeArray depth index z
            writeArray colors index color
  return colors
  where
    edge :: V3 -> V3 -> V3 -> Double
    edge (ax,ay,_) (bx,by,_) (cx,cy,_) = (bx-ax)*(cy-ay)-(by-ay)*(cx-ax)
