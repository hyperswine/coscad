{-# LANGUAGE OverloadedStrings #-}
-- | What `coscad printcheck --gcode` reads from a sliced plate (Bambu Studio
-- or Orca G-code): the brim on the first layer, where support was printed,
-- and where the model's own first layer went (to check that the G-code and
-- the mesh line up). Only the `; FEATURE:`, `; LINE_WIDTH:`, `; Z_HEIGHT:`
-- and `; CHANGE_LAYER` comments and the G0-G3 moves are read.
module Coscad.PrintCheck.Gcode
  ( Sliced (..)
  , parseSliced
  , supportedAt
  , firstLayerNear
  ) where

import qualified Data.ByteString.Char8 as B
import Data.Char (isDigit, ord)
import qualified Data.IntSet as IS
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

data Sliced = Sliced
  { slBrim :: [((Double, Double), Double)]        -- ^ first-layer brim lines: midpoint and area (length x line width), mm²
  , slSupport :: Map.Map (Int, Int) IS.IntSet     -- ^ 2 mm cell -> heights (tenths of a millimetre) with support in it
  , slFirst :: Set.Set (Int, Int)                 -- ^ 1 mm cells the model's own first layer was printed in
  , slLayers :: Int
  }

data Kind = Model | Brim | Support | Other deriving (Eq)

data St = St
  { stX, stY, stZ, stW :: !Double
  , stLayer :: !Int
  , stKind :: !Kind
  , stBrim :: [((Double, Double), Double)]
  , stSupport :: !(Map.Map (Int, Int) IS.IntSet)
  , stFirst :: !(Set.Set (Int, Int))
  }

number :: B.ByteString -> Double
number s = case B.uncons s of
  Just ('-', r) -> negate (positive r)
  Just ('+', r) -> positive r
  _ -> positive s
  where
    digits = B.foldl' (\n c -> n * 10 + fromIntegral (ord c - 48)) 0
    positive t =
      let (whole, r) = B.span isDigit t
       in case B.uncons r of
            Just ('.', f) -> let d = B.takeWhile isDigit f in digits whole + digits d / 10 ^^ B.length d
            _ -> digits whole

parseSliced :: B.ByteString -> Sliced
parseSliced bytes = Sliced (stBrim end) (stSupport end) (stFirst end) (stLayer end)
  where
    end = foldl' step (St 0 0 0 0.42 0 Other [] Map.empty Set.empty) (B.lines bytes)
    after prefix l = B.dropWhile (== ' ') (B.drop (B.length prefix) l)
    step st l
      | B.null l = st
      | B.head l == ';' = comment st l
      | B.head l == 'G' && B.length l > 2 && B.index l 1 `elem` ("0123" :: String) && B.index l 2 == ' ' = move st (B.index l 1) (B.words (B.takeWhile (/= ';') (B.drop 3 l)))
      | otherwise = st
    comment st l
      | p "; CHANGE_LAYER" = st {stLayer = stLayer st + 1}
      | p "; Z_HEIGHT:" = st {stZ = number (after "; Z_HEIGHT:" l)}
      | p "; LINE_WIDTH:" = st {stW = number (after "; LINE_WIDTH:" l)}
      | p "; FEATURE:" = st {stKind = kind (B.takeWhile (/= '\r') (after "; FEATURE:" l))}
      | otherwise = st
      where p prefix = prefix `B.isPrefixOf` l
    kind name
      | name == "Brim" = Brim
      | "Support" `B.isPrefixOf` name = Support
      | name `elem` ["Custom", "Prime tower", "Skirt", "Flush"] = Other
      | otherwise = Model
    move st g ws =
      let field c dflt = case [number (B.tail w) | w <- ws, not (B.null w), B.head w == c] of
            (v : _) -> v
            [] -> dflt
          x = field 'X' (stX st)
          y = field 'Y' (stY st)
          e = field 'E' 0
          chord = sqrt ((x - stX st) ^ (2 :: Int) + (y - stY st) ^ (2 :: Int))
          dx = field 'I' 0
          dy = field 'J' 0
          radius = sqrt (dx * dx + dy * dy)
          arc = g `elem` ("23" :: String) && radius > 1e-9
          cx = stX st + dx
          cy = stY st + dy
          start = atan2 (-dy) (-dx)
          raw = atan2 (y - cy) (x - cx) - start
          sweep
            | chord < 1e-9 = if g == '2' then -2 * pi else 2 * pi
            | g == '2' && raw > 0 = raw - 2 * pi
            | g == '3' && raw < 0 = raw + 2 * pi
            | otherwise = raw
          len = if arc then radius * abs sweep else chord
          point f
            | f == 0 = (stX st, stY st)
            | f == 1 = (x, y)
            | arc = let angle = start + sweep * f in (cx + radius * cos angle, cy + radius * sin angle)
            | otherwise = (stX st + f * (x - stX st), stY st + f * (y - stY st))
          count spacing = max 1 (ceiling (len / spacing) :: Int)
          along spacing = let n = count spacing in [point (fromIntegral i / fromIntegral n) | i <- [0 .. n]]
          -- Attribute a curved brim to the feet along its path.
          brim = let n = if arc then count 1 else 1
                  in [(point ((fromIntegral i + 0.5) / fromIntegral n), len * stW st / fromIntegral n) | i <- [0 .. n - 1]]
          st' = st {stX = x, stY = y}
       in if e <= 0 || len < 1e-9 then st' else case stKind st of
            Brim | stLayer st == 1 -> st' {stBrim = brim ++ stBrim st}
            Support ->
              let z = round (stZ st * 10) :: Int
               in st' {stSupport = foldl' (\m (px, py) -> Map.insertWith IS.union (cell 2 px, cell 2 py) (IS.singleton z) m) (stSupport st) (along 1)}
            Model | stLayer st == 1 -> st' {stFirst = foldl' (\s (px, py) -> Set.insert (cell 1 px, cell 1 py) s) (stFirst st) (along 0.5)}
            _ -> st'

cell :: Double -> Double -> Int
cell size v = floor (v / size)

-- | Whether support was printed under a point (plate coordinates, height
-- above the bed): within 2 mm sideways and from 1.2 mm below to the point's
-- own height.
supportedAt :: Sliced -> (Double, Double, Double) -> Bool
supportedAt sl (x, y, z) = or
  [ maybe False (<= hi) (IS.lookupGE lo zs)
  | dx <- [-1, 0, 1], dy <- [-1, 0, 1]
  , Just zs <- [Map.lookup (cell 2 x + dx, cell 2 y + dy) (slSupport sl)] ]
  where
    lo = round ((z - 1.2) * 10)
    hi = round ((z + 0.1) * 10)

-- | Whether the model's first layer was printed within a millimetre of a point.
firstLayerNear :: Sliced -> (Double, Double) -> Bool
firstLayerNear sl (x, y) = or [Set.member (cell 1 x + dx, cell 1 y + dy) (slFirst sl) | dx <- [-1, 0, 1], dy <- [-1, 0, 1]]
