-- | Shared spatial index for triangle distances and support sections.
module Coscad.Mesh.Tree
  ( Bounds, Tree (..), bounds, size, build, verticalSection ) where

import Coscad.Linalg (V3, vsub)
import Coscad.Mesh (Tri, meshBounds)
import Data.List (sortOn)

type Bounds = (V3,V3)
data Tree = Leaf Bounds [Tri] | Branch Bounds Int Tree Tree
bounds :: Tree -> Bounds
bounds (Leaf b _)=b
bounds (Branch b _ _ _)=b
size :: Tree -> Int
size (Leaf _ ts)=length ts
size (Branch _ n _ _)=n

build :: [Tri] -> Tree
build ts
  | n<=8 = Leaf box ts
  | otherwise = Branch box n (build a) (build b)
  where
    n=length ts; box@(lo,hi)=meshBounds ts
    (dx,dy,dz)=vsub hi lo
    axis :: Int
    axis | dx>=dy && dx>=dz=0 | dy>=dz=1 | otherwise=2
    coordinate (x,y,z) = case axis of 0 -> x; 1 -> y; _ -> z
    centre (p,q,r)=(coordinate p+coordinate q+coordinate r)/3
    (a,b)=splitAt (n `div` 2) (sortOn centre ts)

-- Only the nodes straddling the cutting plane can contribute a segment.
-- Project the two extreme corners using the same half-open convention
-- as the edge intersections. Keep touching leaves for the exact test.
verticalSection :: V3 -> V3 -> Tree -> [Tri]
verticalSection (x,y,_) (dx,dy,_) tree = visit tree []
  where
    visit node rest
      | lo > 0 || hi < 0 = rest
      | otherwise = case node of
          Leaf _ ts -> ts ++ rest
          Branch _ _ l r -> visit l (visit r rest)
      where
        ((x0,y0,_),(x1,y1,_)) = bounds node
        a = dx*(x0-x)
        b = dx*(x1-x)
        c = dy*(y0-y)
        d = dy*(y1-y)
        lo = min a b + min c d
        hi = max a b + max c d
