--------------------------------------------------------------------------------
-- |
-- Module      :  HGeometry.Polygon.Convex.MinkowskiSum
-- Copyright   :  (C) Frank Staals
-- License     :  see the LICENSE file
-- Maintainer  :  Frank Staals
--
-- Computes the Minkowski Sum of two convex polygons. Based on the
-- implementation in "Computational Geometry" by de Berg, van Kreveld,
-- Overmars, and Schwartskopf.
--
--------------------------------------------------------------------------------
module HGeometry.Polygon.Convex.MinkowskiSum
  ( minkowskiSum
  ) where

import           Control.Lens
import           Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NonEmpty
import           Data.Ord (comparing)
import           HGeometry.Ext
import           HGeometry.Point
import           HGeometry.Polygon.Class
import           HGeometry.Polygon.Convex
import           HGeometry.Polygon.Simple.Class

--------------------------------------------------------------------------------


-- | Computes the Minkowski sum of the two input polygons with \(n\)
-- and \(m\) vertices respectively.
--
-- Note: it takes te position of te second polyon as is; you may want to translate it to
-- te origin first.
--
-- The minkowski-sum of the blue and green input polygons is shown in red.
-- ![example](docs/doc-figures/minkowskiSum.svg)
--
-- running time: \(O(n+m)\).
minkowskiSum     :: ( Ord r, Num r
                    , ConvexPolygon_ convexPolygon  edge  point r
                    , ConvexPolygon_ convexPolygon' edge' point' r
                    )
                 => convexPolygon -> convexPolygon'
                 -> ConvexPolygon (point :+ point')
minkowskiSum p q = uncheckedFromCCWPoints . NonEmpty.fromList
                 $ merge' (theVertices p) (theVertices q)
  where
    theVertices p' = case toNonEmptyOf (ccwOuterBoundaryFrom $ bottomMost p') p' of
                       v :| xs -> v:| (xs++[v])

    v .+. w = v .+^ (w^.vector) :+ w

    cmpAngle v v' w w' =
      ccwCmpAround (origin' v') (Point $ v' .-. v) (Point $ w' .-. w)

    -- hack to satisfy GHC 9.8; shouldn't be necessary with 9.10 and on ; just use origin as is
    origin'   :: (Point_ point 2 r, Num r) => point -> Point 2 r
    origin' _ = origin

    merge' vs0@(v:|vs1) ws0@(w:|ws1) = go vs1 ws1
      where
        go []      []      = []
        go []      (w':ws) = v .+. w : merge' vs0      (w':|ws)
        go (v':vs) []      = v .+. w : merge' (v':|vs) ws0
        go (v':vs) (w':ws) = v .+. w : case cmpAngle v v' w w' of
          LT -> merge' (v':|vs) ws0
          GT -> merge' vs0      (w':|ws)
          EQ -> merge' (v':|vs) (w':|ws)

bottomMost :: (Polygon_ polygon edge point r, Ord r) => polygon -> VertexIx polygon
bottomMost = fst . first1Of (minimumVertexBy cmp . withIndex)
  where
    cmp p q = comparing (^.yCoord) p q <> comparing (^.xCoord) p q


-- newtype UnsafeExtra extra = UnsafeExtra extra

-- instance {-# OVERLAPS #-} (Point_ point d r) => Point_ (point :+ UnsafeExtra extra) d r where
--   fromVector v = fromVector v :+ undefined
