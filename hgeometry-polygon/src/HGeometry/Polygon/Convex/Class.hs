--------------------------------------------------------------------------------
-- |
-- Module      :  HGeometry.Polygon.Simple
-- Copyright   :  (C) Frank Staals
-- License     :  see the LICENSE file
-- Maintainer  :  Frank Staals
--
-- A Simple polygon and some basic functions to interact with them.
--
--------------------------------------------------------------------------------
module HGeometry.Polygon.Convex.Class
  ( ConvexPolygon_ -- (..)
  , maxInDirection
  , findMaxWith
  , isStrictlyConvex, isConvex
  , inConvex
  ) where

import HGeometry.Intersection
import Control.Lens
import HGeometry.Point
import HGeometry.Polygon.Simple.Class
import HGeometry.Polygon.Class
import HGeometry.Ext
import Data.Default
import HGeometry.Vector
import HGeometry.Boundary
import           HGeometry.LineSegment
import HGeometry.Triangle.VertexOnly
--------------------------------------------------------------------------------

-- | Class modelling convex polygons.
class ( SimplePolygon_ convexPolygon edge vertex r
      ) => ConvexPolygon_ convexPolygon edge vertex r where

instance (ConvexPolygon_ convexPolygon edge vertex r, Default extra)
         => ConvexPolygon_ (convexPolygon :+ extra) edge vertex r where


--------------------------------------------------------------------------------

-- | Finds the extreme maximum point in the given direction. Based on
-- http://geomalgorithms.com/a14-_extreme_pts.html
--
--
-- pre: The input polygon is strictly convex.
--
-- running time: \(O(\log n)\)
maxInDirection   :: (Num r, Ord r, ConvexPolygon_ convexPolygon edge point r)
                 => Vector 2 r -> convexPolygon -> point
maxInDirection u = findMaxWith (cmpInDirection2 u)

-- | Find the maximum vertex in a convex polygon using a binary search.
-- \( O(\log n) \)
findMaxWith        :: (ConvexPolygon_ convexPolygon edge point r, VertexIx convexPolygon ~ Int)
                   => (point -> point -> Ordering)
                   -> convexPolygon -> point
findMaxWith cmp pg = pg^.outerBoundaryVertexAt (worker 0 n)
  where
    n = numVertices pg
    a `icmp` b = (pg^.outerBoundaryVertexAt a) `cmp` (pg^.outerBoundaryVertexAt b)
    worker a b
      | localMaximum c = c
      | a+1==b         = b
      | otherwise      =
        case  (isUpwards a, isUpwards c, c `icmp` a /= LT) of
          (True, False, _)      -> worker a c -- A is up, C is down, pick [a,c]
          (True, True, True)    -> worker c b -- A is up, C is up, C is GTE A, pick [c,b]
          (True, True, False)   -> worker a c -- A is up, C is LT A, pick [a,c]
          (False, True, _)      -> worker c b -- A is down, C is up, pick [c,b]
          (False, False, False) -> worker c b -- A is down, C is down, C is LT A, pick [c,b]
          (False, _, True)      -> worker a c -- A is down, C is GTE A, pick [a,c]
      where
        c = (a+b) `div` 2
        localMaximum idx = idx `icmp` (c-1) == GT && idx `icmp` (c+1) == GT
    isUpwards idx = idx `icmp` (idx+1) /= GT


--------------------------------------------------------------------------------

-- | \( O(n) \) Check if a polygon is strictly convex.
isStrictlyConvex :: (SimplePolygon_ simplePolygon edge vertex r, Point_ vertex 2 r, Ord r, Num r)
                 => simplePolygon -> Bool
isStrictlyConvex = allOf outerBoundaryWithNeighbours isStrictlyConvexVertex
  where
    isStrictlyConvexVertex (v,(u,w)) = ccw u v w == CCW

-- | \( O(n) \) Check if a polygon is convex.
isConvex :: (SimplePolygon_ simplePolygon edge vertex r, Point_ vertex 2 r, Ord r, Num r)
         => simplePolygon -> Bool
isConvex = allOf outerBoundaryWithNeighbours isConvexVertex
  where
    isConvexVertex (v,(u,w)) = ccw u v w /= CW


--------------------------------------------------------------------------------
-- * inConvex

-- 1. Check if p is on left edge or right edge.
-- 2. Do binary search:
--       Find the largest n where p is on the right of 0 to n.
-- 3. Check if p is on segment n,n+1
-- 4. Check if p is in triangle 0,n,n+1

-- | Check if a point lies inside a convex polygon, on the boundary, or outside of the
--   convex polygon.
--
-- \( O(\log n) \)
inConvex :: ( ConvexPolygon_ convexPolygon edge point r
            , Point_ queryPoint 2 r, Num r, Ord r)
         => queryPoint -> convexPolygon
         -> PointLocationResultWith (EdgeIx convexPolygon) (VertexIx convexPolygon)
inConvex (view asPoint -> q) poly = case q `onSegment` leftEdge of
  StrictlyInside        -> OnBoundaryEdge n
  StrictlyOutside       -> case q `onSegment` rightEdge of
                             StrictlyInside    -> OnBoundaryEdge 0
                             StrictlyOutside   -> worker 1 n
                             OnBoundaryVertex side -> case side of
                                                        Start -> OnBoundaryVertex 0
                                                        End   -> OnBoundaryVertex 1
  OnBoundaryVertex side -> case side of
                             Start -> OnBoundaryVertex 0
                             End   -> OnBoundaryVertex n
  where
    n         = numVertices poly - 1
    point0    = point 0
    leftEdge  = ClosedLineSegment point0 (point n)
    rightEdge = ClosedLineSegment point0 (point 1)
    worker a b
      | a+1 == b                      = case q `onSegment` ClosedLineSegment (point a) (point b) of
            StrictlyInside        -> OnBoundaryEdge a
            OnBoundaryVertex side -> OnBoundaryVertex $ case side of
                                                          Start -> a
                                                          End   -> b
            StrictlyOutside
               | q `intersects` Triangle point0 (point a) (point b) -> StrictlyInside
               | otherwise                                          -> StrictlyOutside
      | ccw point0 (point c) q == CCW = worker c b
      | otherwise                     = worker a c
      where c = (a+b) `div` 2

    point x = poly^.outerBoundaryVertexAt x.asPoint
