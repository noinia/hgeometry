{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}
--------------------------------------------------------------------------------
-- |
-- Module      :  HGeometry.Polygon.Convex.Implementation
-- Copyright   :  (C) Frank Staals
-- License     :  see the LICENSE file
-- Maintainer  :  Frank Staals
--
-- Implementation of a convex polygon, just a newtype wrapper around a simple polygon
--
--------------------------------------------------------------------------------
module HGeometry.Polygon.Convex.Implementation
  ( ConvexPolygon(..)
  , fromSimplePolygon
  , _ConvexPolygon
  , _UncheckedConvexPolygon
  , verifyConvex
  , inConvex
  ) where

import           Control.DeepSeq (NFData)
import           Control.Lens hiding (holes)
import           Data.Maybe (mapMaybe)
import           HGeometry.Boundary
import           HGeometry.Box
import           HGeometry.Cyclic
import           HGeometry.HalfSpace
import           HGeometry.HyperPlane.Class
import           HGeometry.Intersection
import           HGeometry.Line
import           HGeometry.LineSegment
import           HGeometry.LineSegment.PossiblyDegenerate
import           HGeometry.Point
import           HGeometry.Polygon.Class
import           HGeometry.Polygon.Convex.Class
import           HGeometry.Polygon.Simple
import           HGeometry.Polygon.Simple.PossiblyDegenerate
import           HGeometry.Properties
import           HGeometry.Transformation
import qualified HGeometry.Triangle.VertexOnly as VertexOnly
import           HGeometry.Vector
import           HGeometry.Vector.NonEmpty.Util ()

--------------------------------------------------------------------------------

-- | Convex polygons
newtype ConvexPolygon simplePolygon = ConvexPolygon { toSimplePolygon :: simplePolygon
                -- ^ Convert to a simple polygon, i.e. forget the polygon is convex.
                }
  deriving newtype (NFData, Eq)
  deriving stock (Show, Read)


-- | ConvexPolygons are isomorphic to SimplePolygons with the added
--   constraint that all vertices are strictly convex.
--
-- Note that this is unchecked; i.e. one can turn an arbitrary simple polygon
-- into a suposedly convex one.
_UncheckedConvexPolygon :: Iso (ConvexPolygon simplePolgyon) (ConvexPolygon simplePolgyon')
                               simplePolgyon                 simplePolgyon'
_UncheckedConvexPolygon = coerced

-- | Prism that can forget that the polygon is convex
--
_ConvexPolygon :: ( Ord r, Num r, Point_ vertex 2 r, SimplePolygon_ simplePolygon edge vertex r
                  ) => Prism' simplePolygon (ConvexPolygon simplePolygon)
_ConvexPolygon = prism' toSimplePolygon fromSimplePolygon

-- | Polygons are per definition 2 dimensional
type instance Dimension (ConvexPolygon simplePolygon) = 2
type instance NumType   (ConvexPolygon simplePolygon) = NumType simplePolygon


instance (ShiftedEq simplePolygon) => ShiftedEq (ConvexPolygon simplePolygon) where
  type ElemCyclic (ConvexPolygon simplePolygon) = ElemCyclic simplePolygon
  isShiftOf p q = isShiftOf (p^._UncheckedConvexPolygon) (q^._UncheckedConvexPolygon)

instance ( HasVertices simplePolygon simplePolygon'
         ) => HasVertices (ConvexPolygon simplePolygon) (ConvexPolygon simplePolygon') where
  vertices = _UncheckedConvexPolygon . vertices

instance ( HasPoints simplePolygon simplePolygon' v v'
         , Dimension simplePolygon ~ 2, Dimension simplePolygon' ~ 2
         ) => HasPoints (ConvexPolygon simplePolygon) (ConvexPolygon simplePolygon') v v' where
  allPoints = _UncheckedConvexPolygon . allPoints

instance HasVertices' simplePolygon => HasVertices' (ConvexPolygon simplePolygon) where
  type Vertex   (ConvexPolygon simplePolygon) = Vertex   simplePolygon
  type VertexIx (ConvexPolygon simplePolygon) = VertexIx simplePolygon
  vertexAt i = _UncheckedConvexPolygon . vertexAt i
  numVertices = numVertices . view _UncheckedConvexPolygon

instance HasEdges' simplePolygon => HasEdges' (ConvexPolygon simplePolygon) where
  type Edge   (ConvexPolygon simplePolygon) = Edge   simplePolygon
  type EdgeIx (ConvexPolygon simplePolygon) = EdgeIx simplePolygon
  edgeAt i = _UncheckedConvexPolygon . edgeAt i
  numEdges = numEdges . view _UncheckedConvexPolygon

instance ( HasEdges simplePolygon simplePolygon'
         ) => HasEdges (ConvexPolygon simplePolygon) (ConvexPolygon simplePolygon') where
  edges = _UncheckedConvexPolygon . edges

instance ( HasOuterBoundary simplePolygon
         , VertexIx simplePolygon ~ Int
         ) => HasOuterBoundary (ConvexPolygon simplePolygon) where
  outerBoundary = _UncheckedConvexPolygon . outerBoundary
  outerBoundaryVertexAt i = _UncheckedConvexPolygon . outerBoundaryVertexAt i
  ccwOuterBoundaryFrom i = _UncheckedConvexPolygon.ccwOuterBoundaryFrom i
  cwOuterBoundaryFrom i = _UncheckedConvexPolygon.cwOuterBoundaryFrom i

instance HasHoles (ConvexPolygon simplePolygon)

instance ( SimplePolygon_ simplePolygon edge vertex r
         , Point_ vertex 2 r
         ) => Polygon_ (ConvexPolygon simplePolygon) edge vertex r where
  extremes u p = (maxInDirection ((-1) *^ u) p, maxInDirection u p)
  ccwPredecessorOf u = _UncheckedConvexPolygon.ccwPredecessorOf u
  ccwSuccessorOf   u = _UncheckedConvexPolygon.ccwSuccessorOf u

instance ( SimplePolygon_ simplePolygon edge vertex r
         , Point_ vertex 2 r
         ) => SimplePolygon_ (ConvexPolygon simplePolygon) edge vertex r where
  type ConstructableSimplePolygon (ConvexPolygon simplePolygon) edge vertex r =
    ( ConstructableSimplePolygon simplePolygon edge vertex r
    , Ord r
    , Num r
    )
  -- | Additional precondition: the points actually form a convex polygon
  uncheckedFromCCWPoints = ConvexPolygon . uncheckedFromCCWPoints
  fromPoints pts = fromPoints pts >>= fromSimplePolygon

instance ( SimplePolygon_ simplePolygon edge vertex r
         , Point_ vertex 2 r
         ) => ConvexPolygon_ (ConvexPolygon simplePolygon) edge vertex r where


-- | Smart constructor to construct a strictly convex polygon from a
-- simple polygon.
fromSimplePolygon :: ( Ord r, Num r, Point_ vertex 2 r
                     , SimplePolygon_ simplePolygon edge vertex r)
                  => simplePolygon -> Maybe (ConvexPolygon simplePolygon)
fromSimplePolygon pg
  | isStrictlyConvex pg = Just (ConvexPolygon pg)
  | otherwise           = Nothing







{-
instance ( SimplePolygon_ (ConvexPolygon simplePolygon) point r
         , SimplePolygon_ (SimplePolygonF f point) point r
         , Ord r, Fractional r)
       => HasSquaredEuclideanDistance (ConvexPolygon simplePolygon) where
  pointClosestToWithDistance q = pointClosestToWithDistance q . toSimplePolygon
  -- TODO: we should be able to implement this in O(log n) time instead!!
-}

instance ( SimplePolygon_ simplePolygon edge vertex r
         , IsTransformable vertex
         , Point_ vertex 2 r
         ) => IsTransformable (ConvexPolygon simplePolygon) where
  transformBy t = over vertices (transformBy t)

instance (Num r, Ord r, SimplePolygon_ simplePolygon edge vertex r
         ) => IsBoxable (ConvexPolygon simplePolygon) where
  boundingBox pg = Box (Point2 xMin yMin) (Point2 xMax yMax)
    where
      xMin = view xCoord $ maxInDirection (Vector2 (-1) 0   ) pg
      xMax = view xCoord $ maxInDirection (Vector2 1    0   ) pg
      yMin = view yCoord $ maxInDirection (Vector2 0    (-1)) pg
      yMax = view yCoord $ maxInDirection (Vector2 0    1   ) pg


instance ( SimplePolygon_ simplePolygon edge vertex r
         , Point_ vertex 2 r, Num r, Ord r
         , HyperPlane_ line 2 r
         , HasIntersectionWith (HalfSpaceF line) simplePolygon
         ) => HasIntersectionWith (HalfSpaceF line) (ConvexPolygon simplePolygon) where
  halfPlane `intersects` poly = halfPlane `intersects` toSimplePolygon poly
    -- TODO there is a better, O(log n) time implementation. use that instead ...

--------------------------------------------------------------------------------

-- | Verify that a convex polygon is strictly convex.
--
-- running time \( O(n) \)
verifyConvex :: (SimplePolygon_ simplePolygon edge vertex r, Point_ vertex 2 r, Ord r, Num r)
             => ConvexPolygon simplePolygon -> Bool
verifyConvex = isStrictlyConvex . toSimplePolygon

--------------------------------------------------------------------------------

instance ConvexPolygon_ (ConvexPolygon simplePolygon) edge point r
         => HasInPolygon (ConvexPolygon simplePolygon) point r where
  inPolygon = inConvex

instance ( HasInPolygon (ConvexPolygon simplePolygon) point r, Num r, Ord r
         , Eq (VertexIx simplePolygon)
         )
         => Point 2 r `HasIntersectionWith` ConvexPolygon simplePolygon where
  q `intersects` poly = q `inPolygon` poly /= StrictlyOutside

type instance Intersection (Point 2 r) (ConvexPolygon simplePolygon) = Maybe (Point 2 r)

instance ( HasInPolygon (ConvexPolygon simplePolygon) point r, Num r, Ord r
         , Eq (VertexIx simplePolygon)
         ) => Point 2 r `IsIntersectableWith` ConvexPolygon simplePolygon where
  q `intersect` poly | q `intersects` poly = Just q
                     | otherwise           = Nothing

--------------------------------------------------------------------------------

instance ( Num r, Ord r
         , ConvexPolygon_ (ConvexPolygon simplePolygon) edge vertex r
         )
         => LinePV 2 r `HasIntersectionWith` ConvexPolygon simplePolygon where
  l `intersects` poly = case (onSide p l, onSide q l) of
                          (OnLine, _) -> True
                          (_, OnLine) -> True
                          (sp, sq)    -> sp /= sq
    where
      (p,q) = extremes (perpendicularTo l ^. direction) poly

type instance Intersection (LinePV 2 r) (ConvexPolygon simplePolygon) =
  Maybe (PossiblyDegenerateSegment (Point 2 r) (ClosedLineSegment (Point 2 r)))

type instance Intersection (LinePV 2 r)
                           (PossiblyDegenerateSimplePolygon vertex
                              (ConvexPolygon simplePolygon)) =
  Maybe (PossiblyDegenerateSegment (Point 2 r) (ClosedLineSegment (Point 2 r)))

instance ( Fractional r, Ord r
         , ConvexPolygon_ (ConvexPolygon simplePolygon) edge vertex r
         )
         => LinePV 2 r `IsIntersectableWith` ConvexPolygon simplePolygon where
  l `intersect` poly = case mapMaybe (l `intersect`) edgeSegs of
      []      -> Nothing
      [ex]    -> Just $ case ex of
        Line_x_LineSegment_Point p -> SinglePoint p
        Line_x_LineSegment_LineSegment e -> ActualSegment (asClosed e)
      [e1,e2] -> Just $ case e1 of
        Line_x_LineSegment_LineSegment e -> ActualSegment (asClosed e)
        Line_x_LineSegment_Point p       -> case e2 of
          Line_x_LineSegment_Point q       -> ActualSegment (ClosedLineSegment p q)
          Line_x_LineSegment_LineSegment e -> ActualSegment (asClosed e)
      _       -> error "line x convexPolygon intersection. absurd"
    where
      edgeSegs = asHalfOpen <$> poly^..outerBoundaryEdgeSegments
      asHalfOpen s = LineSegment (AnOpenE (s^.start.asPoint)) (AnClosedE (s^.end.asPoint))
      asClosed s   = ClosedLineSegment (s^.start) (s^.end)


instance ( Fractional r, Ord r
         , ConvexPolygon_ (ConvexPolygon simplePolygon) edge vertex r
         )
          => LinePV 2 r `IsIntersectableWith`
               PossiblyDegenerateSimplePolygon vertex (ConvexPolygon simplePolygon) where
  intersect l = \case
    DegenerateVertex v
     | v `onLine` l    -> Just $ SinglePoint (v^.asPoint)
     | otherwise       -> Nothing
    DegenerateEdge e   -> fmap wrap $ l `intersect` (view asPoint <$> e)
    ActualPolygon poly -> l `intersect` poly

wrap :: LineLineSegmentIntersection seg
     -> PossiblyDegenerateSegment (Point 2 (NumType seg)) seg
wrap = \case
  Line_x_LineSegment_Point p         -> SinglePoint p
  Line_x_LineSegment_LineSegment seg -> ActualSegment seg
-- TODO: Unify these types

--------------------------------------------------------------------------------

instance ( HasVertices simplePolygon simplePolygon
         , SimplePolygon_ simplePolygon edge vertex r
         , Point_ vertex 2 r
         , Ord r, Fractional r
         ) => HasPickInteriorPoint (ConvexPolygon simplePolygon) 2 r where
  pointInteriorTo poly = case poly^..vertices of
                           (u:v:w:_) -> pointInteriorTo $ VertexOnly.Triangle u v w
                           _         -> error "pointInteriorTo for convex polygon; absurd"
