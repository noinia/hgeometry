{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# OPTIONS_GHC -Wno-orphans #-}
--------------------------------------------------------------------------------
-- |
-- Module      :  HGeometry.Polygon.Convex.VertexOnly
-- Copyright   :  (C) Frank Staals
-- License     :  see the LICENSE file
-- Maintainer  :  Frank Staals
--
-- A Convex polygon and some basic functions to interact with them.
--
--------------------------------------------------------------------------------
module HGeometry.Polygon.Convex.VertexOnly
  ( ConvexPolygon
  , ConvexPolygonF(..)
  , toSimplePolygon
  , fromSimplePolygon
  , _ConvexPolygon
  , _UncheckedConvexPolygon
  , HalfPlaneConvexPolygonIntersection
  , verifyConvex
  ) where

import Data.Functor.Apply(WrappedApplicative(..))
import           Control.DeepSeq (NFData)
import           Control.Lens hiding (holes)
import           Data.Bifunctor
import           Data.Foldable1
import           Data.Functor.Contravariant (phantom)
import           Data.Kind (Type)
import           Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NonEmpty
import           Data.Maybe (mapMaybe)
import           Data.Vector.NonEmpty (NonEmptyVector)
import           HGeometry.Boundary
import           HGeometry.Box
import qualified HGeometry.Box as Box
import           HGeometry.Cyclic
import           HGeometry.Ext
import           HGeometry.Foldable.Util
import           HGeometry.HalfSpace
import           HGeometry.HyperPlane.Class
import           HGeometry.Intersection
import           HGeometry.Line
import           HGeometry.LineSegment
import           HGeometry.LineSegment.PossiblyDegenerate
import           HGeometry.Point
import           HGeometry.Point.Either
import           HGeometry.Polygon.Class
import           HGeometry.Polygon.Convex.Class
import           HGeometry.Polygon.Simple
import           HGeometry.Polygon.Simple.Implementation
import           HGeometry.Polygon.Simple.PossiblyDegenerate
import           HGeometry.Properties
import           HGeometry.Transformation
import           HGeometry.Triangle
import qualified HGeometry.Triangle.VertexOnly as VertexOnly
import qualified HGeometry.Triangle as Triangle
import           HGeometry.Vector
import           HGeometry.Vector.NonEmpty.Util ()
import           Data.Functor.Classes
import qualified HGeometry.Polygon.Convex.Implementation as Impl

--------------------------------------------------------------------------------

-- | Convex polygons (that only stores vertex data).
newtype ConvexPolygonF f vertex =
        MkConvex { getImpl :: Impl.ConvexPolygon (SimplePolygonF f vertex) }
    deriving newtype (NFData)

-- | By default we use a cyclic non-empty vector to represent convex polygons.
type ConvexPolygon :: Type -> Type
type ConvexPolygon = ConvexPolygonF (Cyclic NonEmptyVector)

instance ( forall a b. HasVertices (SimplePolygonF f a) (SimplePolygonF f b)
         ) => Functor (ConvexPolygonF f) where
  fmap f = MkConvex . over vertices f . getImpl

instance ( forall a b. HasVertices (SimplePolygonF f a) (SimplePolygonF f b)
         ) => Foldable (ConvexPolygonF f) where
  foldMap f = foldMapOf vertices f . getImpl

instance ( forall a b. HasVertices (SimplePolygonF f a) (SimplePolygonF f b)
         ) => Foldable1 (ConvexPolygonF f) where
  foldMap1 f = foldMapOf vertices f . getImpl

instance ( forall a b. HasVertices (SimplePolygonF f a) (SimplePolygonF f b)
         ) => Traversable (ConvexPolygonF f) where
  traverse f (MkConvex pg) = unwrapApplicative $
    MkConvex <$> traverseOf vertices (WrapApplicative . f) pg

instance ( forall a b. HasVertices (SimplePolygonF f a) (SimplePolygonF f b)
         ) => Traversable1 (ConvexPolygonF f) where
  traverse1 f (MkConvex pg) = MkConvex <$> traverseOf vertices f pg

instance ( Show point
         , SimplePolygon_ (ConvexPolygonF f point) edge point r
         ) => Show (ConvexPolygonF f point) where
  showsPrec = showsPrecSimplePolygon "ConvexPolygon"

instance ( Read point
         , SimplePolygon_ (ConvexPolygonF f point) edge point r
         ) => Read (ConvexPolygonF f point) where
  readsPrec = readsPrecSimplePolygon "ConvexPolygon"

deriving instance Eq (Impl.ConvexPolygon (SimplePolygonF f v)) => Eq (ConvexPolygonF f v)

instance Eq1 (SimplePolygonF f) => Eq1 (ConvexPolygonF f) where
  liftEq f pg pg' = liftEq f (toSimplePolygon pg) (toSimplePolygon pg')

-- | Get the wrapper
_AsImpl :: Iso (ConvexPolygonF f vertex)
               (ConvexPolygonF f' vertex')
               (Impl.ConvexPolygon (SimplePolygonF f vertex))
               (Impl.ConvexPolygon (SimplePolygonF f' vertex'))
_AsImpl = coerced

-- | Convert to a simple polygon, i.e. forget the polygon is convex.
toSimplePolygon :: ConvexPolygonF f vertex -> SimplePolygonF f vertex
toSimplePolygon = Impl.toSimplePolygon . getImpl

-- | Convert  from  a simple Polygon
uncheckedFromSimplePolygon :: SimplePolygonF f vertex -> ConvexPolygonF f vertex
uncheckedFromSimplePolygon = MkConvex . Impl.ConvexPolygon

-- | ConvexPolygons are isomorphic to SimplePolygons with the added
--   constraint that all vertices are strictly convex.
--
-- Note that this is unchecked; i.e. one can turn an arbitrary simple polygon
-- into a suposedly convex one.
_UncheckedConvexPolygon :: Iso (ConvexPolygonF f point) (ConvexPolygonF f' point')
                               (SimplePolygonF f point) (SimplePolygonF f' point')
_UncheckedConvexPolygon = iso toSimplePolygon uncheckedFromSimplePolygon

-- | Prism that can forget that the polygon is convex
--
_ConvexPolygon :: forall f point r. (Num r, Ord r, Point_ point 2 r
                                    , VertexContainer f point, HasFromFoldable1 f
               ) => Prism' (SimplePolygonF f point) (ConvexPolygonF f point)
_ConvexPolygon = prism' toSimplePolygon fromSimplePolygon

-- | Smart constructor to construct a strictly convex polygon from a
-- simple polygon.
fromSimplePolygon :: ( Ord r, Num r, Point_ vertex 2 r
                     , VertexContainer f vertex, HasFromFoldable1 f
                     )
                  => SimplePolygonF f vertex -> Maybe (ConvexPolygonF f vertex)
fromSimplePolygon = fmap MkConvex . Impl.fromSimplePolygon

-- | Polygons are per definition 2 dimensional
type instance Dimension (ConvexPolygonF f point) = 2
type instance NumType   (ConvexPolygonF f point) = NumType point

instance (ShiftedEq (f point), ElemCyclic (f point) ~ point
         ) => ShiftedEq (ConvexPolygonF f point) where
  type ElemCyclic (ConvexPolygonF f point) = point
  isShiftOf (MkConvex p) (MkConvex q) = isShiftOf p q

instance ( HasVertices (SimplePolygonF f point) (SimplePolygonF f point')
         ) => HasVertices (ConvexPolygonF f point) (ConvexPolygonF f point') where
  vertices = _AsImpl . vertices

instance ( VertexContainer f point
         ) => HasPoints (ConvexPolygonF f point) (ConvexPolygonF f point') point point' where
  allPoints = _AsImpl . allPoints

instance HasVertices' (SimplePolygonF f point) => HasVertices' (ConvexPolygonF f point) where
  type Vertex   (ConvexPolygonF f point) = Vertex   (SimplePolygonF f point)
  type VertexIx (ConvexPolygonF f point) = VertexIx (SimplePolygonF f point)
  vertexAt i = _AsImpl . vertexAt i
  numVertices = numVertices . view _AsImpl

instance HasEdges' (SimplePolygonF f point) => HasEdges' (ConvexPolygonF f point) where
  type Edge   (ConvexPolygonF f point) = Edge   (SimplePolygonF f point)
  type EdgeIx (ConvexPolygonF f point) = EdgeIx (SimplePolygonF f point)
  edgeAt i = _AsImpl . edgeAt i
  numEdges = numEdges . view _AsImpl

instance ( HasEdges (SimplePolygonF f point) (SimplePolygonF f point')
         ) => HasEdges (ConvexPolygonF f point) (ConvexPolygonF f point') where
  edges = _AsImpl . edges

instance ( HasOuterBoundary (SimplePolygonF f point)
         , VertexIx (SimplePolygonF f point) ~ Int
         ) =>
         HasOuterBoundary (ConvexPolygonF f point) where
  outerBoundary = _AsImpl . outerBoundary
  outerBoundaryVertexAt i = _AsImpl . outerBoundaryVertexAt i
  ccwOuterBoundaryFrom i = _AsImpl.ccwOuterBoundaryFrom i
  cwOuterBoundaryFrom i = _AsImpl.cwOuterBoundaryFrom i

instance HasHoles (ConvexPolygonF f point)

instance ( SimplePolygon_ (SimplePolygonF f point) edge point r
         , HasFromFoldable1 f
         , Point_ point 2 r
         ) => Polygon_ (ConvexPolygonF f point) edge point r where
  extremes u p = (maxInDirection ((-1) *^ u) p, maxInDirection u p)
  ccwPredecessorOf u = _AsImpl . ccwPredecessorOf u
  ccwSuccessorOf   u = _AsImpl . ccwSuccessorOf u


instance ( SimplePolygon_ (SimplePolygonF f point) edge point r
         , HasFromFoldable1 f
         , Point_ point 2 r, HasFromFoldable1 f
         ) => SimplePolygon_ (ConvexPolygonF f point) edge point r where
  type ConstructableSimplePolygon (ConvexPolygonF f point) edge point r =
    ( VertexContainer f point
    , Ord r
    , Num r
    )
  -- | Additional precondition: the points actually form a convex polygon
  uncheckedFromCCWPoints = MkConvex . uncheckedFromCCWPoints
  fromPoints pts = fromPoints pts >>= fromSimplePolygon

instance ( SimplePolygon_ (SimplePolygonF f point) edge point r
         , Point_ point 2 r, HasFromFoldable1 f
         ) => ConvexPolygon_ (ConvexPolygonF f point) edge point r where





{-
instance ( SimplePolygon_ (ConvexPolygonF f point) point r
         , SimplePolygon_ (SimplePolygonF f point) point r
         , Ord r, Fractional r)
       => HasSquaredEuclideanDistance (ConvexPolygonF f point) where
  pointClosestToWithDistance q = pointClosestToWithDistance q . toSimplePolygon
  -- TODO: we should be able to implement this in O(log n) time instead!!
-}

instance ( VertexContainer f point
         , DefaultTransformByConstraints (ConvexPolygonF f point) 2 r
         , Point_ point 2 r
         ) => IsTransformable (ConvexPolygonF f point)

instance ( VertexContainer f point
         , Point_ point 2 r, Num r, HasFromFoldable1 f
         ) => IsBoxable (ConvexPolygonF f point) where
  boundingBox = boundingBox . getImpl

instance ( Point_ point 2 r, Num r, Ord r, VertexContainer f point
         , HyperPlane_ line 2 r, HasFromFoldable1 f
         ) => HasIntersectionWith (HalfSpaceF line) (ConvexPolygonF f point) where
  halfPlane `intersects` (MkConvex poly) =  halfPlane `intersects` poly

--------------------------------------------------------------------------------

-- | Verify that a convex polygon is strictly convex.
--
-- running time \( O(n) \)
verifyConvex :: (Ord r, Num r, Point_ point 2 r, VertexContainer f point, HasFromFoldable1 f)
             => ConvexPolygonF f point -> Bool
verifyConvex = Impl.verifyConvex . Impl.ConvexPolygon . toSimplePolygon


instance ConvexPolygon_ (ConvexPolygonF f point) edge point r
         => HasInPolygon (ConvexPolygonF f point) point r where
  inPolygon = inConvex

instance ( HasInPolygon (ConvexPolygonF f point) point r, Num r, Ord r)
         => Point 2 r `HasIntersectionWith` ConvexPolygonF f point where
  q `intersects` poly = q `inPolygon` poly /= StrictlyOutside

type instance Intersection (Point 2 r) (ConvexPolygonF f point) = Maybe (Point 2 r)

instance ( HasInPolygon (ConvexPolygonF f point) point r, Num r, Ord r
         , VertexContainer f point, HasFromFoldable1 f, Point_ point 2 r
         ) => Point 2 r `IsIntersectableWith` ConvexPolygonF f point where
  q `intersect` (MkConvex poly) = q `intersect` poly

instance ( Num r, Ord r
         , ConvexPolygon_ (ConvexPolygonF nonEmpty vertex) edge vertex r
         , HasFromFoldable1 nonEmpty
         , VertexContainer nonEmpty vertex
         )
         => LinePV 2 r `HasIntersectionWith` ConvexPolygonF nonEmpty vertex where
  l `intersects` (MkConvex poly) = l `intersects` poly


type instance Intersection (LinePV 2 r) (ConvexPolygonF nonEmpty vertex) =
  Maybe (PossiblyDegenerateSegment (Point 2 r) (ClosedLineSegment (Point 2 r)))

type instance Intersection (LinePV 2 r)
                           (PossiblyDegenerateSimplePolygon vertex
                              (ConvexPolygonF nonEmpty vertex)) =
  Maybe (PossiblyDegenerateSegment (Point 2 r) (ClosedLineSegment (Point 2 r)))

instance ( Fractional r, Ord r
         , HasFromFoldable1 nonEmpty
         , ConvexPolygon_ (ConvexPolygonF nonEmpty vertex) edge vertex r
         , HasFromFoldable1 nonEmpty
         , VertexContainer nonEmpty vertex
         )
         => LinePV 2 r `IsIntersectableWith` ConvexPolygonF nonEmpty vertex where
  l `intersect` (MkConvex poly) = l `intersect` poly

instance ( Fractional r, Ord r
         , HasFromFoldable1 nonEmpty
         , ConvexPolygon_ (ConvexPolygonF nonEmpty vertex) edge vertex r
         , HasFromFoldable1 nonEmpty
         , VertexContainer nonEmpty vertex
         )
          => LinePV 2 r `IsIntersectableWith`
               PossiblyDegenerateSimplePolygon vertex (ConvexPolygonF nonEmpty vertex) where
  intersect l degenPoly = intersect l (getImpl <$> degenPoly)

--------------------------------------------------------------------------------

instance ( VertexContainer f vertex, Point_ vertex 2 r
         , Ord r, Fractional r, HasFromFoldable1 f
         ) => HasPickInteriorPoint (ConvexPolygonF f vertex) 2 r where
  pointInteriorTo = pointInteriorTo . getImpl

--------------------------------------------------------------------------------
---- The remainder of the stuff has custom implementations ----------------



-- | A HalfPlane and a Convex polygon intersect in a single component, which is a
-- possiblyDegenerate convex polygon.
type instance Intersection (HalfSpaceF line) (ConvexPolygonF f point) =
  Maybe (HalfPlaneConvexPolygonIntersection f (NumType point) point)

-- | A single Component of a HalfPlane x ConvexPolygon intersection.
type HalfPlaneConvexPolygonIntersection f r vertex =
  PossiblyDegenerateSimplePolygon vertex (ConvexPolygonF f (OriginalOrExtra vertex (Point 2 r)))

-- | If we drag along extra information in the halfplane polygon intersection we lose it
type instance Intersection (HalfSpaceF line :+ extra) (ConvexPolygonF f point :+ extra') =
  Intersection (HalfSpaceF line) (ConvexPolygonF f point)


--------------------------------------------------------------------------------
-- * Intersection between Points  and possibly degenerate convex polygons

instance ( Point_ vertex 2 r, Num r, Ord r, VertexContainer f vertex
         , HyperPlane_ line 2 r, HasFromFoldable1 f
         ) => HalfSpaceF line `HasIntersectionWith`
              PossiblyDegenerateSimplePolygon vertex (ConvexPolygonF f vertex) where
  halfSpace `intersects` degenPoly = case degenPoly of
    DegenerateVertex v -> (v^.asPoint) `intersects` halfSpace
    DegenerateEdge e   -> e `intersects` halfSpace
    ActualPolygon poly -> halfSpace `intersects` poly

--------------------------------------------------------------------------------

instance ( IsIntersectableWith (HalfSpaceF line) (ConvexPolygonF f vertex)
         , HasIntersectionWith (HalfSpaceF line :+ extra) (ConvexPolygonF f vertex :+ extra')
         ) => IsIntersectableWith (HalfSpaceF line :+ extra)
                                  (ConvexPolygonF f vertex :+ extra') where
  (halfPlane :+ _) `intersect` (poly :+ _) = halfPlane `intersect` poly

instance ( Point_ vertex 2 r, Fractional r, Ord r, VertexContainer f vertex
         , VertexContainer f (OriginalOrExtra vertex (Point 2 r))
         , HasFromFoldable1 f
         ) => IsIntersectableWith (HalfSpaceF (LinePV 2 r)) (ConvexPolygonF f vertex) where
  halfPlane `intersect` poly = case comps of
      []  -> Nothing
      [c] -> Just c
      _   -> error "halfplane x convexPolygon intersection: absurd."
    where
      comps = collectComponents (halfPlane^.boundingHyperPlane)
            . groupWith (\v -> (v^.asPoint) `intersects` halfPlane) . Cyclic
            $ toNonEmptyOf vertices poly
  -- halfPlane `intersect` poly = case halfPlane `intersect` (toSimplePolygon poly) of
  --   [comp] -> Just $ ConvexPolygon <$> comp
  --             -- note that the intersection between a halfspace and a convex polygon
  --             -- is indeed guaranteed to be convex. Hence the 'ConvexPolygon' call here
  --             -- is safe.
  --   _      -> Nothing


-- | Collect the connected components
collectComponents   :: forall cyclic f vertex r. ( Point_ vertex 2 r, Ord r, Fractional r
                       , VertexContainer f (OriginalOrExtra vertex (Point 2 r))
                       , Traversable1 cyclic, HasFromFoldable1 f
                       )
                    => LinePV 2 r -- ^ the bounding line of the halfplane
                    -> cyclic (Bool, NonEmpty vertex)
                    -> [HalfPlaneConvexPolygonIntersection f r vertex]
collectComponents l = foldMapOf (asFold1 withCyclicNeighbours) f
  where
    -- We go through the components with their neighbours. Each component
    -- is a non-empty list of vertices in CCW order along the polygon.
    --
    -- For each component [v1,..,vn] we may need to add two vertices; the intersection
    -- point of l with the edge between the last vertex um of the previous component and
    -- v1, and the intersection point of l with the edge between vn and the first vertex
    -- w1 of the next component
    f :: ((Bool, NonEmpty vertex), V2 (Bool, NonEmpty vertex))
      -> [HalfPlaneConvexPolygonIntersection f r vertex]
    f ((b, current@(v1 :| rest)), V2 (_, NonEmpty.last -> um) (_, w1 :| _))
      | not b     = []
      | otherwise = let vn     = NonEmpty.last current
                        extras = mapMaybe (intersectionPoint l) [(vn,w1), (um,v1)]
                    in pure $ case (NonEmpty.nonEmpty extras,NonEmpty.nonEmpty rest) of
                       (Nothing, Nothing)        -> DegenerateVertex v1
                       (Nothing, Just (p :| [])) -> DegenerateEdge
                                                  $ ClosedLineSegment p v1
                       (extras',  _)             -> ActualPolygon poly
                         where
                           poly = uncheckedFromCCWPoints
                                $ (fmap Extra <$> extras') <<> (Original <$> current)

-- | Helper to combine at most two a's into one
(<<>)     :: Semigroup a => Maybe a -> a -> a
xs <<> ys = case xs of
              Nothing  -> ys
              Just xs' -> xs' <> ys

-- | Compute the intersection between a line and the "edge" given by the two vertices.
-- We treat the edge as open; i.e. we only report the intersection if it is interior
intersectionPoint            :: (Point_ vertex 2 r, Ord r, Fractional r)
                             => LinePV 2 r -> (vertex, vertex) -> Maybe (Point 2 r)
intersectionPoint line (u,v) = case line `intersect` OpenLineSegment u v of
                                 Just (Line_x_LineSegment_Point p) -> Just p
                                 _                                 -> Nothing

-- | Convert a traversal into a fold.
asFold1       :: Traversal1 s t a b -> Fold1 s a
asFold1 t aFa = phantom . t (phantom . aFa)

--------------------------------------------------------------------------------
-- * Intersecting a Halfspace and a Possibly Degenerate Convex Polygon

-- | Intersecting a halfplane witha possibly degenerate convex polygon
-- gives us a possibly degenerate polygon again.
--
type instance Intersection (HalfSpaceF line)
                           (PossiblyDegenerateSimplePolygon vertex (ConvexPolygonF f vertex))
  = Maybe (PossiblyDegenerateSimplePolygon
              (OriginalOrExtra vertex (CanonicalPoint vertex))
              (ConvexPolygonF f (OriginalOrExtra vertex (CanonicalPoint vertex)))
          )
   -- we lose some information here; if we are a degenreate point we are guaranteed
   -- to be an original; the type also allows it to be an Extra.

instance ( Point_ vertex 2 r, Fractional r, Ord r, VertexContainer f vertex
         , VertexContainer f (OriginalOrExtra vertex (Point 2 r))
         , HyperPlane_ line 2 r
         , IsIntersectableWith (HalfSpaceF line) (ConvexPolygonF f vertex)
         , HasFromFoldable1 f
         -- this one is satisfied for e.g. line ~ LinePV

         , IsIntersectableWith (LinePV 2 r) line
         , Intersection (LinePV 2 r) line ~ Maybe (LineLineIntersectionG r line')
         ) => HalfSpaceF line `IsIntersectableWith`
              PossiblyDegenerateSimplePolygon vertex (ConvexPolygonF f vertex) where
  halfSpace `intersect` degenPoly = case degenPoly of
    DegenerateVertex v -> DegenerateVertex (Original v) <$ ((v^.asPoint) `intersect` halfSpace)
    DegenerateEdge e   -> e `intersect` halfSpace <&> \case
      ClosedLineSegment_x_HalfSpace_Point v           -> DegenerateVertex (Original v)
      ClosedLineSegment_x_HalfSpace_SubSegment s      -> DegenerateEdge s
      ClosedLineSegment_x_HalfSpace_CompleteSegment _ -> DegenerateEdge (Original <$> e)

    ActualPolygon poly -> first Original <$> halfSpace `intersect` poly

--------------------------------------------------------------------------------
-- * Intersection of Triangle and ConvexPolygon

type instance Intersection (Triangle side corner) (ConvexPolygonF f vertex) =
  Intersection (VertexOnly.Triangle corner) (ConvexPolygonF f vertex)

type instance Intersection (VertexOnly.Triangle corner) (ConvexPolygonF f vertex) =
  Maybe (PossiblyDegenerateSimplePolygon (OriginalOrCanonical vertex)
                                         (ConvexPolygonF f (OriginalOrCanonical vertex))
        )

instance ( Point_ point 2 r, Point_ point' 2 r, Num r, Ord r, VertexContainer f point
         , VertexContainer f (Point 2 r)
         ) => HasIntersectionWith (Triangle side point') (ConvexPolygonF f point) where
  triangle `intersects` poly = (triangle^._VertexOnlyTriangle) `intersects` poly

instance ( Point_ point 2 r, Point_ point' 2 r, Num r, Ord r, VertexContainer f point
         , VertexContainer f (Point 2 r)
         ) => HasIntersectionWith (VertexOnly.Triangle point') (ConvexPolygonF f point) where
  triangle `intersects` poly = anyOf vertices                  (`intersects` tri) poly'
                              || anyOf outerBoundaryEdgeSegments (`intersects` tri) poly'
    where
      poly' :: ConvexPolygonF f (Point 2 r)
      poly' = poly&vertices %~ view asPoint
      tri = (^.asPoint) <$> triangle


type V vertex r = OriginalOrExtra vertex (Point 2 r)

instance ( Point_ vertex 2 r, Point_ corner 2 r, Fractional r, Ord r, VertexContainer f vertex
         , VertexContainer f (Point 2 r)
         , VertexContainer f (OriginalOrCanonical vertex)
         , VertexContainer f (OriginalOrExtra (OriginalOrCanonical vertex) (Point 2 r))
         , HasFromFoldable1 f
         , forall a b. HasVertices (SimplePolygonF f a) (SimplePolygonF f b)
         ) => IsIntersectableWith (Triangle side corner) (ConvexPolygonF f vertex) where
  triangle `intersect` poly = (triangle^._VertexOnlyTriangle) `intersect` poly

instance ( Point_ vertex 2 r, Point_ corner 2 r, Fractional r, Ord r, VertexContainer f vertex
         , VertexContainer f (Point 2 r)
         , VertexContainer f (OriginalOrCanonical vertex)
         , VertexContainer f (OriginalOrExtra (OriginalOrCanonical vertex) (Point 2 r))
         , HasFromFoldable1 f
         , forall a b. HasVertices (SimplePolygonF f a) (SimplePolygonF f b)
         ) => IsIntersectableWith (VertexOnly.Triangle corner) (ConvexPolygonF f vertex) where
  triangle `intersect` poly = foldr intersect' (Just $ ActualPolygon $ poly&vertices %~ Original)
                                               (Triangle.intersectingHalfPlanes triangle)



-- | Helper to repeatedly intersect a halfplane and a convex polygon
intersect'      :: ( Point_ vertex 2 r, Fractional r, Ord r, VertexContainer f vertex
                   , VertexContainer f (Point 2 r)
                   , VertexContainer f (OriginalOrCanonical vertex)
                   , VertexContainer f (OriginalOrExtra (OriginalOrCanonical vertex) (Point 2 r))
                   , HasFromFoldable1 f
                   , forall a b. HasVertices (SimplePolygonF f a) (SimplePolygonF f b)
                   )
                => HalfSpaceF (LinePV 2 r)
                -> Maybe (PossiblyDegenerateSimplePolygon (V vertex r)
                                                          (ConvexPolygonF f (V vertex r)))
                -> Maybe (PossiblyDegenerateSimplePolygon (V vertex r)
                                                          (ConvexPolygonF f (V vertex r)))
intersect' h mp = do p <- mp
                     bimap flatten (fmap flatten) <$> h `intersect` p

-- | Flatten two nested originals
flatten :: OriginalOrExtra (OriginalOrExtra vertex extra) extra -> OriginalOrExtra vertex extra
flatten = \case
  Extra e    -> Extra e
  Original o -> o


-- * Intersection of Rectangle and ConvexPolygon

type instance Intersection (Rectangle corner) (ConvexPolygonF f vertex) =
  Maybe (PossiblyDegenerateSimplePolygon (OriginalOrCanonical vertex)
                                         (ConvexPolygonF f (OriginalOrCanonical vertex))
        )

instance ( Point_ point 2 r, Point_ point' 2 r, Num r, Ord r, VertexContainer f point
         , VertexContainer f (Point 2 r)
         ) => HasIntersectionWith (Rectangle point') (ConvexPolygonF f point) where
  rectangle `intersects` poly =
       anyOf vertices                  (`intersects` rect) poly'
    || anyOf outerBoundaryEdgeSegments (`intersects` rect) poly'
    where
      poly' :: ConvexPolygonF f (Point 2 r)
      poly' = poly&vertices %~ view asPoint
      rect  = (^.asPoint) <$> rectangle


instance ( Point_ vertex 2 r, Point_ corner 2 r, Fractional r, Ord r, VertexContainer f vertex
         , VertexContainer f (Point 2 r)
         , VertexContainer f (OriginalOrCanonical vertex)
         , VertexContainer f (OriginalOrExtra (OriginalOrCanonical vertex) (Point 2 r))
         , HasFromFoldable1 f
         , forall a b. HasVertices (SimplePolygonF f a) (SimplePolygonF f b)
         ) => IsIntersectableWith (Rectangle corner) (ConvexPolygonF f vertex) where
  rect `intersect` poly = foldr intersect' (Just $ ActualPolygon $ poly&vertices %~ Original)
                                           (Box.intersectingHalfPlanes rect)

--------------------------------------------------------------------------------
-- * Halfspace x Rectangle Intersection

type instance Intersection (HalfSpaceF line) (Rectangle corner) =
  Maybe (PossiblyDegenerateSimplePolygon (CanonicalPoint corner)
                                         (ConvexPolygon (CanonicalPoint corner))
        )

-- this type is not entirely right; as we need to constrain the dimension to 2

instance ( Point_ corner 2 r, Num r, Ord r
         ) => HasIntersectionWith (HalfSpaceF (LinePV 2 r)) (Rectangle corner) where
  halfPlane `intersects` rect' = any ((`intersects` halfPlane) . (^.asPoint)) (Box.corners rect')

instance ( Point_ corner 2 r, Fractional r, Ord r
         ) => IsIntersectableWith (HalfSpaceF (LinePV 2 r)) (Rectangle corner) where
  halfPlane `intersect` rect' = fmap (fmap flatten')
                             <$> halfPlane `intersect` toConvexPolygon rect'
    where
      flatten' = \case
        Original p -> p
        Extra p    -> p

      toConvexPolygon :: Rectangle corner -> ConvexPolygon (Point 2 r)
      toConvexPolygon = uncheckedFromCCWPoints . fmap (^.asPoint) . Box.corners

----------------------------------------
-- Halfspaces represented by LineEQ

instance ( Point_ corner 2 r, Num r, Ord r
         ) => HasIntersectionWith (HalfSpaceF (LineEQ r)) (Rectangle corner) where
  halfPlane `intersects` rect' = any ((`intersects` halfPlane) . (^.asPoint)) (Box.corners rect')

instance ( Point_ corner 2 r, Fractional r, Ord r
         ) => IsIntersectableWith (HalfSpaceF (LineEQ r)) (Rectangle corner) where
  (HalfSpace s l) `intersect` rect' = HalfSpace s (supportingLine l)
                                      `intersect` rect'

----------------------------------------
-- Halfspaces represented by VerticalOrLineEQ

instance ( Point_ corner 2 r, Num r, Ord r
         ) => HasIntersectionWith (HalfSpaceF (VerticalOrLineEQ r)) (Rectangle corner) where
  (HalfSpace s l) `intersects` rect' = case l of
    VerticalLineThrough x -> Point1 x `intersects` (extent rect' ^.component @0)
    NonVertical l'        -> HalfSpace s l' `intersects` rect'

instance ( Point_ corner 2 r, Fractional r, Ord r
         ) => IsIntersectableWith (HalfSpaceF (VerticalOrLineEQ r)) (Rectangle corner) where
  h `intersect` rect' = consistentHalfSpace h `intersect` rect'

-- | Convert a halfspace from VerticalorLineEQ to LinePV
consistentHalfSpace                 :: Num r
                                    => HalfSpaceF (VerticalOrLineEQ r) -> HalfSpaceF (LinePV 2 r)
consistentHalfSpace (HalfSpace s l) = case l of
    VerticalLineThrough _ -> HalfSpace s (supportingLine l)
    NonVertical _         -> HalfSpace s (supportingLine l)

--------------------------------------------------------------------------------
-- * Halfspace x Triangle Intersection


type instance Intersection (HalfSpaceF line) (Triangle side corner) =
  Intersection (HalfSpaceF line) (VertexOnly.Triangle corner)

type instance Intersection (HalfSpaceF line) (VertexOnly.Triangle corner) =
  Maybe (PossiblyDegenerateSimplePolygon (CanonicalPoint corner)
                                         (ConvexPolygon (CanonicalPoint corner))
        )
-- this type is not entirely right; as we need to constrain the dimension to 2

instance ( Point_ corner 2 r, Num r, Ord r
         ) => HasIntersectionWith (HalfSpaceF (LinePV 2 r)) (Triangle side corner) where
  halfPlane `intersects` tri = halfPlane `intersects` (tri^._VertexOnlyTriangle)

instance ( Point_ corner 2 r, Num r, Ord r
         ) => HasIntersectionWith (HalfSpaceF (LinePV 2 r)) (VertexOnly.Triangle corner) where
  halfPlane `intersects` tri = anyOf (Triangle.corners.traverse1.asPoint)
                                     (`intersects` halfPlane) tri

instance ( Point_ corner 2 r, Fractional r, Ord r
         ) => IsIntersectableWith (HalfSpaceF (LinePV 2 r)) (Triangle side corner) where
  halfPlane `intersect` tri = halfPlane `intersect` (tri^._VertexOnlyTriangle)

instance ( Point_ corner 2 r, Fractional r, Ord r
         ) => IsIntersectableWith (HalfSpaceF (LinePV 2 r)) (VertexOnly.Triangle corner) where
  halfPlane `intersect` tri = fmap (fmap flatten')
                           <$> halfPlane `intersect` toConvexPolygon tri
    where
      flatten' = \case
        Original p -> p
        Extra p    -> p

      toConvexPolygon :: VertexOnly.Triangle corner -> ConvexPolygon (Point 2 r)
      toConvexPolygon = uncheckedFromCCWPoints . fmap (^.asPoint) . view Triangle.corners
                      . toCounterClockwiseTriangle
