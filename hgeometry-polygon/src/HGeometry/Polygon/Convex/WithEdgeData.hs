{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# OPTIONS_GHC -Wno-orphans #-}
--------------------------------------------------------------------------------
-- |
-- Module      :  HGeometry.Polygon.Convex.WithEdgeData
-- Copyright   :  (C) Frank Staals
-- License     :  see the LICENSE file
-- Maintainer  :  Frank Staals
--
-- A Convex polygon and some basic functions to interact with them.
--
--------------------------------------------------------------------------------
module HGeometry.Polygon.Convex.WithEdgeData
  ( ConvexPolygon
  , ConvexPolygonF(..)
  , toSimplePolygon
  , fromSimplePolygon
  , _ConvexPolygon
  , _UncheckedConvexPolygon
  -- , HalfPlaneConvexPolygonIntersection
  , verifyConvex
  ) where

import Data.Functor.Apply(WrappedApplicative(..), MaybeApply (..))
import           Control.DeepSeq (NFData)
import           Control.Lens hiding (holes)
import           Data.Foldable1
import           Data.Kind (Type)
import           Data.Vector.NonEmpty (NonEmptyVector)
import           HGeometry.Boundary
import           HGeometry.Box
import           HGeometry.Cyclic
import           HGeometry.Foldable.Util
import           HGeometry.HalfSpace
import           HGeometry.HyperPlane.Class
import           HGeometry.Intersection
import           HGeometry.Line
import           HGeometry.LineSegment
import           HGeometry.LineSegment.PossiblyDegenerate
import           HGeometry.Point
import           HGeometry.Polygon.Class
import           HGeometry.Polygon.Convex.Class
import           HGeometry.Polygon.Simple.WithEdgeData( SimplePolygonF
                                                      , VertexContainer
                                                      )
import           HGeometry.Polygon.Simple.Class
import           HGeometry.Polygon.Simple.InPolygon
import           HGeometry.Polygon.Simple.Implementation
import           HGeometry.Polygon.Simple.PossiblyDegenerate
import           HGeometry.Properties
import           HGeometry.Transformation
import           HGeometry.Vector
import           HGeometry.Vector.NonEmpty.Util ()
import           Data.Functor.Classes
import qualified HGeometry.Polygon.Convex.Implementation as Impl
import Data.Zip (Zip)
import Data.Semigroup.Bitraversable
import Data.Bifoldable1
import Data.Bitraversable
import Data.Bifoldable

--------------------------------------------------------------------------------

-- | Convex polygons (that only stores vertex data).
newtype ConvexPolygonF f edge vertex =
        MkConvex { getImpl ::
                 Impl.ConvexPolygon (SimplePolygonF f edge vertex) }
    deriving newtype (NFData)

-- | By default we use a cyclic non-empty vector to represent convex polygons.
type ConvexPolygon :: Type -> Type -> Type
type ConvexPolygon = ConvexPolygonF (Cyclic NonEmptyVector)

instance ( forall a b. HasVertices (SimplePolygonF f edge a) (SimplePolygonF f edge b)
         ) => Functor (ConvexPolygonF f edge) where
  fmap f = MkConvex . over vertices f . getImpl

instance ( forall a b. HasVertices (SimplePolygonF f edge a) (SimplePolygonF f edge b)
         ) => Foldable (ConvexPolygonF f edge) where
  foldMap f = foldMapOf vertices f . getImpl

instance ( forall a b. HasVertices (SimplePolygonF f edge a) (SimplePolygonF f edge b)
         ) => Foldable1 (ConvexPolygonF f edge) where
  foldMap1 f = foldMapOf vertices f . getImpl

instance ( forall a b. HasVertices (SimplePolygonF f edge a) (SimplePolygonF f edge b)
         ) => Traversable (ConvexPolygonF f edge) where
  traverse f (MkConvex pg) = unwrapApplicative $
    MkConvex <$> traverseOf vertices (WrapApplicative . f) pg

instance ( forall a b. HasVertices (SimplePolygonF f edge a) (SimplePolygonF f edge b)
         ) => Traversable1 (ConvexPolygonF f edge) where
  traverse1 f (MkConvex pg) = MkConvex <$> traverseOf vertices f pg

instance ( forall edge a b. HasVertices (SimplePolygonF f edge a) (SimplePolygonF f edge b)
         , forall v    a b. HasEdges    (SimplePolygonF f a v) (SimplePolygonF f b v)
         ) => Bifunctor (ConvexPolygonF f) where
  bimap :: forall e e' v v'.
            (e -> e') -> (v -> v') -> ConvexPolygonF f e v -> ConvexPolygonF f e' v'
  bimap f g (MkConvex pg) = MkConvex $
        pg&vertices                                            %~ g
          &edges @(Impl.ConvexPolygon (SimplePolygonF f e v')) %~ f

instance ( forall edge a b. HasVertices (SimplePolygonF f edge a) (SimplePolygonF f edge b)
         , forall v    a b. HasEdges    (SimplePolygonF f a v)    (SimplePolygonF f b v)
         ) => Bifoldable (ConvexPolygonF f) where
  bifoldMap f g (MkConvex pg) = foldMapOf vertices g pg <> foldMapOf edges f pg

instance ( forall edge a b. HasVertices (SimplePolygonF f edge a) (SimplePolygonF f edge b)
         , forall v    a b. HasEdges    (SimplePolygonF f a v)    (SimplePolygonF f b    v)
         , Bitraversable (SimplePolygonF f)
         ) => Bitraversable (ConvexPolygonF f) where
  bitraverse f g (MkConvex (Impl.ConvexPolygon pg)) =
    MkConvex . Impl.ConvexPolygon <$> bitraverse f g pg
    -- unforutuantely, it seems I cannot easily write this using HasEdes and HasVertices
    -- the following requires 2 traversals of the edges; that seems wasteful.
    -- or otherwise I think I need a join :: h (h a) -> h a

-- bitraverse  :: forall h e e' v v'. Applicative h =>
--             (e -> h e') -> (v -> h v') -> ConvexPolygonF f e v -> h (ConvexPolygonF f e' v')
--   bitraverse f g (MkConvex pg) = combine <$> over vertices g pg <*> over edges h pg
--     where
--       combine pgV pgE = pgv&edges %~ assign

-- instance ( forall edge a b. HasVertices (SimplePolygonF f edge a) (SimplePolygonF f edge b)
--          , forall v    a b. HasEdges    (SimplePolygonF f a v)    (SimplePolygonF f b    v)
--          ) => Bitraversable (ConvexPolygonF f) where
--   bitraverse  :: forall h e e' v v'. Applicative h =>
--             (e -> h e') -> (v -> h v') -> ConvexPolygonF f e v -> h (ConvexPolygonF f e' v')
--   bitraverse f g (MkConvex pg) = combine <$> over vertices g pg <*> over edges h pg
--     where
--       combine pgV pgE = pgv&edges %~ assign


instance ( forall edge a b. HasVertices (SimplePolygonF f edge a) (SimplePolygonF f edge b)
         , forall v    a b. HasEdges    (SimplePolygonF f a v)    (SimplePolygonF f b v)
         ) => Bifoldable1 (ConvexPolygonF f) where
  bifoldMap1 f g (MkConvex pg) = foldMapOf vertices g pg <> foldMapOf edges1 f pg

-- | use edges to implement an IndexedTraversal1
--
-- pre: edges is non-empty
edges1          :: forall graph graph'. HasEdges graph graph'
                => IndexedTraversal1 (EdgeIx graph) graph graph' (Edge graph) (Edge graph')
edges1 peFe' gr = case runMaybeApply (edges peGe' gr) of
                    Left res -> res
                    Right _  -> error "edges1. empty traversal"
  where
    peGe' = rmap (MaybeApply . Left) peFe'

instance ( forall edge a b. HasVertices (SimplePolygonF f edge a) (SimplePolygonF f edge b)
         , forall v    a b. HasEdges    (SimplePolygonF f a    v) (SimplePolygonF f b    v)
         , Bitraversable1 (SimplePolygonF f)
         ) => Bitraversable1 (ConvexPolygonF f) where
  bitraverse1 f g (MkConvex (Impl.ConvexPolygon pg)) =
    MkConvex . Impl.ConvexPolygon <$> bitraverse1 f g pg

instance ( Show point
         , SimplePolygon_ (ConvexPolygonF f edge point) edge point r
         ) => Show (ConvexPolygonF f edge point) where
  showsPrec = showsPrecSimplePolygon "ConvexPolygon"

instance ( Read point
         , SimplePolygon_ (ConvexPolygonF f () point) () point r
         ) => Read (ConvexPolygonF f () point) where
  readsPrec = readsPrecSimplePolygon "ConvexPolygon"

deriving instance Eq (Impl.ConvexPolygon (SimplePolygonF f e v)) => Eq (ConvexPolygonF f e v)

instance Eq1 (SimplePolygonF f edge) => Eq1 (ConvexPolygonF f edge) where
  liftEq f pg pg' = liftEq f (toSimplePolygon pg) (toSimplePolygon pg')

-- | Get the wrapper
_AsImpl :: Iso (ConvexPolygonF f  edge vertex)
               (ConvexPolygonF f' edge vertex')
               (Impl.ConvexPolygon (SimplePolygonF f  edge vertex))
               (Impl.ConvexPolygon (SimplePolygonF f' edge vertex'))
_AsImpl = coerced

-- | Convert to a simple polygon, i.e. forget the polygon is convex.
toSimplePolygon :: ConvexPolygonF f edge vertex -> SimplePolygonF f edge vertex
toSimplePolygon = Impl.toSimplePolygon . getImpl

-- | Convert  from  a simple Polygon
uncheckedFromSimplePolygon :: SimplePolygonF f edge vertex -> ConvexPolygonF f edge vertex
uncheckedFromSimplePolygon = MkConvex . Impl.ConvexPolygon

-- | ConvexPolygons are isomorphic to SimplePolygons with the added
--   constraint that all vertices are strictly convex.
--
-- Note that this is unchecked; i.e. one can turn an arbitrary simple polygon
-- into a suposedly convex one.
_UncheckedConvexPolygon :: Iso (ConvexPolygonF f edge point) (ConvexPolygonF f' edge point')
                               (SimplePolygonF f edge point) (SimplePolygonF f' edge point')
_UncheckedConvexPolygon = iso toSimplePolygon uncheckedFromSimplePolygon

-- | Prism that can forget that the polygon is convex
--
_ConvexPolygon :: forall f point edge r. (Num r, Ord r, Point_ point 2 r
                                    , VertexContainer f point, VertexContainer f edge
                                    , HasFromFoldable1 f
               ) => Prism' (SimplePolygonF f edge point) (ConvexPolygonF f edge point)
_ConvexPolygon = prism' toSimplePolygon fromSimplePolygon

-- | Smart constructor to construct a strictly convex polygon from a
-- simple polygon.
fromSimplePolygon :: ( Ord r, Num r, Point_ vertex 2 r
                     , VertexContainer f vertex, VertexContainer f edge, HasFromFoldable1 f
                     )
                  => SimplePolygonF f edge vertex -> Maybe (ConvexPolygonF f edge vertex)
fromSimplePolygon = fmap MkConvex . Impl.fromSimplePolygon

-- | Polygons are per definition 2 dimensional
type instance Dimension (ConvexPolygonF f edge point) = 2
type instance NumType   (ConvexPolygonF f edge point) = NumType point

instance ( ShiftedEq (f (point,edge)), ElemCyclic (f (point,edge)) ~ (point,edge)
         , Zip f, Eq point, Eq edge
         ) => ShiftedEq (ConvexPolygonF f edge point) where
  type ElemCyclic (ConvexPolygonF f edge point) = point
  isShiftOf (MkConvex p) (MkConvex q) = isShiftOf p q

instance ( HasVertices (SimplePolygonF f edge point) (SimplePolygonF f edge point')
         ) => HasVertices (ConvexPolygonF f edge point) (ConvexPolygonF f edge point') where
  vertices = _AsImpl . vertices

instance ( VertexContainer f point
         ) => HasPoints (ConvexPolygonF f edge point) (ConvexPolygonF f edge point') point point' where
  allPoints = _AsImpl . allPoints

instance HasVertices' (SimplePolygonF f edge point) => HasVertices' (ConvexPolygonF f edge point) where
  type Vertex   (ConvexPolygonF f edge point) = Vertex   (SimplePolygonF f edge point)
  type VertexIx (ConvexPolygonF f edge point) = VertexIx (SimplePolygonF f edge point)
  vertexAt i = _AsImpl . vertexAt i
  numVertices = numVertices . view _AsImpl

instance HasEdges' (SimplePolygonF f edge point) => HasEdges' (ConvexPolygonF f edge point) where
  type Edge   (ConvexPolygonF f edge point) = Edge   (SimplePolygonF f edge point)
  type EdgeIx (ConvexPolygonF f edge point) = EdgeIx (SimplePolygonF f edge point)
  edgeAt i = _AsImpl . edgeAt i
  numEdges = numEdges . view _AsImpl

instance ( HasEdges (SimplePolygonF f edge point) (SimplePolygonF f edge point')
         ) => HasEdges (ConvexPolygonF f edge point) (ConvexPolygonF f edge point') where
  edges = _AsImpl . edges

instance ( HasOuterBoundary (SimplePolygonF f edge point)
         , VertexIx (SimplePolygonF f edge point) ~ Int
         ) =>
         HasOuterBoundary (ConvexPolygonF f edge point) where
  outerBoundary = _AsImpl . outerBoundary
  outerBoundaryVertexAt i = _AsImpl . outerBoundaryVertexAt i
  ccwOuterBoundaryFrom i = _AsImpl.ccwOuterBoundaryFrom i
  cwOuterBoundaryFrom i = _AsImpl.cwOuterBoundaryFrom i

instance HasHoles (ConvexPolygonF f edge point)

instance ( SimplePolygon_ (SimplePolygonF f edge point) edge point r
         , HasFromFoldable1 f
         , Point_ point 2 r
         ) => Polygon_ (ConvexPolygonF f edge point) edge point r where
  extremes u p = (maxInDirection ((-1) *^ u) p, maxInDirection u p)
  ccwPredecessorOf u = _AsImpl . ccwPredecessorOf u
  ccwSuccessorOf   u = _AsImpl . ccwSuccessorOf u


instance ( SimplePolygon_ (SimplePolygonF f edge point) edge point r
         , HasFromFoldable1 f
         , Point_ point 2 r, HasFromFoldable1 f
         ) => SimplePolygon_ (ConvexPolygonF f edge point) edge point r where
  type ConstructableSimplePolygon (ConvexPolygonF f edge point) edge point r =
    ( VertexContainer f point
    , VertexContainer f edge
    , Ord r
    , Num r
    )
  -- | Additional precondition: the points actually form a convex polygon
  uncheckedFromCCWPoints = MkConvex . uncheckedFromCCWPoints
  fromPoints pts = fromPoints pts >>= fromSimplePolygon

instance ( SimplePolygon_ (SimplePolygonF f edge point) edge point r
         , Point_ point 2 r, HasFromFoldable1 f
         ) => ConvexPolygon_ (ConvexPolygonF f edge point) edge point r where





{-
instance ( SimplePolygon_ (ConvexPolygonF f edge point) point r
         , SimplePolygon_ (SimplePolygonF f edge point) point r
         , Ord r, Fractional r)
       => HasSquaredEuclideanDistance (ConvexPolygonF f edge point) where
  pointClosestToWithDistance q = pointClosestToWithDistance q . toSimplePolygon
  -- TODO: we should be able to implement this in O(log n) time instead!!
-}

instance ( VertexContainer f point, VertexContainer f edge
         , DefaultTransformByConstraints (ConvexPolygonF f edge point) 2 r
         , Point_ point 2 r
         ) => IsTransformable (ConvexPolygonF f edge point)

instance ( VertexContainer f point, VertexContainer f edge
         , Point_ point 2 r, Num r, HasFromFoldable1 f
         ) => IsBoxable (ConvexPolygonF f edge point) where
  boundingBox = boundingBox . getImpl

instance ( Point_ point 2 r, Num r, Ord r, VertexContainer f point
         , VertexContainer f edge
         , HyperPlane_ line 2 r, HasFromFoldable1 f
         ) => HasIntersectionWith (HalfSpaceF line) (ConvexPolygonF f edge point) where
  halfPlane `intersects` (MkConvex poly) =  halfPlane `intersects` poly

--------------------------------------------------------------------------------

-- | Verify that a convex polygon is strictly convex.
--
-- running time \( O(n) \)
verifyConvex :: (Ord r, Num r, Point_ point 2 r
                , VertexContainer f point
                , VertexContainer f edge, HasFromFoldable1 f)
             => ConvexPolygonF f edge point -> Bool
verifyConvex = Impl.verifyConvex . Impl.ConvexPolygon . toSimplePolygon


instance ConvexPolygon_ (ConvexPolygonF f edge point) edge point r
         => HasInPolygon (ConvexPolygonF f edge point) point r where
  inPolygon = inConvex

instance ( HasInPolygon (ConvexPolygonF f edge point) point r, Num r, Ord r)
         => Point 2 r `HasIntersectionWith` ConvexPolygonF f edge point where
  q `intersects` poly = q `inPolygon` poly /= StrictlyOutside

type instance Intersection (Point 2 r) (ConvexPolygonF f edge point) = Maybe (Point 2 r)

instance ( HasInPolygon (ConvexPolygonF f edge point) point r, Num r, Ord r
         , VertexContainer f edge
         , VertexContainer f point, HasFromFoldable1 f, Point_ point 2 r
         ) => Point 2 r `IsIntersectableWith` ConvexPolygonF f edge point where
  q `intersect` (MkConvex poly) = q `intersect` poly

instance ( Num r, Ord r
         , ConvexPolygon_ (ConvexPolygonF nonEmpty edge vertex) edge vertex r
         , HasFromFoldable1 nonEmpty
         , VertexContainer nonEmpty vertex
         , VertexContainer nonEmpty edge
         )
         => LinePV 2 r `HasIntersectionWith` ConvexPolygonF nonEmpty edge vertex where
  l `intersects` (MkConvex poly) = l `intersects` poly


type instance Intersection (LinePV 2 r) (ConvexPolygonF nonEmpty edge vertex) =
  Maybe (PossiblyDegenerateSegment (Point 2 r) (ClosedLineSegment (Point 2 r)))

type instance Intersection (LinePV 2 r)
                           (PossiblyDegenerateSimplePolygon vertex
                              (ConvexPolygonF nonEmpty edge vertex)) =
  Maybe (PossiblyDegenerateSegment (Point 2 r) (ClosedLineSegment (Point 2 r)))

instance ( Fractional r, Ord r
         , HasFromFoldable1 nonEmpty
         , ConvexPolygon_ (ConvexPolygonF nonEmpty edge vertex) edge vertex r
         , HasFromFoldable1 nonEmpty
         , VertexContainer nonEmpty vertex
         , VertexContainer nonEmpty edge
         )
         => LinePV 2 r `IsIntersectableWith` ConvexPolygonF nonEmpty edge vertex where
  l `intersect` (MkConvex poly) = l `intersect` poly

instance ( Fractional r, Ord r
         , HasFromFoldable1 nonEmpty
         , ConvexPolygon_ (ConvexPolygonF nonEmpty edge vertex) edge vertex r
         , HasFromFoldable1 nonEmpty
         , VertexContainer nonEmpty vertex
         , VertexContainer nonEmpty edge
         )
          => LinePV 2 r `IsIntersectableWith`
               PossiblyDegenerateSimplePolygon vertex (ConvexPolygonF nonEmpty edge vertex) where
  intersect l degenPoly = intersect l (getImpl <$> degenPoly)

--------------------------------------------------------------------------------

instance ( VertexContainer f vertex, Point_ vertex 2 r
         , Ord r, Fractional r, HasFromFoldable1 f, VertexContainer f edge
         ) => HasPickInteriorPoint (ConvexPolygonF f edge vertex) 2 r where
  pointInteriorTo = pointInteriorTo . getImpl

--------------------------------------------------------------------------------



-- -- data EmptyOrNonEmpty = Empty_ | NonEmpty_


-- -- type family Foo (x :: EmptyOrNonEmpty) a where
-- --   Foo Empty_    a = Applicative a
-- --   Foo NonEmpty_ a = Apply a


-- data GetterOrLens = Getter_ | Lens_

-- data Blah a = Blah Int a deriving (Show)
-- data Bloe a = Bloe Int a deriving (Show)

-- type family MyConstraint gl f where
--   MyConstraint Getter_ f = (Contravariant f)
--   MyConstraint Lens_   f = ()

-- type family MyFunction gl f a b where
--   MyFunction Getter_ f a a = a -> f a
--   MyFunction Lens_   f a b = a -> f b

-- type family MyResult gl a b where
--   MyResult Getter_ a a = a
--   MyResult Lens_   a b = b


-- class MyField t where
--   type T t :: GetterOrLens
--   type T t = Lens_
--   myField :: forall a b.
--              forall f. (Functor f, MyConstraint (T t) f)
--           => MyFunction (T t) f a b
--           -> t a -> f (t b)
--    -- so only non-type changing lens for now

-- instance MyField Blah where
--   myField f (Blah i x) = Blah i <$> f x

-- instance MyField Bloe where
--   type T Bloe = Getter_
--   myField f s@(Bloe _ x) = s <$ f x

-- test :: Blah String
-- test = (Blah 5 "blerh") & myField %~ (++ "bleh")


-- -- test2 = (Bloe 5 "blerh") & myField %~ (++ "bleh")

-- test3 :: String
-- test3 = (Bloe 5 "blerh") ^. myField



-- Getter    = (Contravariant f, Functor f)    => (a -> f a) -> s -> f s
-- Lens      = Functor f                       => (a -> f b) -> s -> f t






-- Traversal = Applicative f                   => (a -> f b) -> s -> f t
-- Fold      = Contravariant f, Applicative f) => (a -> f a) -> s -> f s

-- IndexedFold      = (Indexable i p, Contravariant f, Applicative f) => p a (f a) -> s -> f s
-- IndexedTraversal = (Indexable i p,                  Applicative f) => p a (f b) -> s -> f t


-- Prism            = (Choice p, Applicative f)                       => p a (f b) -> p s (f t)
