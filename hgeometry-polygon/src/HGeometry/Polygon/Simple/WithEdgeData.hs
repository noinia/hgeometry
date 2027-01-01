{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE QuantifiedConstraints #-}
{- HLINT ignore "Redundant bracket" -}
--------------------------------------------------------------------------------
-- |
-- Module      :  HGeometry.Polygon.Simple.WithEdgeData
-- Copyright   :  (C) Frank Staals
-- License     :  see the LICENSE file
-- Maintainer  :  Frank Staals
--
-- A Simple polygon type that stores both vertex and edge data.
--
--------------------------------------------------------------------------------
module HGeometry.Polygon.Simple.WithEdgeData
  ( SimplePolygon
  , SimplePolygonF
  , _VertexOnlySimplePolygon
  , fromVertexOnly
  , VertexOnly.VertexContainer
  ) where

import Control.Monad(void)
import qualified Data.Functor.Apply as Apply
import qualified HGeometry.Polygon.Simple.Type as VertexOnly
import           Control.Lens
import           HGeometry.Cyclic
import           HGeometry.Foldable.Util
import HGeometry.Polygon.Class
import Data.Bitraversable
import Data.Semigroup.Bitraversable
import HGeometry.Point
import HGeometry.Properties
import HGeometry.Transformation
import Data.Foldable1
import           Data.Vector.NonEmpty(NonEmptyVector)
import qualified Data.Foldable as F
import Data.Bifoldable
import Data.Bifoldable1
import HGeometry.Kernel (IsBoxable, HasIntersectionWith(..), HalfSpaceF, HyperPlane_ )
import Data.Zip
import Prelude hiding (zip)
import           Control.DeepSeq (NFData)
import GHC.Generics(Generic)
import HGeometry.Polygon.Simple.Class

--------------------------------------------------------------------------------

-- | A simple polygon that stores both vertex and edge data
data SimplePolygonF f edge vertex =
     MkSimplePolygonWithEdgeData { _vertexData :: f vertex
                                 , _edgeData   :: f edge
                                 }
     -- invariant: the edgeData i stores the data of the edge between vertices i and i+1.
  deriving (Show,Generic)

instance (NFData (f edge), NFData (f vertex)) => NFData (SimplePolygonF f edge vertex )


type SimplePolygon = SimplePolygonF (Cyclic NonEmptyVector)

-- | Lens to access the vertex data
vertexData      :: Lens (SimplePolygonF f edge vertex) (SimplePolygonF f edge vertex')
                        (f vertex)                     (f vertex')
vertexData f pg = (\vd -> pg { _vertexData = vd }) <$> f (_vertexData pg)

-- | Lens to access the edge data
edgeData      :: Lens (SimplePolygonF f edge vertex) (SimplePolygonF f edge' vertex)
                      (f edge)                     (f edge')
edgeData f pg = (\vd -> pg { _edgeData = vd }) <$> f (_edgeData pg)


-- | Lens to treat the vertex data as a simple polygon without edge data
_VertexOnlySimplePolygon :: Lens (SimplePolygonF f edge vertex)
                                 (SimplePolygonF f edge vertex')
                                 (VertexOnly.SimplePolygonF f vertex)
                                 (VertexOnly.SimplePolygonF f vertex')
_VertexOnlySimplePolygon = vertexData . from VertexOnly._SimplePolygonF


type instance Dimension (SimplePolygonF f edge vertex) = 2
type instance NumType   (SimplePolygonF f edge vertex) = NumType vertex

instance Functor f => Functor (SimplePolygonF f edge) where
  fmap f (MkSimplePolygonWithEdgeData vs es) = MkSimplePolygonWithEdgeData  (fmap f vs) es

instance Foldable f => Foldable (SimplePolygonF f edge) where
  foldMap f (MkSimplePolygonWithEdgeData vs _) = foldMap f vs

instance Foldable1 f => Foldable1 (SimplePolygonF f edge) where
  foldMap1 f (MkSimplePolygonWithEdgeData vs _) = foldMap1 f vs

instance Traversable f => Traversable (SimplePolygonF f edge) where
  traverse f (MkSimplePolygonWithEdgeData vs es) =
           (`MkSimplePolygonWithEdgeData` es) <$> traverse f vs
instance Traversable1 f => Traversable1 (SimplePolygonF f edge) where
  traverse1 f (MkSimplePolygonWithEdgeData vs es) =
           (`MkSimplePolygonWithEdgeData` es) <$> traverse1 f vs

instance Functor f => Bifunctor (SimplePolygonF f) where
  bimap f g (MkSimplePolygonWithEdgeData vs es) = MkSimplePolygonWithEdgeData (fmap g vs) (fmap f es)

instance Foldable f => Bifoldable (SimplePolygonF f) where
  bifoldMap f g (MkSimplePolygonWithEdgeData vs es) = foldMap g vs <> foldMap f es

instance Traversable f => Bitraversable (SimplePolygonF f) where
  bitraverse f g (MkSimplePolygonWithEdgeData vs es) =
             MkSimplePolygonWithEdgeData <$> traverse g vs <*> traverse f es

instance Foldable1 f => Bifoldable1 (SimplePolygonF f) where
  bifoldMap1 f g (MkSimplePolygonWithEdgeData vs es) = foldMap1 g vs <> foldMap1 f es

instance Traversable1 f => Bitraversable1 (SimplePolygonF f) where
  bitraverse1 f g (MkSimplePolygonWithEdgeData vs es) =
             MkSimplePolygonWithEdgeData <$> traverse1 g vs Apply.<.> traverse1 f es


instance ( VertexOnly.VertexContainer f vertex
         ) => HasVertices (SimplePolygonF f edge vertex) (SimplePolygonF f edge vertex') where
  vertices = vertexData .> traversed1

instance ( VertexOnly.VertexContainer f vertex
         ) => HasVertices' (SimplePolygonF f edge vertex) where
  type Vertex   (SimplePolygonF f edge vertex) = vertex
  type VertexIx (SimplePolygonF f edge vertex) = Int
  vertexAt i = vertexData .> iix i
  numVertices = F.length . _vertexData

instance ( VertexOnly.VertexContainer f edge
         ) => HasEdges (SimplePolygonF f edge vertex) (SimplePolygonF f edge' vertex) where
  edges = edgeData .> traversed

instance ( VertexOnly.VertexContainer f edge
         ) => HasEdges' (SimplePolygonF f edge vertex) where
  type Edge   (SimplePolygonF f edge vertex) = edge
  type EdgeIx (SimplePolygonF f edge vertex) = Int
  edgeAt i = edgeData .> iix i
  numEdges = F.length . _edgeData

instance ( VertexOnly.VertexContainer f vertex
         ) => HasOuterBoundary (SimplePolygonF f edge vertex) where
  outerBoundary = vertexData .> traversed1
  outerBoundaryVertexAt i = singular (vertexAt i)

  ccwOuterBoundaryFrom i = vertexData .> traverseRightFrom i
  cwOuterBoundaryFrom  i = vertexData .> traverseLeftFrom  i

instance HasHoles (SimplePolygonF f edge vertex)

instance ( Point_ vertex 2 r
         , HasFromFoldable1 f
         , VertexOnly.VertexContainer f vertex
         , VertexOnly.VertexContainer f edge
         , Polygon_ (VertexOnly.SimplePolygonF f vertex) e vertex r
         ) => Polygon_ (SimplePolygonF f edge vertex) edge vertex r where

  ccwPredecessorOf u = _VertexOnlySimplePolygon .> ccwPredecessorOf u
  ccwSuccessorOf   u = _VertexOnlySimplePolygon .> ccwSuccessorOf   u

instance ( VertexOnly.VertexContainer f vertex
         , DefaultTransformByConstraints (SimplePolygonF f edge vertex) 2 r
         , DefaultTransformByConstraints (VertexOnly.SimplePolygonF f vertex) 2 r
         , IsTransformable (VertexOnly.SimplePolygonF f vertex)
         , Point_ vertex 2 r
         , IsTransformable vertex
         , HasFromFoldable1 f, Eq r
         ) => IsTransformable (SimplePolygonF f edge vertex) where
  transformBy t = over _VertexOnlySimplePolygon (transformBy t)

instance ( VertexOnly.VertexContainer f vertex
         ) => HasPoints (SimplePolygonF f edge vertex) (SimplePolygonF f edge vertex') vertex vertex' where
  allPoints = vertexData . traversed1

instance ( VertexOnly.VertexContainer f vertex
         , Point_ vertex 2 r
         ) => IsBoxable (SimplePolygonF f edge vertex)


instance ( ShiftedEq (f (vertex, edge))
         , ElemCyclic (f (vertex,edge)) ~ (vertex,edge)
         , Zip f
         ) => ShiftedEq (SimplePolygonF f edge vertex) where
  type ElemCyclic (SimplePolygonF f edge vertex) = (vertex,edge)
  isShiftOf p q = isShiftOf (zipVerticesAndEdges p) (zipVerticesAndEdges q)
    where
      zipVerticesAndEdges (MkSimplePolygonWithEdgeData vs es) = zip vs es

instance ( Point_ vertex 2 r, HasFromFoldable1 f, Functor f
         , SimplePolygon_             (VertexOnly.SimplePolygonF f vertex) () vertex r
         , ConstructableSimplePolygon (VertexOnly.SimplePolygonF f vertex) () vertex r
         , VertexOnly.VertexContainer f vertex, VertexOnly.VertexContainer f edge
         ) => SimplePolygon_ (SimplePolygonF f edge vertex) edge vertex r where
  type ConstructableSimplePolygon (SimplePolygonF f edge vertex) edge vertex r =
    ( Ord r
    , Num r
    )

  -- | Additional precondition: the points actually form a convex polygon
  uncheckedFromCCWPoints = fromVertexOnly . uncheckedFromCCWPoints

  fromPoints = fmap fromVertexOnly . fromPoints

-- | Construct a polygon with edge data from a polygon that only has
-- | vertex data.
fromVertexOnly    :: Functor f
                  => VertexOnly.SimplePolygonF f vertex -> SimplePolygonF f () vertex
fromVertexOnly pg = let vs = view VertexOnly._SimplePolygonF pg
                    in MkSimplePolygonWithEdgeData vs (void vs)


instance ( HyperPlane_ line 2 r
         , HasIntersectionWith (HalfSpaceF line) (VertexOnly.SimplePolygonF f point)
         ) => HasIntersectionWith (HalfSpaceF line) (SimplePolygonF f edge point) where
  halfPlane `intersects` poly = halfPlane `intersects` (poly^._VertexOnlySimplePolygon)
