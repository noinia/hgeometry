{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE TemplateHaskell #-}
{- HLINT ignore "Avoid lambda using `infix`" -}
--------------------------------------------------------------------------------
-- |
-- Module      :  HGeometry.Triangle
-- Copyright   :  (C) Frank Staals
-- License     :  see the LICENSE file
-- Maintainer  :  Frank Staals
--
-- Data types to represent Triangles
--
--------------------------------------------------------------------------------
module HGeometry.Triangle
  ( Triangle
  , _VertexOnlyTriangle
  , module HGeometry.Triangle.Class

  , VertexOnly.LineTriangleIntersection(..)
  , InOrExcluded(..)
  , _Included, _Excluded
  , tagUpperSides
  ) where

import Data.Finitary
import qualified Data.Functor.Apply as Apply
import Control.Lens
import Data.Foldable1
import GHC.Generics (Generic)
import HGeometry.Box.Boxable
import HGeometry.Ext
import HGeometry.HalfLine
import HGeometry.Intersection
import HGeometry.Line
import HGeometry.HyperPlane.Class
import HGeometry.LineSegment
import HGeometry.Point
import HGeometry.Properties
import HGeometry.Transformation
import HGeometry.Triangle.Class
import HGeometry.Vector
import qualified HGeometry.Triangle.VertexOnly as VertexOnly
import Data.Bifoldable
import Data.Bitraversable
import Data.Semigroup.Bitraversable
import Data.Bifoldable1
--------------------------------------------------------------------------------

-- | Triangles in d-dimensional space that can store additional
--   information about its edges or sides.
--
-- it is not checked that the corners of the triangle are actually on a hyperplane.
data Triangle side corner = TriangleWithSideInfo (Vector 3 corner)
                                                 (Vector 3 side)
    -- Let Vector3 a b c  be the corners then the sides correspond to
    --     Vector3 (a,b) (b,c) (c,a)
  deriving (Generic, Eq, Ord, Show, Read)
  deriving (Functor,Foldable,Traversable)

-- | Lens to access the triangle as if it was a simple triangle (that stores only)
-- data at vertices.
_VertexOnlyTriangle :: Lens (Triangle side corner)    (Triangle side corner')
                        (VertexOnly.Triangle corner)  (VertexOnly.Triangle corner')
_VertexOnlyTriangle f (TriangleWithSideInfo (Vector3 a b c) es) =
    (\(VertexOnly.Triangle a' b' c') -> TriangleWithSideInfo (Vector3 a' b' c') es)
    <$> f (VertexOnly.Triangle a b c)
{-# INLINE _VertexOnlyTriangle #-}

-- | Forget about the side information
toVertexOnlyTriangle :: Triangle side corner -> VertexOnly.Triangle corner
toVertexOnlyTriangle = view _VertexOnlyTriangle

instance Bifunctor Triangle where
  bimap f g (TriangleWithSideInfo vs es) = TriangleWithSideInfo (fmap g vs) (fmap f es)

instance Bifoldable Triangle where
  bifoldMap f g (TriangleWithSideInfo vs es) = foldMap g vs <> foldMap f es

instance Bitraversable Triangle where
  bitraverse f g (TriangleWithSideInfo vs es) =
             TriangleWithSideInfo <$> traverse g vs <*> traverse f es

instance Bifoldable1 Triangle where
  bifoldMap1 f g (TriangleWithSideInfo vs es) = foldMap1 g vs <> foldMap1 f es

instance Bitraversable1 Triangle where
  bitraverse1 f g (TriangleWithSideInfo vs es) =
             TriangleWithSideInfo <$> traverse1 g vs Apply.<.> traverse1 f es

instance Reversing (Triangle side corner) where
  reversing (TriangleWithSideInfo vs (Vector3 ab bc ca)) =
            TriangleWithSideInfo (reversing vs) (Vector3 ca ab bc)

-- instance Traversable Triangle where
--   traverse f (TriangleWithSideInfo vs es) = MkTriangle <$> traverse f v

instance Foldable1 (Triangle side) where
  foldMap1 f (TriangleWithSideInfo vs _) = foldMap1 f vs

instance Traversable1 (Triangle side) where
  traverse1 f (TriangleWithSideInfo vs es) =
            (\vs' -> TriangleWithSideInfo vs' es) <$> traverse1 f vs

type instance Dimension (Triangle side point) = Dimension point
type instance NumType   (Triangle side point) = NumType point

instance ( Point_ point (Dimension point) (NumType point)
         ) => Triangle_ (Triangle side point) side point where

instance HasCorners (Triangle side point) (Triangle side point') point point' where
  corners f (TriangleWithSideInfo vs es) = (\vs' -> TriangleWithSideInfo vs' es) <$> f vs
  {-# INLINE corners #-}

instance HasSides (Triangle side point) (Triangle side' point) side side' where
  sides f (TriangleWithSideInfo vs es) = TriangleWithSideInfo vs <$> f es
  {-# INLINE sides #-}

instance ( Point_ point (Dimension point) (NumType point)
         ) => ConstructableTriangle_ (Triangle () point) point where
  mkTriangle a b c = TriangleWithSideInfo (Vector3 a b c) (pure ())

instance HasVertices' (Triangle side point) where
  type Vertex   (Triangle side point) = point
  type VertexIx (Triangle side point) = Int -- make this an AtMostThree?
  vertexAt i = corners.iix i
  numVertices = const 3

instance HasVertices (Triangle side point) (Triangle side point') where
  vertices = cloneIndexedTraversal1 (corners.components)

instance HasEdges' (Triangle side point) where
  type Edge  (Triangle side point)  = side
  -- ^ Indices are taken modulo 3, The edges of a Triangle a b c are ordered (a,b), (b,c),
  -- (c,a)
  type EdgeIx (Triangle side point) = Int
  edgeAt i = sides.iix i
  {-# INLINE edgeAt #-}
  numEdges = const 3

instance HasEdges (Triangle side point) (Triangle side' point) where
  edges = sides .> itraversed
  {-# INLINE edges #-}

instance HasPoints (Triangle side point) (Triangle side point') point point' where
  allPoints = corners.components

instance ( DefaultTransformByConstraints (Triangle side point) d r
         , Point_ point d r
         ) => IsTransformable (Triangle side point)

instance ( Point_ point d r
         , Ord (Vector d r)
         ) => IsBoxable (Triangle side point)

instance ( Point_ point 2 r
         , Num r, Ord r
         ) => HasIntersectionWith (Point 2 r) (Triangle side point) where
  q `intersects` t = allOf components (q `intersects`) $
                     intersectingHalfPlanes @(LinePV 2 r) t

--------------------------------------------------------------------------------

-- | The extra value is the parameter t so that the intersection point
-- is line^.anchor + t*line^.direction
type instance Intersection (LinePV 3 r) (Triangle side point') =
    Maybe (VertexOnly.LineTriangleIntersection (Point 3 r :+ r) (ClosedLineSegment (Point 3 r :+ r)))

-- | Same here, we also return the parameter at which the ray intersects the point
type instance Intersection (HalfLine point) (Triangle side point') =
    Maybe (VertexOnly.LineTriangleIntersection
            (Point 3 (NumType point) :+ NumType point)
            (ClosedLineSegment (Point 3 (NumType point) :+ NumType point))
          )

instance ( Point_ point  3 r
         , Fractional r, Ord r
         ) => HasIntersectionWith (LinePV 3 r) (Triangle side point)

instance ( Point_ point  3 r
         , Fractional r, Ord r
         ) => IsIntersectableWith (LinePV 3 r) (Triangle side point) where
  l `intersect` tri = l `intersect` toVertexOnlyTriangle tri

instance ( Point_ point  3 r
         , Point_ point' 3 r
         , Fractional r, Ord r
         ) => HasIntersectionWith (HalfLine point) (Triangle side point')

instance ( Point_ point  3 r
         , Point_ point' 3 r
         , Fractional r, Ord r
         ) => IsIntersectableWith (HalfLine point) (Triangle side point') where
  ray `intersect` tri = ray `intersect` toVertexOnlyTriangle tri

-- | Testing for intersections between closed line segments and triangles
instance (Point_ point 2 r, Point_ vertex 2 r, Num r, Ord r
         ) => HasIntersectionWith (ClosedLineSegment point) (Triangle side vertex) where
  seg0 `intersects` tri = seg0 `intersects` toVertexOnlyTriangle tri

instance ( Point_ corner 2 r, Point_ vertex 2 r, Num r, Ord r
         ) => HasIntersectionWith (Triangle side corner) (Triangle side vertex) where
  triA `intersects` triB = toVertexOnlyTriangle triA `intersects` toVertexOnlyTriangle triB

instance (Point_ vertex 2 r, Fractional r, Eq r
         ) => HasPickInteriorPoint (Triangle side vertex) 2 r where
  pointInteriorTo = pointInteriorTo . toVertexOnlyTriangle



--------------------------------------------------------------------------------

-- | Whether a side is included or excluded
data InOrExcluded = Excluded | Included
          deriving (Show,Read,Eq,Ord,Generic)

makePrisms ''InOrExcluded

instance Finitary InOrExcluded


-- | Given a CCW Triangle, tag it with whether or not the side should
-- be included or not. A side is included if it is an upper boundary
-- of the triangle (or a left boundary in case the side is vertical).
tagUpperSides   :: (Point_ point 2 r, Ord r, Fractional r
                   ) => Triangle side point -> Triangle InOrExcluded point
tagUpperSides t@(Triangle_ a b c) = t&sides .~ Vector3 (classify a b c)
                                                       (classify b c a)
                                                       (classify c a b)
  where
    f b' = if b' then Included else Excluded
    classify u v other = f $ case lineThrough u v of
      VerticalLineThrough x -> other^.xCoord > x
      NonVertical l         -> verticalSideTest other l == PointBelowHyperPlane
   -- TODO: it should be possible to write this without the fractional constraint.
