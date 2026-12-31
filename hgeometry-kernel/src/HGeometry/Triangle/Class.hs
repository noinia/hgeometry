{-# LANGUAGE UndecidableInstances #-}
--------------------------------------------------------------------------------
-- |
-- Module      :  HGeometry.Triangle.Class
-- Copyright   :  (C) Frank Staals
-- License     :  see the LICENSE file
-- Maintainer  :  Frank Staals
--
-- A class of types representing Triangles
--
--------------------------------------------------------------------------------
module HGeometry.Triangle.Class
  ( Triangle_(..), pattern Triangle_
  , ConstructableTriangle_(..)
  , HasCorners(..), HasSides(..)
  , toCounterClockwiseTriangle
  , triangleSignedArea2X
  , intersectingHalfPlanes
  , toBarricentric, fromBarricentric
  , inTriangle
  -- * Re-exports from Hiraffe
  , HasVertices(..), HasVertices'(..)
  , HasEdges(..), HasEdges' (..)
  ) where

import Data.Default
import HGeometry.Ext
import Control.Lens
import HGeometry.HalfSpace
import HGeometry.Line.Class
import HGeometry.Line.PointAndVector
import HGeometry.Point
import HGeometry.Properties (NumType, Dimension)
import HGeometry.Vector
import Hiraffe.Graph.Class (HasVertices(..), HasVertices'(..), HasEdges(..), HasEdges' (..))
import HGeometry.Boundary

--------------------------------------------------------------------------------

-- $setup
-- >>> import HGeometry.Triangle.VertexOnly


-- | Class representing triangles
class ( Point_   corner (Dimension corner) (NumType corner)
      , HasVertices triangle triangle
      , HasEdges triangle triangle
      , Vertex triangle ~ corner
      , Edge triangle ~ side
      , HasCorners triangle triangle corner corner
      , HasSides   triangle triangle side side
      )
     => Triangle_ triangle side corner | triangle -> corner
                                       , triangle -> side where

  -- | Lens to access the corners of the triangle (non type changing).
  corners' :: Lens' triangle (Vector 3 corner)
  corners' = corners

  -- | Lens to access the sides of the triangle (non type changing).
  sides' :: Lens' triangle (Vector 3 side)
  sides' = sides

-- | Types that have 3 corners
class HasCorners triangle triangle' corner corner' | triangle -> corner
                                                   , triangle' -> corner'
                                                   , triangle corner' -> triangle'
                                                   , triangle' corner -> triangle
                                                    where
  -- | Lens to access the corners of the triangle.
  corners :: Lens triangle triangle' (Vector 3 corner) (Vector 3 corner')

-- | Types that have 3 sides
class HasSides triangle triangle' side side' | triangle -> side
                                             , triangle' -> side'
                                             , triangle side' -> triangle'
                                             , triangle' side -> triangle
                                             where
  -- | Lens to access the sides of the triangle.
  sides :: Lens triangle triangle' (Vector 3 side) (Vector 3 side')


-- | Class representing constructable triangles
class Triangle_ triangle () corner => ConstructableTriangle_ triangle corner where
  -- | Construct a triangle from its three vertices.
  mkTriangle :: corner -> corner -> corner -> triangle

  -- | Construct a CCW triangle from its three vertices.
  mkCCWTriangle       :: ( Num r, Eq r
                         , Point_ corner 2 r
                         ) => corner -> corner -> corner -> triangle
  mkCCWTriangle u v w = toCounterClockwiseTriangle $ mkTriangle u v w


--------------------------------------------------------------------------------
-- * Ext instances

instance Triangle_ triangle side corner => Triangle_ (triangle :+ extra) side corner where

instance HasCorners triangle triangle' corner corner' =>
         HasCorners (triangle :+ extra) (triangle' :+ extra) corner corner' where
  corners = core.corners

instance HasSides triangle triangle' side side' =>
         HasSides (triangle :+ extra) (triangle' :+ extra) side side' where
  sides = core.sides

instance ( ConstructableTriangle_ triangle corner
         , Default extra
         ) => ConstructableTriangle_ (triangle :+ extra) corner where
  mkTriangle a b c = mkTriangle a b c :+ def

--------------------------------------------------------------------------------

-- | Pattern match on a triangle
pattern Triangle_ :: Triangle_ triangle side corner => corner -> corner -> corner -> triangle
pattern Triangle_ u v w <- (view corners -> Vector3 u v w)
{-# COMPLETE Triangle_ #-}
{-# INLINE Triangle_ #-}

--------------------------------------------------------------------------------
-- * Two dimensional convenience functions


-- | Computes the double-signed area of a triangle
triangleSignedArea2X                   :: ( Num r
                                          , Point_ corner 2 r
                                          , Triangle_ triangle side corner
                                          ) => triangle -> r
triangleSignedArea2X (Triangle_ a b c) = sum [ p^.xCoord * q^.yCoord - q^.xCoord * p^.yCoord
                                             | (p,q) <- edges'
                                             ]
  where
    edges' = [(a,b),(b,c),(c,a)]
{-# INLINE triangleSignedArea2X #-}

-- | Make sure that the triangles vertices are given in counter clockwise order
--
-- >>> let t = Triangle origin (Point2 0 (-1)) (Point2 (-1) 0) :: Triangle (Point 2 Int)
-- >>> toCounterClockwiseTriangle t
-- Triangle (Point2 0 0) (Point2 (-1) 0) (Point2 0 (-1))
toCounterClockwiseTriangle :: ( Num r, Eq r
                              , Point_ corner 2 r
                              , Triangle_ triangle side corner
                              ) => triangle -> triangle
toCounterClockwiseTriangle t@(Triangle_ a b c)
    | isCounterClockwise t = t
    | otherwise            = t&corners .~ Vector3 a c b

-- | Test if the triangle is counterlcockwise
isCounterClockwise :: (Triangle_ triangle side corner
                      , Point_ corner 2 r, Num r, Eq r) => triangle -> Bool
isCounterClockwise = (\x -> x == abs x) . triangleSignedArea2X
{-# INLINE isCounterClockwise #-}

-- | Get the three halfplanes such that the triangle is the intersection of those
-- halfspaces. The vector of halfplanes corresponds to the vector of sides of the triangle.
--
-- >>> let t = Triangle origin (Point2 0 (-1)) (Point2 (-1) 0) :: Triangle (Point 2 Int)
-- >>> mapM_ print $ intersectingHalfPlanes @(LinePV 2 Int) t
-- HalfSpace Positive (LinePV (Point2 0 0) (Vector2 0 (-1)))
-- HalfSpace Negative (LinePV (Point2 0 (-1)) (Vector2 (-1) 1))
-- HalfSpace Negative (LinePV (Point2 (-1) 0) (Vector2 1 0))
intersectingHalfPlanes :: forall line triangle side point r.
                          ( Triangle_ triangle side point
                          , Point_ point 2 r
                          , Line2_ line r
                          , Num r, Ord r
                          , HasSupportingLine line
                          )
                       => triangle
                       -> Vector 3 (HalfPlaneF line)
intersectingHalfPlanes t@(Triangle_ u v w) = Vector3 (halfPlane u v) (halfPlane v w) (halfPlane w u)
  where
    halfPlane' = if isCounterClockwise t then leftHalfPlane else rightHalfPlane
    halfPlane p q = convertBoundingLineOf . halfPlane' $ lineThrough p q


-- | Given a point q and a triangle, q inside the triangle, get the baricentric
-- cordinates of q
toBarricentric                                   :: ( Fractional r
                                                    , Point_ point 2 r
                                                    , Triangle_ triangle side point
                                                    )
                                                 => point -> triangle
                                                 -> Vector 3 r
toBarricentric (Point2_ qx qy) (Triangle_ a b c) = Vector3 alpha beta gamma
  where
    Point2_ ax ay = a
    Point2_ bx by = b
    Point2_ cx cy = c

    dett  = (by - cy)*(ax - cx) + (cx - bx)*(ay - cy)

    alpha = ((by - cy)*(qx - cx) + (cx - bx)*(qy - cy)) / dett
    beta  = ((cy - ay)*(qx - cx) + (ax - cx)*(qy - cy)) / dett
    gamma = 1 - alpha - beta
    -- see https://en.wikipedia.org/wiki/Barycentric_coordinate_system#Conversion_between_barycentric_and_Cartesian_coordinates

-- | Given a vector of barricentric coordinates and a triangle, get the
-- corresponding point in the same coordinate sytsem as the vertices of the
-- triangle.
fromBarricentric                                   :: ( Triangle_ triangle side point
                                                      , Point_ point d r
                                                      , Num r
                                                      )
                                                   => Vector 3 r
                                                   -> triangle
                                                   -> Point d r
fromBarricentric (Vector3 a b c) (Triangle_ p q r) = let f = view vector in
                                                       Point $ a *^ f p ^+^ b *^ f q ^+^ c *^ f r


-- | Test if a point lies in a triangle, and if so on which side or vertex the point lies
inTriangle     :: forall point triangle side corner r.
                ( Point_ corner 2 r
                , Point_ point 2 r, Ord r, Num r, Triangle_ triangle side corner
                , Num (EdgeIx triangle), Num (VertexIx triangle)
                )
                => point
                -> triangle
                -> PointLocationResultWith (EdgeIx triangle) (VertexIx triangle)
inTriangle q t = case (q `inHalfSpace`) <$> intersectingHalfPlanes @(LinePV 2 r) t of
  Vector3 Outside    _          _          -> StrictlyOutside
  Vector3 _          Outside    _          -> StrictlyOutside
  Vector3 _          _          Outside    -> StrictlyOutside

  Vector3 Inside     Inside     Inside     -> StrictlyInside
  Vector3 OnBoundary OnBoundary _          -> OnBoundaryVertex 1
      -- this swallows the cae that all three are onBoundary (which means the triangle is )
      -- actually just a point
  Vector3 OnBoundary _          OnBoundary -> OnBoundaryVertex 0
  Vector3 _          OnBoundary OnBoundary -> OnBoundaryVertex 2

  Vector3 OnBoundary _          _          -> OnBoundaryEdge 0
  Vector3 _          OnBoundary _          -> OnBoundaryEdge 1
  Vector3 _          _          OnBoundary -> OnBoundaryEdge 2
