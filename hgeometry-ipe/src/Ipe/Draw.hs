{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE UndecidableInstances #-}
--------------------------------------------------------------------------------
-- |
-- Module      :  Ipe.Draw
-- Copyright   :  (C) Frank Staals
-- License     :  see the LICENSE file
-- Maintainer  :  Frank Staals
--
-- Class and setup for rendering/drawing
--
--------------------------------------------------------------------------------
module Ipe.Draw
  ( Rendered
  , Attr
  , IsDrawable(..)

  -- * The Ipe backend
  , Ipe
  ) where

import HGeometry.Ext
import HGeometry.Point
import Control.Lens
import Data.Kind (Type)
import Ipe.Types
import Ipe.FromIpe
import Ipe.IpeOut
import Ipe.Attributes
import HGeometry.Polygon
import HGeometry.Vector
import HGeometry.PolyLine
import HGeometry.BezierSpline
import HGeometry.LineSegment
import HGeometry.HalfLine
-- import HGeometry.Cone
import HGeometry.Triangle
import qualified HGeometry.Triangle.VertexOnly as VertexOnly
import Data.List.NonEmpty (NonEmpty)

--------------------------------------------------------------------------------

-- | The type of objects a backend renders
type family Rendered backend :: Type


-- | An Attribute Assignment
type Attr backend geom = AttrOf backend geom -> AttrOf backend geom

-- | A class that expresses that something is drawable using a particular backend
class ( Monoid (Rendered backend)
      ) => IsDrawable backend geom where

  -- | A GADT that expresses possible attributes for a particular object
  type AttrOf backend geom :: Type

  -- | Draw some objects
  draw :: [Attr backend geom] -> geom -> Rendered backend

instance ( IsDrawable backend a
         ) => IsDrawable backend (NonEmpty a) where
  type AttrOf backend (NonEmpty a) = AttrOf backend a
  draw ats = foldMap (draw @backend ats)

instance ( IsDrawable backend a
         ) => IsDrawable backend [a] where
  type AttrOf backend [a] = AttrOf backend a
  draw ats = foldMap (draw @backend ats)

instance ( Point_ vertex 2 r, Num r
         , IsDrawable backend (SimplePolygonF f vertex)
         , VertexContainer f vertex
         , Monoid (Rendered backend)
         ) => IsDrawable backend (ConvexPolygonF f vertex) where
  type AttrOf backend (ConvexPolygonF f vertex) = AttrOf backend (SimplePolygonF f vertex)
  draw ats poly = draw @backend ats (toSimplePolygon poly)

instance ( Point_ corner 2 r, Num r
         , IsDrawable backend (SimplePolygon corner)
         , Monoid (Rendered backend)
         ) => IsDrawable backend (Triangle side corner) where
  type AttrOf backend (Triangle side corner) = AttrOf backend (SimplePolygon corner)
  draw ats tri = draw @backend ats (uncheckedFromCCWPoints tri :: SimplePolygon corner)
  -- if we can draw a simple polygon we can draw a 2d triangle

instance ( Point_ corner 2 r, Num r
         , IsDrawable backend (SimplePolygon corner)
         , Monoid (Rendered backend)
         ) => IsDrawable backend (VertexOnly.Triangle corner) where
  type AttrOf backend (VertexOnly.Triangle corner) = AttrOf backend (SimplePolygon corner)
  draw ats tri = draw @backend ats (uncheckedFromCCWPoints tri :: SimplePolygon corner)
  -- if we can draw a simple polygon we can draw a 2d triangle


--------------------------------------------------------------------------------
-- * Ipe Backend utils

-- | The Ipe backend
type data Ipe (r :: Type)

type instance Rendered (Ipe r) = [IpeObject r]

instance IsDrawable (Ipe r) (IpeObject r) where
  type AttrOf (Ipe r) (IpeObject r) = CommonAttributes r Maybe
  draw ats o = [ foldl' (\o' f -> o'&commonAttributes %~ f) o ats ]

instance IsDrawable (Ipe r) (Path r) where
  type AttrOf (Ipe r) (Path r) = PathAttributes r
  draw ats p = [ IpePath (p :+ mkAttrs ats) ]

instance IsDrawable (Ipe r) (IpeSymbol r) where
  type AttrOf (Ipe r) (IpeSymbol r) = SymbolAttributes r
  draw ats p = [ IpeUse (p :+ mkAttrs ats) ]

instance ( Point_ vertex 2 r, VertexContainer f vertex, Num r
         ) => IsDrawable (Ipe r) (SimplePolygonF f vertex) where
  type AttrOf (Ipe r) (SimplePolygonF f vertex) = PathAttributes r
  draw ats pg = draw @(Ipe r) ats (review _asSimplePolygon pg')
    where
      pg' = uncheckedFromCCWPoints $ toNonEmptyOf (vertices.asPoint) pg


instance (Point_ point 2 r, Fractional r
         ) => IsDrawable (Ipe r) (ClosedLineSegment point) where
  type AttrOf (Ipe r) (ClosedLineSegment point) = PathAttributes r
  draw ats (ClosedLineSegment s t) = draw @(Ipe r) @(PolyLine point) ats
                                   $ polyLineFromPoints (Vector2 s t)

instance ( Point_ point 2 r, Fractional r
         -- , HasPoints (PolyLineF f point) (PolyLineF (Point 2 r)) point (Point 2 r)
         ) => IsDrawable (Ipe r) (PolyLine point) where
  type AttrOf (Ipe r) (PolyLine point) = PathAttributes r
  draw ats poly = draw @(Ipe r) ats thePath
    where
      thePath = singletonPath . PolyLineSegment $ poly&allPoints %~ (^.asPoint)

instance (Point_ point 2 r, Fractional r
         ) => IsDrawable (Ipe r) (CubicBezier point) where
  type AttrOf (Ipe r) (CubicBezier point) = PathAttributes r
  draw ats bez = draw @(Ipe r) ats thePath
    where
      thePath = singletonPath . CubicBezierSegment $ bez&allPoints %~ (^.asPoint)

-- see Ipe.Instances for a DefaultIpeOut for Cone; we should probably move that to here
--
--
-- instance (Point_ apex 2 r, Fractional r, Ord r, Show r
--          ) => IsDrawable (Ipe r) (Cone r apex edge) where
--   type AttrOf (Ipe r) (Cone r apex edge) = PathAttributes r
--   draw _ats c = [iO $ defIO c]

instance (Point_ point 2 r, Fractional r, Ord r, Show r, Show point
         ) => IsDrawable (Ipe r) (HalfLine point) where
  type AttrOf (Ipe r) (HalfLine point) = PathAttributes r
  draw _ats hl = [iO $ defIO hl]

--------------------------------------------------------------------------------

instance IsDrawable (Ipe r) (Point 2 r) where
  type AttrOf (Ipe r) (Point 2 r) = SymbolAttributes r
  draw ats p = [ IpeUse $ ipeDiskMark p & attributes %~ applyAttrs ats ]

-- -- | Create an ipe mark
-- ipeMark     :: Text -> Point 2 r -> IpeSymbol r :+ SymbolAttributes r
-- ipeMark n p = Symbol p n :+ def

-- -- | Creates a disk ipe mark
-- ipeDiskMark :: Point 2 r -> IpeSymbol r :+ SymbolAttributes r
-- ipeDiskMark = ipeMark "mark/disk(sx)"
