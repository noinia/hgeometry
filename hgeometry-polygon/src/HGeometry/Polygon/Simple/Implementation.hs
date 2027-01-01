{-# LANGUAGE OverloadedStrings #-}
--------------------------------------------------------------------------------
-- |
-- Module      :  HGeometry.Polygon.Simple.Implementation
-- Copyright   :  (C) Frank Staals
-- License     :  see the LICENSE file
-- Maintainer  :  Frank Staals
--
-- default implementations for simple polygons
--
--------------------------------------------------------------------------------
module HGeometry.Polygon.Simple.Implementation
  (
  -- * Polygon
    isCounterClockwise
  , toCounterClockwiseOrder
  -- * Show
  , showsPrecSimplePolygon
  -- * Read
  , readsPrecSimplePolygon
  -- * Aeson
  , toJSONSimplePolgyon, parseJSONSimplePolygon
  -- * HasSquaredEuclideanDistance
  -- , vertexClosestToWithDistanceSimplePolygon
  ) where

import           Control.Lens
import           Data.Aeson
import qualified Data.Aeson as Aeson
import           Data.Aeson.Types (Parser)
import qualified Data.List.NonEmpty as NonEmpty
import           HGeometry.Polygon.Class
import           HGeometry.Polygon.Simple.Class
import           Control.Monad.State

--------------------------------------------------------------------------------
-- * Polygon_


-- | Test if the outer boundary of the polygon is in clockwise or counter
-- clockwise order.
--
-- Note that this function is useful only for implementing fromPoints;
-- since any valid simplePolygon should be in CCW order!
--
-- running time: \( O(n) \)
isCounterClockwise :: (Num r, Eq r, SimplePolygon_ simplePolygon edge vertex r)
                   => simplePolygon -> Bool
isCounterClockwise = (\x -> x == abs x) . signedArea2X

-- | Make sure that every edge has the polygon's interior on its left,
-- by orienting the outer boundary into counter-clockwise order, and
-- the inner borders (i.e. any holes, if they exist) into clockwise order.
--
-- Note that this function is useful only for implementing fromPoints;
-- since any valid simplePolygon should be in CCW order!
--
-- running time: \( O(n) \)
toCounterClockwiseOrder   :: (Num r, Eq r, SimplePolygon_ simplePolygon edge vertex r)
                          => simplePolygon -> simplePolygon
toCounterClockwiseOrder pg
  | isCounterClockwise pg = pg
  | otherwise             = flip evalState vs $ pg&outerBoundary %%~ assign'
  where
    vs = NonEmpty.reverse . toNonEmptyOf outerBoundary $ pg
    assign' _ = do x <- gets NonEmpty.head
                   modify $ NonEmpty.fromList . NonEmpty.tail
                   pure x

--------------------------------------------------------------------------------
-- * Show

-- | helper implementation for show
showsPrecSimplePolygon           :: ( SimplePolygon_ simplePolygon edge vertex r
                                    , Show vertex
                                    )
                                 => String -- ^ Polygon type name
                                 -> Int
                                 -> simplePolygon -> ShowS
showsPrecSimplePolygon name k pg = showParen (k > app_prec) $
                                     showString name . showChar ' ' .
                                     showsPrec 11 (pg^..outerBoundary)
  where
    app_prec = 10


--------------------------------------------------------------------------------
-- * Read

-- | default implementation for readsPrec
readsPrecSimplePolygon        :: forall simplePolygon vertex r.
                                 ( Read vertex
                                 , SimplePolygon_ simplePolygon () vertex r
                                 )
                              => String -- ^ constructor name
                              -> Int -> ReadS simplePolygon
readsPrecSimplePolygon name d = readParen (d > app_prec) $ \r ->
      [ (uncheckedFromCCWPoints @simplePolygon @() @vertex @r $ NonEmpty.fromList vs, t)
      | (name', s) <- lex r
      , name == name'
      , (vs, t) <- reads s
      ]
    where app_prec = 10


--------------------------------------------------------------------------------
-- * Aeson

toJSONSimplePolgyon    :: ( ToJSON vertex
                          , SimplePolygon_ simplePolygon () vertex r
                          ) => simplePolygon -> Value
toJSONSimplePolgyon pg = object [ "tag"      Aeson..= ("SimplePolygon" :: String)
                                , "vertices" Aeson..= (pg^..outerBoundary)
                                ]

-- instance (FromJSON r, Eq r, Num r, FromJSON p) => FromJSON (Polygon Simple p r) where
parseJSONSimplePolygon :: forall simplePolygon vertex r.
                          ( FromJSON vertex
                          , SimplePolygon_ simplePolygon () vertex r
                          ) => Value -> Parser simplePolygon
parseJSONSimplePolygon = withObject "Polygon" $ \o -> o .: "tag" >>= \case
                           "SimplePolygon" -> pSimple o
                           (_ :: String)   -> fail "Not a SimplePolygon"
  where
    pSimple o = uncheckedFromCCWPoints @simplePolygon @() @vertex @r . NonEmpty.fromList
             <$> o .: "vertices"



--------------------------------------------------------------------------------
-- * HasSquaredEuclideanDistance

{-

pointClosestToWithDistanceSimplePolygon      :: forall simplePolygon vertex vertex' r.
                                                ( SimplePolygon_ simplePolygon edge vertex r
                                                , Point_ vertex' 2 r
                                                , Fractional r, Ord r
                                                )
                                             => vertex'
                                             -> simplePolygon
                                             -> (Point 2 r, r)
pointClosestToWithDistanceSimplePolygon q poly =
    minimumBy (comparing snd)
  . map (pointClosestToWithDistance q) . id @[ClosedLineSegment 2 vertex r]
  $ poly^..outerBoundaryEdgeSegments

-}

--------------------------------------------------------------------------------
