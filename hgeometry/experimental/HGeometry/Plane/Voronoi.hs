module HGeometry.Plane.Voronoi
  ( BoundedVoronoiDiagram
  , voronoiDiagramIn
  , voronoiDiagramIn'
  , voronoiDiagramInWith

  , voronoiVerticesIn'
  , voronoiVerticesInWith

  , closestAt
  , closestAt'
  ) where

import           Control.Lens
import           Data.Foldable1
import qualified Data.Map.Monoidal as MonoidalMap
import           Data.Map.Monoidal (MonoidalMap)
import           HGeometry.Polygon.Convex
import           HGeometry.Point
import           HGeometry.Plane
import           HGeometry.Ext
import           HGeometry.Intersection
import           HGeometry.Triangle
import           HGeometry.Plane.BruteForce(BoundedVertex, EnvVertex, BoundedLowerEnvelope)
import qualified HGeometry.Plane.BruteForce as BruteForce
import qualified HGeometry.Plane.Randomized2 as Randomized
import           HGeometry.VoronoiDiagram.ViaLowerEnvelope (pointToPlane)
import qualified Data.Set as Set
import qualified Data.Set.NonEmpty as NESet
import           System.Random

import Ipe.Writer
--------------------------------------------------------------------------------

type BoundedVoronoiDiagram r site =
  MonoidalMap site (ConvexPolygon (BoundedVertex (EnvVertex r site) r site))

-- | Computes the voronoi diagram in a given region.
--
-- this currently uses the brute force lower envelope algorithm.
voronoiDiagramIn :: ( Point_ point 2 r, Ord r, Fractional r
                    , Foldable1 set, Functor set
                    , Ord point
                    , Show point, Show r -- FIXME
                    )
                 => Triangle InOrExcluded (Point 2 r) -> set point -> BoundedVoronoiDiagram r point
voronoiDiagramIn = voronoiDiagramInWith BruteForce.lowerEnvelopeOn

-- | Computes the voronoi diagram in a given region.
--
--
-- pre: - The region contains all vertices of the Voronoi diagram.
--      - The Voronoi diagram has at least one vertex (i.e. the points are not all collinear)
--
-- uses a randomized algorithm.
voronoiDiagramIn'     :: ( Point_ point 2 r, Ord r, Fractional r
                         , Foldable1 set, Functor set, RandomGen gen
                         , Ord point
                         , Show point, Show r, IpeWriteText r -- FIXME
                         )
                      => gen -> Triangle InOrExcluded (Point 2 r) -> set point
                      -> BoundedVoronoiDiagram r point
voronoiDiagramIn' gen = voronoiDiagramInWith (Randomized.lowerEnvelopeOn' gen)



-- | Computes the voronoi diagram in a given region with the given lower-envelope algorithm.
voronoiDiagramInWith :: ( Point_ point 2 r, Ord r, Fractional r
                        , Foldable1 set, Functor set
                        , Ord point
                        , Show point, Show r -- FIXME
                        )
                     =>
                     ( Triangle InOrExcluded (Point 2 r) -> set (Plane r :+ point)
                       -> BoundedLowerEnvelope r (Plane r :+ point)
                     )  -- ^ The lower envelope algorithm
                     -> Triangle InOrExcluded (Point 2 r)
                     -> set point -> BoundedVoronoiDiagram r point
voronoiDiagramInWith lowerEnvelopeOn domain = MonoidalMap.mapKeys (^.extra)
                                            . fmap (over vertices (BruteForce.mapPlane (^.extra)))
                                            . lowerEnvelopeOn domain
                                            . fmap (\p -> pointToPlane p :+ p)
  -- TODO: figure out if mapping monotonically is safe...


--------------------------------------------------------------------------------

-- | Randomized algorithm to compute the set of vertices of the
-- Voronoi diagram that lie inside the given domain.
voronoiVerticesIn'            :: ( Point_ point 2 r, Ord point, RandomGen gen
                                 , Ord r, Fractional r, Functor set, Foldable1 set
                                 , IpeWriteText r, Show r, Show point
                                 )
                              => gen
                              -> Triangle InOrExcluded (Point 2 r)
                              -> set point
                              -> Set.Set (EnvVertex r (Plane r :+ point))
voronoiVerticesIn' gen domain = voronoiVerticesInWith (Randomized.verticesIn 0 gen)
                                                      (toCounterClockwiseTriangle domain)


-- | Compute the set of vertices inside the given domain
voronoiVerticesInWith  :: (Point_ point 2 r, Ord point
                          , Ord r, Fractional r, Functor set, Foldable1 set
                          )
                       => ( Triangle InOrExcluded (Point 2 r)
                          -> NESet.NESet (Plane r :+ point)
                          -> Set.Set (EnvVertex r (Plane r :+ point))
                          )
                       -> Triangle InOrExcluded (Point 2 r)
                       -> set point -> Set.Set (EnvVertex r (Plane r :+ point))
voronoiVerticesInWith lowerEnvVerticesIn domain = lowerEnvVerticesIn domain
                                                . foldMap1 NESet.singleton
                                                . fmap (\p -> pointToPlane p :+ p)


--------------------------------------------------------------------------------

-- | Given a site and a voronoi diagram, find the set of sites that
-- are closest at the query point i.e. find the set of cells that
-- contain the query point.
--
-- (this uses a very naive O(n) time implementation)
closestAt      :: ( Point_ queryPoint 2 r
                  , Point_ site 2 r, Ord r, Fractional r, Ord site
                  -- , Show site, Show r
                  , HasIntersectionWith queryPoint
                                        (ConvexPolygon (BoundedVertex (EnvVertex r site) r site))
                  ) => queryPoint -> BoundedVoronoiDiagram r site -> Set.Set site
closestAt q = MonoidalMap.keysSet
            . MonoidalMap.filter (\cell -> q `intersects` cell)

-- | Naive closest at implementation
closestAt'   :: ( Point_ queryPoint 2 r
                , Point_ site 2 r, Ord r, Fractional r, Ord site
                , Foldable set
                -- , Show site, Show r,
                ) => queryPoint -> set site -> Set.Set site
closestAt' q = maybe mempty fst
             . MonoidalMap.minView
             . foldMap (\s -> MonoidalMap.singleton (squaredEuclideanDist q s) (Set.singleton s)
                       )
