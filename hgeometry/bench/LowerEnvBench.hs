{-# LANGUAGE  UndecidableInstances  #-}
module Main(main) where

import Control.DeepSeq
import Data.Word
import HGeometry.Plane.LowerEnvelope.Connected.Randomized qualified as Randomized
import HGeometry.VoronoiDiagram (VoronoiDiagram, voronoiDiagramWith')
import HGeometry.VoronoiDiagram qualified as BruteForce
import HGeometry.Kernel
import HGeometry.Duality
import Control.Lens
import System.Random
import Data.Foldable1
import Data.Foldable
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty(..))
import Data.List.NonEmpty qualified as NonEmpty
import Test.Tasty.Bench
import HGeometry.Plane.BruteForce
import HGeometry.Plane.Sample
import HGeometry.Plane.LowerEnvelope.Connected.BruteForce qualified as Original
import HGeometry.ByIndex
import R

--------------------------------------------------------------------------------



voronoiDiagram :: ( Point_ point 2 r, Functor f, Ord point
                   , Ord r, Fractional r, Foldable1 f
                   , Show point, Show r
                   ) => f point -> VoronoiDiagram point ()
voronoiDiagram = voronoiDiagramWith' $ Randomized.computeVertexForm (mkStdGen 1)


-- | pre: n > 0
randomPoints   :: ( Uniform point
                  ) => Int -> IO (NonEmpty point)
randomPoints n = NonEmpty.fromList . take n . points <$> getStdGen
  where
    points = List.unfoldr (Just . uniform)

fromPoint   :: Point 2 Word8 -> Point 2 R
fromPoint p = p&coordinates %~ fromIntegral








main :: IO ()
main = do
  let n = 50
  pts <- force . fmap fromPoint <$> randomPoints n
  let planes = force $ labelWithIndex $ fmap liftPointToPlane $ pts
  -- let vd = voronoiDiagram pts
  -- print vd
  defaultMain
    [ bgroup "Lower Envelope/Voronoi Diagram Benchmarks"
        [ bench "Randomized"    $ nf voronoiDiagram pts
        , bench "Brute Force"   $ nf BruteForce.voronoiDiagram pts

        ]
    , bgroup "Computin vertices bench"
        [ bench "old brute force" $ nf Original.computeVertexForm planes
        , bench "new bruteForce"  $ nf bruteForceVertices (Sample (toList planes) n mempty n)
        ]
    ]
