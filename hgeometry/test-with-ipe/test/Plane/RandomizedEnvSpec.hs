{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UndecidableInstances #-}
module Plane.RandomizedEnvSpec
  where

import           HGeometry.Polygon.Convex.Internal (verifyConvex)
import           GHC.Generics (Generic)
import           Control.Monad
import           HGeometry.Polygon.Simple.Sample
import           Prelude hiding (zipWith)
import           Data.Zip
import           HGeometry.LineSegment
import           HGeometry.HalfLine
import           Data.Maybe
import           Golden
import           Data.Bifunctor
import           Data.Foldable1
import qualified Data.Set as Set
import           Data.Ord
import           Control.Lens hiding (Prism)
import           System.OsPath
import           Ipe
import           System.Random
import           Data.List (sort)
import           Data.Foldable (Foldable(..))
import           HGeometry.Kernel
import           Plane.BruteForce
import           Plane.BruteForceSpec(drawVD, verticesOf)
import           Plane.Sample
import           Test.Hspec
import           Test.Hspec.QuickCheck
import           Test.Hspec.WithTempFile
import           Test.QuickCheck hiding (Positive, Negative)
import           Test.QuickCheck.Instances ()
import HGeometry.Plane.LowerEnvelope.Connected.BruteForce qualified as Original
import           R
import           Plane.LowerEnvelopeSpec (MyPlane(..))
import Data.Set.NonEmpty qualified as NESet
import           Data.Set (Set)
import Data.Map qualified as Map
import Data.Map.Monoidal qualified as MonoidalMap
import           Data.Map.Monoidal (MonoidalMap)
import qualified Plane.Randomized2 as Randomized
import qualified Data.List as List
import           Data.List.NonEmpty (NonEmpty(..))
import Data.List.NonEmpty qualified as NonEmpty
import           HGeometry.Ext
import           HGeometry.Polygon
import           HGeometry.Cone
import           HGeometry.Point.Either
import           Ipe.Color
import           HGeometry.Polygon.Simple.PossiblyDegenerate
import           HGeometry.Intersection
import           HGeometry.Ipe.Instances
import           Ipe.AllColors
import           HGeometry.Plane.LowerEnvelope.Connected.Primitives
import           Data.Text (Text)
import           Debug.Pretty.Simple
import           HGeometry.VoronoiDiagram.ViaLowerEnvelope (pointToPlane)
import           Debug.Trace
import           Ipe.Draw
import           Test.Util
import           Data.Traversable
import           System.Random.Stateful
import           HGeometry.HalfPlane.CommonIntersection.Bounded
import           Test.Common
import           Plane.Voronoi

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Lower envelope tests" $ do
         voronoiSpec
         randomizedSameAsBruteForce

--------------------------------------------------------------------------------

data SameAsBruteForce = SameAsBruteForce (Input3 MyPlane) (Triangle (Point 2 R)) StdGen
  deriving (Show)

instance Arbitrary SameAsBruteForce where
  arbitrary = SameAsBruteForce <$> arbitrary <*> arbitrary <*> arbitrary
  shrink (SameAsBruteForce hs@(Input3 planes) tri gen)
    | length planes > 11 = [ SameAsBruteForce hs' tri gen
                           | hs' <- shrink hs
                           ]
    | otherwise = []

randomizedSameAsBruteForce = describe "randomized same as brute force" $ do
    xprop "randomized2 same as (new) brute force" $
      \(SameAsBruteForce (Input3 planes) domain gen) ->
        verticesOf (Randomized.verticesIn 0 gen domain planes)
        ===
        verticesOf (bruteForceVerticesIn domain planes)

    prop "manual" $
      let planes :: NESet.NESet (Plane R)
          planes =
            NESet.fromList (Plane (-22.66667) (-8.04762) (-18.14286) :| [Plane (-21.26316) 22.21739 (-22.73334),Plane (-9) (-5.84616) 17.8,Plane (-5.86667) (-21.1) 12,Plane (-5.5) 0.5 (-14.81819),Plane (-1.46667) 21.66666 (-14.84616),Plane (-1.33334) (-19.36364) 22,Plane 8 (-3) 17.58333,Plane 10.83333 1.7 12.7,Plane 16.25 5.75 (-12),Plane 18.16666 8.17647 21.26666])

          domain = Triangle (Point2 (-17) 8.66666)
                            (Point2 (-3.71429) (-16.375))
                            (Point2 14.5625 11.54545)
      in  \(gen :: StdGen) ->
         -- [] /= [Point3 (-7.29838) (-7.94493) (-176.28186),Point3 (-3.72279) 3.96035 (-49.72319),Point3 (-0.67060) 1.44623 (-14.58138),Point3 (-0.40602) (-0.27312) (-20.16806),Point3 (-0.21516) 0.16165 (-14.56684)]
        verticesOf (Randomized.verticesIn 0 gen domain planes)
        ===
        verticesOf (bruteForceVerticesIn domain planes)

--------------------------------------------------------------------------------

-- TODO: It may be that we have to create separate output files for the randomized one
-- as it produces its results in a different order from the brute force one.

voronoiSpec :: Spec
voronoiSpec = describe "Voronoi specs" $ do
                testIpe [osp|trivial.ipe|]
                        [osp|trivial_out|]
                testIpe [osp|simplest.ipe|]
                        [osp|simplest_out|]
                testIpe [osp|simpler.ipe|]
                        [osp|simpler_out|]
                testIpe [osp|simple.ipe|]
                        [osp|simple_out|]
                testIpe [osp|simple1.ipe|]
                        [osp|simple1_out|]
                testIpe [osp|foo.ipe|]
                        [osp|foo_randomized_out|]

testIpe            :: OsPath -> OsPath -> Spec
testIpe inFp outFp = do
    (points, domain) <- runIO $ do
        inFp' <- getDataFileName ([osp|test-with-ipe/VoronoiDiagram/|] <> inFp)
        (points' :: NonEmpty (Point 2 R :+ _))   <- NonEmpty.fromList <$> readAllFrom inFp'
        (domain' :: Triangle (Point 2 R) :+ _):_ <- readAllFrom inFp'
        pure (points'&mapped.extra %~ fromMaybe blue . (^.stroke)
             ,domain'^.core)

    let seed = 1234
        gen = mkStdGen seed
        vd = voronoiDiagramIn' gen     domain points
        out = concat [ [iO $ defIO domain &layer ?~  "domain" ]
                     , drawVD vd
                     , [ iO $ defIO p &stroke     ?~ c
                                      &layer      ?~ "sites"
                                      &symbolSize ?~ IpeSize (Named "normal")
                       | p :+ c <- toList points
                       ]
                     ]
    goldenWith [osp|data/test-with-ipe/VoronoiDiagram/new/|]
               (ipeFileGolden { name = outFp })
               (addStyleSheet opacitiesStyle $ singlePageFromContent out)
