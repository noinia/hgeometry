{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UndecidableInstances #-}
module Plane.RandomizedEnvSpec
  where

import Ipe.Draw
import           HGeometry.VoronoiDiagram.ViaLowerEnvelope (pointToPlane)
import Data.Foldable1
import           Prelude hiding (zipWith)
import           Data.Maybe
import           Golden
import           Control.Lens hiding (Prism)
import           System.OsPath
import           Ipe
import qualified Data.Set as Set
import           System.Random
import           Data.Foldable (Foldable(..))
import           HGeometry.Kernel
import           HGeometry.Triangle
import           HGeometry.Polygon.Convex
import           HGeometry.Plane.BruteForce as BruteForce
import           Plane.BruteForceSpec(drawVD, verticesOf)
import           Test.Hspec
import           Test.Hspec.QuickCheck
import           Test.Hspec.WithTempFile
import           Test.QuickCheck hiding (Positive, Negative, vector)
import           Test.QuickCheck.Instances ()
import           R
import           Plane.LowerEnvelopeSpec (MyPlane(..))
import Data.Set.NonEmpty qualified as NESet
import qualified HGeometry.Plane.Randomized2 as Randomized
import           Data.List.NonEmpty (NonEmpty(..))
import Data.List.NonEmpty qualified as NonEmpty
import           HGeometry.Ext
import           Ipe.Color
import           Test.Util
import           HGeometry.Plane.Voronoi
import           Test.Common()
import System.Environment (withArgs)
--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Lower envelope tests" $ do
         voronoiSpec
         randomizedSameAsBruteForce

--------------------------------------------------------------------------------

data SameAsBruteForce plane = SameAsBruteForce (Input3 plane)
                                               (Triangle InOrExcluded (Point 2 R)) StdGen
  deriving (Show)

instance (Arbitrary plane, Ord plane, Show plane) => Arbitrary (SameAsBruteForce plane) where
  arbitrary = SameAsBruteForce
           <$> arbitrary <*> (toCounterClockwiseTriangle <$> arbitrary) <*> arbitrary

  shrink (SameAsBruteForce hs@(Input3 planes) tri gen)
      | n > 11    = [ SameAsBruteForce hs' tri gen
                    | hs' <- shrinkSt ((< n) . length) hs
                    ]
      | otherwise = []
    where
      n         = length planes
      shrinkSt p = filter p . shrink


colors :: NonEmpty (IpeColor R)
colors = NonEmpty.cycle basicNamedColors


----------------------------------------
-- normalize the coordinates of an Env Vertex
newtype WeakEnvVertex r plane = WeakV (EnvVertex r plane)
        deriving (Show)
type instance NumType   (WeakEnvVertex r plane) = r
type instance Dimension (WeakEnvVertex r plane) = 2

unWeak :: Iso (WeakEnvVertex r plane) (WeakEnvVertex r' plane')
              (EnvVertex r plane) (EnvVertex r' plane')
unWeak = coerced

instance HasVector (WeakEnvVertex r plane) (WeakEnvVertex r plane) where
  vector = unWeak.vector
instance HasCoordinates (WeakEnvVertex r plane) (WeakEnvVertex r plane) where
  coordinates = unWeak.coordinates

instance Affine_ (WeakEnvVertex r plane) 2 r
instance Point_ (WeakEnvVertex r plane) 2 r

planesOf :: Ord plane => EnvVertex r plane -> Set.Set plane
planesOf = foldMap Set.singleton

instance (Ord plane, Eq r) => Eq (WeakEnvVertex r plane) where
  (WeakV u) == (WeakV v) = f u == f v
    where
      f w = (planesOf w, location w)

instance (Ord plane, Ord r) => Ord (WeakEnvVertex r plane) where
  (WeakV u) `compare` (WeakV v) = f u `compare` f v
    where
      f w = (planesOf w, location w)


-- normalize :: ConvexPolygon (BoundedVertex (EnvVertex r site) r site) ->
--              ConvexPolygon (BoundedVertex (WeakEnvVertex r site) r site)
-- normalize = over (vertices._Original) WeakV


--------------------------------------------------------------------------------


squareMark = "mark/square(sx)"

--------------------------------------------------------------------------------


bug = prop "same voronoi vertices as brute force" $
      \((SameAsBruteForce (Input3 points') domain gen) :: SameAsBruteForce (Point 2 R)) ->
        let points = NonEmpty.zipWith (:+) (toNonEmpty points') colors
            vv     = Set.map WeakV $ voronoiVerticesIn' gen domain points
            bruteF = Set.map WeakV $ voronoiVerticesInWith bruteForceVerticesIn domain points
            vd     = voronoiDiagramIn' gen domain points
            vdB    = voronoiDiagramIn domain points
        in counterexample (show points) $
           counterexample (show vv) $
           counterexample (show vd) $
           counterexample (show vdB) $
           ipeCounterExample (points, domain
                             -- , [ draw @(Ipe R) [ stroke ?~ blue
                             --                   ]
                             --          (Symbol (v^.asPoint) squareMark)
                             --   | v <- toList vv
                             --   ]
                             , [ draw @(Ipe R) [ stroke ?~ red ]
                                      (Symbol (v^.asPoint) squareMark)
                               | v <- toList bruteF
                               ]
                             , vdB
                             ) $
               vv
               ===
               bruteF


randomizedSameAsBruteForce = describe "randomized same as brute force" $ do
    xprop "randomized2 same as (new) brute force" $
      \((SameAsBruteForce (Input3 planes) domain gen) :: SameAsBruteForce MyPlane)->
        let rand = verticesOf (Randomized.verticesIn 0 gen domain planes)
            bf   = verticesOf (bruteForceVerticesIn domain planes)
        in counterexample ("missing " <> show (bf `Set.difference` rand)) $
           counterexample ("extra "   <> show (rand `Set.difference` bf)) $
           rand === bf
    bug

    prop "manual" $
      let planes :: NESet.NESet (Plane R)
          planes =
            NESet.fromList (Plane (-22.66667) (-8.04762) (-18.14286) :| [Plane (-21.26316) 22.21739 (-22.73334),Plane (-9) (-5.84616) 17.8,Plane (-5.86667) (-21.1) 12,Plane (-5.5) 0.5 (-14.81819),Plane (-1.46667) 21.66666 (-14.84616),Plane (-1.33334) (-19.36364) 22,Plane 8 (-3) 17.58333,Plane 10.83333 1.7 12.7,Plane 16.25 5.75 (-12),Plane 18.16666 8.17647 21.26666])

          domain :: Triangle InOrExcluded (Point 2 R)
          domain = mkCCWTriangle (Point2 (-17) 8.66666)
                                 (Point2 (-3.71429) (-16.375))
                                 (Point2 14.5625 11.54545)
                     & sides @(Triangle () (Point 2 R)) .~ pure Excluded
      in  \(gen :: StdGen) ->
         -- [] /= [Point3 (-7.29838) (-7.94493) (-176.28186),Point3 (-3.72279) 3.96035 (-49.72319),Point3 (-0.67060) 1.44623 (-14.58138),Point3 (-0.40602) (-0.27312) (-20.16806),Point3 (-0.21516) 0.16165 (-14.56684)]
        verticesOf (Randomized.verticesIn 0 gen domain planes)
        ===
        verticesOf (bruteForceVerticesIn domain planes)

--------------------------------------------------------------------------------

-- TODO: It may be that we have to create separate output files for the randomized one
-- as it produces its results in a different order from the brute force one.

-- FIXME: so actually, we should normalize the order in which we write them.

-- >>> length [1,2,4]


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
        (domain' :: Triangle () (Point 2 R) :+ _):_ <- readAllFrom inFp'
        pure (points'&mapped.extra %~ fromMaybe blue . (^.stroke)
             ,domain'^.core
                & sides @(Triangle () (Point 2 R)) .~ pure Excluded
             )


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



-- degenPoints = NonEmpty.fromList [

--                                 ]




debug :: IO ()
debug = withArgs ["--seed", "1070874672" ] $
        hspec spec
        -- hspec $ testIpe [osp|bar.ipe|]
        --                 [osp|bar_randomized_out|]


--------------------------------------------------------------------------------
