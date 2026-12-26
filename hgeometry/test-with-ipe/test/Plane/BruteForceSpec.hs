{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UndecidableInstances #-}
module Plane.BruteForceSpec
  where

import HGeometry.Boundary
import           GHC.Generics (Generic)
import           Control.Monad
import           HGeometry.Polygon.Simple.Sample
import           Prelude hiding (zipWith)
import           Data.Zip
import           HGeometry.HalfLine
import           Data.Maybe
import           Golden
import           Data.Foldable1
import qualified Data.Set as Set
import           System.Random
import           System.Random.Stateful
import           Data.Ord
import           Control.Lens hiding (Prism)
import           System.OsPath
import           Ipe
import           Data.List (sort)
import           Data.Foldable (Foldable(..))
import           HGeometry.Triangle
import           HGeometry.Point
import           HGeometry.Vector
import           HGeometry.HalfSpace
import           HGeometry.Transformation
import           HGeometry.Properties
import           HGeometry.Line
import           HGeometry.Intersection
import           HGeometry.HyperPlane
import           HGeometry.Plane.BruteForce
import           Test.Hspec
import           Test.Hspec.QuickCheck
import           Test.Hspec.WithTempFile
import           Test.QuickCheck hiding (sample, Positive, Negative)
import           Test.QuickCheck.Instances ()
import HGeometry.Plane.LowerEnvelope.Connected.BruteForce qualified as Original
import           R
import           Plane.LowerEnvelopeSpec (MyPlane(..))
import Data.Set.NonEmpty qualified as NESet
import           Data.Set (Set)
import Data.Map qualified as Map
import Data.Map.Monoidal qualified as MonoidalMap
import           Data.List.NonEmpty (NonEmpty(..))
import Data.List.NonEmpty qualified as NonEmpty
import           HGeometry.Ext
import           HGeometry.Polygon
import           HGeometry.Cone
import           Ipe.Color
import           Ipe.AllColors
import           Debug.Trace
import           Test.Util
import           HGeometry.Plane.Voronoi

import qualified Test.QuickCheck as QuickCheck
import Data.Semigroup
--------------------------------------------------------------------------------

-- | Generate a triangular domain, and a non-empty list of points
-- strictly inside the domain.
data Queries = Queries (Triangle InOrExcluded (Point 2 R)) (NonEmpty (Point 2 R))
             deriving (Show,Eq,Generic)

instance Arbitrary Queries where
  arbitrary = do domain   <- arbitrary
                 queries' <- scale (*100) $
                             fmap NonEmpty.fromList . listOf1 $
                               arbitrary `suchThat` all (> 0)
                 let queries = barrycentric domain <$> queries'
                 pure $ Queries domain queries
  -- shrink = const []
  -- shrink = genericShrink
  shrink (Queries tri qs) = [ Queries tri qs'
                            | qs' <- shrinkSt (`intersects` tri) qs
                            ]
    where
      shrinkSt p = mapMaybe (NonEmpty.nonEmpty . NonEmpty.filter p) . shrink


-- | Make sure that we indeed generate points inside the triangle.
testBarrycentric :: Spec
testBarrycentric = prop "test barrycentric" $
                     \(Queries t pts) -> all (`intersects` t) pts

-- | Generates arbitary points in a triangle
arbitraryPointsInTriangle   :: Triangle () (Point 2 R) -> Gen [Point 2 R]
arbitraryPointsInTriangle t = do seed <- arbitrary
                                 n    <- arbitrary
                                 let gen = mkStdGen seed
                                     t'  :: Triangle () (Point 2 Double)
                                     t'  = t&vertices.coordinates %~ realToFrac

                                     sample g = over coordinates realToFrac
                                             <$> sampleFromTriangle t' g
                                 pure $ runStateGen_ gen $ replicateM n . sample

-- | Generate arbitrary pints in the intersection of a triangle and a an other region.
arbitraryPointInIntersection             :: Point 2 R `HasIntersectionWith` region
                                         => Triangle () (Point 2 R) -> region -> Gen [Point 2 R]
arbitraryPointInIntersection domain cone =
  filter (`intersects` cone) <$>  arbitraryPointsInTriangle domain

--------------------------------------------------------------------------------

-- | A clipped cone data type (represented by the two bounding arys)
data ClippedCone apex = ClippedCone { _leftBoundary'  :: HalfLine apex
                                    , _rightBoundary' :: HalfLine apex
                                    }

deriving instance Show (HalfLine apex) => Show (ClippedCone apex)
deriving instance Eq   (HalfLine apex) => Eq   (ClippedCone apex)

instance ( Arbitrary apex, Point_ apex 2 r, Num r, Ord r, Arbitrary r
         ) => Arbitrary (ClippedCone apex) where
  arbitrary = do (cone :: Cone r apex ()) <- arbitrary
                 lambdas                  <- arbitrary `suchThat` all (> 0)
                 pure $ fromConeAndShifts cone lambdas

-- | Construct a clipped cone from a given cone and some offsets w.r.t the apex.
fromConeAndShifts              :: ( Num r, Point_ apex 2 r)
                               => Cone r apex edge -> Vector 2 r -> ClippedCone apex
fromConeAndShifts cone lambdas = ClippedCone leftRay rightRay
  where
    shift lambda v = HalfLine ((cone^.apex) .+^ (lambda *^ v)) v
    Vector2 leftRay rightRay = zipWith shift lambdas
                             $ Vector2 (cone^.leftBoundaryVector.core)
                                       (cone^.rightBoundaryVector.core)

instance ( Point_ point 2 r, Num r, Ord r
         ) => Point 2 r `HasIntersectionWith` ClippedCone point where
  q `intersects` (ClippedCone (HalfLine al vl) (HalfLine ar vr)) =
    all (q `intersects`) [ rightHalfPlane (LinePV (al^.asPoint) vl) -- right of the left boundary
                         , leftHalfPlane  (LinePV (ar^.asPoint) vr) -- left of the right boundary
                         , leftHalfPlane  (LinePV (al^.asPoint) (ar .-. al))
                         ]
  {-# INLINE intersects #-}

--------------------------------------------------------------------------------

-- -- | Helper data type to generate tests for our cone and clipped cone cover tests
-- data ConeInput' cone = ConeInput { _domain  :: Triangle (Point 2 R)
--                                  , _cone     :: cone
--                                  , _pointsIn :: [Point 2 R]
--                                  } deriving (Show,Eq,Functor,Generic)

-- type ConeInput        = ConeInput' (Cone R (Point 2 R) ())
-- type ClippedConeInput = ConeInput' (ClippedCone (Point 2 R))

-- instance ( Arbitrary cone
--          , Point 2 R `HasIntersectionWith` cone
--          ) => Arbitrary (ConeInput' cone) where
--   arbitrary = do domain <- arbitrary
--                  cone   <- arbitrary
--                  pts    <- resize 300 $ arbitraryPointInIntersection domain cone
--                  pure $ ConeInput domain cone pts
--   shrink = genericShrink

-- coneCovers :: Spec
-- coneCovers = describe "Cone Covers" $ do
--     prop "cone cover contains domain" $
--       \(ConeInput domain (cone :: Cone R (Point 2 R) ()) pts) ->
--         let corners'      = filter (`intersects` cone) (toList domain)
--             intersections = coneTriangleBoundaryIntersections cone domain
--         in ipeCounterExample (domain,cone,corners',intersections) $
--            case coverCone domain cone of
--              Nothing
--                | null pts  -> discard -- don't test with empty pts
--                | otherwise -> counterexample (show pts) $ property False
--              Just poly -> counterexample (show
--                                            (poly
--                                            )
--                                          ) $
--                           ipeCounterExample ( poly
--                                             ) $
--                           conjoin [ counterexample (show v) $ Every $ v `intersects` poly
--                                   | v <- intersections ++ corners' ++ pts
--                                   ]

--     prop "clipped cone cover contains domain" $
--       \(ConeInput domain (clippedCone :: ClippedCone (Point 2 R)) pts) ->
--         let (ClippedCone leftRay rightRay) = clippedCone
--             corners'      = filter (`intersects` clippedCone) (toList domain)
--             -- intersections = filter (`intersects` clippedCone) $
--             --                 coneTriangleBoundaryIntersections (definingCone cone) domain
--          in ipeCounterExample (domain,corners') $
--             case coverClippedCone domain leftRay rightRay of
--               Nothing
--                 | null pts  -> discard -- don't test with empty clipped cones
--                 | otherwise -> counterexample (show pts) $ property False
--               Just poly -> counterexample (show
--                                             (poly, leftRay, rightRay)
--                                           ) $
--                            ipeCounterExample ( poly
--                                              , leftRay
--                                              , rightRay
--                                              ) $
--                            conjoin [ counterexample (show v) $ Every $ v `intersects` poly
--                                    | v <- corners' ++ pts
--                                    ]


--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Brute Force Lower envelope tests" $ do
         bruteForceSpec

bruteForceSpec :: Spec
bruteForceSpec = describe "Brute force related tests" $ do
         missing
         -- verifyCellProperties -- FIXME!!
         testBarrycentric
         voronoiSpec

         modifyMaxSize (const 60) $ do
           prop "new brute force same as original" $
             \(planes :: NESet.NESet MyPlane) ->
               verticesOf (bruteForceVertices planes)
               ===
               Map.keysSet (Original.computeVertexForm planes)

           -- prop "prisms are interiorly disjoint" $
           --   \(planes :: NESet.NESet MyPlane) ->
           --     let input  = Sample (toList planes) (length planes) [] (length planes)
           --         env    = bruteForceTriangulatedEnvelope input
           --         prisms = toList $ foldMap (^.core) env
           --     in
           --       mconcat [ counterexample (show (a,b)) $ interiorlyDisjoint a b
           --               | a <- prisms, b <- prisms, a /= b
           --               ]

           --       show () === "foo"

         voronoiClosest
         prop "brute force voronoi diagram; sites contained in voronoi regions" $
             \(Input3 sites' :: Input3 (Point 2 R)) (Queries domain _) ->
               let sites = assignColors sites'
                   vd    = voronoiDiagramIn domain (toNonEmpty sites)
                   p `implies` q = not p || q
                   -- we sdhould not use the ==> in the interior;
                   -- i.e. we don't necessarily want only point sets
                   -- that all are inside the domain.
               in not (null vd) ==>
                    ipeCounterExample (domain, sites, vd) $
                    counterexample (show vd) $
                    conjoin [ (s `intersects` domain) `implies`
                              (s `intersects` cell)
                            | (s,cell) <- MonoidalMap.assocs vd
                            ]

         modifyMaxSize (const 13) $ do
           prop "brute force envelope; indeed lowest at query points" $
             \(Input3 planes :: Input3 MyPlane) (Queries domain queries) ->
               let env   = lowerEnvelopeOn domain planes
               in counterexample (show env) $
                  ipeCounterExample (queries, domain, toList env) $
                    not (null env) ==>
                      conjoin [ verifyLowestEnv (toNonEmpty planes) q env
                              | q <- toList queries
                              ]


         lowest

--------------------------------------------------------------------------------

-- | Generate at least three planes
newtype MyPlanes = MyPlanes (NESet.NESet MyPlane)
                 deriving (Show,Eq)

instance Arbitrary MyPlanes where
  arbitrary = MyPlanes <$> arbitrary `suchThat` ((>= 3) . length)

foo = QuickCheck.sample (arbitrary :: Gen (Triangle InOrExcluded (Point 2 R)))


bar = do (domain : _) <- QuickCheck.sample' (arbitrary :: Gen (Triangle InOrExcluded (Point 2 R)))
         (_ : _ : _ : _ : _ : MyPlanes planes : _) <- QuickCheck.sample' arbitrary
         let env = lowerEnvelopeOn domain planes
         print (domain,planes, env)
         print "woei"
         print $ ifoldMap (\h cell -> All $
                                -- counterexample (show (h,cell)) $
                                -- ipeCounterExample (cell, domain) $
                                verifyConvex cell
                           ) env
         print "blah"
         print env
         -- print $ ipeCounterExample env





verifyCellProperties :: Spec
verifyCellProperties = describe "verifying cell properties" $ do
  prop "cells convex" $
    \(MyPlanes planes) (!domain :: (Triangle InOrExcluded (Point 2 R))) ->
      let env = traceShow (domain,planes,env) $
                lowerEnvelopeOn (traceShowId domain) (traceShowId planes)
      in not (null env)
{-
      in not (null env) ==>
           ipeCounterExample env $
           ifoldMap (\h cell -> Every $
                                counterexample (show (h,cell)) $
                                ipeCounterExample (cell, domain) $
                                traceShow (domain,cell) $ verifyConvex cell

                    ) env
-}

voronoiClosest :: Spec
voronoiClosest = prop "brute force voronoi diagram; covers all points" $
             \(Input3 sites' :: Input3 (Point 2 R)) (Queries domain queries) ->
               let sites = assignColors sites'
                   vd = voronoiDiagramIn domain (toNonEmpty sites)
                   verifyClosest sites q vd =
                     let ss  = closestAt q vd
                         ss' = closestAt' q sites
                     in ss === ss'
               in not (null vd) ==>
                    ipeCounterExample (queries, domain, sites, vd) $
                    counterexample (show vd) $
                    conjoin [ verifyClosest sites q vd
                            | q <- toList queries
                            ]

lowest :: Spec
lowest = prop "brute force triangulated envelope; indeed lowest at query points" $
             \(MyPlanes planes) (Queries domain queries) ->
               let env = triangulatedLowerEnvelopeOn domain planes
               in if null env then trace ("discarding empty envelope " <> show planes) discard
                              else counterexample (show env) $
                  ipeCounterExample (queries, domain, toList env) $
                    not (null env) ==> conjoin [ verifyLowest (toNonEmpty planes) q env
                                               | q <- toList queries
                                               ]


{-
           prop "dummy" $
             \(planes :: NESet.NESet MyPlane) ->
               let input = Sample (toList planes) (length planes) [] (length planes)
               in show (bruteForceTriangulatedEnvelope input) === "foo"

-}
         -- runIO test

--------------------------------------------------------------------------------

type Cell = ConvexPolygon (BoundedVertex (EnvVertex R MyPlane) R MyPlane)

-- | Given the planes and a query; verify that the lower envelope is
-- correct at the given query point.
verifyLowestEnv          :: NonEmpty MyPlane -> Point 2 R
                         -> BoundedLowerEnvelope R MyPlane
                         -> Property
verifyLowestEnv hs q = counterexample (show q)
                     . allAtLowest
                     . ifoldMap findContainingCells
  where
    findContainingCells      :: MyPlane -> Cell -> [(MyPlane, Cell)]
    findContainingCells h pg
      | q `intersects` pg = [(h,pg)]
      | otherwise         = []

    allAtLowest = \case
      []   -> Every $ counterexample "No cell containing the query point!"
                    $ counterexample ("lowest should be: " <> show lowestAtQ) False
      tris -> foldMap (\(h,tri) -> Every $ counterexample (show tri) $ isLowestAtQ h) tris

    isLowestAtQ   :: MyPlane -> Every
    isLowestAtQ h = let z = evalAt q h
                    in foldMap (\h' -> Every $
                                 counterexample (show h') $
                                 counterexample (show (z,evalAt q h')) $
                                 z <= evalAt q h'
                               ) hs

    lowestAtQ = minimumBy (comparing $ evalAt q) hs






-- | Verify that the lower envelope is correct at the query point
verifyLowest          :: NonEmpty MyPlane -> Point 2 R
                      -> TriangulatedLowerEnvelope R MyPlane
                      -> Property
verifyLowest hs q = counterexample (show q)
                  . allAtLowest
                  . ifoldMap findContainingPrisms
  where
    findContainingPrisms    :: MyPlane -> NonEmpty (Prism R MyPlane)
                            -> [(MyPlane, Prism R MyPlane)]
    findContainingPrisms h = foldMap $ \tri -> ([(h, tri) | q `intersects` tri])

    allAtLowest = \case
      []   -> Every $ counterexample "No prism containing the query point!"
                    $ counterexample ("lowest should be: " <> show lowestAtQ) False
      tris -> foldMap (\(h,tri) -> Every $ counterexample (show tri) $ isLowestAtQ h) tris


    -- allPrismsCorrect   :: MyPlane -> NonEmpty (Prism R MyPlane :+ extra) -> Every
    -- allPrismsCorrect h = Every . counterexample (show h) . foldMap (prismIsCorrect h)

    -- prismIsCorrect         :: MyPlane -> Prism R MyPlane :+ extra -> Every
    -- prismIsCorrect h (tri :+ _)
    --   | q `intersects` projectPrism tri = Every $ counterexample (show tri) $ isLowestAtQ h
    --   | otherwise                       = mempty

    isLowestAtQ   :: MyPlane -> Every
    isLowestAtQ h = let z = evalAt q h
                    in foldMap (\h' -> Every $
                                 counterexample (show h') $
                                 counterexample (show (z,evalAt q h')) $
                                 z <= evalAt q h'
                               ) hs

    lowestAtQ = minimumBy (comparing $ evalAt q) hs




verticesOf :: (Plane_ plane r, Ord r, Fractional r)
           => Set (EnvVertex r plane) -> Set (Point 3 r)
verticesOf = Set.map location

-- sort . map location . toList


-- {-
-- -- | Test whether two prisms are interiorly disjoint
-- interiorlyDisjoint     :: (Plane_ plane r, Fractional r, Ord plane, Ord r)
--                        => Prism r plane -> Prism r plane -> Bool
-- interiorlyDisjoint a b = case projectPrism a `intersect` projectPrism b  of
--   Just (ActualPolygon _) -> False
--   _                      -> True

-- -}
----------------------------------------------------------------------------------
-- * Some helper utils for firuting out whether the input planes are in general position

isInGeneralPosition        :: (Foldable set, Plane_ plane r, Ord plane, Fractional r, Ord r)
                           => set plane -> Bool
isInGeneralPosition planes = and
  [ -- uniqueOn (\(Plane_ a _ _) -> a) planes
  -- , uniqueOn (\(Plane_ _ b _) -> b) planes
  -- , uniqueOn (\(Plane_ _ _ c) -> c) planes
   all (null . view extraDefiners) $ bruteForceVertices planes
  ]


uniqueOn f = snd . foldr (\x (s,b) -> let y = f x in (Set.insert y s, b && Set.notMember y s))
                         (mempty,True)

--------------------------------------------------------------------------------

colors :: [IpeColor R]
colors = cycle (NonEmpty.drop 3 basicNamedColors <> toList (namedSet myColors))

myColors :: Map.Map _ (IpeValue (RGB R))
myColors = nonRepeated allColors

mkCone                     :: Num r => apex -> Vector 2 r -> Vector 2 r -> Cone r apex ()
mkCone a incoming outgoing = Cone a (negated incoming :+ ()) (outgoing :+ ())


--------------------------------------------------------------------------------
-- * Debugging things


data Input' plane = Input' (Triangle InOrExcluded (Point 2 R))
                          (NESet.NESet plane)
                          [Point 2 R] -- possible queries
                  deriving (Show,Read)

runTest (Input' domain planes queries) = do
  print $ isInGeneralPosition planes
{-
          traverse_  print planes
          putStrLn "========================="

          traverse_ print vertices''

          putStrLn "========================="
          writeIpeFile [osp|env.ipe|]
            . addStyleSheet (createIpeStyle "myColors" myColors)
            . ipeFile . NonEmpty.fromList . fmap (fromContent . concat)
            $ [ [ drawEnv env
                , drawVertices vertices''
                , [iO $ defIO domain  &layer ?~  "domain"]
                ]
              , [ drawVertices vertices''
                , [iO $ defIO domain  &layer ?~  "domain"]
                , drawEnv env'
                ]
              ]

-}
          -- print $ intersectionVector orangePlane greenPlane

  -- where

  --   env = lowerEnvelopeOn domain planes
  --   vertices'' = bruteForceVertices planes

  --   subPlanes = NonEmpty.fromList [planes `ix'` 0, planes `ix'` 2, planes `ix'` 3]
  --   env' = lowerEnvelopeOn domain subPlanes
  --   ix' xs i = toList xs List.!! i

    -- greenPlane = planes `ix` 0
    -- orangePlane = planes `ix` 3



----------------------------------------------------------------------------------
-- * Drawing Utilities

drawVertices :: (Plane_ plane r, Fractional r, Ord plane, Ord r)
             => Set (EnvVertex r plane)
             -> [IpeObject r]
drawVertices = foldMap $ \v -> [iO $ defIO (v^.asPoint) &layer ?~  "vertices"
                               ]

drawEnv :: forall plane r.
           (Plane_ plane r, Ord plane, Ord r, Fractional r, Show r)
        => BoundedLowerEnvelope r (plane :+ IpeColor r) -> [IpeObject r]
drawEnv = ifoldMap draw'
  where
    draw' (_h :+ color) cell = [ iO $ ipeSimplePolygon cell &fill ?~ color
                                                            &layer ?~  "env"
                               ]

drawVD :: forall site r.
          (Ord site, Ord r, Fractional r, Show r)
       => BoundedVoronoiDiagram r (site :+ IpeColor r) -> [IpeObject r]
drawVD = ifoldMap draw'
  where
    draw' (h :+ color) cell = [ iO $ ipeSimplePolygon cell &fill    ?~ color
                                                           &layer   ?~  "env"
                                                           &opacity ?~ "30%"
                              ]

--------------------------------------------------------------------------------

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
                        [osp|foo_out|]


                -- the pair testcase does not satisfy the precondition;
                -- i.e. there are planes contributing to voronoi cells inside T
                -- but we are not given its halfplanes
                -- testIpe [osp|colinear.ipe|]
                --         [osp|colinear_out|]
                -- testIpe [osp|pair.ipe|]
                --         [osp|pair_out|]


                -- testIpe [osp|buggy.ipe|]
                --         [osp|buggy_out|]

testIpe            :: OsPath -> OsPath -> Spec
testIpe inFp outFp = do
    (points, domain) <- runIO $ do
        inFp' <- getDataFileName ([osp|test-with-ipe/VoronoiDiagram/|] <> inFp)
        (points' :: NonEmpty (Point 2 R :+ _))   <- NonEmpty.fromList <$> readAllFrom inFp'
        (domain' :: Triangle () (Point 2 R) :+ _):_ <- readAllFrom inFp'
        pure (points'&mapped.extra %~ fromMaybe blue . (^.stroke)
             , (domain'^.core)&sides .~ pure Excluded
             )

    let vd = voronoiDiagramIn     domain points
        -- vv = bruteForceVerticesIn domain points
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

type MyPoint = Point 2 R :+ IpeColor R

myPoints :: NonEmpty (Point 2 R :+ IpeColor R)
myPoints = NonEmpty.fromList . flip (zipWith (:+)) colors $
           [ Point2 0 0
           , Point2 10 10
           , Point2 100 20
           , Point2 20  200
           , Point2 30 40
           ]

testVD = writeIpeFile [osp|vd.ipe|]
            . addStyleSheet (createIpeStyle "myColors" myColors)
            . addStyleSheet opacitiesStyle
            . singlePageFromContent $
              [ iO $ defIO p  &stroke ?~  c
                              &layer ?~  "sites"
              | p :+ c <- toList myPoints ]
              <>
              drawVD vd
              <>
              [ iO $ defIO domain  &layer ?~  "domain" ]

  where
    vd =   voronoiDiagramIn domain myPoints
    domain = mkCCWTriangle (Point2 (-200) (-200)) (Point2 500 0) (Point2 0 500)
                 & sides @(Triangle () (Point 2 R)) .~ pure Excluded

-- voronoiSpec = describe "Voronoi diagrams again" $ do
--                 prop "closest pair shares edge" $
--                   \(sites :: NESet.NESet MyPoint) ->





-- Triangle (Point2 (-15) 80) (Point2 0 0) (Point2 0 41.88235~)
-- Cone {_apex = Point2 42.775 22.01408~, _leftBoundaryVector = Vector2 0.66666~ (-80.73418~) :+ (), _rightBoundaryVector = Vector2 (-41.79311~) 46.16666~ :+ ()}



bugI :: NonEmpty (Point 2 R)
bugI = Point2 0 0 :| [Point2 0 1,Point2 1 2]

bugDomain ::Triangle InOrExcluded (Point 2 R)
bugDomain = mkCCWTriangle (Point2 7.75 (-4.5)) (Point2 (-8.85715) 9) (Point2 7.4 (-4.42858))
            & sides @(Triangle () (Point 2 R)) .~ pure Excluded

bugX = voronoiDiagramIn bugDomain bugI



testBug = prop "testbug; brute force voronoi diagram; covers all points" $
          let sites' = NESet.fromList bugI
              domain = bugDomain
              sites = assignColors sites'
              queries = [Point2 1.5 0.5]
              vd = voronoiDiagramIn domain (toNonEmpty sites)
              verifyClosest sites q vd =
                     let ss  = closestAt q vd
                         ss' = closestAt' q sites
                     in ss === ss'
          in not (null vd) ==>
                    ipeCounterExample (queries, domain, sites, vd) $
                    counterexample (show vd) $
                    conjoin [ verifyClosest sites q vd
                            | q <- toList queries
                            ]

testBug1 = prop "testbug; brute force voronoi diagram; covers all points" $
          let sites' = NESet.fromList bugI
              domain = bugDomain
              sites = assignColors sites'
              queries = [Point2 1.5 0.5]
              vd = voronoiDiagramIn domain (toNonEmpty sites)
              verifyClosest sites q vd =
                     let ss  = closestAt q vd
                         ss' = closestAt' q sites
                     in ss === ss'
          in not (null vd) ==>
                    ipeCounterExample (queries, domain, sites, vd) $
                    counterexample (show vd) $
                    conjoin [ verifyClosest sites q vd
                            | q <- toList queries
                            ]

--------------------------------------------------------------------------------

-- bug :

missing :: Spec
missing = describe "black point does not have a region" $ do
            it "black point issue" $
              show (vd^?ix blackP) `shouldBe`
              "Just (ConvexPolygon [DomainCorner (Point2 (-2) 1) (-3),EdgeIntersection (Point2 (-0.58334~) (-0.41667~)) (-0.16667~) (Vector2 (Point2 (-1) 0) (Point2 0 (-0.5))),EdgeIntersection (Point2 0.125 1) 1.25 (Vector2 (Point2 (-1) 0) (Point2 0 (-0.5)))])"
            it "vd has two regions" $
              length vd `shouldBe` 2

            it "mirrored vd also has two regions" $ do
              length vd' `shouldBe` 2

            -- runIO $ printAsIpeSelection (draw @(Ipe R) [] (mirror tri))

            -- runIO $ printAsIpeSelection (draw @(Ipe R) [] (view core <$> halfPlanes)
            --                             <>
            --                             draw @(Ipe R) [stroke ?~ black] tri
            --                             <>
            --                             draw @(Ipe R) [stroke ?~ green] intersection
            --                             )

            -- it "intersection should be nonmpty" $
            --   show intersection `shouldBe` ""
            -- fixme: these tests are just to print debugging stuff
  where
    -- the black one does not have a voronoi region somehow
    blackP :: Point 2 R
    blackP = Point2 (-1) 0
    whiteP = Point2 0 (-0.5)
    redP = Point2 2 (-0.5)

    tri :: Triangle InOrExcluded (Point 2 R)
    tri = mkCCWTriangle (Point2 1 1) (Point2 1 (-2)) (Point2 (-2) 1)
             & sides @(Triangle () (Point 2 R))
                .~ pure Excluded

    sites = NonEmpty.fromList [blackP, whiteP, redP]
    vd    = voronoiDiagramIn tri (toNonEmpty sites)


    -- Just intersection = boundedCommonIntersection halfPlanes

    halfPlanes :: NonEmpty (HalfPlaneF (VerticalOrLineEQ R) :+ Maybe (Plane R :+ Point 2 R))
    halfPlanes = ( HalfSpace Negative ( NonVertical ( LineEQ 0 1 ) ) :+ Nothing ) :|
                 [ HalfSpace Positive ( NonVertical ( LineEQ ( -1 ) ( -1 ) ) ) :+ Nothing
                 , HalfSpace Positive ( VerticalLineThrough 1 ) :+ Nothing
                 , HalfSpace Positive ( NonVertical ( LineEQ 2 0.75 ) ) :+ Just ( Plane 0 1 0.25 :+ Point2 0 ( -0.5 ) )
                 , HalfSpace Positive ( NonVertical ( LineEQ 6 ( -3.25 ) ) ) :+ Just ( Plane ( -4 ) 1 4.25 :+ Point2 2 ( -0.5 ) )
                 ]

    mirror :: (IsTransformable g, NumType g ~ R, Dimension g ~ 2) => g -> g
    mirror = transformBy (reflectionH |.| translation (Vector2 10 0))

    vd' = voronoiDiagramIn (mirror tri) (mirror sites)

{-

  boundedCommonIntersection halfPlanes `shouldBe` blackVoronoiRegion
  where
    halfPlanes :: HalfPlaneF _
    halfPlanes = blackHalfPlanes <> intersectingHalfPlanes tri
    blackHalfPlanes = []


    blackVoronoiRegion = undefined -- some triangle


    -- input = Input3 (fromList (Point2 (-1) 0 :| [Point2 0 (-0.5),Point2 2 (-0.5)]))
    -- queries = Queries tri (q :| [])
    q = Point2 (-0.3) 0.2


-}

-- | Given a CCW Triangle t, assign the (left) halfspaces to each side, so that
-- t is the intersection of these three halfspaces.
withIntersectingHalfPlanes :: forall line triangle triangle' side point r.
                          ( Triangle_ triangle side point
                          , Point_ point 2 r
                          , Line2_ line r
                          , Num r, Ord r
                          , HasSupportingLine line
                          , HasSides triangle triangle' side (side :+ HalfPlaneF line)
                          )
                       => triangle
                       -> triangle'
withIntersectingHalfPlanes t@(Triangle_ u v w) =
    t&sides %~ zipWith (flip (:+)) (Vector3 (leftPlane u v) (leftPlane v w) (leftPlane w u))
  where
    leftPlane p q = convertBoundingLineOf . leftHalfPlane $ lineThrough p q
