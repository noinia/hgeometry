{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UndecidableInstances #-}
module Triangle.InTriangleSpec where
  -- ( spec
  -- ) where

import Data.Foldable1
import           System.OsPath
import           Control.Lens
import           Data.Foldable
import           Data.Maybe
import           HGeometry.Triangle.VertexOnly
import           HGeometry.Polygon
import           HGeometry.Point
import           HGeometry.Line
import           HGeometry.Vector
import           HGeometry.HalfSpace
import           HGeometry.Boundary
import           HGeometry.LineSegment
import           HGeometry.Ext
-- import           HGeometry.PlaneGraph.Class
-- import           Hiraffe.PlanarGraph.Class
-- import           Hiraffe.Graph.Class
import           HGeometry.Instances()
import           HGeometry.Intersection
import           Test.Hspec
import qualified Data.List.NonEmpty as NonEmpty
import           Data.List.NonEmpty (NonEmpty(..))
import           Golden
import           Ipe
import           R
import           Data.Text (Text)
import           Test.Hspec.QuickCheck
import           Test.QuickCheck

--------------------------------------------------------------------------------

-- | A Counterclockwise triangle
newtype CCWTriangle point = CCWTriangle (Triangle point)
        deriving (Show,Read,Eq,Ord,Functor,Foldable)

instance (Arbitrary point, Point_ point 2 r, Eq point, Ord r, Num r
         ) => Arbitrary (CCWTriangle point) where
  arbitrary = CCWTriangle . toCounterClockwiseTriangle <$> arbitrary




spec :: Spec
spec = describe "inTriangle tests" $ do
         ipeTest [osp|pointInTriangle.ipe|]
         prop "inTriangle consistent with inTriangleSimple" $
           \(q :: Point 2 R) (tri :: Triangle (Point 2 R)) ->
             case inTriangleSimple q tri of
               Inside     -> inTriangle q tri == StrictlyInside
               Outside    -> inTriangle q tri == StrictlyOutside
               OnBoundary -> case inTriangle q tri of
                 OnBoundaryVertex _ -> True
                 OnBoundaryEdge _   -> True
                 _                  -> False

         prop "inTriangle onVertex correct positive " $
           \(tri :: Triangle (Point 2 R)) ->
             ifoldMapOf vertices (\i v -> Every $ counterexample (show (i,v)) $
               inTriangle v tri === OnBoundaryVertex i)  tri

         prop "inTriangle onEdge correct " $
           \(i :: Int) (lambda :: R) (tri :: Triangle (Point 2 R)) ->
             let seg = getEdge tri (i `mod` 3)
                 q   = interpolate lambda seg
                 res = inTriangle q tri
             in counterexample (show q) $ counterexample (show res) $
             case res of
                  OnBoundaryEdge j   -> i `mod` 3 == j && 0 < lambda && lambda < 1
                  OnBoundaryVertex _ -> lambda == 0 || lambda == 1
                  StrictlyOutside    -> lambda < 0 || lambda > 1
                  StrictlyInside     -> False

         prop "inTriangle consistent with inPolygon" $
           \(q :: Point 2 R) (CCWTriangle (tri :: Triangle (Point 2 R))) ->
             inTriangle q tri
             ===
             (q `inPolygon` fromJust (fromPoints tri :: Maybe (SimplePolygon _)))

         prop "inTriangle consistent with intersects" $
           \(q :: Point 2 R) (tri :: Triangle (Point 2 R)) ->
             case inTriangle q tri of
               StrictlyOutside -> not $ q `intersects` tri
               _               -> q `intersects` tri

         prop "inHalfSpace consistent with intersects (LinePV)" $
           \(q :: Point 2 R) (h :: HalfPlaneF (LinePV 2 R)) ->
             case inHalfSpace q h of
               Outside -> not $ q `intersects` h
               _       -> q `intersects` h
         prop "inHalfSpace consistent with intersects (LineEQ)" $
           \(q :: Point 2 R) (h :: HalfPlaneF (LineEQ R)) ->
             case inHalfSpace q h of
               Outside -> not $ q `intersects` h
               _       -> q `intersects` h

         prop "inHalfSpace consistent with intersects (GeneralLine)" $
           \(q :: Point 2 R) (h :: HalfPlaneF (VerticalOrLineEQ R)) ->
             case inHalfSpace q h of
               Outside -> not $ q `intersects` h
               _       -> q `intersects` h


ipeTest inFp = do
  (points, triangles) <- runIO $ do
        inFp' <- getDataFileName ([osp|test-with-ipe/Triangle/|] <> inFp)
        (points' :: NonEmpty (IpeSymbol R :+ _))  <- NonEmpty.fromList <$> readAllFrom inFp'
        (domains' :: NonEmpty (Triangle (Point 2 R) :+ _)) <- NonEmpty.fromList <$> readAllFrom inFp'
        pure (points',domains')

  for_ triangles $ \(tri :+ triAts) -> do
    for_ points $ \(p :+ pAts) ->
      it ("inTriangle: " <> show tri <> ", " <> show (p^.symbolPoint)) $
        inTriangle (p^.symbolPoint) tri `shouldSatisfy` answer (triAts^.stroke)
                                                               (pAts^.stroke)
                                                               (p^.symbolName)

answer                :: (Eq edge, Eq v)
                      => Maybe (IpeColor R) -> Maybe (IpeColor R) -> Text
                      -> PointLocationResultWith edge v -> Bool
answer triCol ptCol sym ans
  | triCol == ptCol && sym == "mark/disk(sx)" = StrictlyInside == ans
  | triCol == ptCol && sym == "mark/box(sx)"  = case ans of
                                                  OnBoundaryVertex _ -> True
                                                  OnBoundaryEdge   _ -> True
                                                  _                  -> False
  | otherwise                                 = StrictlyOutside == ans


--------------------------------------------------------------------------------

-- | Test where the query point lies with respect to the triangle
inTriangleSimple   :: forall point triangle side corner r.
                     ( Point_ corner 2 r
                     , Point_ point 2 r, Ord r, Num r, Triangle_ triangle side corner)
                   => point -> triangle -> PointLocationResult
inTriangleSimple q = foldMap1 (q `inHalfSpace`) . intersectingHalfPlanes @(LinePV 2 r)


{-
instance HasOuterFace (Triangle corner) where

instance HasDarts' (Triangle corner)  where
  type DartIx (Triangle corner) = Int
  type Dart   (Triangle corner) = ()
  dartAt i = _
  numDarts _ = 6

instance HasDarts (Triangle corner)  (Triangle corner)  where
  darts = undefined

instance DiGraph_ (Triangle corner) where

instance BidirGraph_ (Triangle corner) where
instance Graph_ (Triangle corner) where
instance PlanarGraph_ (Triangle corner) where
instance HasFaces' (Triangle corner)  where
  type FaceIx (Triangle corner) = Bool -- InsideOrOutside
  type Face   (Triangle corner) = ()
  faceAt b = \case
    False -> undefined
    True ->  undefined
  numFaces _ = 2

instance HasFaces (Triangle corner)  (Triangle corner)  where
instance Point_ corner 2 r => PlaneGraph_ (Triangle corner) corner where

-}


getEdge (Triangle_ a b c) = \case
  0 -> ClosedLineSegment a b
  1 -> ClosedLineSegment b c
  2 -> ClosedLineSegment c a
  _ -> error "absurd"


bug :: Triangle (Point 2 R)
bug = Triangle (Point2 0 0.5) (Point2 0 0) (Point2 4 0)

bug' = (Point2 0 0.45 `inHalfSpace`) <$> intersectingHalfPlanes @(LinePV 2 R) bug


myPolygon :: SimplePolygon (Point 2 R)
Just myPolygon = fromPoints myTri
myTri = Triangle (Point2 (-2) 1) (Point2 1 2) (Point2 0 0)

-- fromPoints [ origin
--                            , Point2 160 0
--                            , Point2 144 80
--                            , Point2 64 112
--                            , Point2 64 64
--                            , Point2 0 64
--                            ]



foo = myPolygon^..outerBoundaryWithNeighbours.withIndex


--          3
--          0.1

--          Point2 0 0.45
--          OnBoundaryEdge 0
