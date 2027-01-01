{-# LANGUAGE UndecidableInstances #-}
--------------------------------------------------------------------------------
-- |
-- Module      :  HGeometry.LineSegment.Internal
-- Copyright   :  (C) Frank Staals
-- License     :  see the LICENSE file
-- Maintainer  :  Frank Staals
--
-- Line segment data type and some basic functions on line segments
--
--------------------------------------------------------------------------------
module HGeometry.LineSegment.Internal
  ( LineSegment(LineSegment, ClosedLineSegment, OpenLineSegment)
  , ClosedLineSegment
  , OpenLineSegment
  , EndPoint(EndPoint,OpenE,ClosedE)
  , AnEndPoint(AnEndPoint,AnOpenE,AnClosedE)
  , module HGeometry.LineSegment.Class
  , spanIn
  , EndPoint_(..)
  , asALineSegment
  , inPerpendicularSlab
  ) where


import Control.Lens
import Data.Functor.Apply qualified as Apply
import Data.Kind (Type)
import HGeometry.Box.Boxable
import HGeometry.Intersection
import HGeometry.Interval
import Data.Void
import HGeometry.Boundary
import HGeometry.Line.Class
import HGeometry.Line.PointAndVector
import HGeometry.LineSegment.Class
import HGeometry.Point
import HGeometry.Properties (NumType, Dimension)
import HGeometry.Transformation
import HGeometry.Vector
import Text.Read
import Data.Foldable1
import GHC.Generics (Generic)
import Control.DeepSeq
import Hiraffe.Graph.Class(HasVertices'(..), HasVertices(..))

-- import HGeometry.Number.Real.Rational
-- import Debug.Trace

--------------------------------------------------------------------------------

-- >>> :{
-- testseg :: ClosedLineSegment (Point 2 Double)
-- testseg = ClosedLineSegment (Point2 5.0 6.0) (Point2 10.0 10.0)
--
-- myPoint :: Point 2 Double
-- myPoint = interpolate 0.5 testseg
-- :}



-- testI :: ClosedInterval (Point 2 Double)
-- testI = ClosedInterval (Point2 5.0 6.0) (Point2 10.0 10.0)






-- | Data type representing intervals
type LineSegment :: (Type -> Type) -> Type -> Type
newtype LineSegment endPoint point = MkLineSegment (Interval endPoint point)
              deriving (Generic)
              deriving newtype (NFData)

-- | A type representing Closed LineSegments
type ClosedLineSegment point = LineSegment (EndPoint Closed) point

-- | A type representing Open LineSegments
type OpenLineSegment point   = LineSegment (EndPoint Open) point

-- | Construct a line Segment
pattern LineSegment     :: endPoint point -> endPoint point -> LineSegment endPoint point
pattern LineSegment p q = MkLineSegment (Interval p q)
{-# COMPLETE LineSegment #-}

-- | Construct a closed interval
pattern ClosedLineSegment     :: point -> point -> ClosedLineSegment point
pattern ClosedLineSegment s t = LineSegment (ClosedE s) (ClosedE t)
{-# COMPLETE ClosedLineSegment #-}

-- | Construct an open ended interval
pattern OpenLineSegment     :: point -> point -> OpenLineSegment point
pattern OpenLineSegment s t = LineSegment (OpenE s) (OpenE t)
{-# COMPLETE OpenLineSegment #-}

type instance NumType   (LineSegment endPoint point) = NumType point
type instance Dimension (LineSegment endPoint point) = Dimension point

deriving instance (Eq (endPoint point)
                  ) => Eq (LineSegment endPoint point)
deriving instance (Ord (endPoint point)
                  ) => Ord (LineSegment endPoint point)


instance Foldable endPoint => Foldable (LineSegment endPoint) where
  foldMap f (LineSegment s t) = foldMap f s <> foldMap f t

instance Functor endPoint => Functor (LineSegment endPoint) where
  fmap f (LineSegment s t) = LineSegment (fmap f s) (fmap f t)

instance Traversable endPoint => Traversable (LineSegment endPoint) where
  traverse f (LineSegment s t) = LineSegment <$> traverse f s <*> traverse f t

instance Foldable1 endPoint => Foldable1 (LineSegment endPoint) where
  foldMap1 f (LineSegment s t) = foldMap1 f s <> foldMap1 f t

instance Traversable1 endPoint => Traversable1 (LineSegment endPoint) where
  traverse1 f (LineSegment s t) = LineSegment <$> traverse1 f s Apply.<.> traverse1 f t



-- | Lens to get the underlying interval
_LineSegmentInterval :: Iso (LineSegment endPoint point) (LineSegment endPoint' point')
                            (Interval endPoint point)    (Interval    endPoint' point')
_LineSegmentInterval = iso (\(MkLineSegment i) -> i) MkLineSegment

instance ( IxValue (endPoint point) ~ point
         , EndPoint_ (endPoint point)
         ) => HasStart (LineSegment endPoint point) point where
  start = _LineSegmentInterval.start

instance ( IxValue (endPoint point) ~ point
         ) => HasStartPoint (LineSegment endPoint point) (endPoint point) where
  startPoint = _LineSegmentInterval.startPoint


instance ( IxValue (endPoint point) ~ point
         , EndPoint_ (endPoint point)
         ) => HasEnd (LineSegment endPoint point) point where
  end = _LineSegmentInterval.end

instance ( IxValue (endPoint point) ~ point
         ) => HasEndPoint (LineSegment endPoint point) (endPoint point) where
  endPoint = _LineSegmentInterval.endPoint

type instance StartPointOf (LineSegment endPoint point) = endPoint point
type instance EndPointOf   (LineSegment endPoint point) = endPoint point

instance ( IxValue (endPoint point) ~ point
         , EndPoint_ (endPoint point)
         ) => IntervalLike_ (LineSegment endPoint point) point where

instance ( IxValue (endPoint point) ~ point
         , EndPoint_ (endPoint point)
         , Point_ point (Dimension point) (NumType point)
         ) => LineSegment_ (LineSegment endPoint point) point where

instance ( IxValue (endPoint point) ~ point
         , EndPoint_ (endPoint point)
         , Point_ point (Dimension point) (NumType point)
         ) => ConstructableLineSegment_ (LineSegment endPoint point) point where
  uncheckedLineSegment s t = LineSegment (mkEndPoint s) (mkEndPoint t)

instance ( Point_ point (Dimension point) (NumType point)
         ) => ClosedLineSegment_ (ClosedLineSegment point) point where

instance ( Point_ point (Dimension point) (NumType point)
         ) => OpenLineSegment_ (OpenLineSegment point) point where

instance ( Traversable1 endPoint
         , Dimension point ~ Dimension point'
         , Point_ point  (Dimension point) (NumType point)
         , Point_ point' (Dimension point) (NumType point')
         ) => HasPoints (LineSegment endPoint point) (LineSegment endPoint point')
                        point                        point' where
  allPoints f (LineSegment s t) = Apply.liftF2 LineSegment (traverse1 f s) (traverse1 f t)


-- foo     :: ( Eq r
--          , Additive_ (VectorFamily' d r)
--          , IxValue (VectorFamily' d r) ~ r
--          , HasComponents (VectorFamily' d Bool) Bool
--          ) => Vector d r -> Vector d r -> Bool




instance ( Traversable1 endPoint
         , Point_ point d r
         , d ~ Dimension point, r ~  NumType point
         , Ord r
         , Ord (Vector d r)
         ) => IsBoxable (LineSegment endPoint point)


-- deriving instance (Show (Interval endPoint point)) => Show (LineSegment endPoint point)

instance {-# OVERLAPPABLE #-}
         ( Show (endPoint point)
         -- , OptCVector_ 2 (endPoint point)
         ) => Show (LineSegment endPoint point) where
  showsPrec k (LineSegment s t) = showParen (k > appPrec) $
                                    showString "LineSegment "
                                    . showsPrec (appPrec+1) s
                                    . showChar ' '
                                    . showsPrec (appPrec+1) t

instance {-# OVERLAPPING #-}
         ( Show point
         -- , OptCVector_ 2 point
         ) => Show (ClosedLineSegment point) where
  showsPrec k (ClosedLineSegment s t) = showParen (k > appPrec) $
                                    showString "ClosedLineSegment "
                                    . showsPrec (appPrec+1) s
                                    . showChar ' '
                                    . showsPrec (appPrec+1) t

appPrec :: Int
appPrec = 10

instance ( Read (endPoint point) --, OptCVector_ 2 (endPoint point))
         ) => Read (LineSegment endPoint point) where
  readPrec = parens (prec appPrec $ do
                          Ident "LineSegment" <- lexP
                          p <- step readPrec
                          q <- step readPrec
                          return (LineSegment p q))

instance {-# OVERLAPPING #-}
         (Read point -- , OptCVector_ 2 point)
         ) => Read (ClosedLineSegment point) where
  readPrec = parens (prec appPrec $ do
                          Ident "ClosedLineSegment" <- lexP
                          p <- step readPrec
                          q <- step readPrec
                          return (ClosedLineSegment p q))


-- type instance VectorFamily d (LineSegment endPoint point) =
--   WrapVector d (Interval endPoint point) (LineSegment endPoint point)



instance ( Point_ point d r
         , Has_ Metric_ d r
         , EndPoint_ (endPoint point)
         , IxValue (endPoint point) ~ point
         , Num r
         ) => HasSupportingLine (LineSegment endPoint point) where
  supportingLine seg = lineThrough @(LinePV d r) @point
                                   (seg^.start) (seg^.end)
  {-# INLINE supportingLine #-}

instance ( Fractional r, Ord r
         , HasSquaredEuclideanDistance point
         , Point_ point d r
         ) => HasSquaredEuclideanDistance (ClosedLineSegment point) where
  pointClosestToWithDistance q seg@(ClosedLineSegment a b)
      | m `intersects` seg = z
      | otherwise          = minOn snd (pointClosestToWithDistance q a)
                                       (pointClosestToWithDistance q b)
    where
      z       :: (Point d r, r)
      z@(m,_) = pointClosestToWithDistance q (supportingLine seg)

      minOn       :: Ord b => (a -> b) -> a -> a -> a
      minOn f x y = if f x <= f y then x else y

-- type Intersection (Point d r) (ClosedLineSegment point)

instance ( HasOnSegment (LineSegment endPoint point) d
         , Point_ point d r
         , Fractional r, Ord r
         ) => Point d r `HasIntersectionWith` LineSegment endPoint point where
  -- >>> test `intersects` testseg
  -- True
  intersects q s = onSegment q s /= StrictlyOutside

instance {-# OVERLAPPING #-}
         ( HasOnSegment (LineSegment endPoint point) 2
         , Point_ point 2 r
         , Num r, Ord r
         , IxValue (endPoint point) ~ point, EndPoint_ (endPoint point)
         ) => Point 2 r `HasIntersectionWith` LineSegment endPoint point where
  -- >>> test `intersects` testseg
  -- True
  intersects q s = onSegment2 q s /= StrictlyOutside

-- | Implementation of OnSegment for 2 dimensional segments that only uses Ord and Num r
-- constraints.
--
onSegment2                          :: ( Point_ point 2 r, Point_ point' 2 r, Ord r, Num r
                                       , LineSegment_ lineSegment point')
                                    => point -> lineSegment
                                    -> PointLocationResultWith Void StartOrEnd
onSegment2 q seg@(LineSegment_ s t) = case inPerpendicularSlab q seg of
    StrictlyOutside      -> StrictlyOutside
    StrictlyInside
      | onLine q supLine -> StrictlyInside
      | otherwise        -> StrictlyOutside
    OnBoundaryEdge side
      | onLine q supLine -> OnBoundaryVertex side
      | otherwise        -> StrictlyOutside
  where
    supLine = LinePV (s^.asPoint) (t .-. s)
  -- note: we test whether we are in the slab first; since that involves less precision
  -- and thus tends to be faster (in case there is no intersection)

-- | Test if the given query point q lies in the slab perpendicular to
-- the given line segment
inPerpendicularSlab                          :: ( Point_ point 2 r, Point_ point' 2 r, Ord r, Num r
                                                , LineSegment_ lineSegment point'
                                                )
                                             => point -> lineSegment
                                             -> PointLocationResultWith StartOrEnd Void
inPerpendicularSlab q seg@(LineSegment_ s t) = case onSide q l of
    RightSide -> StrictlyOutside
    LeftSide  -> maybeInterior
    OnLine    -> case seg^.startPoint.to endPointType of
                   Closed -> case maybeInterior of
                               StrictlyOutside  -> StrictlyOutside
                               StrictlyInside   -> OnBoundaryEdge Start
                               OnBoundaryEdge _ -> OnBoundaryEdge Start
                               -- if the segment is zero length and we are both on
                               -- the start and on the edge, then I guess we report
                               -- that we are on the start of the segment.
                   Open   -> StrictlyOutside
    -- We test the OnLine case last on purpose, as this requires higher precision.
  where
    -- if we already know we are not on the wrong side w.r.t the starting point:
    maybeInterior = case onSide q r of
      LeftSide  -> StrictlyOutside
      RightSide -> StrictlyInside
      OnLine    -> case seg^.endPoint.to endPointType of
                     Closed -> OnBoundaryEdge End
                     Open   -> StrictlyOutside

    supLine = LinePV (s^.asPoint) (t .-. s)
    l = perpendicularTo supLine
    r = perpendicularTo $ LinePV (t^.asPoint) (t .-. s)







instance {-# OVERLAPPING #-} ( Point_ point 2 r, Num r
         ) => HasOnSegment (ClosedLineSegment point) 2 where
  onSegment = onSegment2
instance {-# OVERLAPPING #-} ( Point_ point 2 r, Num r
         ) => HasOnSegment (OpenLineSegment point) 2 where
  onSegment = onSegment2
instance {-# OVERLAPPING #-} ( Point_ point 2 r, Num r
         ) => HasOnSegment (LineSegment AnEndPoint point) 2 where
  onSegment = onSegment2

instance ( Point_ point d r, Fractional r) => HasOnSegment (ClosedLineSegment point) d where
  onSegment = onClosedSegmentD

instance ( Point_ point d r, Fractional r) => HasOnSegment (OpenLineSegment point) d where
  onSegment = onOpenSegmentD

instance ( Point_ point d r, Fractional r) => HasOnSegment (LineSegment AnEndPoint point) d where
  onSegment = onSegmentD

-- | Implementation of onSegment for d-dimensional segments. The function should
onSegmentDWith                           :: ( Point_ point d r
                                            , Point_ point' d r
                                            , LineSegment_ lineSegment point'
                                            , Fractional r, Eq r
                                            )
                                         => (r -> PointLocationResultWith Void startOrEnd)
                                         -> point -> lineSegment
                                         -> PointLocationResultWith Void startOrEnd
onSegmentDWith f (view asPoint -> q) seg = maybe StrictlyOutside f mLambda
  where
    mLambda = (q .-. (seg^.start.asPoint)) `scalarMultiple` ((seg^.end) .-. (seg^.start))

onClosedSegmentD :: ( Point_ point d r, Point_ point' d r, Fractional r, Ord r
                    , ClosedLineSegment_ lineSegment point'
                    ) => point -> lineSegment -> PointLocationResultWith Void StartOrEnd
onClosedSegmentD = onSegmentDWith $ \lambda -> case 0 `compare` lambda of
    GT -> StrictlyOutside
    LT -> case lambda `compare` 1 of
      LT -> StrictlyInside
      GT -> StrictlyOutside
      EQ -> OnBoundaryVertex End
    EQ -> OnBoundaryVertex Start

onOpenSegmentD :: ( Point_ point d r, Point_ point' d r, Fractional r, Ord r
                  , OpenLineSegment_ lineSegment point'
                  ) => point -> lineSegment -> PointLocationResultWith Void StartOrEnd
onOpenSegmentD = onSegmentDWith $ \lambda -> if 0 < lambda && lambda < 1
                                             then StrictlyInside else StrictlyOutside

onSegmentD      :: ( Point_ point d r, Point_ point' d r, Fractional r, Ord r
                   ) => point -> LineSegment AnEndPoint point'
                  -> PointLocationResultWith Void StartOrEnd
onSegmentD q seg = onSegmentDWith f q seg
  where
    f lambda = case 0 `compare` lambda of
                 GT -> StrictlyOutside
                 LT -> case lambda `compare` 1 of
                   LT -> StrictlyInside
                   GT -> StrictlyOutside
                   EQ -> case seg^.endPoint.to endPointType of
                           Closed -> OnBoundaryVertex End
                           Open   -> StrictlyOutside
                 EQ -> case seg^.startPoint.to endPointType of
                         Closed -> OnBoundaryVertex Start
                         Open   -> StrictlyOutside

instance ( Point_ point d r
         , IxValue (endPoint point) ~ point
         , EndPoint_ (endPoint point)
         , IsTransformable point
         ) => IsTransformable (LineSegment endPoint point) where
  transformBy t s = s&start %~ transformBy t
                     &end   %~ transformBy t

instance ( IxValue (endPoint vertex) ~ vertex, EndPoint_ (endPoint vertex)
         ) => HasVertices' (LineSegment endPoint vertex) where
  type Vertex   (LineSegment endPoint vertex) = vertex
  type VertexIx (LineSegment endPoint vertex) = StartOrEnd
  vertexAt = \case
    Start -> \paFa -> start (indexed paFa Start)
    End   -> \paFa -> end   (indexed paFa End)
  {-# INLINE vertexAt #-}
  numVertices = const 2

instance ( Traversable1 endPoint, EndPoint_ (endPoint v)
         , IxValue (endPoint v) ~ v
         )
           => HasVertices (LineSegment endPoint v) (LineSegment endPoint v') where
  vertices = conjoined traverse1 (itrav.indexed)
    where
      itrav f (LineSegment s t) =
        LineSegment <$> traverse1 (f Start) s Apply.<.> traverse1 (f End) t
  {-# INLINE vertices #-}




  -- traverse1' f xs =
  --     -- Get the length of the vector in /O(1)/ time
  --     let !n = G.length xs
  --     -- Use fromListN to be more efficient in construction of resulting vector
  --     -- Also behaves better with compact regions, preventing runtime exceptions
  --     in  Data.Vector.fromListN n Applicative.<$> Traversable.traverse f (toList xs<)


-- type R = RealNumber 5

-- intersects2 :: Point 2 R -> ClosedLineSegment (Point 2 R) -> Bool
-- intersects2 = intersects

-- testseg1 :: ClosedLineSegment (Point 2 R)
-- testseg1 = ClosedLineSegment (Point2 5.0 6.0) (Point2 10.0 10.0)

-- myPoint :: Point 2 R
-- myPoint = Point2 11 11


--------------------------------------------------------------------------------

-- | Computes the span of the interval in the given direction. Note that the returned
-- interval is a proper interval, i.e. with the start smaller than the end.
--
-- >>> spanIn xCoord (ClosedLineSegment (Point2 5 (10 :: Int)) (Point2 20 0))
-- Interval (AnEndPoint Closed 5) (AnEndPoint Closed 20)
-- >>> spanIn yCoord (ClosedLineSegment (Point2 5 (10 :: Int)) (Point2 20 0))
-- Interval (AnEndPoint Closed 0) (AnEndPoint Closed 10)
spanIn             :: ( Point_ point d r, Ord r
                      , IxValue (endPoint point) ~ point
                      -- , EndPoint_ (endPoint r)
                      , EndPoint_ (endPoint point)
                      )
                   => Getter point r
                   -> LineSegment endPoint point
                   -> Interval AnEndPoint r
spanIn coord'' seg = case (i^.start) `compare` (i^.end) of
                       LT -> i
                       EQ -> Interval (AnClosedE (s^._endPoint)) (AnClosedE (e^._endPoint))
                       GT -> Interval e s
  where
    i@(Interval s e) = view coord'' <$> seg^._LineSegmentInterval.to asAnInterval


-- | convert into an LineSegment whose endpoints are explicitly tagged.
asALineSegment   :: LineSegment_ segment point => segment -> LineSegment AnEndPoint point
asALineSegment e = LineSegment (asAnEndPoint $ e^.startPoint) (asAnEndPoint $ e^.endPoint)
