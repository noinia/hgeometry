module HGeometry.Plane.Randomized2
  ( verticesIn
  , lowerEnvelopeOn'
  ) where

import           Data.Ord(comparing)
import           Witherable
import           Data.Foldable hiding (minimumBy, maximumBy)
import           Data.Foldable1 hiding (minimumBy, maximumBy)
import Data.Maybe(maybeToList)
import           HGeometry.Triangle
import           HGeometry.Plane
import           HGeometry.Ext
import           HGeometry.Kernel
import           HGeometry.Polygon
import           Data.Set (Set)
import qualified Data.Set as Set
import           Data.Set.NonEmpty (NESet, pattern IsNonEmpty, pattern IsEmpty)
import qualified Data.Set.NonEmpty as NESet
import           System.Random
import           Control.Lens hiding (Prism, Prism',prism)
import           Data.List.NonEmpty (NonEmpty(..))
import           HGeometry.Plane.BruteForce
import           HGeometry.Plane.Sample
import           Prelude hiding (filter)
import           Data.Map.Monoidal (MonoidalMap)
import qualified Data.Map.Monoidal as Map
import           Data.Semigroup
import           HGeometry.Plane.LowerEnvelope.Connected.Primitives(intersectionPoint)
import           HGeometry.Combinatorial.Util


import           System.IO.Unsafe (unsafePerformIO)
import           Debug.Trace
import           Ipe hiding (depth)
import           Ipe.Draw
import           Ipe.Color

--------------------------------------------------------------------------------

-- | Given a domain and a set of planes; computes for each plane the region at which it is
-- lowest.
--
-- The union of these regions covers the domain.
--
-- pre: - The domain contains all vertices of the lower envelope diagram.
--      - The lower envelope has at least one vertex
--
lowerEnvelopeOn'            :: ( Plane_ plane r, Ord plane, Ord r, Fractional r
                              , Foldable1 set, RandomGen gen
                              , Show plane, Show r, IpeWriteText r
                              )
                           => gen -> Triangle InOrExcluded (Point 2 r) -> set plane
                           -> BoundedLowerEnvelope r plane
lowerEnvelopeOn' gen domain = fromVertices domain . verticesIn 0 gen domain
                            . foldMap1 NESet.singleton

-- | Randomized algorithm to compute the vertices of the lower
-- | envelope in the given triangular domain.
--
-- We return a vertex v iff:
-- - it lies strictly inside the domain, or
-- - in the interior of an edge bounding the top-side of the domain. (i.e. in the interior of an edge pq for which the domain is locally below or right of the edge).
--
-- This makes sure that if we have some existing triangulation, we only report a
-- vertex once.
verticesIn               :: forall gen plane corner r.
                            ( Plane_ plane r, Ord r, Fractional r
                            , RandomGen gen
                            , Ord plane
                            , Point_ corner 2 r

                            , Show r, Show plane, Show corner, IpeWriteText r
                            )
                         => Int -- TODO: remove
                         -> gen
                         -> Triangle InOrExcluded corner
                         -> NESet plane
                         -> Set (EnvVertex r plane)
verticesIn depth gen0 domain hs
  -- | traceShow ("verticesIn",depth, n,domain, hs) False = undefined
  | n <= n0   = bruteForceVerticesIn domain hs
  | otherwise = lowerEnv $ sampleSubset gen0 r n hs
 where
   n = length hs
   -- r = n^{1/4}
   r = n0 `max` (ceiling . sqrt . sqrt $ fromIntegral n)

   lowerEnv                           :: (Sample NESet plane, gen) -> Set (EnvVertex r plane)
   lowerEnv (Sample rs _ rest _, gen) = foldMap report vs
                                     <> ifoldMap (foldMap . recurse) env
                                     -- TODO: pass the gens
     where
       -- | The envelope; in which each vertex is tagged with whether it lies in the domain
       -- and its conflict list
       env :: TriangulatedLowerEnvelope'' r plane
       env = -- debugDraw ("env " <> show depth) $
             triangulate . withExtraConflictLists domain rest <$> fromVertices domain vs

       -- | Compute the vertices of the sample using a brute force manner
       vs = Set.mapMonotonic mkVertex $ bruteForceVertices rs
         -- note: we will just tag the vertex with additional info; so mkVertex is monotonic

       -- | Test if we should report some vertex  from the sample
       report (v :+ (inside', cl)) = if inside' && null cl then Set.singleton v else mempty

       -- | We recurse on every prism
       recurse        :: plane
                      -> Prism'' r plane
                      -> Set (EnvVertex r plane)
       recurse h cell = case conflictListOf cell of
                          IsEmpty       -> mempty
                          IsNonEmpty cl ->
                                     verticesIn (depth+1) gen cell' $
                                       -- $ traceShowWith ("recurse with", h, cell', "->",) $
                                         (definers' h cell <> cl)
                                        -- FIXME: we can just use: 'cell' rather than cell'
         where cell' = (^.asPoint) <$> cell


       -- | Tag the vertex with whether it lies in the closure of the
       -- | domain, and its conflict list
       mkVertex   :: EnvVertex r plane -> EnvVertex r plane :+ (Bool, Set plane)
       mkVertex v = v :+ ( v `inDomain` domain
                         , computeConflictList v
                         )

       computeConflictList v = let v' = location v
                               in Set.filter (\h -> verticalSideTest v' h == PointAboveHyperPlane) rest
       -- TODO: this should use the batched point loc, but whatever.


-- Every vertex is tagged with whether it lies in the domain, and its conflict list.
type V r plane = BoundedVertex (EnvVertex r plane) r plane :+ (Bool, Set plane)

type Prism'' r plane = Triangle InOrExcluded (V r plane)


tagOpposites :: (Triangle_ triangle side corner) => triangle
             -> Vector 3 (Vector 2 corner, corner)
tagOpposites (Triangle_ u v w) = Vector3 (Vector2 u v, w)
                                         (Vector2 v w, u)
                                         (Vector2 w u, v)



-- | A more sloppy version of definers that just incldues all planes
-- | that appear at vertices as well.
definers'         :: forall plane r. (Ord plane, Plane_ plane r, Ord r, Fractional r
                    , Show plane, Show r
                    ) => plane -> Prism'' r plane -> NESet.NESet plane
definers' h prism =  NESet.insertSet h $ foldMap perSide prism
  where
    perSide = \case
      (EdgeIntersection _ _ vs :+ _) -> foldMap Set.singleton vs
      (ProperVertex v :+ _)          -> foldMap Set.singleton v
      _                              -> mempty



-- | Given the plane h bounding the prism from above, computes the *at
-- most four* definers of the prism. i.e. the planes that contribute
-- to the definition of the prism. That will be the plane h that
-- defiens the top of the prism, as well as one plane per side.
definers         :: forall plane r. (Ord plane, Plane_ plane r, Ord r, Fractional r
                    , Show plane, Show r
                    ) => plane -> Prism'' r plane -> NESet.NESet plane
definers h prism = traceShowWith ("definers",h,prism,"->",) $
         NESet.insertSet h $ edgeIntersections `Set.union` commonPropers
  where
    edgeIntersections = flip foldMap prism $ \case
      (EdgeIntersection _ _ vs :+ _) -> foldMap Set.singleton vs
      _                              -> mempty

    commonPropers = foldMap perSide (tagOpposites prism)
    -- for each side, return the at most one plane that defines/intersects on this side
    -- (and is lowest above the other/third corner of the prism.)
    perSide (Vector2 u v, w) = lowestAt (w^.core.location2) (defs u `Set.intersection` defs v)
    -- computes the defining planes at a given vertex.
    defs (v' :+ _) = case v' of
      ProperVertex v          -> Set.delete h $ foldMap Set.singleton v
      EdgeIntersection _ _ vs -> Set.delete h $ foldMap Set.singleton vs
      DomainCorner _ _        -> mempty

    -- given a set of planes and a point q, retain only the lowest plane above q
    -- we will return at most one usch a plane.
    lowestAt   :: Point 2 r -> Set.Set plane -> Set.Set plane
    lowestAt q = foldMap Set.singleton . minimumOn (evalAt q)


-- ok; the remaining issue is that there may be a domain corner that was an
-- edge intersection before (and thus had some definer). We forget about its definers.

-- if we now have a proper vertex with some defining plane h', this plane h' may
-- also have been a definer at the intersection. However, we've forgotten about that.
-- (and thus it actually occurs twice; but we don't know that anymore.)



-- | Given a function and a collection, compute the minimum element in
-- the collection according to the projection function.
minimumOn   :: (Ord b, Foldable f) => (a -> b) -> f a -> Maybe a
minimumOn f = minimumByOf folded (comparing f)

-- type BoundedLowerEnvelope'' r plane =
--   MonoidalMap plane (ConvexPolygon (V r plane))

-- | Triangulated lower envelope; with conflict lists
type TriangulatedLowerEnvelope'' r plane =
  MonoidalMap plane (NonEmpty (Prism'' r plane))


data Edge'' r plane = Edge'' (Vector 2 plane) (V r plane) (V r plane)

-- TODO: define this
-- edgesOf :: TriangulatedLowerEnvelope'' r plane -> NonEmpty (Edge'' plane)
-- edgesOf = ifoldMap (\h -> foldMap (\prism ->
--                    )

-- Edge'' (Vector2 h _)
--                    )


--------------------------------------------------------------------------------



-- | Given the pair of planes h1 h2 that define an edge e, and its two
-- endpoints u and v (together with) their conflict lists. Compute the at most
-- two vertices of the lower envelope on the interior of e.
--
-- Note that the third plane h3 defining such a vertex must be in the conflict list of
-- of exactly one of the two endpoints u and v.
--
-- if there is a plane h' that appears in both conflict lists then there are no vertices
-- on the edge.
verticesOnEdge :: (Plane_ plane r, Ord r, Fractional r, Ord plane)
               => Vector 2 plane -> V r plane -> V r plane -> Set (EnvVertex r plane)
verticesOnEdge (Vector2 h1 h2) (u :+ (_,clU)) (v :+ (_,clV))
    | null (clU `Set.intersection` clV) = case (mu',mv') of
        (Nothing,Nothing)  -> mempty
        (Nothing, Just v') -> onSeg v'
        (Just u', Nothing) -> onSeg u'
        (Just u', Just v') -> case u' `cmp` v' of
          GT -> mempty
          LT -> onSeg u' <> onSeg v'
          EQ -> let h4 = v'^.core
                in Set.mapMonotonic (over extraDefiners (h4:)) $ onSeg u'
                 -- single vertex where all four intersect; so add h4 as as the forth plane
    | otherwise                         = mempty
  where
    -- mu' is the candidate for u'; i.e. the extremal intersection point among the
    -- planes passing below u. Symetrically mv' is this point for the planes passing below v.
    mu' = maximumBy cmp [ h3 :+ p | h3 <- toList clU, p <- intersectionPoint' h1 h2 h3 ]
    mv' = minimumBy cmp [ h3 :+ p | h3 <- toList clV, p <- intersectionPoint' h1 h2 h3 ]
    intersectionPoint' a b c = maybeToList $ intersectionPoint (Three a b c)

    -- create a vertex out of the intersection point, provided it lies in the interior of the
    -- edge.
    onSeg (h3 :+ (Point3 x y z))
          | up `cmp'` p == LT && p `cmp'` vp == LT = Set.singleton $ EnvVertex h1 h2 h3 [] p z
          | otherwise                              = mempty
      where
        p = Point2 x y
        up = u^.asPoint
        vp = v^.asPoint

    cmp' = cmpInDirection (v .-. u)
    cmp (_ :+ p) (_ :+ q) = cmp' (projectPoint @2 p) (projectPoint q)
   -- compute the extremal intersection points w.r.t the direction
   -- from u to v let u' be the point from the onlyU planes, and v'
   -- from the onlyV planes. if u' appears before v' then u' and v'
   -- are actually vertices on the envelope we report the subset of
   -- those that appears on the edge uv (ie. if they appear in between
   -- u) and v. otherwise, there is no vertex on the edge.


maximumBy :: Foldable f => (a -> a -> Ordering) -> f a -> Maybe a
maximumBy = maximumByOf folded

minimumBy :: Foldable f => (a -> a -> Ordering) -> f a -> Maybe a
minimumBy = minimumByOf folded


classify :: Ord a => Set a -> Set a -> (Set a, Set a, Set a)
classify xs ys = (xs `Set.difference` ys, ys `Set.difference` xs, xs `Set.intersection` ys)

-- | Given two ordered lists xs ys, returns a triple with (onlyInXS, onlyInYS, inBoth)
-- classify'               :: Ord a => [a] -> [a] -> ([a],[a],[a])
-- classify' []     ys     = ([],ys,[])
-- classify' xs     []     = (xs,[],[])
-- classify' (x:xs) (y:ys) = case x `compare` y of
--     LT -> over _1 (x:) $ classify' xs     (y:ys)
--     GT -> over _2 (y:) $ classify' (x:xs) ys
--     EQ -> over _3 (x:) $ classify' xs     ys




-- this is very similar to merge from mergeSort



--------------------------------------------------------------------------------


-- | Compute the conflict lists of the extra vertices, i.e. the corners of the
-- domain and the intersection points on the boundary.
withExtraConflictLists           :: (Plane_ plane r, Ord r, Fractional r
                                    , Ord plane, Point_ corner 2 r
                                    )
                                 => Triangle InOrExcluded corner
                                 -> Set plane
                                 -> ConvexPolygon
                                       (BoundedVertex (EnvVertex r plane :+ (Bool, Set plane))
                                                                 r plane

                                       )
                                 -> ConvexPolygon (V r plane)
withExtraConflictLists domain hs = over vertices $ \case
      ProperVertex (v :+ cl)    -> ProperVertex v            :+ cl
      DomainCorner p z          -> DomainCorner p z          :+ (False, computeConflictList p z)
      EdgeIntersection p z defs -> let inside' = p `inDomain` domain
                                       cl      = computeConflictList p z
                                   in  EdgeIntersection p z defs :+ (inside', cl)
  where
    computeConflictList (Point2 x y) z = let q = Point3 x y z in
                                         Set.filter (\h -> verticalSideTest q h == PointAboveHyperPlane) hs
                            -- TODO: this should use the batched point loc, but whatever.


-- instance (Point_ corner 2 r, Ord r, Num r
--          ) => HasIntersectionWith (EnvVertex r plane) (Triangle corner) where
--   v `intersects` tri = (v^.asPoint) `intersects` tri




-- | minimum value below which we just use the bruteForce method anyway
n0 :: Int
n0 = 10
-- n0 = 5

-- | computes the conflict list of a prism
conflictListOf :: Ord plane
               => Triangle side (v :+ (bool, Set plane)) -> Set plane
conflictListOf = foldOf (folded.extra._2)

                           -- OriginalOrExtra (orig :+ (bool,Set plane))
                           --                  (extra :+ (bool,Set plane))


-- foldMap (bifoldMap (^.extra._2) (^.extra._2))

  -- toListOf (folded.both.extra._2.folded)


  -- foldMap (

  -- both (^.extra._2))


-- bruteForceEnvelope =


{-


-- | For every plane, the list of prisms, each together with their conflict list
type TriangulatedEnvelope r plane = MonoidalNEMap plane (NonEmpty (Prism r plane :+ [plane]))



data Prism r plane


type Probability = Double









-- | Given a set H, a subset S (which is a (s/n)-sample) compute the
-- lower envelope of the planes in S, and their conflict lists w.r.t
-- the planes in H.
lowerEnvelope' :: forall plane r subset gen. ( Plane_ plane r
                        , Ord r, Fractional r
                        , Foldable1 subset
                        , RandomGen gen
                        , Show r, Show plane
                        , Ord plane
                        ) => gen -> Sample subset plane ->
                           ( TriangulatedEnvelope r plane
                           , Box (Point 2 r)
                           , gen
                           )
lowerEnvelope' gen0 input = lowerEnv gen0 input
  where
    nDelta = ceiling . sqrt . sqrt $ fromIntegral (totalSize input)
    r      = min (sampleSize input) nDelta

    lowerEnv                           :: gen
                                       -> Sample subset plane
                                       -> ( TriangulatedEnvelope r plane
                                          , Box (Point 2 r)
                                          , gen
                                          )
    lowerEnv gen sample@(Sample ss s rest n)
      | n <= n0 || s <= nDelta = let (env, bBox) = bruteForceEnvelope sample
                                 in (env, bBox, gen)
      | otherwise              = let (sample', gen') = sampleSubset gen r s ss
                                 in lowerEnv1 gen' sample' rest n

    lowerEnv1 :: gen -> Sample NonEmpty plane -> [plane] -> Int ->
                 ( TriangulatedEnvelope r plane
                 , Box (Point 2 r)
                 , gen
                 )
    lowerEnv1 gen (Sample rs r restSs s) restHs n = undefined
      where
        (env, bBox) = bruteForceEnvelope (Sample rs r (restSs <> restHs) n)
        env'        = ifoldMap (\h -> foldMap (go h)) env
          -- this should either become a traverse; or we should split gen' all the time

        go h nabla@(prism :+ conflictList) = case NonEmpty.nonEmpty conflictList of
          Nothing            -> singleton h (NonEmpty.singleton nabla)
            -- we found an actual prism in the final solution
          Just conflictList' -> _
            where
              --
              extended    = definingPlanes h prism <> conflictList'
              (rs',rest') = undefined
              m           = length extended

              env         = lowerEnv _ (Sample rs' r' rest' m)


definingPlanes h prism = h :| undefined
-- this may now introduce some duplicatesI guess




type Definers plane = [plane]



    -- lowerEnv0 :: gen -> Sample subset plane -> ( TriangulatedEnvelope r plane
    --                                            , Box (Point 2 r)
    --                                            , gen
    --                                            )
    -- lowerEnv0 gen
    --   where
    --     verticesEnv     = bruteForceLowerEnvelope rs rest
    --     bBox            = boundingBox . fmap projectPoint $ verticesEnv



    -- menv'           :: Maybe (TriangulatedEnvelope r plane)
    -- triangulatedEnv = triangulate <$> menv


    -- menv :: Maybe (MinimizationDiagram r (MDVertex r plane [plane]) plane)
    -- menv = bruteForceEnvelope allPlanes rs
    -- (rs,rest,gen1) = sample gen0 r ss

    -- lowerEnv =


    -- env = undefined
    -- bbox = undefined
    -- gen' = undefined

{-

-- | Given two sets H and R of planes; compute the lower envelope of R using a brute force
-- method, and compute the conflict lists of every vertex w.r.t the first set H.
--
-- O(r^4 + rn)
bruteForceEnvelope           :: forall plane r set set'.
                                ( Plane_ plane r, Ord r, Fractional r
                                , Foldable1 set, Foldable1 set'
                                , Ord plane
                                , Show plane, Show r
                                )
                             => set plane
                             -> set' plane
                             -> Maybe (MinimizationDiagram r (MDVertex r plane [plane]) plane)
bruteForceEnvelope allPlanes = NEMap.withNonEmpty Nothing (Just . toDiagram)
                             . BruteForce.computeVertexForm
  where
    toDiagram :: VertexForm NEMap.NEMap r plane
              -> MinimizationDiagram r (MDVertex r plane [plane]) plane
    toDiagram = mapVertices (fmap (^.core))
              . fromVertexForm
              . NEMap.mapWithKey (\v defs -> vertexConflictList allPlanes v :+ defs)



data Prism r plane = Prism (Triangle (MDVertex r plane [plane]))
  -- prism may be unbounded as well


-- | Compute the conflict list of a vertex.
vertexConflictList          :: ( Point_ vertex 3 r, Ord r, Num r
                               , Plane_ plane r, Foldable set
                               ) => set plane -> vertex -> [plane]
vertexConflictList planes v = filter (v `liesAbove`) (toList planes)
  where
    v `liesAbove` h = verticalSideTest v h /= PointAboveHyperPlane



-- | The unbounded edges of a prism
unboundedEdges :: Prism r plane -> Maybe (Vector 2 (HalfLine (Point 3 r)))
unboundedEdges = \case
    BoundedRegion _    -> Nothing
    UnboundedRegion () -> Just $ Vector2 (HalfLine _ _) (HalfLine _ _)
  where

-- | Planes that conflict with an edge of the prism.
edgeConflictLists              :: ( Plane_ plane r, Ord r, Num r, Foldable set
                                  ) => set plane -> HalfLine (Point 3 r) -> [plane]
edgeConflictLists planes prism = let Vector2 hl hl' = unboundedEdges prism
                                 in filter (\h -> h `intersects` hl || h `intersects` hl')
                                           (toList planes)

-- | Triangulate the regions
triangulate :: forall plane r. MinimizationDiagram r (MDVertex r plane [plane]) plane
            -> MonoidalNEMap plane (NonEmpty (Prism r plane))
triangulate = MonoidalNEMap . fmap triangulate' . asMap
  where
    triangulate'        :: Region r (MDVertex r plane [plane]) -> NonEmpty (Prism r plane)
    triangulate' region = undefined

-}

-}


-- type V r plane = BoundedVertex (EnvVertex r plane) r plane :+ (Bool, Set plane)

-- type Prism'' r plane = Triangle InOrExcluded (V r plane)


-- | Compute the set of vertices in the lower envelope
envVertices :: (Ord r, Ord plane) => TriangulatedLowerEnvelope'' r plane -> Set.Set (V r plane)
envVertices = foldMap (foldMap (foldMap Set.singleton))


{-

Ok, when we recurse, a point may initially be an EdgeIntersection, but
then be retagged as a domain corner :

DomainCorner (Point2 (-7015.30784~) 5452.31548~) (-326847.51037~)

and thus we may forget about its definers. This causes us to forget about the original
relevant plane(s)

-}



debugDraw         :: forall r plane.
                  (Num r, Ord r, IpeWriteText r, Show plane, Ord plane, Show r)
                  => String -> TriangulatedLowerEnvelope'' r plane
                  -> TriangulatedLowerEnvelope'' r plane
debugDraw str env = unsafePerformIO $ do
                       putStrLn "--------------------------------------------------------------------------------"
                       putStrLn str
                       putStrLn "-----------------"
                       printAsIpeSelection (foldMap draw' $ zip colors $ toList env)
                       for_ (envVertices env) $ \v -> do
                         print v
                         print $ "conflicts of " <> show (v^.core.location2)
                         for_ (v^.extra._2) print
                         -- print $ "definers of " <> show (v^.core.location2)

                       -- imapM_ (\h prisms ->  do
                       --           putStrLn $ "conflicts of " <> show h
                       --           mapM_ printConflicts prisms
                       --        ) env
                       putStrLn "--------------------------------------------------------------------------------"
                       pure env
  where
    draw' (color, prisms) = foldMap ((\prism -> mconcat
                                         [ draw @(Ipe r) [fill ?~ color ] prism
                                         -- , foldMap
                                         --      (draw @(Ipe r) [stroke ?~ color])
                                         --      (conflicts prism)
                                         ]
                                    )
                                    -- . foo
                                    ) prisms

    colors = toList basicNamedColors

    -- foo :: Triangle side corner -> Triangle side corner
    -- foo tri@(Triangle_ a b c) | ccw a b c == CoLinear = traceShowWith ("BOOM",) tri
    --                           | otherwise = tri


    printConflicts prism = mapM_ (\v -> let theConflicts = v^.extra._2
                                        in if null theConflicts
                                           then pure ()
                                           else print (v^.asPoint, v^.extra._2)
                                 ) prism

    conflicts :: Prism'' r plane -> Set plane
    conflicts = foldOf (folded.extra._2)

    -- extra'     :: Getting k (OriginalOrExtra (a :+ e) (b :+ e)) e
    -- extra' f s = case s of
    --    Original (_ :+ e) -> s <$ f e
    --    Extra    (_ :+ e) -> s <$ f e
