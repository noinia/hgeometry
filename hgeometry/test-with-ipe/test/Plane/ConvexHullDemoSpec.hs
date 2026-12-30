{-# LANGUAGE QuasiQuotes #-}
module Plane.ConvexHullDemoSpec where

import HGeometry.Vector
import           Data.Foldable1
import           System.Random
import           Data.Foldable
import           Golden
import           Test.Hspec
import           HGeometry.Plane.BruteForce
import           HGeometry.Plane.Randomized2
import           Control.Lens hiding (Prism)
import           System.OsPath
import qualified Wavefront
import qualified Codec.Wavefront.Object as Wavefront
import           Codec.Wavefront.Object (objLocations, objFaces)
import           Codec.Wavefront.Location (Location(..))
import           Codec.Wavefront.Face (Face(..),FaceIndex(..))
import           Codec.Wavefront (ElementF(..), Element)
import           R
import qualified Data.Vector as Vector
import qualified Data.Vector.NonEmpty as NonEmptyVector
import qualified Data.Set as Set
import qualified Data.Set.NonEmpty as NESet
import qualified HGeometry.Triangle.VertexOnly as VertexOnly
import  HGeometry.Triangle
import           HGeometry.Point
import           HGeometry.Ext
import           HGeometry.Duality
import           HGeometry.Plane.ObjEncoder (writeFile)
import           Prelude hiding (writeFile)
import Ipe hiding (path)
import System.IO.Unsafe(unsafePerformIO)
import Test.QuickCheck
import Test.Hspec.QuickCheck
--------------------------------------------------------------------------------



spec :: Spec
spec = describe "Convex hull via lower envelope" $ do
         pure ()
{-
         prop "suzanne same as brute force" $ withNumTests 1 $
           \(OBJSet pts) ->
             Set.map T (upperHull pts) === Set.map T (bruteForceUpperHull pts)
-}
newtype OBJPointSet = OBJSet (NonEmptyVector.NonEmptyVector (Point 3 R :+ Int))
        deriving (Show,Eq)

suzannePath :: OsPath
suzannePath = [osp|test-with-ipe/golden/Render/suzanne/suzanne.obj|]

suzannePoints :: OBJPointSet
suzannePoints = unsafePerformIO $ OBJSet . snd <$> readPointsFrom suzannePath
{-# NOINLINE suzannePoints #-}

instance Arbitrary OBJPointSet where
  arbitrary = pure suzannePoints
  shrink (OBJSet pts) = [ OBJSet (take' i pts)
                        | i <- [1..(length pts - 2)]
                        ]


newtype T = T (VertexOnly.Triangle (Point 3 R :+ Int))
        deriving (Show)

theIndices (T t) = foldMap (Set.singleton . (^.core)) t

instance Eq T where
  t == t' = theIndices t == theIndices t'
instance Ord T where
  t `compare` t' = theIndices t `compare` theIndices t'

--------------------------------------------------------------------------------

runCHDemo :: IO ()
runCHDemo = chDemo suzannePath

bruteForceUpperHull :: ( Point_ point 3 r, Ord r, Fractional r, Ord point
                       , Functor set, Foldable set
                       )
                    => set point -> Set.Set (VertexOnly.Triangle point)
bruteForceUpperHull = upperHullWith $ bruteForceVerticesIn boundedDomain

-- | The randomized upper hull algorithm (with a fixed seed )
upperHull :: ( Point_ point 3 r, Ord r, Fractional r, Ord point
             , Functor set, Foldable1 set

             , Show point, Show r, IpeWriteText r
             )
          => set point -> Set.Set (VertexOnly.Triangle point)
upperHull = upperHullWith $ verticesIn 0 gen boundedDomain . foldMap1 NESet.singleton
  where
    gen = mkStdGen 1234


upperHullWith loweEnv = foldMap toTriangles
                      . loweEnv
                      . fmap (\p -> dualHyperPlane p :+ p)

-- | Our bounded domain
boundedDomain :: forall r. (Num r, Eq r) => Triangle InOrExcluded (Point 2 r)
boundedDomain =
      mkCCWTriangle (Point2 (negate maxX) (negate maxY))
                    (Point2 (negate maxX) maxY)
                    (Point2 (10 * maxX) 0)
        & sides @(Triangle () (Point 2 r))
                .~ pure Excluded

  where
    maxX = 100000
    maxY = 200000


seed = 10000


toTriangles v = let EnvVertex p q r rest _ _ = view extra <$> v
                in Set.singleton (mkTriangle p q r)
                   <> case rest of
                        [] -> mempty
                        _  -> mempty
-- mempty -- FIXME: do something with the remaining points
                          -- can we just form a triangle with to p and q?
                        -- error $ "more than three points !? " <> show (length rest)


readPointsFrom       :: OsPath -> IO (_,_)
readPointsFrom path = do
    fp <- getDataFileName path
    Wavefront.fromFile fp >>= \case
      Left err  -> error err
      Right obj -> do
        let -- we label them with the locations
            pts :: Vector.Vector (Point 3 R :+ Int)
            pts = Vector.imap (\i p ->
                                 over coordinates realToFrac $
                                   Point3 (locX p) (negate $ locZ p) (locY p)
                                   -- somehow the coord system is weird here as well
                                   :+ (i+1)
                                   -- in the OBJ file, indices are 1 indexed
                              ) (Wavefront.objLocations obj)

        pure (obj, take' 100
                   $ NonEmptyVector.unsafeFromVector pts)

take' i = NonEmptyVector.unsafeFromVector . NonEmptyVector.take i



chDemo       :: OsPath -> IO ()
chDemo path = do (obj, pts') <- readPointsFrom path
                 let
                       -- the triangles of the hull
                     tris = upperHull pts'
                     outObj = mkOut obj tris
                     bruteForceTris = bruteForceUpperHull pts'
                     bruteForceObj = mkOut obj bruteForceTris

                 print (length pts')

                 writeFile [osp|/tmp/out.obj|] outObj
                 writeFile [osp|/tmp/out_bruteForce.obj|] bruteForceObj
                 -- traverse_ print pts'
                 -- traverse_ print tris
  where
    mkOut obj tris = obj { objLocations = Wavefront.objLocations obj
                         , objFaces     = fromTriangles tris
                         }



fromTriangles :: (Foldable set, Point_ point d r) => set (VertexOnly.Triangle (point :+ Int))
              -> Vector.Vector (Element Face)
fromTriangles = Vector.fromList
              . fmap (\t -> let Vector3 i j k = fmap (^.extra.to fi) (t^.corners)
                            in Element Nothing [] Nothing 0 $ Face i j k []
                     )
              . toList
  where
    fi i = FaceIndex i Nothing Nothing

-- toObject :: (Point_ point 3 r) => Set.Set (Triangle (point :+ Int)) -> WavefrontOBJ
-- toObject tris = WavefrontOBJ
--                  { objLocations = mempty
--                  , objTexCoords = mempty
--                  , objNormals  = mempty
--                  , objPoints   = mempty
--                  , objLines    = mempty
--                  , objFaces    = faces
--                  , objMtlLibs  = mempty
--                  }
--   where
--     locs = mempty
--     faces = mempty

--------------------------------------------------------------------------------
