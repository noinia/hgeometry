{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
module Ipe.ReaderSpec where

import           Control.Lens
import           Control.Monad ((>=>))
import           Data.ByteString (ByteString)
import           Data.Maybe
import           HGeometry.Ext
import           HGeometry.Number.Real.Rational
import           HGeometry.Point
import           HGeometry.Polygon
import           Ipe
import           Ipe.Path
import           Ipe.Reader
import qualified Paths_hgeometry_ipe as Paths
import           System.OsPath
import           Test.Hspec

--------------------------------------------------------------------------------

type R = RealNumber 5

-- | specializes to use Double as Numtype
fromIpeXML' :: IpeRead (t Double) => ByteString -> Either ConversionError (t Double)
fromIpeXML' = fromIpeXML


spec :: Spec
spec = do
    describe "IpeReadText" $ do
      it "parses a polyline into a Path" $
        ipeReadText "\n128 656 m\n224 768 l\n304 624 l\n432 752 l\n"
        `shouldBe` Right ops
    describe "IpeReadAttrs" $ do
      it "parses a symbols attributes" $
        (show $ readXML useTxt
                >>= ipeReadAttrsFrom @(SymbolAttributes Double))
        `shouldBe`
        "Right (SymbolAttributes {_commonAttrs = CommonAttributes {_layer = Nothing, _matrix = Nothing, _pin = Nothing, _transformations = Nothing}, _stroke = Just (IpeColor (Named \"black\")), _fill = Nothing, _pen = Nothing, _symbolSize = Just (IpeSize (Named \"normal\"))})"
    describe "IpeRead" $ do
      it "parses a Symbol" $
        fromIpeXML' useTxt
        `shouldBe` Right useSym
    -- it "parses a path" $
      --   (show $ fromIpeXML'
          -- "<use name=\"mark/disk(sx)\" pos=\"320 736\" size=\"normal\" stroke=\"black\"/>"
-- )
      --   `shouldBe`
-- "Right (Path {_pathSegments = PolyLineSegment (PolyLine {_points = Seq2 (Point2 [128.0,656.0] :+ ()) (fromList [Point2 [224.0,768.0] :+ (),Point2 [304.0,624.0] :+ ()]) (Point2 [432.0,752.0] :+ ())}) :< fromList []})"

    describe "parse simplepolygon in CCW order" $ do
      let act fName = do
                   fp   <- getDataFileName fName
                   (pgs :: [SimplePolygon (Point 2 R)]) <- fmap (^.core)
                                                                  <$> readAllFrom fp
                   pure . listToMaybe $ filter (not . isCounterClockwise) pgs
      it "simple" $
        act [osp|test/clockwisepg.ipe|] `shouldReturn` Nothing
      it "simple ccw" $
        act [osp|test/ccw.ipe|] `shouldReturn` Nothing
      it "multipolygon?" $
        act [osp|test/multipolygon.ipe|] `shouldReturn` Nothing
      it "minimized" $
        act [osp|test/minimized.ipe|] `shouldReturn` Nothing
      -- it "world" $
      --   act [osp|test-with-ipe/Polygon/Triangulation/world.ipe|] `shouldReturn` Nothing

  where
    useTxt = "<use name=\"mark/disk(sx)\" pos=\"320 736\" size=\"normal\" stroke=\"black\"/>"
    useSym = Symbol (Point2 320 736) "mark/disk(sx)"
--     symAttrs =

    -- translatedUse = "<use matrix=\"1 0 0 1 4.44908 -4.21815\" name=\"mark/disk(sx)\" pos=\"320 736\" size=\"normal\" stroke=\"black\"/>"




    ops = [ MoveTo $ Point2 128 (656 :: Double)
          , LineTo $ Point2 224 768
          , LineTo $ Point2 304 624
          , LineTo $ Point2 432 752
          ]



-- clockwisePGText :: ByteString
-- clockwisePGText = mconcat ["<path stroke=\"black\">"
--                       , "336 592 m"
--                       , "208 560 l"
--                       , "160 672 l"
--                       , "320 720 l"
--                       , "400 640 l"
--                       , "h"
--                       , "</path>"
--                       ]



-- | Get the data file as an OsPath
getDataFileName :: OsPath -> IO OsPath
getDataFileName = decodeFS >=> Paths.getDataFileName >=> encodeFS


isCounterClockwise :: (Num r, Eq r, SimplePolygon_ simplePolygon edge point r)
                   => simplePolygon -> Bool
isCounterClockwise = (\x -> x == abs x) . signedArea2X
