{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns -Wno-missing-signatures #-}
module ClosestPairSpec(spec) where

import R
import HGeometry.ClosestPair
import HGeometry.Miso.Svg.StaticCanvas
import HGeometry.Miso.OrphanInstances ()
import System.OsPath
import HGeometry
import Golden
import Test.Hspec
import Test.Hspec.WithTempFile
import qualified Data.List.NonEmpty as NonEmpty
import Data.Foldable
import HGeometry.Miso.Svg.Draw
import Control.Lens
import Ipe.Color
import qualified Ipe.AllColors as Ipe
import Ipe.Attributes

--------------------------------------------------------------------------------

spec :: Spec
spec = goldenWith [osp|docs/doc-figures/|]
         (svgFileGolden { name = [osp|closestPair|] })
           (staticCanvas_ canvas [] $ mconcat
               [ draw @SVG [stroke ?~ bettinaRed ] closestPairSegment
               , mconcat [ draw @SVG [fill ?~ colorOf p ] p
                         | p <- toList myPoints
                         ]
               ]
           )


Vector2 s t = closestPair myPoints

closestPairSegment = ClosedLineSegment s t

myPoints :: NonEmpty.NonEmpty (Point 2 R)
myPoints = NonEmpty.fromList $
           [ Point2 80 112
           , Point2 96 144
           , Point2 160 176
           , Point2 208 128
           , Point2 210 65
           , Point2 120 90
           , Point2 192 48
           , Point2 48 190
           , Point2 128 16
           ]

canvas :: StaticCanvas R
canvas = staticCanvas 240 200

colorOf p | p `elem` [s,t] = bettinaBlue
          | otherwise      = black


bettinaBlue = toSVGRange <$> Ipe.bettinaBlue
bettinaRed  = toSVGRange <$> Ipe.bettinaRed
-- bettinaYellow  = toSVGRange <$> Ipe.bettinaYellow
-- bettinaGreen  = toSVGRange <$> Ipe.bettinaGreen

toSVGRange :: R -> R
toSVGRange = fromIntegral . floor @_ @Int . (* 255)
