{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
module Graphics.Compose.Internal.Picture.Section
  ( getSection
  , getShapeSection
  , pointsToSection
  , pointToSection
  , dimToSection
  , toRectangle
  , mapPoint
  , mapXY
  , translateSection
  , scaleSection
  , minSection
  , rotateSection
  , sectionCenter
  , subPoints
  , shapeToImage
  , imageHeight
  , imageWidth
  , sectionHeight
  , sectionWidth
  , useTransformation
  , Section(..)
  ) where

import Data.Bifunctor (bimap)
import Data.Foldable1 (foldMap1)
import Data.List.NonEmpty (NonEmpty, data (:|))
import Data.Text qualified as T
import Graphics.Compose.Internal.Picture.Data
import Graphics.Compose.Internal.JuicyPixels.Font (textBoundingBox)
import Graphics.Gloss.Data.Bitmap ( BitmapData, bitmapSize )
import Graphics.Text.TrueType (BoundingBox(..))
import qualified Data.List.NonEmpty as NE

pointsToSection :: Point -> Point -> Section
pointsToSection (Point x1 y1) (Point x2 y2) =
  Section (Point (min x1 x2) (min y1 y2)) (Point (max x1 x2) (max y1 y2))
pointsToSection' :: NE.NonEmpty Point -> Section
pointsToSection' = foldMap1 pointToSection  
pointToSection :: Point -> Section
pointToSection p = Section p p
class HasSection a where
  getSection' :: a -> Section
getSection :: Image -> Section
getSection (Image sect _) = sect
getShapeSection :: Shape -> Section

getShapeSection (AtomicShape s) = getAtomicSection $ extract s
getShapeSection (Overlay s1 s2) = getShapeSection s1 <> getShapeSection s2
getShapeSection (Translate s) = uncurryWith translateSection $ getShapeSection <$> s
getShapeSection (Scale s) = uncurryWith scaleSection $ getShapeSection <$> s
getShapeSection (Crop points s) = minSection (pointsToSection' points) $ getShapeSection s
getShapeSection (EmptyShape (Point w h)) = dimToSection (w, h)

getAtomicSection :: AtomicShape -> Section
getAtomicSection (Polygon _ points) = foldMap1 getSection' points
getAtomicSection (Line _ p1 p2) = pointsToSection p1 p2
getAtomicSection (Curve _ curveSegment) = getCurveSegmentSection curveSegment
getAtomicSection (NP npAtomicShape) = uncurryWith getNPAtomicSection npAtomicShape

getNPAtomicSection :: Angle -> NPAtomicShape -> Section
getNPAtomicSection angle (Ellipse a)         = getEllipseSection angle $ extract $ extract a
getNPAtomicSection angle (Text a)            = rotateSection angle $ getTextSection $ extract a
getNPAtomicSection angle (Bitmap bitmapData) = rotateSection angle $ uncurryWith scaleSection $ getBitmapSection <$> bitmapData
getBitmapSection :: BitmapData -> Section
getBitmapSection bitmapData = dimToSection $ bimap fromIntegral fromIntegral $ bitmapSize bitmapData

getTextSection :: TextShape -> Section
getTextSection (TextShape txt _yScl sz (TextInfo font _ _ _)) =
  let bb = textBoundingBox sz font (T.unpack txt)
      -- Rasterific's advance computation exceeds fontyfruity's ink bounding
      -- box (they compute glyph advances differently for the same font).
      -- Add a proportional right margin so the last glyph is not clipped.
      margin = max 8 ((_xMax bb - _xMin bb) * 0.6)
  in pointsToSection (Point (_xMin bb) (_yMin bb)) (Point (_xMax bb + margin) (_yMax bb))

controlPointFromPull :: Point -> Float -> Angle -> Point
controlPointFromPull (Point px py) pull angle =
  Point (px + pull * cosAngle angle) (py + pull * sinAngle angle)
getPulledPointSection :: PulledPoint -> Section
getPulledPointSection (PulledPoint lp lA rp rA (Point px py)) =
    let leftControl = if lp == 0 then Nothing else Just (controlPointFromPull (Point px py) lp lA)
        rightControl = if rp == 0 then Nothing else Just (controlPointFromPull (Point px py) rp rA)
        points = case (leftControl, rightControl) of
          (Just l, Just r) -> Point px py :| [l, r]
          (Just l, Nothing) -> Point px py :| [l]
          (Nothing, Just r) -> Point px py :| [r]
          (Nothing, Nothing) -> Point px py :| []
    in pointsToSection' points
instance HasSection PulledPoint where
  getSection' = getPulledPointSection
getCurveSegmentSection :: CurveSegment -> Section
getCurveSegmentSection (CurveSegment s sA sP e eA eP) =
  let sC = controlPointFromPull s sP sA
      eC = controlPointFromPull e eP eA
  in pointsToSection' (s :| [sC, e, eC])

instance HasSection CurveSegment where
  getSection' = getCurveSegmentSection

dimToSection :: (Float, Float) -> Section
dimToSection (w, h) = Section (Point (-w/2) (-h/2)) (Point (w/2) (h/2))

-- | The four corners of a 'Section' in counter-clockwise winding order,
-- starting at the bottom-left.  The order matters for polygon-based
-- operations such as 'Crop'.
toRectangle :: Section -> NonEmpty Point
toRectangle (Section (Point x1 y1) (Point x2 y2)) =
  Point x1 y1 :| [Point x2 y1, Point x2 y2, Point x1 y2]

mapSection :: (Point -> Point) -> Section -> Section
mapSection f = pointsToSection' . fmap f . toRectangle

mapXY :: (Float -> Float) -> (Float -> Float) -> Point -> Point
mapXY fx fy (Point x y) = Point (fx x) (fy y)

translateSection :: Translation -> Section -> Section
translateSection (Translation x y) = mapSection $ mapXY (+ x) (+ y)

scaleSection :: ScaleFactor -> Section -> Section
scaleSection (ScaleFactor x y) = mapSection $ mapXY (* x) (* y)

ellipsePointAt :: Float -> Float -> Float -> Point
ellipsePointAt w h paramAngle =
  let rad = paramAngle * pi / 180
  in Point ((w / 2) * cos rad) ((h / 2) * sin rad)

normalizeDeg :: Float -> Float
normalizeDeg deg = deg - fromIntegral (floor (deg / 360 :: Float) :: Int) * 360

angleInWedge :: Float -> Float -> Bool
angleInWedge paramAngle wedgeAngle = normalizeDeg paramAngle <= wedgeAngle

extremaAngles :: Angle -> [Float]
extremaAngles theta =
  let t = angToRad theta
      rad2deg r = r * 180 / pi
  in [ rad2deg (atan2 1 0 - t)
     , rad2deg (atan2 (-1) 0 - t)
     , rad2deg (atan2 (-1) 0 - t)
     , rad2deg (atan2 1 0 - t)
     ]

getEllipseSection :: Angle -> EllipseShape -> Section
getEllipseSection angle (EllipseShape w h Nothing) = dimToSection (2 * topX, 2 * topY)
  where
    a = w / 2
    b = h / 2
    c = cosAngle angle
    s = sinAngle angle
    topX = sqrt (a * a * c * c + b * b * s * s)
    topY = sqrt (a * a * s * s + b * b * c * c)
getEllipseSection rotAngle (EllipseShape w h (Just wedgeAngle)) =
  pointsToSection' $
    (Point 0 0) :|
      [ rotatePoint rotAngle (ellipsePointAt w h 0)
      , rotatePoint rotAngle (ellipsePointAt w h wedgeAngle)
      ]
      ++ [ rotatePoint rotAngle (ellipsePointAt w h a)
         | a <- extremaAngles rotAngle
         , angleInWedge a wedgeAngle
         ]

minSection :: Section -> Section -> Section
minSection (Section p1 p2) (Section q1 q2) =
  Section (maxPoint p1 q1) (minPoint p2 q2)

rotateSection :: Angle -> Section -> Section
rotateSection angle = mapSection (rotatePoint angle)
-- | This returns a vector because it is the position of the center relative to the origin.
sectionCenter :: Section -> Vector
sectionCenter (Section (Point x1 y1) (Point x2 y2)) = Vector ((x1 + x2) / 2) ((y1 + y2) / 2)

subPoints :: Point -> Point -> Vector
subPoints (Point x1 y1) (Point x2 y2) = Vector (x1 - x2) (y1 - y2)

shapeToImage :: Shape -> Image 
shapeToImage shape = Image (getShapeSection shape) shape

imageHeight :: Image -> Float
imageHeight = sectionHeight . getSection
imageWidth :: Image -> Float
imageWidth = sectionWidth . getSection

getTransformedSection :: ShapeF Section -> Section
getTransformedSection (AtomicShapeF (WithAntiAlias _ atomicShape)) = getAtomicSection atomicShape
getTransformedSection (OverlayF sect1 sect2) = sect1 <> sect2
getTransformedSection (TranslateF (With tr sect)) = translateSection tr sect
getTransformedSection (ScaleF (With sc sect)) = scaleSection sc sect
getTransformedSection (CropF points sect) = minSection (pointsToSection' points) sect
getTransformedSection (EmptyShapeF (Point w h)) = dimToSection (w, h)
useTransformation :: ShapeF Image -> Image 
useTransformation img = Image { boundingBox = getTransformedSection (getSection <$> img), shape = Shape $ fmap shape img }