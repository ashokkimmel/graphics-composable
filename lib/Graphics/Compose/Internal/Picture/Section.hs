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


import Data.Foldable1 (foldMap1)
import Data.List.NonEmpty (NonEmpty( (:|) ))
import Data.Text qualified as T
import Graphics.Compose.Internal.Picture.Data
import Graphics.Compose.Internal.Picture.Bitmap (BitmapData, bitmapWidth, bitmapHeight)
import Graphics.Text.TrueType (BoundingBox(..), stringBoundingBox, PointSize (PointSize))
import Numeric.Geometry.Angle (Angle)
import Numeric.Geometry.Angle qualified as A

-- Internal helpers

boxCorners :: Box -> NonEmpty Point
boxCorners (Box (Point x1 y1) (Point x2 y2)) =
  Point x1 y1 :| [Point x2 y1, Point x2 y2, Point x1 y2]

boundsOf :: NonEmpty Point -> Box
boundsOf (p :| ps) = foldr merge (Box p p) ps
  where
    merge (Point x y) (Box (Point x1 y1) (Point x2 y2)) =
      Box (Point (min x x1) (min y y1)) (Point (max x x2) (max y y2))

scalePoint :: ScaleFactor -> Point -> Point
scalePoint (ScaleFactor sx sy) (Point x y) = Point (x * sx) (y * sy)

-- | Section constructors

pointsToSection' :: NonEmpty Point -> Section
pointsToSection' pts = Section $ \a ->
  boundsOf $ fmap (rotatePoint (A.zero A.- a)) pts

pointsToSection :: Point -> Point -> Section
pointsToSection p1 p2 = pointsToSection' (p1 :| [p2])

pointToSection :: Point -> Section
pointToSection p = pointsToSection' (p :| [])

dimToSection :: (Float, Float) -> Section
dimToSection (w, h) = pointsToSection' $
  Point (-w/2) (-h/2) :| [Point (w/2) (h/2)]

-- | Section operations

translateSection :: Translation -> Section -> Section
translateSection (Translation tx ty) sect = Section $ \a ->
  let Box p1 p2 = runSection sect a
      Point dx dy = rotatePoint (A.zero A.- a) (Point tx ty)
  in Box (mapXY (+dx) (+dy) p1) (mapXY (+dx) (+dy) p2)

-- | Scale a section. Since scaling in the original frame is not axis-independent,
-- we unrotate the box corners, scale, then reproject.
scaleSection :: ScaleFactor -> Section -> Section
scaleSection sf sect = Section $ \a ->
  let box     = runSection sect a
      corners = fmap (rotatePoint a) (boxCorners box)
      scaled  = fmap (scalePoint sf) corners
      reback  = fmap (rotatePoint (A.zero A.- a)) scaled
  in boundsOf reback

-- | Rotating a shape by @angle@ shifts the query axis by @-angle@.
rotateSection :: Angle -> Section -> Section
rotateSection angle sect = Section $ \a -> runSection sect (a A.- angle)

minSection :: Section -> Section -> Section
minSection s1 s2 = Section $ \a ->
  let Box p1 p2 = runSection s1 a
      Box q1 q2 = runSection s2 a
  in Box (maxPoint p1 q1) (minPoint p2 q2)

-- | Get the cached axis-aligned bounding box of an image.
getSection :: Image -> AxisBox
getSection (Image ab _) = ab

getShapeSection :: Shape -> Section
getShapeSection (AtomicShape s)        = getAtomicSection (extract s)
getShapeSection (Overlay s1 s2)        = getShapeSection s1 <> getShapeSection s2
getShapeSection (Translate s)          = uncurryWith translateSection $ getShapeSection <$> s
getShapeSection (Scale s)              = uncurryWith scaleSection $ getShapeSection <$> s
getShapeSection (Rotate s)             = uncurryWith rotateSection $ getShapeSection <$> s
getShapeSection (Crop points s)        = minSection (pointsToSection' points) (getShapeSection s)
getShapeSection (EmptyShape (Point w h)) = dimToSection (w, h)

getAtomicSection :: AtomicShape -> Section
getAtomicSection (Polygon _ points)  = foldMap1 getSection' points
getAtomicSection (Line _ p1 p2)      = pointsToSection p1 p2
getAtomicSection (Curve _ cs)        = getCurveSegmentSection cs
getAtomicSection (NP npShape)        = uncurryWith getNPAtomicSection npShape

getNPAtomicSection :: Angle -> NPAtomicShape -> Section
getNPAtomicSection angle (Ellipse a)  = rotateSection angle $ getEllipseSection (extract a)
getNPAtomicSection angle (Text a)     = rotateSection angle $ getTextSection (extract a)
getNPAtomicSection angle (Bitmap bd)  = rotateSection angle $ uncurryWith scaleSection $ getBitmapSection <$> bd

getBitmapSection :: BitmapData -> Section
getBitmapSection bd = dimToSection (fromIntegral (bitmapWidth bd), fromIntegral (bitmapHeight bd))

getTextSection :: TextShape -> Section
getTextSection (TextShape txt _yScl sz (TextInfo font _ _ _)) =
  let bb = stringBoundingBox font 96 (PointSize sz) (T.unpack txt)
  in pointsToSection (Point (_xMin bb) (_yMin bb)) (Point (_xMax bb) (_yMax bb))

controlPointFromPull :: Point -> Float -> Angle -> Point
controlPointFromPull (Point px py) pull angle =
  Point (px + pull * A.cos angle) (py + pull * A.sin angle)

getPulledPointSection :: PulledPoint -> Section
getPulledPointSection (PulledPoint lp lA rp rA (Point px py)) =
  let leftControl  = if lp == 0 then Nothing else Just (controlPointFromPull (Point px py) lp lA)
      rightControl = if rp == 0 then Nothing else Just (controlPointFromPull (Point px py) rp rA)
      pts = case (leftControl, rightControl) of
        (Just l, Just r)   -> Point px py :| [l, r]
        (Just l, Nothing)  -> Point px py :| [l]
        (Nothing, Just r)  -> Point px py :| [r]
        (Nothing, Nothing) -> Point px py :| []
  in pointsToSection' pts

class HasSection a where
  getSection' :: a -> Section

instance HasSection PulledPoint where
  getSection' = getPulledPointSection

getCurveSegmentSection :: CurveSegment -> Section
getCurveSegmentSection (CurveSegment s sA sP e eA eP) =
  let sC = controlPointFromPull s sP sA
      eC = controlPointFromPull e eP eA
  in pointsToSection' (s :| [sC, e, eC])

instance HasSection CurveSegment where
  getSection' = getCurveSegmentSection

ellipsePointAt :: Float -> Float -> Angle -> Point
ellipsePointAt w h angle =
  Point ((w / 2) * A.cos angle) ((h / 2) * A.sin angle)

extremaAngles :: [Angle]
extremaAngles =
  [ A.atan2 1    0
  , A.atan2 0    1
  , A.atan2 (-1) 0
  , A.atan2 0  (-1)
  ]

getEllipseSection :: EllipseShape -> Section
getEllipseSection (EllipseShape w h Nothing) = Section $ \a ->
  let ra = w / 2
      rb = h / 2
      c  = A.cos a
      s  = A.sin a
      topX = sqrt (ra*ra*c*c + rb*rb*s*s)
      topY = sqrt (ra*ra*s*s + rb*rb*c*c)
  in Box (Point (-topX) (-topY)) (Point topX topY)
getEllipseSection (EllipseShape w h (Just wedgeAngle)) =
  pointsToSection' $
    (Point 0 0) :|
      [ ellipsePointAt w h A.zero
      , ellipsePointAt w h wedgeAngle
      ]
      ++ [ ellipsePointAt w h a
         | a <- extremaAngles
         , a <= wedgeAngle
         ]

toRectangle :: AxisBox -> NonEmpty Point
toRectangle (AxisBox box) = boxCorners box

mapXY :: (Float -> Float) -> (Float -> Float) -> Point -> Point
mapXY fx fy (Point x y) = Point (fx x) (fy y)

sectionCenter :: AxisBox -> Vector
sectionCenter (AxisBox (Box (Point x1 y1) (Point x2 y2))) =
  Vector ((x1 + x2) / 2) ((y1 + y2) / 2)

subPoints :: Point -> Point -> Vector
subPoints (Point x1 y1) (Point x2 y2) = Vector (x1 - x2) (y1 - y2)

shapeToImage :: Shape -> Image
shapeToImage shape = Image' (AxisBox $ runSection (getShapeSection shape) A.zero) shape

imageHeight :: Image -> Float
imageHeight = sectionHeight . getSection

imageWidth :: Image -> Float
imageWidth = sectionWidth . getSection

getTransformedSection :: ShapeF () Section -> Section
getTransformedSection (AtomicShapeF (WithAntiAlias _ atomicShape)) = getAtomicSection atomicShape
getTransformedSection (OverlayF _ s1 s2)       = s1 <> s2
getTransformedSection (TranslateF (With tr sect)) = translateSection tr sect
getTransformedSection (ScaleF (With sc sect))     = scaleSection sc sect
getTransformedSection (RotateF (With angle sect)) = rotateSection angle sect
getTransformedSection (CropF points sect)    = minSection (pointsToSection' points) sect
getTransformedSection (EmptyShapeF (Point w h))   = dimToSection (w, h)

useTransformation :: ShapeF () Image -> Image
useTransformation img = Image'
  { boundingBox = AxisBox $ runSection sect A.zero
  , shape = Shape $ fmap shape img
  }
  where sect = getTransformedSection (getShapeSection . shape <$> img)
