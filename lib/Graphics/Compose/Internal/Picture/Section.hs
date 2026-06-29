{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
module Graphics.Compose.Internal.Picture.Section
  ( getSection
  , getTextSection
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

-- | Section constructors

pointsToSection' :: NonEmpty Point -> Section
pointsToSection' pts = Section $ \m ->
  boundsOf $ fmap (transformPoint m) pts

pointsToSection :: Point -> Point -> Section
pointsToSection p1 p2 = pointsToSection' (p1 :| [p2])

pointToSection :: Point -> Section
pointToSection p = pointsToSection' (p :| [])

dimToSection :: (Float, Float) -> Section
dimToSection (w, h) = pointsToSection' $
  Point (-w/2) (-h/2) :| [Point (w/2) (h/2)]

-- | Section operations

translateSection :: Translation -> Section -> Section
translateSection (Translation tx ty) sect = Section $ \m ->
  let Box p1 p2 = runSection sect m
      Vector dx dy = transformVector m (Vector tx ty)
  in Box (mapXY (+dx) (+dy) p1) (mapXY (+dx) (+dy) p2)

-- | Scale a section by composing the scaling matrix into the query transform.
scaleSection :: ScaleFactor -> Section -> Section
scaleSection sf sect = Section $ \m -> runSection sect (m <> scaleM2x2 sf)

-- | Rotate a section by composing the rotation matrix into the query transform.
rotateSection :: Angle -> Section -> Section
rotateSection angle sect = Section $ \m -> runSection sect (m <> rotationM2x2 angle)

minSection :: Section -> Section -> Section
minSection s1 s2 = Section $ \m ->
  let Box p1 p2 = runSection s1 m
      Box q1 q2 = runSection s2 m
  in Box (maxPoint p1 q1) (minPoint p2 q2)

-- | Does the first box (as a filled rectangle) contain the second?
boxContains :: Box -> Box -> Bool
boxContains (Box (Point ox1 oy1) (Point ox2 oy2)) (Box (Point ix1 iy1) (Point ix2 iy2)) =
  ox1 <= ix1 && oy1 <= iy1 && ox2 >= ix2 && oy2 >= iy2

-- | Combine the sections of an 'Overlay' node's two branches, given each
-- branch's own cached (untransformed) bounding box.
--
-- If one branch's box already encloses the other's at identity, that
-- containment holds under /any/ linear query transform too: every point of
-- the enclosed branch's shape lies within its own box, so it also lies
-- within the enclosing box, and linear maps preserve containment. So once
-- we've computed the enclosing branch's true (transformed) section, we only
-- need the enclosed branch's cached box transformed the cheap way (its four
-- corners) to check whether it still fits inside — if so, the enclosed
-- branch's own section can only make the union bigger by being recomputed
-- the expensive way, so it's skipped entirely.
overlaySection :: AxisBox -> Section -> AxisBox -> Section -> Section
overlaySection b1 sect1 b2 sect2
  | runAxisBox b1 `boxContains` runAxisBox b2 = skipEnclosed sect1 b2 sect2
  | runAxisBox b2 `boxContains` runAxisBox b1 = skipEnclosed sect2 b1 sect1
  | otherwise = sect1 <> sect2
  where
    skipEnclosed enclosing enclosedBox enclosedSect = Section $ \m ->
      let outerBox = runSection enclosing m
          innerApprox = runSection (pointsToSection' (toRectangle enclosedBox)) m
      in if outerBox `boxContains` innerApprox
           then outerBox
           else let Box p1 p2 = outerBox
                    Box q1 q2 = runSection enclosedSect m
                in Box (minPoint p1 q1) (maxPoint p2 q2)

-- | Get the cached axis-aligned bounding box of an image.
getSection :: Image -> AxisBox
getSection (Image ab _) = ab

getShapeSection :: Shape -> Section
getShapeSection (AtomicShape _ s)      = getAtomicSection s
getShapeSection (Overlay b1 s1 b2 s2)  = overlaySection b1 (getShapeSection s1) b2 (getShapeSection s2)
getShapeSection (Translate s tr)       = translateSection tr (getShapeSection s)
getShapeSection (Scale s sf)           = scaleSection sf (getShapeSection s)
getShapeSection (Rotate s angle)       = rotateSection angle (getShapeSection s)
getShapeSection (Crop points s)        = minSection (pointsToSection' points) (getShapeSection s)
getShapeSection (EmptyShape (Point w h)) = dimToSection (w, h)

getAtomicSection :: AtomicShape -> Section
getAtomicSection (Polygon _ points)  = foldMap1 getSection' points
getAtomicSection (Line _ p1 p2)      = pointsToSection p1 p2
getAtomicSection (Curve _ cs)        = getCurveSegmentSection cs
getAtomicSection (NP npShape m)      = getNPAtomicSection m npShape

-- | Apply an 'NP' shape's local transform by composing it into the query
-- transform of an existing 'Section'.
applyM2x2 :: M2x2 -> Section -> Section
applyM2x2 m sect = Section $ \q -> runSection sect (q <> m)

getNPAtomicSection :: M2x2 -> NPAtomicShape -> Section
getNPAtomicSection m (Ellipse wedge _) = applyM2x2 m $ getEllipseSection wedge
getNPAtomicSection m (Text shape _)    = applyM2x2 m $ getTextSection shape
getNPAtomicSection m (Bitmap bd)       = applyM2x2 m $ getBitmapSection bd

getBitmapSection :: BitmapData -> Section
getBitmapSection bd = dimToSection (fromIntegral (bitmapWidth bd), fromIntegral (bitmapHeight bd))

-- | The bounding box of a text shape rasterised at 'referenceTextSize'.
-- The 'NP' transform scales this up to the text's actual displayed size.
getTextSection :: TextShape -> Section
getTextSection (TextShape txt (TextInfo font _ _ _)) =
  let bb = stringBoundingBox font 96 (PointSize referenceTextSize) (T.unpack txt)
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

unitCirclePointAt :: Angle -> Point
unitCirclePointAt angle = Point (A.cos angle) (A.sin angle)

extremaAngles :: [Angle]
extremaAngles =
  [ A.atan2 1    0
  , A.atan2 0    1
  , A.atan2 (-1) 0
  , A.atan2 0  (-1)
  ]

-- | Section of the unit circle (radius 1), optionally restricted to the
-- pie-slice from angle 0 to the given wedge angle.  The 'NP' transform
-- scales/rotates/shears this into the final ellipse.
getEllipseSection :: Maybe Angle -> Section
getEllipseSection Nothing = Section $ \(M2x2 (Vector a c) (Vector b d)) ->
  let topX = sqrt (a^(2::Int) + b^(2::Int))
      topY = sqrt (c^(2::Int) + d^(2::Int))
  in Box (Point (-topX) (-topY)) (Point topX topY)
getEllipseSection (Just wedgeAngle) =
  pointsToSection' $
    (Point 0 0) :|
      [ unitCirclePointAt A.zero
      , unitCirclePointAt wedgeAngle
      ]
      ++ [ unitCirclePointAt a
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
shapeToImage shape = Image' (AxisBox $ runSection (getShapeSection shape) mempty) shape

imageHeight :: Image -> Float
imageHeight = sectionHeight . getSection

imageWidth :: Image -> Float
imageWidth = sectionWidth . getSection

getTransformedSection :: ShapeF AxisBox Section -> Section
getTransformedSection (AtomicShapeF _ atomicShape) = getAtomicSection atomicShape
getTransformedSection (OverlayF b1 s1 b2 s2)   = overlaySection b1 s1 b2 s2
getTransformedSection (TranslateF sect tr)    = translateSection tr sect
getTransformedSection (ScaleF sect sc)        = scaleSection sc sect
getTransformedSection (RotateF sect angle)    = rotateSection angle sect
getTransformedSection (CropF points sect)    = minSection (pointsToSection' points) sect
getTransformedSection (EmptyShapeF (Point w h))   = dimToSection (w, h)

useTransformation :: ShapeF AxisBox Image -> Image
useTransformation img = Image'
  { boundingBox = AxisBox $ runSection sect mempty
  , shape = Shape $ fmap shape img
  }
  where sect = getTransformedSection (getShapeSection . shape <$> img)
