module Graphics.Compose.Internal.Gloss.Picture
  ( toPictureScaled
  , toPictureRotated
  , toPictureTranslated
  , toPictureImage
  , toPictureShape
  , toPictureAtomicShape
  , toPictureNPAtomicShape
  , pointToGlossPoint
  ) where

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Graphics.Compose.Internal.Gloss.Gloss qualified as ComposeGloss
import Graphics.Compose.Internal.Picture.Data
import Graphics.Compose.Internal.Picture.Section (sectionCenter)
import Graphics.Gloss qualified as Gloss

toPictureScaled :: (a -> Gloss.Picture) -> Scaled a -> Gloss.Picture
toPictureScaled f (WithScale x y shape) = Gloss.scale x y (f shape)

toPictureRotated :: (a -> Gloss.Picture) -> Angled a -> Gloss.Picture
toPictureRotated f (WithAngle angle shape) = Gloss.rotate (angToDeg angle) (f shape)

toPictureTranslated :: (a -> Gloss.Picture) -> Translated a -> Gloss.Picture
toPictureTranslated f (WithTranslate x y shape) = Gloss.translate x y (f shape)

toPictureImage :: Image -> Gloss.Picture
toPictureImage (Image box shp) =
  let Vector xc yc = sectionCenter box
  in toPictureShape (Translate $ WithTranslate (-xc) (-yc) shp)

toPictureShape :: Shape -> Gloss.Picture
toPictureShape (AtomicShape x) = uncurryWith toPictureAtomicShape x
toPictureShape (Overlay s1 s2) = Gloss.pictures [toPictureShape s2, toPictureShape s1]
toPictureShape (Translate s) = toPictureTranslated toPictureShape s
toPictureShape (Scale s) = toPictureScaled toPictureShape s
toPictureShape (Crop _ s) = toPictureShape s
toPictureShape (EmptyShape _) = Gloss.blank

toPictureAtomicShape :: AntiAlias -> AtomicShape -> Gloss.Picture
toPictureAtomicShape _ (Line color p1 p2) =
  Gloss.color (toGlossColor color) $ Gloss.Line [pointToGlossPoint p1, pointToGlossPoint p2]
toPictureAtomicShape antiAlias (NP s) = toPictureRotated (toPictureNPAtomicShape antiAlias) s
toPictureAtomicShape _ (Polygon (ShapeColors fillColor outlineColor) points) =
  let glossPoints = pointToGlossPoint . point <$> points
      polygonPath = Gloss.Polygon (NE.toList glossPoints)
  in Gloss.pictures
      [ Gloss.color (toGlossColor fillColor) polygonPath
      , Gloss.color (toGlossColor outlineColor) (Gloss.lineLoop (NE.toList glossPoints))
      ]
toPictureAtomicShape _ (Curve color (CurveSegment start _ _ end _ _)) =
  Gloss.color (toGlossColor color) $ Gloss.Line [pointToGlossPoint start, pointToGlossPoint end]

toPictureNPAtomicShape :: AntiAlias -> NPAtomicShape -> Gloss.Picture
toPictureNPAtomicShape _ (Ellipse (WithShapeColors filled outline (WithThickness mfloat (EllipseShape w h wedge)))) =
  case wedge of
    Nothing -> Gloss.scale 1 (h / w) $ ComposeGloss.circleColor (toGlossColor filled) (toGlossColor outline) mfloat (w / 2)
    Just wedgeAngle -> Gloss.scale 1 (h / w) $ ComposeGloss.arcColor (toGlossColor filled) (toGlossColor outline) mfloat 0 wedgeAngle (w / 2)
toPictureNPAtomicShape _ (Text (WithLineColor color (TextShape text yScale size _))) =
  Gloss.Scale (size / 119.05) (yScale * size / 119.05) $ Gloss.color (toGlossColor color) $ Gloss.Text (T.unpack text)
toPictureNPAtomicShape _ (Bitmap x) = toPictureScaled Gloss.Bitmap x

pointToGlossPoint :: Point -> (Float, Float)
pointToGlossPoint (Point x y) = (x, y)
