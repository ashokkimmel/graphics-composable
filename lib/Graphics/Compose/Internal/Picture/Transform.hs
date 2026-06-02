{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE FlexibleInstances #-}
module Graphics.Compose.Internal.Picture.Transform
  ( rotateImage,rotateShape,scaleImage,translateImage,scaleImageTo,scaleAxisBox,translateAxisBox,rotateTranslation,rotateScaleFactor,rotateAngled,rotatePulledPoint,rotateCurveSegment
  ) where
import Graphics.Compose.Internal.Picture.Section
-- NonEmpty is available via other modules; no direct import needed here.
import Graphics.Compose.Internal.Picture.Data
import Numeric.Geometry.Angle (Angle)
import Numeric.Geometry.Angle qualified as A
-- Concrete rotation helpers (replacing the removed `Rotate` class and its
-- instances). These call the small, type-specific helpers below so behaviour
-- remains identical to the previous implementation.
rotateTranslation :: Angle -> Translation -> Translation
rotateTranslation angle (Translation x y) =
  let Point nx ny = rotatePoint angle (Point x y)
  in Translation nx ny

rotateScaleFactor :: Angle -> ScaleFactor -> ScaleFactor
rotateScaleFactor angle (ScaleFactor x y) =
  let Point nx ny = rotatePoint angle (Point x y)
  in ScaleFactor nx ny

rotateAngled :: Angle -> With Angle b -> With Angle b
rotateAngled angle (WithAngle currentAngle shape) = WithAngle (currentAngle A.+ angle) shape

rotatePulledPoint :: Angle -> PulledPoint -> PulledPoint
rotatePulledPoint angle (PulledPoint lp lA rp rA p) =
    PulledPoint lp (lA A.+ angle) rp (rA A.+ angle) (rotatePoint angle p)

rotateCurveSegment :: Angle -> CurveSegment -> CurveSegment
rotateCurveSegment angle (CurveSegment s sA sP e eA eP) =
    CurveSegment (rotatePoint angle s) (sA A.+ angle) sP (rotatePoint angle e) (eA A.+ angle) eP

rotateImage :: Angle -> Image -> Image
rotateImage angle (Image _ shape) = shapeToImage $ rotateShape angle shape
scaleAxisBox :: ScaleFactor -> AxisBox -> AxisBox
scaleAxisBox (ScaleFactor sx sy) (AxisBox (Box p1 p2)) =
  AxisBox $ Box (mapXY (*sx) (*sy) p1) (mapXY (*sx) (*sy) p2)

translateAxisBox :: Translation -> AxisBox -> AxisBox
translateAxisBox (Translation dx dy) (AxisBox (Box p1 p2)) =
  AxisBox $ Box (mapXY (+dx) (+dy) p1) (mapXY (+dx) (+dy) p2)

scaleImage :: ScaleFactor -> Image -> Image
scaleImage sc (Image sect shape) = Image' (scaleAxisBox sc sect) (Scale $ With sc shape)

translateImage :: Translation -> Image -> Image
translateImage tr (Image sect shape) = Image' (translateAxisBox tr sect) (Translate $ With tr shape)
-- So as not to exceed bounds or distort aspect ratio, we scale the image to fit within the target dimensions.
scaleImageTo :: Float -> Float -> Image -> Image
scaleImageTo targetWidth targetHeight img =
  let currentWidth  = sectionWidth $ getSection img
      currentHeight = sectionHeight $ getSection img
      scale = min (targetWidth / currentWidth) (targetHeight / currentHeight)
  in scaleImage (ScaleFactor scale scale) img

rotateShape :: Angle -> Shape -> Shape
rotateShape angle shape = Rotate $ With angle shape