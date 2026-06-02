{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE FlexibleInstances #-}
module Graphics.Compose.Internal.Picture.Transform
  ( rotate,scaleImage,translateImage,scaleImageTo
  ,Rotate) where
import Graphics.Compose.Internal.Picture.Section
import Data.List.NonEmpty (NonEmpty)
import Graphics.Compose.Internal.Picture.Data
import Data.Bifunctor (first)

class Rotate a where
  rotate :: Angle -> a -> a
  default rotate :: (Functor f, Rotate x, a ~ f x) => Angle -> a -> a
  rotate angle = fmap (rotate angle)

instance Rotate a => Rotate [a]
instance Rotate a => Rotate (NonEmpty a)
instance Rotate a => Rotate (WithAntiAlias a)
instance Rotate a => Rotate (Translated a) where 
  rotate angle (With a shape) = With (rotate angle a) (rotate angle shape)

instance Rotate Vector where
  rotate angle (Vector x y) = Vector (x * cosAngle angle - y * sinAngle angle)
                                    (x * sinAngle angle + y * cosAngle angle)

instance Rotate Translation where
  rotate angle (Translation x y) =
    let Point nx ny = rotate angle (Point x y)
    in Translation nx ny

instance Rotate ScaleFactor where
  rotate angle (ScaleFactor x y) =
    let Point nx ny = rotate angle (Point x y)
    in ScaleFactor nx ny

instance Rotate (Angled a) where
  rotate = rotateAngled
rotateAngled :: Angle -> With Angle b -> With Angle b
rotateAngled angle (WithAngle currentAngle shape) = WithAngle (currentAngle + angle) shape

instance Rotate a => Rotate (Scaled a) where
  rotate angle (WithScale x y shape) =
    let Point nx ny = rotate angle (Point x y)
    in WithScale nx ny (rotate angle shape)

instance Rotate Shape where
  rotate = rotateShape

instance Rotate AtomicShape where
  rotate = rotateAtomicShape 

instance Rotate Point where
  rotate = rotatePoint
rotatePulledPoint :: Angle -> PulledPoint -> PulledPoint
rotatePulledPoint angle (PulledPoint lp lA rp rA p) =
    PulledPoint lp (lA + angle) rp (rA + angle) (rotate angle p)
instance Rotate PulledPoint where
  rotate = rotatePulledPoint
rotateCurveSegment :: Angle -> CurveSegment -> CurveSegment
rotateCurveSegment angle (CurveSegment s sA sP e eA eP) =
    CurveSegment (rotate angle s) (sA + angle) sP (rotate angle e) (eA + angle) eP
instance Rotate CurveSegment where
  rotate = rotateCurveSegment
instance Rotate Image where 
  rotate angle (Image _ shape) = shapeToImage $ rotate angle shape
scaleImage :: ScaleFactor -> Image -> Image
scaleImage sc (Image sect shape) = Image' (scaleSection sc sect) (Scale $ With sc shape)
translateImage :: Translation -> Image -> Image
translateImage (Translation dx dy) (Image sect shape) = Image'
 (translateSection (Translation dx dy) sect) 
 (Translate $ WithTranslate dx dy shape)
-- So as not to exceed bounds or distort aspect ratio, we scale the image to fit within the target dimensions.
scaleImageTo :: Float -> Float -> Image -> Image
scaleImageTo targetWidth targetHeight img =
  let currentWidth  = sectionWidth $ getSection img
      currentHeight = sectionHeight $ getSection img
      scale = min (targetWidth / currentWidth) (targetHeight / currentHeight)
  in scaleImage (ScaleFactor scale scale) img

rotateAtomicShape :: Angle -> AtomicShape -> AtomicShape
rotateAtomicShape angle (Polygon colors points) = Polygon colors $ rotate angle <$> points
rotateAtomicShape angle (Line color p1 p2) = Line color (rotate angle p1) (rotate angle p2)
rotateAtomicShape angle (Curve color curveSegment) = Curve color (rotate angle curveSegment)
rotateAtomicShape angle (NP npAtomicShape) = NP (rotate angle npAtomicShape)

rotateShape :: Angle -> Shape -> Shape
rotateShape angle = hyloShape runShape alg where 
  alg :: ShapeF Shape -> Shape
  alg (AtomicShapeF s)   = AtomicShape (rotate angle s)
  alg (OverlayF s1 s2)   = Overlay s1 s2
  alg (TranslateF s)     = Translate $ first (rotate angle) s
  alg (ScaleF s)         = Scale     $ first (rotate angle) s 
  alg (CropF points s)   = Crop (rotate angle <$> points) s  
  alg (EmptyShapeF size) = EmptyShape $ rotate angle size