module Graphics.Compose.Internal.Picture.Geometry 
    ( Point(..)
    , Vector(Vector',Vector)
    , Translation(Translation,Translation')
    , ScaleFactor(ScaleFactor,ScaleFactor')
    , scaleVector
    , RotateTranslate
    , RotateScaleTranslate
    , ScaleTranslate
    , RotateScale
    , scale
    , translate
    , rotate
    ) where
import Numeric.Geometry.Angle (Angle)
import qualified Numeric.Geometry.Angle as A
-- | A 2-D point.  @Point x y@ — X increases rightward, Y increases upward.
-- A point differs from a vector in that a point is an absolute position, while a vector is a relative displacement.
data Point = Point !Float !Float deriving Show
newtype Vector = Vector' { toPoint :: Point } deriving Show

pattern Vector :: Float -> Float -> Vector
pattern Vector x y = Vector' (Point x y)
{-# COMPLETE Vector #-}


newtype Translation = Translation' Vector 
pattern Translation :: Float -> Float -> Translation 
pattern Translation x y = Translation' (Vector x y)  
{-# COMPLETE Translation #-}
instance Semigroup Translation where
  Translation x1 y1 <> Translation x2 y2 = Translation (x1 + x2) (y1 + y2)
instance Show Translation where
  show (Translation x y) = "Translation " ++ show x ++ " " ++ show y
newtype ScaleFactor = ScaleFactor' Vector
pattern ScaleFactor :: Float -> Float -> ScaleFactor
pattern ScaleFactor x y = ScaleFactor' (Vector x y)
{-# COMPLETE ScaleFactor #-}
instance Show ScaleFactor where
  show (ScaleFactor x y) = "ScaleFactor " ++ show x ++ " " ++ show y
instance Semigroup ScaleFactor where
  ScaleFactor x1 y1 <> ScaleFactor x2 y2 = ScaleFactor (x1 * x2) (y1 * y2)
scaleVector :: ScaleFactor -> Vector -> Vector
scaleVector (ScaleFactor x y) (Vector x' y') = Vector (x * x') (y * y')
data Transform rotate scale translate = Transform
  { tRotate :: rotate
  , tScale :: scale
  , tTranslate :: translate
  } deriving Show
type RotateTranslate = Transform Angle () Translation
type RotateScaleTranslate = Transform Angle ScaleFactor Translation
type ScaleTranslate = Transform () ScaleFactor Translation
type RotateScale = Transform Angle ScaleFactor ()
scale :: ScaleFactor -> Transform a ScaleFactor b -> Transform a ScaleFactor b
scale s t = t { tScale = s <> tScale t }
translate :: Translation -> Transform a b Translation -> Transform a b Translation
translate tr t = t { tTranslate = tr <> tTranslate t }
rotate :: Angle -> Transform Angle a b -> Transform Angle a b
rotate r t = t { tRotate = r A.+ tRotate t }