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
    , M2x2(..)
    , identityM2x2
    , rotationM2x2
    , scaleM2x2
    , transformVector
    , transformPoint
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

-- | A 2x2 linear-transform matrix, given by its two column vectors.
data M2x2 = M2x2 !Vector !Vector deriving Show

-- | @m1 <> m2@ is the matrix that applies @m2@ then @m1@.
instance Semigroup M2x2 where
  m <> M2x2 c0 c1 = M2x2 (transformVector m c0) (transformVector m c1)

instance Monoid M2x2 where
  mempty = identityM2x2

identityM2x2 :: M2x2
identityM2x2 = M2x2 (Vector 1 0) (Vector 0 1)

-- | The 2x2 rotation matrix for a given angle.
rotationM2x2 :: Angle -> M2x2
rotationM2x2 theta = M2x2 (Vector (A.cos theta) (A.sin theta)) (Vector (-(A.sin theta)) (A.cos theta))

-- | The 2x2 scaling matrix for a given scale factor.
scaleM2x2 :: ScaleFactor -> M2x2
scaleM2x2 (ScaleFactor x y) = M2x2 (Vector x 0) (Vector 0 y)

-- | Apply a 2x2 matrix (given as its two columns) to a vector.
transformVector :: M2x2 -> Vector -> Vector
transformVector (M2x2 (Vector a c) (Vector b d)) (Vector x y) = Vector (a * x + b * y) (c * x + d * y)

-- | Apply a 2x2 matrix to a point, treating it as a vector through the origin.
transformPoint :: M2x2 -> Point -> Point
transformPoint m (Point x y) = toPoint (transformVector m (Vector x y))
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