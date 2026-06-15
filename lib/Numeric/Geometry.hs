module Numeric.Geometry
    ( Point(..)
    , Vector(Vector',Vector)
    , Translation(Translation,Translation')
    , ScaleFactor(ScaleFactor,ScaleFactor')
    , scaleVector
    ) where
-- | A 2-D point.  @Point x y@ — X increases rightward, Y increases upward.
-- A point differs from a vector in that a point is an absolute position, while a vector is a relative displacement.
data Point = Point !Float !Float deriving Show
newtype Vector = Vector' { toPoint :: Point } deriving Show

pattern Vector :: Float -> Float -> Vector
pattern Vector x y = Vector' (Point x y)
{-# COMPLETE Vector #-}

instance Semigroup Vector where
  Vector x1 y1 <> Vector x2 y2 = Vector (x1 + x2) (y1 + y2)
instance Monoid Vector where
  mempty = Vector 0 0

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
