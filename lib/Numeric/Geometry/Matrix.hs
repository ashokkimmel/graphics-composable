module Numeric.Geometry.Matrix where
import Numeric.Geometry.Angle (Angle)
import Numeric.Geometry.Angle qualified as A
import Numeric.Geometry (type Vector, data Vector, ScaleFactor(ScaleFactor), Translation(Translation))
type V2 = Vector 
pattern V2 :: Float -> Float -> Vector
pattern V2 a b = Vector a b 
{-# COMPLETE V2 #-}
data M2x2 = M2x2 !V2 !V2 deriving Show 
data M2x3 = M2x3 !M2x2 !V2 deriving Show
data V3 a = V3 a a a deriving Show

-- | Multiply a 2x2 matrix (given as its two columns) by a column vector.
mulMatVec :: M2x2 -> V2 -> V2
mulMatVec (M2x2 (V2 a c) (V2 b d)) (V2 x y) = V2 (a * x + b * y) (c * x + d * y)

-- | Multiply two 2x2 matrices, each given as a pair of columns.
mulMat :: M2x2 -> M2x2 -> M2x2
mulMat m (M2x2 c0 c1) = M2x2 (mulMatVec m c0) (mulMatVec m c1)

-- | The 2x2 identity matrix.
identityM2x2 :: M2x2
identityM2x2 = M2x2 (V2 1 0) (V2 0 1)

-- | The 2x2 rotation matrix for a given angle.
rotationMatrix :: Angle -> M2x2
rotationMatrix theta = M2x2 (V2 (A.cos theta) (A.sin theta)) (V2 (-(A.sin theta)) (A.cos theta))

instance Semigroup M2x2 where
  (<>) = mulMat
instance Monoid M2x2 where
  mempty = identityM2x2


-- | Apply a 2x3 affine transform (a 2x2 matrix followed by a translation) to a vector.
mulM2x3Vec :: M2x3 -> V2 -> V2
mulM2x3Vec (M2x3 m t) v = mulMatVec m v <> t

-- | Embed a 2x2 matrix as a 2x3 affine matrix with no translation.
toM2x3 :: M2x2 -> M2x3
toM2x3 m = M2x3 m mempty

-- | The 2x3 identity transform.
identityM2x3 :: M2x3
identityM2x3 = toM2x3 identityM2x2

-- | The 2x3 affine transform that rotates by a given angle, with no translation.
rotationM2x3 :: Angle -> M2x3
rotationM2x3 = toM2x3 . rotationMatrix

-- | The 2x2 scaling matrix for a given scale factor.
scaleMatrix :: ScaleFactor -> M2x2
scaleMatrix (ScaleFactor x y) = M2x2 (V2 x 0) (V2 0 y)

-- | The 2x3 affine transform that scales by a given factor, with no translation.
scaleM2x3 :: ScaleFactor -> M2x3
scaleM2x3 = toM2x3 . scaleMatrix

-- | The 2x3 affine transform that translates by a given vector, with no scaling or rotation.
translationM2x3 :: Translation -> M2x3
translationM2x3 (Translation x y) = M2x3 identityM2x2 (V2 x y)

-- | Compose two affine transforms, where each @M2x3 m t@ maps @x@ to @m \`mulMatVec\` x \`addV2\` t@.
-- The result applies the second transform first, then the first.
mulM2x3 :: M2x3 -> M2x3 -> M2x3
mulM2x3 (M2x3 m1 t1) (M2x3 m2 t2) = M2x3 (mulMat m1 m2) (mulMatVec m1 t2 <> t1)

instance Semigroup M2x3 where
  (<>) = mulM2x3
instance Monoid M2x3 where
  mempty = identityM2x3

-- | The two rows of a 2x3 affine matrix, e.g. for sending to a shader as @vec3@ uniforms.
toRows :: M2x3 -> (V3 Float, V3 Float)
toRows (M2x3 (M2x2 (V2 a c) (V2 b d)) (V2 tx ty)) = (V3 a b tx, V3 c d ty)
