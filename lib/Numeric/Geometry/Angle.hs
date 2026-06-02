{-# LANGUAGE ExplicitNamespaces #-}
module Numeric.Geometry.Angle 
    (Angle
    , fromDeg, fromRad
    , toRad, toDeg,zero
    , (-), (+),(*),atan2,atan
    , sin, cos, tan) where 
-- | An angle stored internally in radians.
-- Not necessarily normalized to any particular range, but the trigonometric functions will work correctly regardless of the range.
-- If you use toRad or toDeg, you can convert to a specific range if needed.
-- Construct with 'fromDeg' or 'fromRad'.
import Prelude qualified as P 
import Prelude (Float, Eq, Ord, Show,(.))
newtype Angle = Angle Float
  deriving (Eq,Ord,Show)
sin, cos, tan :: Angle -> Float
sin = P.sin . toRad
cos = P.cos . toRad
tan = P.tan . toRad

-- | Convert degrees to an 'Angle'.
fromDeg :: Float -> Angle
fromDeg deg = Angle (deg P.* P.pi P./ 180)

-- | Convert radians to an 'Angle'.
fromRad :: Float -> Angle
fromRad = Angle

-- | Extract the radian value from an 'Angle'.
toRad :: Angle -> Float
toRad (Angle a) = a

-- | Convert an 'Angle' to degrees.
toDeg :: Angle -> Float
toDeg (Angle a) = a P.* 180 P./ P.pi

(+) :: Angle -> Angle -> Angle
(+) (Angle a1) (Angle a2) = Angle (a1 P.+ a2)
(-) :: Angle -> Angle -> Angle
(-) (Angle a1) (Angle a2) = Angle (a1 P.- a2)
infixl 6 +
infixl 6 -
(*) :: Angle -> Float  -> Angle
(*) (Angle a) f = Angle (a P.* f)
atan2 :: Float -> Float -> Angle
atan2 y x = fromRad (P.atan2 y x)
zero :: Angle
zero = fromRad 0
atan :: Float -> Angle
atan = fromRad . P.atan