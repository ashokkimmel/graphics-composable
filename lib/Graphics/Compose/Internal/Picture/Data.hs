{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeData #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
module Graphics.Compose.Internal.Picture.Data
  ( Color
  , ShapeColors(..)
  , toGlossColor, fromGlossColor
  , AntiAlias(..)
  , Tag(..)
  , type Translate', type Scale', type Thickness'
  , Vector(..), Translation, ScaleFactor, Thickness
  , pattern Translation, pattern ScaleFactor, pattern Thickness
  , WithThickness, WithShapeColors, WithLineColor, Angled, Scaled, Translated, WithAntiAlias
  , With(..)
  , hyloShape
  , pattern WithAngle, pattern WithScale, pattern WithAntiAlias, pattern WithTranslate
  , pattern WithShapeColors, pattern WithThickness, pattern WithLineColor, pattern With_
  , Section(..)
  , ShapeF(..)
  , TupleLike(..), put, uncurryWith, lensTuple
  , maxPoint, minPoint,addPoints,rotatePoint
  , Image(..), combineImage
  , Shape(runShape,Shape,Overlay,AtomicShape,Translate,Scale,EmptyShape,Crop), mapShape, mapShape'
  , PulledPoint(..), Point(..), CurveSegment(..)
  , Angle
  , sinAngle, cosAngle, tanAngle
  , degToAngle, radToAngle, angToRad, angToDeg
  , AtomicShape(..), EllipseShape(..)
  , FontWeight(..), FontStyle(..), TextInfo(..), defaultTextInfo
  , TextShape(..), NPAtomicShape(..)
  , sectionHeight, sectionWidth,mapPoint
  ) where
import Graphics.Compose.Internal.Picture.Geometry
import Data.Bifunctor
import Data.Functor (($>))
import Data.List.NonEmpty (NonEmpty)
import Graphics.Gloss (BitmapData)
import Graphics.Gloss qualified as Gloss
import Graphics.Rendering.OpenGL (Color4)
import Graphics.Rendering.OpenGL qualified as GL
import Data.Text (Text)
import Graphics.Text.TrueType (Font)
import Graphics.Compose.Internal.JuicyPixels.Font (defaultFont)

-- | RGBA colour with each channel in the range @[0, 1]@.
-- Construct values with 'RGBA01', 'RGB255', etc. from "Graphics.Compose.Color".
type Color = Color4 Float

-- | The two colours needed to draw a filled shape with an outline.
data ShapeColors = ShapeColors
  { fillColor    :: Color  -- ^ Interior fill colour.
  , outlineColor :: Color  -- ^ Perimeter / stroke colour.
  } deriving Show

-- | Convert to a Gloss 'Gloss.Color'.
toGlossColor :: Color -> Gloss.Color
toGlossColor (GL.Color4 r g b a) = Gloss.makeColor r g b a

-- | Convert from a Gloss 'Gloss.Color'.
fromGlossColor :: Gloss.Color -> Color
fromGlossColor c = let (r, g, b, a) = Gloss.rgbaOfColor c in GL.Color4 r g b a

data AntiAlias = NoAntiAlias | AntiAlias deriving (Eq, Show)

newtype Tag a b = Tag { unTag :: b }
  deriving (Functor, Foldable, Traversable,Show)

instance Bifunctor Tag where
  bimap _ g (Tag b) = Tag (g b)

type data Translate'
type data Scale'
type data Thickness'

type Translation = Tag Translate' Vector
type ScaleFactor = Tag Scale' Vector
type Thickness = Tag Thickness' (Maybe Float)

pattern Translation :: Float -> Float -> Translation
pattern Translation x y = Tag (Vector x y)

pattern ScaleFactor :: Float -> Float -> ScaleFactor
pattern ScaleFactor x y = Tag (Vector x y)

pattern Thickness :: Maybe Float -> Thickness
pattern Thickness t = Tag t

{-# COMPLETE Translation #-}
{-# COMPLETE ScaleFactor #-}
{-# COMPLETE Thickness #-}

type WithThickness = With Thickness
type WithShapeColors = With ShapeColors
type WithLineColor = With Color
type Angled = With Angle
type Scaled = With ScaleFactor
type Translated = With Translation
type WithAntiAlias = With AntiAlias

data With a b = With
  { something :: a
  , dataOf :: b
  }
  deriving (Functor,Show,Foldable,Traversable)

instance Bifunctor With where
  bimap f g (With a b) = With (f a) (g b)

pattern WithAngle :: Angle -> b -> With Angle b
pattern WithAngle a b = With a b

pattern WithScale :: Float -> Float -> b -> Scaled b
pattern WithScale x y z = With (ScaleFactor x y) z

pattern WithAntiAlias :: AntiAlias -> b -> With AntiAlias b
pattern WithAntiAlias a b = With a b

pattern WithTranslate :: Float -> Float -> b -> Translated b
pattern WithTranslate x y z = With (Translation x y) z

pattern WithShapeColors :: Color -> Color -> b -> WithShapeColors b
pattern WithShapeColors fill outline shape = With (ShapeColors fill outline) shape

pattern WithThickness :: Maybe Float -> b -> WithThickness b
pattern WithThickness thickness shape = With (Thickness thickness) shape

pattern WithLineColor :: Color -> b -> WithLineColor b
pattern WithLineColor color shape = With color shape

{-# COMPLETE WithAngle #-}
{-# COMPLETE WithScale #-}
{-# COMPLETE WithAntiAlias #-}
{-# COMPLETE WithThickness #-}
{-# COMPLETE WithShapeColors #-}
{-# COMPLETE WithLineColor #-}
{-# COMPLETE WithTranslate #-}

pattern With_ :: b -> With a b
pattern With_ a <- With _ a

{-# COMPLETE With_ #-}

-- | Axis-aligned bounding box.
-- All coordinates are in shape-space (Y axis points upward, origin at centre).
data Section = Section
  { bottomLeft :: Point  -- ^ Lower-left corner.
  , topRight   :: Point  -- ^ Upper-right corner.
  } deriving Show

class Functor f => TupleLike f where
  extract :: f a -> a

instance TupleLike (With a) where
  extract (With _ shape) = shape

instance TupleLike (Tag a) where
  extract (Tag shape) = shape

instance TupleLike ((,) a) where
  extract (_, shape) = shape

put :: TupleLike f => f a -> b -> f b
put = ($>)
{-# INLINE put #-}

uncurryWith :: (a -> b -> c) -> With a b -> c
uncurryWith f (With a b) = f a b

lensTuple :: Functor f => (a -> f b) -> (With e a -> f (With e b))
lensTuple f a = fmap (put a) (f $ extract a)

maxPoint :: Point -> Point -> Point
maxPoint (Point x1 y1) (Point x2 y2) = Point (max x1 x2) (max y1 y2)

minPoint :: Point -> Point -> Point
minPoint (Point x1 y1) (Point x2 y2) = Point (min x1 x2) (min y1 y2)

instance Semigroup Section where
  (Section p1 p2) <> (Section q1 q2) =
    let bl = minPoint p1 q1
        tr = maxPoint p2 q2
    in Section bl tr

-- | A renderable picture together with its axis-aligned bounding box.
-- The bounding box drives all layout combinators (@above@, @beside@, etc.).
data Image = Image
  { boundingBox :: Section  -- ^ Tight bounding box of the image content.
  , shape       :: Shape
  } deriving Show

-- | Overlay two images, taking the union of their bounding boxes.
combineImage :: Image -> Image -> Image
combineImage (Image s1 sh1) (Image s2 sh2) = Image (s1 <> s2) (Overlay sh1 sh2)

-- | The tree of drawing commands that make up an image.
data ShapeF a
  = AtomicShapeF (WithAntiAlias AtomicShape)
  | OverlayF a a 
  | TranslateF (Translated a)
  | ScaleF (Scaled a)
  | EmptyShapeF Point -- Size 
  | CropF (NonEmpty Point) a
  deriving (Functor, Foldable, Traversable,Show)
data Shape = Shape {runShape :: (ShapeF Shape)} deriving Show 
hyloShape :: (a -> ShapeF a) -> (ShapeF b -> b) -> a -> b 
hyloShape coalg alg = go where 
  go x = alg (fmap go (coalg x))
pattern AtomicShape :: WithAntiAlias AtomicShape -> Shape
pattern AtomicShape s = Shape (AtomicShapeF s)
pattern Overlay :: Shape -> Shape -> Shape
pattern Overlay s1 s2 = Shape (OverlayF s1 s2)
pattern Translate :: Translated Shape -> Shape
pattern Translate s = Shape (TranslateF s)
pattern Scale :: Scaled Shape -> Shape
pattern Scale s = Shape (ScaleF s)
pattern EmptyShape :: Point -> Shape
pattern EmptyShape wh = Shape (EmptyShapeF wh)
pattern Crop :: NonEmpty Point -> Shape -> Shape
pattern Crop points s = Shape (CropF points s)
{-# COMPLETE AtomicShape, Overlay, Translate, Scale, EmptyShape, Crop #-}

instance Semigroup Shape where
  s1 <> s2 = Overlay s1 s2

mapShape
  :: forall c.
     (c Translation, c ScaleFactor, c (NonEmpty Point), c AtomicShape,c Point)
  => (forall a. c a => a -> a)
  -> Shape
  -> Shape
mapShape f (AtomicShape s) = AtomicShape $ f <$> s
mapShape f (Overlay s1 s2) = Overlay (mapShape @c f s1) (mapShape @c f s2)
mapShape f (Translate s) = Translate $ mapShape' @c f s
mapShape f (Scale s) = Scale $ mapShape' @c f s
mapShape f (Crop points s) = Crop (f points) (mapShape @c f s)
mapShape f (EmptyShape wh) = EmptyShape $ f wh

mapShape'
  :: forall c x.
     (c Translation, c ScaleFactor, c (NonEmpty Point), c AtomicShape, c x,c Point)
  => (forall a. c a => a -> a)
  -> With x Shape
  -> With x Shape
mapShape' f = bimap f (mapShape @c f)
{-# INLINE mapShape #-}

-- | A polygon vertex with optional Bézier control handles.
-- @lpull@ / @rpull@ are the magnitudes of the left and right handles;
-- @langle@ / @rangle@ are their angles.  Set both pulls to 0 for a sharp
-- corner (equivalent to a plain 'Point').
data PulledPoint = PulledPoint
  { lpull  :: Float  -- ^ Left-handle magnitude.
  , langle :: Angle  -- ^ Left-handle direction.
  , rpull  :: Float  -- ^ Right-handle magnitude.
  , rangle :: Angle  -- ^ Right-handle direction.
  , point  :: Point  -- ^ The vertex itself.
  } deriving Show


-- | Vector addition of two points.
addPoints :: Vector -> Point -> Point
addPoints (Vector x1 y1) (Point x2 y2) = Point (x1 + x2) (y1 + y2)

-- | Apply independent functions to the X and Y coordinates.
mapPoint :: (Float -> Float) -> (Float -> Float) -> Point -> Point
mapPoint f g (Point x y) = Point (f x) (g y)
data CurveSegment = CurveSegment
  { start :: Point
  , sAngle :: Angle
  , sPull :: Float
  , end :: Point
  , eAngle :: Angle
  , ePull :: Float
  }deriving Show


-- | A single indivisible drawing primitive.
data AtomicShape
  = Polygon ShapeColors (NonEmpty PulledPoint)  -- ^ Filled polygon with optional Bézier edges.
  | Line Color Point Point                      -- ^ Straight line segment.
  | Curve Color CurveSegment                    -- ^ Cubic Bézier curve.
  | NP (Angled NPAtomicShape)                   -- ^ Non-polygon primitives (ellipse, text, bitmap).
  deriving Show

-- | Parameters for an ellipse or pie-slice.
data EllipseShape = EllipseShape
  { width  :: Float        -- ^ Total width (diameter on X axis).
  , height :: Float        -- ^ Total height (diameter on Y axis).
  , wedge  :: Maybe Float  -- ^ If @Just angle@, draw only the sector from 0 to @angle@ radians.
  } deriving Show

-- | Font weight variants for 'TextInfo'.
data FontWeight = Regular | Bold   deriving (Show, Eq, Ord)

-- | Font style variants for 'TextInfo'.
data FontStyle  = Normal  | Italic deriving (Show, Eq, Ord)

-- | Font styling metadata attached to a 'TextShape'.
-- Use 'defaultTextInfo' and override individual fields as needed.
data TextInfo = TextInfo
  { fontOf     :: Font  -- ^ Font family name.
  , fontWeight :: FontWeight    -- ^ Regular or Bold.
  , fontStyle  :: FontStyle     -- ^ Normal or Italic.
  , underline  :: Bool          -- ^ Draw an underline rule.
  } deriving (Show)

-- | Default text styling: bundled font, regular weight, normal style, no underline.
defaultTextInfo :: TextInfo
defaultTextInfo = TextInfo
  { fontOf     = defaultFont 
  , fontWeight = Regular
  , fontStyle  = Normal
  , underline  = False
  }

data TextShape = TextShape
  { text :: Text
  , yScale :: Float
  , size :: Float
  , textInfo :: TextInfo
  } deriving Show

data NPAtomicShape
  = Ellipse (WithShapeColors (WithThickness EllipseShape))
  | Text (WithLineColor TextShape)
  | Bitmap (Scaled BitmapData) deriving Show

sectionHeight :: Section -> Float
sectionHeight (Section (Point _ y1) (Point _ y2)) = abs (y2 - y1)

sectionWidth :: Section -> Float
sectionWidth (Section (Point x1 _) (Point x2 _)) = abs (x2 - x1)

rotatePoint :: Angle -> Point -> Point
rotatePoint angle (Point x y) =
  Point (x * cosAngle angle - y * sinAngle angle)
        (x * sinAngle angle + y * cosAngle angle)