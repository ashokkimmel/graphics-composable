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
  (module Graphics.Compose.Internal.Picture.Data
  , module Graphics.Compose.Internal.Picture.Geometry 
  , Shape'(runShape,Shape,Overlay,AtomicShape,Translate,Scale,Rotate,EmptyShape,Crop)
  ) where
import Graphics.Compose.Internal.Picture.Geometry hiding (scale,translate,rotate)
import Data.List.NonEmpty (NonEmpty)
import Graphics.Compose.Internal.Picture.Bitmap (BitmapData)
import Data.Text (Text)
import Graphics.Text.TrueType (Font)
import Numeric.Geometry.Angle qualified as A 
import Numeric.Geometry.Angle (Angle)

-- | RGBA colour with each channel in the range @[0, 1]@.
-- Construct values with 'RGBA01', 'RGB255', etc. from "Graphics.Compose.Color".
data Color = Color !Float !Float !Float !Float deriving Show
-- | The two colours needed to draw a filled shape with an outline.
data ShapeColors = ShapeColors
  { fillColor    :: Maybe Color  -- ^ Interior fill colour.
  , outlineColor :: Maybe Color  -- ^ Perimeter / stroke colour.
  } deriving Show

data AntiAlias = NoAntiAlias | AntiAlias deriving (Eq, Show)

-- | Axis-aligned bounding box at a given axis angle.
-- All coordinates are in shape-space (Y axis points upward, origin at centre).
data Box = Box
  { bottomLeft :: Point  -- ^ Lower-left corner.
  , topRight   :: Point  -- ^ Upper-right corner.
  } deriving Show
newtype AxisBox = AxisBox { runAxisBox :: Box } deriving Show
-- | Bounding box as a function of a linear transform applied to the shape.
-- @runSection mempty@ gives the standard axis-aligned box.
newtype Section = Section { runSection :: M2x2 -> Box }
getAxisBox :: Section -> AxisBox
getAxisBox (Section s) = AxisBox (s mempty)

maxPoint :: Point -> Point -> Point
maxPoint (Point x1 y1) (Point x2 y2) = Point (max x1 x2) (max y1 y2)

minPoint :: Point -> Point -> Point
minPoint (Point x1 y1) (Point x2 y2) = Point (min x1 x2) (min y1 y2)

instance Semigroup AxisBox where
  AxisBox (Box p1 p2) <> AxisBox (Box q1 q2) =
    AxisBox $ Box (minPoint p1 q1) (maxPoint p2 q2)

instance Semigroup Section where
  s1 <> s2 = Section $ \a ->
    let Box p1 p2 = runSection s1 a
        Box q1 q2 = runSection s2 a
    in Box (minPoint p1 q1) (maxPoint p2 q2)

-- | A renderable picture together with its axis-aligned bounding box.
-- The bounding box drives all layout combinators (@above@, @beside@, etc.).
data Image = Image'
  { boundingBox :: AxisBox  -- ^ Cached axis-aligned bounding box.
  , shape       :: Shape
  } deriving Show
pattern Image :: AxisBox -> Shape -> Image
pattern Image s sh <- Image' s sh
{-# COMPLETE Image #-}
-- | Overlay two images, taking the union of their bounding boxes.
-- Each side's own (cached, untransformed) box is kept on the resulting
-- 'Overlay' node so that later bounding-box queries (e.g. after a rotation)
-- can cheaply tell when one side's box already encloses the other's,
-- letting them skip recomputing the enclosed side's section.
combineImage :: Image -> Image -> Image
combineImage (Image s1 sh1) (Image s2 sh2) = Image' (s1 <> s2) (Overlay s1 sh1 s2 sh2)


-- | The tree of drawing commands that make up an image.
data ShapeF x a
  = AtomicShapeF AntiAlias AtomicShape
  | OverlayF x a x a
  | TranslateF a Translation
  | ScaleF a ScaleFactor
  | RotateF a Angle
  | EmptyShapeF Point -- Size
  | CropF (NonEmpty Point) a
  deriving (Functor, Foldable, Traversable,Show)
data Shape' x = Shape {runShape :: (ShapeF x (Shape' x))} deriving Show
-- | @x@ caches each 'Overlay' branch's own axis-aligned bounding box.
type Shape = Shape' AxisBox
hylo :: Functor f => (a -> f a) -> (f b -> b) -> a -> b
hylo coalg alg = go where
  go x = alg (fmap go (coalg x))
pattern AtomicShape :: AntiAlias -> AtomicShape -> Shape
pattern AtomicShape aa s = Shape (AtomicShapeF aa s)
-- | Overlay two shapes, each tagged with its own cached bounding box.
pattern Overlay :: AxisBox -> Shape -> AxisBox -> Shape -> Shape
pattern Overlay b1 s1 b2 s2 = Shape (OverlayF b1 s1 b2 s2)
pattern Translate :: Shape -> Translation -> Shape
pattern Translate s tr <- Shape (TranslateF s tr) where
  Translate s tr = Shape (TranslateF s tr)
pattern Scale :: Shape -> ScaleFactor -> Shape
pattern Scale s sf = Shape (ScaleF s sf)
pattern EmptyShape :: Point -> Shape
pattern EmptyShape wh = Shape (EmptyShapeF wh)
pattern Crop :: NonEmpty Point -> Shape -> Shape
pattern Crop points s = Shape (CropF points s)
pattern Rotate :: Shape -> Angle -> Shape
pattern Rotate s a = Shape (RotateF s a)
{-# COMPLETE AtomicShape, Overlay, Translate, Scale, Rotate, EmptyShape, Crop #-}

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
  | NP NPAtomicShape M2x2                       -- ^ Non-polygon primitives (ellipse, text, bitmap), placed by a 2x2 transform.
  deriving Show

-- | The point size that text is rasterised at before the 'NP' transform is applied.
referenceTextSize :: Float
referenceTextSize = 64

-- | Font weight variants for 'TextInfo'.
data FontWeight = Regular | Bold   deriving (Show, Eq, Ord)

-- | Font style variants for 'TextInfo'.
data FontStyle  = Normal  | Italic deriving (Show, Eq, Ord)

-- | Font styling metadata attached to a 'TextShape'.
data TextInfo = TextInfo
  { fontOf     :: Font  -- ^ Font family.
  , fontWeight :: FontWeight    -- ^ Regular or Bold.
  , fontStyle  :: FontStyle     -- ^ Normal or Italic.
  , underline  :: Bool          -- ^ Draw an underline rule.
  } deriving (Show)


data TextShape = TextShape
  { text :: Text
  , textInfo :: TextInfo
  } deriving Show

data NPAtomicShape
  = Ellipse (Maybe Angle) ShapeColors  -- ^ Unit circle (radius 1) transformed by the 'NP' matrix; @Just angle@ draws only the sector from 0 to @angle@ radians.
  | Text TextShape Color
  | Bitmap BitmapData deriving Show

boxHeight :: Box -> Float
boxHeight (Box (Point _ y1) (Point _ y2)) = abs (y2 - y1)

boxWidth :: Box -> Float
boxWidth (Box (Point x1 _) (Point x2 _)) = abs (x2 - x1)

sectionHeight :: AxisBox -> Float
sectionHeight = boxHeight . runAxisBox

sectionWidth :: AxisBox -> Float
sectionWidth = boxWidth . runAxisBox

rotatePoint :: Angle -> Point -> Point
rotatePoint angle (Point x y) =
  Point (x * A.cos angle - y * A.sin angle)
        (x * A.sin angle + y * A.cos angle)

-- | An image parameterised by window size, for use with 'displayGLFull'.
type Dynamic = (Float, Float) -> Image