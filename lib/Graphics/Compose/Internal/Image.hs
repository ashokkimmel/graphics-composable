module Graphics.Compose.Internal.Image where
import Graphics.Compose.Internal.Picture hiding (rotate)
import Graphics.Compose.Internal.Picture.Transform qualified as T
import qualified Graphics.Gloss as Gloss
import qualified Graphics.Compose.Internal.OpenGL.Render as GLRender
import Graphics.Compose.Internal.OpenGL.Render (displayGL')
import Graphics.Compose.Internal.OpenGL.State qualified as RS
import qualified Graphics.Compose.Internal.JuicyPixels.Render as JPRender
import qualified Data.List.NonEmpty as NE
import Data.Foldable1
import Prelude hiding (maximum, minimum)
import qualified Data.Text as T
import Codec.Picture qualified as JP
import qualified Data.Vector.Storable as VS
import Foreign (mallocForeignPtrBytes, withForeignPtr, copyBytes)
import Graphics.Gloss.Data.Bitmap (bitmapDataOfForeignPtr, BitmapFormat (..), PixelFormat (..), RowOrder (..))

-- ---------------------------------------------------------------------------
-- Alignment types
-- ---------------------------------------------------------------------------

-- | Horizontal anchor used by alignment combinators.
data HorizontalAlignment = LeftAlign | CenterAlign | RightAlign
  deriving (Eq, Show, Enum)

-- | Vertical anchor used by alignment combinators.
data VerticalAlignment = BottomAlign | MiddleAlign | TopAlign
  deriving (Eq, Show, Enum)

-- | Whether a primitive is drawn as a filled shape or an outline only.
data Mode = Outline | Fill deriving (Eq, Show, Enum)

-- ---------------------------------------------------------------------------
-- Transforms
-- ---------------------------------------------------------------------------

-- | Rotate an image clockwise by the given number of degrees.
rotate :: Float -> Image -> Image
rotate = T.rotate . degToAngle

-- | Scale an image by independent X and Y factors.
--
-- @scale 2 1@ doubles the width; @scale 1 0.5@ halves the height.
scale :: Float -> Float -> Image -> Image
scale x y = T.scaleImage (ScaleFactor x y)

-- ---------------------------------------------------------------------------
-- Alignment internals
-- ---------------------------------------------------------------------------

-- | Convert an @(HorizontalAlignment, VerticalAlignment)@ pair and a
-- 'Section' into the absolute @(x, y)@ point that the anchor refers to.
getAlignment :: (HorizontalAlignment, VerticalAlignment) -> Section -> (Float, Float)
getAlignment (ha, va) Section{bottomLeft=(Point left bottom), topRight=(Point right top)} =
    let x = left + (right - left) * case ha of
                LeftAlign   -> 0
                CenterAlign -> 0.5
                RightAlign  -> 1
        y = bottom + (top - bottom) * case va of
                BottomAlign -> 0
                MiddleAlign -> 0.5
                TopAlign    -> 1
    in (x, y)

-- ---------------------------------------------------------------------------
-- Display
-- ---------------------------------------------------------------------------

-- | Open a Gloss window and display a static image.
display :: Gloss.Display -> Gloss.Color -> Image -> IO ()
display x c = Gloss.display x c . toPictureImage

-- | Like 'display', but scales the image to fill a named window.
--
-- @displayFull (title, (w,h), (x,y)) bg img@ opens a @w×h@ window at
-- screen position @(x, y)@ and scales @img@ to fit.
displayFull :: (String, (Int, Int), (Int, Int)) -> Gloss.Color -> Image -> IO ()
displayFull (title, (w, h), (x, y)) c =
    display windowOf c . scaleImageTo (fromIntegral w) (fromIntegral h)
  where
    windowOf = Gloss.InWindow title (w, h) (x, y)

-- | Open a hardware-accelerated OpenGL window of the given size.
--
-- @displayGL (w, h) background frameLimit img@
displayGL :: (Int, Int) -> Color -> Float -> Image -> IO ()
displayGL sz col fl img = do
    state <- RS.initState
    displayGL' sz col state fl img

-- | Like 'displayGL', but scales @img@ to fill the window.
displayGLFull :: (Int, Int) -> Color -> Float -> Image -> IO ()
displayGLFull (w, h) col fl img = do
    state <- RS.initState
    GLRender.displayGL' (w, h) col state fl $ scaleImageTo (fromIntegral w) (fromIntegral h) img
blank :: Image
blank = shapeToImage (EmptyShape (Point 0 0))

-- ---------------------------------------------------------------------------
-- Alignment combinators (internal)
-- ---------------------------------------------------------------------------
unList :: ([a] -> b) -> a -> a -> b 
unList f x y = f [x, y]
-- | Place @img1@ so that its @(x1a, y1a)@ anchor coincides with the
-- @(x2a, y2a)@ anchor of @img2@.  Returns only the translated @img1@;
-- does /not/ combine the two images.
align2Image' :: (HorizontalAlignment, HorizontalAlignment)
             -> (VerticalAlignment,   VerticalAlignment)
             -> Image -> Image -> Image
align2Image' (x1a, x2a) (y1a, y2a) img1@(Image section1 _) (Image section2 _) =
    translateImage translationOf img1
  where
    (x1, y1) = getAlignment (x1a, y1a) section1
    (x2, y2) = getAlignment (x2a, y2a) section2
    translationOf = Translation (x2 - x1) (y2 - y1)
alignImages :: (HorizontalAlignment, HorizontalAlignment)
            -> (VerticalAlignment,   VerticalAlignment)
            -> [Image] -> Image
alignImages ha va = foldr (align2Image ha va) blank
-- | Align @img1@ relative to @img2@ and return the union of both images.
align2Image :: (HorizontalAlignment, HorizontalAlignment)
            -> (VerticalAlignment,   VerticalAlignment)
            -> Image -> Image -> Image
align2Image xal yal img1 img2 = align2Image' xal yal img1 img2 `combineImage` img2

duplicateTuple :: a -> (a, a)
duplicateTuple x = (x, x)

-- ---------------------------------------------------------------------------
-- Layout combinators
-- ---------------------------------------------------------------------------

-- | Place @top@ directly above @bottom@, aligned on the given horizontal axis.
aboveAlign :: HorizontalAlignment -> [Image] -> Image
aboveAlign = flip alignImages (BottomAlign, TopAlign) . duplicateTuple

-- | Place @left@ directly to the left of @right@, aligned on the given
-- vertical axis.
besideAlign :: VerticalAlignment -> [Image] -> Image
besideAlign = alignImages (RightAlign, LeftAlign) . duplicateTuple

-- | Place two images one above the other, centre-aligned.
--
-- @above top bottom@
above :: [Image] -> Image
above = aboveAlign CenterAlign

-- | Place two images side by side, middle-aligned.
--
-- @beside left right@
beside :: [Image] -> Image
beside = besideAlign MiddleAlign

-- ---------------------------------------------------------------------------
-- Stacking combinators
-- ---------------------------------------------------------------------------

-- | Draw @front@ on top of @back@, aligning both on the given anchors.
overlayAlign :: HorizontalAlignment -> VerticalAlignment -> [Image] -> Image
overlayAlign a b = alignImages (duplicateTuple a) (duplicateTuple b)

-- | Draw @front@ centred on top of @back@.
--
-- @overlay front back@
overlay :: [Image] -> Image
overlay = overlayAlign CenterAlign MiddleAlign

-- | Draw @front@ behind @back@ (argument order is reversed from 'overlay').
--
-- @underlayAlign ha va front back = overlayAlign ha va back front@
underlayAlign :: HorizontalAlignment -> VerticalAlignment -> [Image] -> Image
underlayAlign a b = overlayAlign a b . reverse 

-- | Draw @front@ centred behind @back@.
--
-- @underlay front back = overlay back front@
underlay :: [Image] -> Image
underlay = overlay . reverse

-- ---------------------------------------------------------------------------
-- Primitives
-- ---------------------------------------------------------------------------

-- | A solid circle with the given colour and radius.
circle :: Color -> Float -> Image
circle color radius = shapeToImage
    (AtomicShape (With NoAntiAlias
      (NP (WithAngle 0
        (Ellipse (WithShapeColors color color
          (WithThickness Nothing (EllipseShape (2 * radius) (2 * radius) Nothing))))))))

-- | An axis-aligned ellipse with the given colour, width, and height.
ellipse :: Color -> Float -> Float -> Image
ellipse color width height =
    Image (Section (Point (-width / 2) (-height / 2)) (Point (width / 2) (height / 2)))
      (AtomicShape (With NoAntiAlias
        (NP (WithAngle 0
          (Ellipse (WithShapeColors color color
            (WithThickness Nothing (EllipseShape width height Nothing))))))))

-- | A straight line segment between two points.
line :: Color -> Vector -> Image
line color (Vector x y) = shapeToImage (AtomicShape (With NoAntiAlias $
  Line color (Point 0 0) (Point x y)))

-- | A filled polygon.  Vertices are given in any order; the fill colour
-- is applied inside and the outline colour to the perimeter.
--
-- Returns an empty image when given zero vertices.
polygon :: Color -> Color -> [Point] -> Image
polygon fillColor outlineColor points =
    case points of
        [] -> Image (Section (Point 0 0) (Point 0 0))
                    (AtomicShape (With NoAntiAlias (Line fillColor (Point 0 0) (Point 0 0))))
        (p : ps) ->
            let nonEmptyPoints = p NE.:| ps
                minX = minimum [x | Point x _ <- nonEmptyPoints]
                maxX = maximum [x | Point x _ <- nonEmptyPoints]
                minY = minimum [y | Point _ y <- nonEmptyPoints]
                maxY = maximum [y | Point _ y <- nonEmptyPoints]
                pulledPoints = fmap (PulledPoint 0 0 0 0) nonEmptyPoints
            in Image (Section (Point minX minY) (Point maxX maxY))
                     (AtomicShape (With NoAntiAlias
                       (Polygon (ShapeColors fillColor outlineColor) pulledPoints)))

-- | An axis-aligned rectangle with the given fill colour, outline colour,
-- width, and height.  The bounding box origin is at the bottom-left corner.
rectangle :: Color -> Color -> Float -> Float -> Image
rectangle fillColor outlineColor width height =
    let points = [Point 0 0, Point width 0, Point width height, Point 0 height]
    in Image (Section (Point 0 0) (Point width height))
             (AtomicShape (With NoAntiAlias
               (Polygon (ShapeColors fillColor outlineColor)
                 (NE.fromList (map (PulledPoint 0 0 0 0) points)))))

-- ---------------------------------------------------------------------------
-- Cropping
-- ---------------------------------------------------------------------------

-- | Crop an image to a convex polygon (given in shape-local coordinates).
-- Pixels outside the polygon become transparent.
crop' :: NE.NonEmpty Point -> Image -> Image
crop' points (Image _ shape) = Image (foldMap1 pointToSection points) (Crop points shape)

-- | Like 'crop'', but the polygon vertices are interpreted relative to
-- the /centre/ of the image's bounding box rather than its origin.
crop :: NE.NonEmpty Point -> Image -> Image
crop points img = crop' (fmap (addPoints (sectionCenter (getSection img))) points) img

-- | Trim a fixed number of units from each edge.
--
-- @cropAll (left, right, top, bottom) img@
cropAll :: (Float, Float, Float, Float) -> Image -> Image
cropAll (left, right, top, bottom)
        img@(Image Section{bottomLeft = Point imgLeft imgBottom, topRight = Point imgRight imgTop} _) =
    crop' (toRectangle Section{ bottomLeft = Point (imgLeft + left)  (imgBottom + bottom)
                               , topRight   = Point (imgRight - right) (imgTop - top) }) img

-- | Trim @x@ units from the left edge.
cropLeft   :: Float -> Image -> Image
cropLeft   x = cropAll (x, 0, 0, 0)

-- | Trim @x@ units from the right edge.
cropRight  :: Float -> Image -> Image
cropRight  x = cropAll (0, x, 0, 0)

-- | Trim @y@ units from the top edge.
cropTop    :: Float -> Image -> Image
cropTop    y = cropAll (0, 0, y, 0)

-- | Trim @y@ units from the bottom edge.
cropBottom :: Float -> Image -> Image
cropBottom y = cropAll (0, 0, 0, y)

-- ---------------------------------------------------------------------------
-- Text
-- ---------------------------------------------------------------------------

-- | Render a string using the default font and styling.
--
-- @text color pointSize str@
--
-- The point size is measured in pixels at 72 DPI (1 pt = 1 px).
-- The bounding box is computed from actual font metrics, so 'above',
-- 'beside', and 'overlay' all align correctly.
text :: Color -> Float -> T.Text -> Image
text = textWith defaultTextInfo

-- | Like 'text' but with explicit 'TextInfo' for font styling
-- (weight, style, underline, font family).
textWith :: TextInfo -> Color -> Float -> T.Text -> Image
textWith info color size str =
    shapeToImage (AtomicShape (With NoAntiAlias
      (NP (WithAngle 0 (Text (WithLineColor color (TextShape str 1.0 size info)))))))

-- ---------------------------------------------------------------------------
-- Instantiation
-- ---------------------------------------------------------------------------

-- | Rasterise an 'Image' into a flat pixel bitmap and return a new 'Image'
-- that renders that bitmap.  The result is visually identical but is a single
-- atomic 'Bitmap' shape rather than a deep drawing-command tree.
--
-- Resolution is one pixel per coordinate unit.
instantiate :: Image -> IO Image
instantiate img@(Image sect _) = do
    let w    = max 1 (round (sectionWidth  sect))
        h    = max 1 (round (sectionHeight sect))
        imgW = sectionWidth  sect
        imgH = sectionHeight sect
        xs   = imgW / fromIntegral w
        ys   = imgH / fromIntegral h
        jpImg = JPRender.renderImage w h (RGBA01 0 0 0 0) img
        vec  = JP.imageData jpImg
        n    = VS.length vec
    fptr <- mallocForeignPtrBytes n
    withForeignPtr fptr $ \dst ->
        VS.unsafeWith vec $ \src ->
            copyBytes dst src n
    let fmt     = BitmapFormat { rowOrder = TopToBottom, pixelFormat = PxRGBA }
        bmpData = bitmapDataOfForeignPtr w h fmt fptr False
        Vector cx cy = sectionCenter sect
        bmpShape = Translate (WithTranslate cx cy
                     (AtomicShape (With NoAntiAlias
                       (NP (WithAngle 0 (Bitmap (WithScale xs ys bmpData)))))))
    pure $ Image sect bmpShape
