-- | A 2D image-composition library in the spirit of @2htdp\/image@ and Gloss.
--
-- Images are first-class values.  You build complex pictures by composing
-- simpler ones with layout combinators like 'overlay', 'above', and 'beside'.
-- Every image carries its own bounding box, so combinators can align images
-- automatically without you tracking pixel offsets.
--
-- == Coordinate system
--
-- The origin @(0, 0)@ is at the /centre/ of each image's bounding box.
-- The Y axis points /upward/ (the mathematical convention, matching Gloss
-- and OpenGL).  You rarely need raw coordinates; the combinators handle
-- placement for you.
--
-- == Quick start
--
-- @
-- import Graphics.Compose
-- import Graphics.Compose.Color
-- import Graphics.Compose.Internal.JuicyPixels.PNG (renderToPNG)
--
-- main :: IO ()
-- main = renderToPNG "out.png" 400 400 white $
--   overlay (text black 24 \"Hello, world!\")
--           (circle blue 80)
-- @
--
-- == Rendering backends
--
-- * __JuicyPixels__ — pure Haskell rasteriser that writes PNG/JPEG/BMP files.
--   Import "Graphics.Compose.Internal.JuicyPixels.PNG" etc.
-- * __Gloss__ — interactive window via 'display' \/ 'displayFull'.
-- * __OpenGL__ — hardware-accelerated window via 'displayGL' \/ 'displayGLFull'.
module Graphics.Compose
     -- * Core types
    ( Image
    , Color
    , Point(..)
    , Section(..)
    , displayGL
    , displayGLFull
    , renderToJPImage
    , renderToJPImageSimple
    , Dynamic
      -- * Layout
    , textWith 
      -- ** Stacking
    , overlay
    , overlayAlign
    , underlay
    , underlayAlign
    , grid
    , gridAlign
      -- ** Vertical
    , above
    , aboveAlign
      -- ** Horizontal
    , beside
    , besideAlign
      -- ** Alignment control
    , HorizontalAlignment(..)
    , VerticalAlignment(..)
      -- * Transforms
    , rotate
    , scale
      -- * Cropping
    , crop
    , cropAll
    , cropLeft
    , cropRight
    , cropTop
    , cropBottom
      -- * Primitives
    , circle
    , ellipse
    , line
    , polygon
    , rectangle
      -- * Dimensions
    , imageHeight
    , imageWidth
      -- * Colour helpers
    , data RGBA01
    , data RGBA255
    , data RGB01
    , data RGB255
    , subPoints
    , unList 
    , disp
    ) where

import Graphics.Compose.Image
import Graphics.Compose.Internal.Picture
import Graphics.Compose.Internal.OpenGL.JuicyPixels 
import Graphics.Compose.Window
import Graphics.Compose.Color (white)

disp :: Image -> IO ()
disp = displayGLFull (800,800) white 