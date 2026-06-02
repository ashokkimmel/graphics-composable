{-# LANGUAGE ScopedTypeVariables #-}
module Graphics.Compose.Internal.JuicyPixels.Render
  ( renderText
  ) where

import Codec.Picture qualified as CP
import Data.Text qualified as T
import Graphics.Compose.Internal.Picture.Data
import qualified Graphics.Rasterific as Rast
import Graphics.Rasterific.Texture (uniformTexture)
import Graphics.Text.TrueType (BoundingBox(..), Font, PointSize(..), stringBoundingBox)
import qualified Graphics.Rendering.OpenGL as GL

colorToPixel :: Color -> CP.PixelRGBA8
colorToPixel (GL.Color4 r g b a) =
  CP.PixelRGBA8 (clamp8 r) (clamp8 g) (clamp8 b) (clamp8 a)
  where
    clamp8 c = round (c * 255) `min` 255 `max` 0

textBoundingBox :: Float -> Font -> String -> BoundingBox
textBoundingBox sz font = stringBoundingBox font 96 (PointSize sz)

-- | Render a text shape to an image.
renderText :: Color -> TextShape -> IO (CP.Image CP.PixelRGBA8)
renderText color (TextShape txt _yScale sz info) = do
  let font = fontOf info
      str = T.unpack txt
      BoundingBox{_xMin = xMin, _xMax = xMax, _yMin = yMin, _yMax = yMax} = textBoundingBox sz font str
      w = max 1 (ceiling (xMax - xMin))
      h = max 1 (ceiling (yMax - yMin))
      fgPixel = colorToPixel color
  pure $
    Rast.renderDrawing w h (CP.PixelRGBA8 0 0 0 0) $
      Rast.withTexture (uniformTexture fgPixel) $
        Rast.printTextAt font (PointSize sz) (Rast.V2 (-xMin) yMax) str
