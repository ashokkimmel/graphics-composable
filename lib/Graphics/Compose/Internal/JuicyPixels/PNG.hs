module Graphics.Compose.Internal.JuicyPixels.PNG
  ( savePNG
  , renderToPNG
  ) where

import Graphics.Compose.Internal.Picture.Data (Color)
import Graphics.Compose.Internal.Picture.Data qualified as PD
import Graphics.Compose.Internal.JuicyPixels.Render (renderImage)
import Codec.Picture hiding (Image)
import Codec.Picture qualified as JP

-- | Save a JuicyPixels RGBA image as a PNG file.
savePNG :: FilePath -> JP.Image PixelRGBA8 -> IO ()
savePNG path = savePngImage path . ImageRGBA8

-- | Render a 'PD.Image' and save it as PNG.
renderToPNG :: FilePath -> Int -> Int -> Color -> PD.Image -> IO ()
renderToPNG path w h bg img = savePNG path (renderImage w h bg img)
