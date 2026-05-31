module Graphics.Compose.Internal.JuicyPixels.BMP
  ( saveBMP
  , renderToBMP
  ) where

import Graphics.Compose.Internal.Picture.Data (Color)
import Graphics.Compose.Internal.Picture.Data qualified as PD
import Graphics.Compose.Internal.JuicyPixels.Render (renderImage)
import Codec.Picture hiding (Image)
import Codec.Picture qualified as JP

-- | Save a JuicyPixels RGBA image as a BMP file.
saveBMP :: FilePath -> JP.Image PixelRGBA8 -> IO ()
saveBMP = writeBitmap

-- | Render a 'PD.Image' and save it as BMP.
renderToBMP :: FilePath -> Int -> Int -> Color -> PD.Image -> IO ()
renderToBMP path w h bg img = saveBMP path (renderImage w h bg img)
