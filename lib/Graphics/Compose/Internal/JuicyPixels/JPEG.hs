module Graphics.Compose.Internal.JuicyPixels.JPEG
  ( saveJPEG
  , renderToJPEG
  ) where

import Graphics.Compose.Internal.Picture.Data (Color)
import Graphics.Compose.Internal.Picture.Data qualified as PD
import Graphics.Compose.Internal.JuicyPixels.Render (renderImage)
import Codec.Picture hiding (Image)
import Codec.Picture qualified as JP

-- | Convert RGBA to RGB by compositing onto white.
toRGB :: JP.Image PixelRGBA8 -> JP.Image PixelRGB8
toRGB = pixelMap $ \(PixelRGBA8 r g b a) ->
  let af = fromIntegral a / 255.0 :: Float
      blend c = round (af * fromIntegral c + (1 - af) * 255)
  in PixelRGB8 (blend r) (blend g) (blend b)

-- | Save a JuicyPixels RGBA image as a JPEG file at the given quality (0–100).
saveJPEG :: Int -> FilePath -> JP.Image PixelRGBA8 -> IO ()
saveJPEG quality path = saveJpgImage quality path . ImageRGB8 . toRGB

-- | Render a 'PD.Image' and save it as JPEG.
renderToJPEG :: Int -> FilePath -> Int -> Int -> Color -> PD.Image -> IO ()
renderToJPEG quality path w h bg img = saveJPEG quality path (renderImage w h bg img)
