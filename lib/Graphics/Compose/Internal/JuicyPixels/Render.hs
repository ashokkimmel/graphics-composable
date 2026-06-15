{-# LANGUAGE ScopedTypeVariables #-}
module Graphics.Compose.Internal.JuicyPixels.Render
  ( renderText
  ) where

import Graphics.Compose.Internal.Picture.Data
import Codec.Picture hiding (Image)
import Codec.Picture qualified as CP
import Codec.Picture.Types (MutableImage(..), createMutableImage, unsafeFreezeImage)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import qualified Graphics.Rasterific as Rast
import Graphics.Rasterific.Texture (uniformTexture)
import Graphics.Text.TrueType (Font, PointSize(..), BoundingBox(..), stringBoundingBox)
import Data.Text qualified as T

-- ---------------------------------------------------------------------------
-- Color helpers
-- ---------------------------------------------------------------------------

colorToPixel :: Color -> PixelRGBA8
colorToPixel (Color r g b a) =
  PixelRGBA8 (clamp r) (clamp g) (clamp b) (clamp a)
  where clamp c = round (c * 255) `min` 255 `max` 0

blendOver :: PixelRGBA8 -> PixelRGBA8 -> PixelRGBA8
blendOver (PixelRGBA8 sr sg sb sa) (PixelRGBA8 dr dg db da) =
  let alpha  = fromIntegral sa / 255.0 :: Float
      inv    = 1.0 - alpha
      dAlpha = fromIntegral da / 255.0 :: Float
      outA   = alpha + dAlpha * inv
  in if outA == 0
       then PixelRGBA8 0 0 0 0
       else PixelRGBA8
              (blend alpha inv sr dr outA)
              (blend alpha inv sg dg outA)
              (blend alpha inv sb db outA)
              (round (outA * 255))
  where
    blend a i s d o =
      round ((a * fromIntegral s + i * fromIntegral d * (fromIntegral da / 255.0)) / o)

writeBlend :: MutableImage s PixelRGBA8 -> Int -> Int -> PixelRGBA8 -> ST s ()
writeBlend img x y src
  | x < 0 || y < 0 || x >= mutableImageWidth img || y >= mutableImageHeight img = return ()
  | otherwise = do
      dst <- readPixel img x y
      writePixel img x y (blendOver src dst)

textBoundingBox :: Float -> Font -> String -> BoundingBox
textBoundingBox sz font = stringBoundingBox font 96 (PointSize sz)

-- | Render a text shape to an image, rasterised at the given point size.
renderText :: Float -> Color -> TextShape -> IO (CP.Image CP.PixelRGBA8)
renderText sz color (TextShape txt (TextInfo font _ _ _)) = do
  let str = T.unpack txt
      BoundingBox{_xMin=xMin, _xMax=xMax, _yMin=yMin, _yMax=yMax} = textBoundingBox sz font str
      w = max 1 $ ceiling (xMax - xMin)
      h = max 1 $ ceiling (yMax - yMin)
  return $ runST $ do
    img <- createMutableImage w h (PixelRGBA8 0 0 0 0)
    renderTextST img font color sz str
    unsafeFreezeImage img

-- | Render text into a mutable image.
renderTextST :: MutableImage s PixelRGBA8 -> Font -> Color -> Float -> String -> ST s ()
renderTextST img font color sz str = do
  let imgW    = mutableImageWidth img
      imgH    = mutableImageHeight img
      fgPixel = colorToPixel color
      BoundingBox{_xMin=xMin, _yMax=yMax} = textBoundingBox sz font str
      overlay = Rast.renderDrawing imgW imgH (PixelRGBA8 0 0 0 0) $
        Rast.withTexture (uniformTexture fgPixel) $
          Rast.printTextAt font (PointSize sz) (Rast.V2 (-xMin) yMax) str
  forM_ [0 .. imgH - 1] $ \y ->
    forM_ [0 .. imgW - 1] $ \x -> do
      let src = pixelAt overlay x y
      when (src /= PixelRGBA8 0 0 0 0) $
        writeBlend img x y src
