{-# LANGUAGE ScopedTypeVariables #-}

module Graphics.Compose.Internal.OpenGL.Text
  ( renderTextToTexture
  ) where

import Codec.Picture qualified as JP
import Data.Text qualified as T
import Control.Monad (forM_)
import Foreign (ForeignPtr, Word8, withForeignPtr, mallocForeignPtrBytes, copyBytes)
import Foreign.ForeignPtr (castForeignPtr)
import Foreign.Ptr (plusPtr)
import Graphics.Compose.Internal.JuicyPixels.Render qualified as JPRender
import Graphics.Compose.Internal.Picture.Data qualified as P
import Graphics.Compose.Internal.Picture.Section (shapeToImage, imageHeight, imageWidth)
import Graphics.Gloss.Data.Bitmap (bitmapDataOfForeignPtr, BitmapFormat (..), PixelFormat (..), RowOrder (..))
import Graphics.Gloss (BitmapData)
import Graphics.Rendering.OpenGL (Color4(..))
import qualified Data.Vector.Storable as VS

-- | Render text to a BitmapData texture that can be used in OpenGL.
renderTextToTexture :: P.Color -> Float -> T.Text -> IO (BitmapData, (Int, Int))
renderTextToTexture color pointSize textStr = do
  let img = shapeToImage
              (P.AtomicShape
                (P.With P.NoAntiAlias
                  (P.NP (P.With (P.degToAngle 0)
                    (P.Text (P.With color (P.TextShape textStr 1.0 pointSize P.defaultTextInfo)))))))
      width = max 1 (ceiling (imageWidth img))
      height = max 1 (ceiling (imageHeight img))
      jpImg = JPRender.renderImage width height (Color4 0 0 0 0) img
      pixels = JP.imageData jpImg
      nbytes = width * height * 4

  fptr <- mallocForeignPtrBytes nbytes
  withForeignPtr fptr $ \dst -> do
    -- JuicyPixels image rows are top-to-bottom. The bitmap drawing path
    -- expects BottomToTop ordering for displayed textures, so copy rows
    -- flipped vertically into the destination buffer.
    let rowBytes = width * 4
    VS.unsafeWith pixels $ \src -> do
      forM_ [0 .. height - 1] $ \r -> do
        let srcOff = r * rowBytes
            dstOff = (height - 1 - r) * rowBytes
        copyBytes (dst `plusPtr` dstOff) (src `plusPtr` srcOff) rowBytes

  let fmt = BitmapFormat { rowOrder = BottomToTop, pixelFormat = PxRGBA }
      bmpData = bitmapDataOfForeignPtr width height fmt (castForeignPtr fptr :: ForeignPtr Word8) False

  return (bmpData, (width, height))

