{-# LANGUAGE ScopedTypeVariables #-}

module Graphics.Compose.Internal.OpenGL.Text
  ( renderTextToTexture
  ) where

import Codec.Picture qualified as JP
import Control.Monad (forM_)
import Foreign (ForeignPtr, Word8, withForeignPtr, mallocForeignPtrBytes, copyBytes)
import Foreign.ForeignPtr (castForeignPtr)
import Foreign.Ptr (plusPtr)
import Graphics.Compose.Internal.JuicyPixels.Render qualified as JPRender
import Graphics.Compose.Internal.Picture.Data qualified as P
import Graphics.Gloss.Data.Bitmap (bitmapDataOfForeignPtr, BitmapFormat (..), PixelFormat (..), RowOrder (..))
import Graphics.Gloss (BitmapData)
import qualified Data.Vector.Storable as VS


-- | Render text to a BitmapData texture that can be used in OpenGL.
renderTextToTexture :: P.Color -> P.TextShape -> IO (BitmapData, (Int, Int))
renderTextToTexture color textShape = do
  jpImg <- JPRender.renderText color textShape
  let width = JP.imageWidth jpImg
      height = JP.imageHeight jpImg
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