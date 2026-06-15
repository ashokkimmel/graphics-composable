{-# LANGUAGE ScopedTypeVariables #-}

module Graphics.Compose.Internal.OpenGL.Text
  ( renderTextToTexture
  ) where

import Codec.Picture qualified as JP
import Control.Monad (forM_)
import Foreign (withForeignPtr, mallocForeignPtrBytes, copyBytes)
import Foreign.ForeignPtr (castForeignPtr)
import Foreign.Ptr (plusPtr)
import Graphics.Compose.Internal.JuicyPixels.Render qualified as JPRender
import Graphics.Compose.Internal.Picture.Data qualified as P
import Graphics.Compose.Internal.Picture.Bitmap (BitmapData(..), PixelFormat(..), RowOrder(..))
import qualified Data.Vector.Storable as VS


-- | Render text to a BitmapData texture that can be used in OpenGL,
-- rasterised at the given point size.
renderTextToTexture :: Float -> P.Color -> P.TextShape -> IO BitmapData
renderTextToTexture sz color textShape = do
  jpImg <- JPRender.renderText sz color textShape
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

  return BitmapData
    { bitmapWidth   = width
    , bitmapHeight  = height
    , bitmapPixFmt  = PxRGBA
    , bitmapRowOrd  = BottomToTop
    , bitmapCacheMe = False
    , bitmapPtr     = castForeignPtr fptr
    }