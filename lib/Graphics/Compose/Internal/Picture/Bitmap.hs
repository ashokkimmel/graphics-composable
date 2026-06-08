module Graphics.Compose.Internal.Picture.Bitmap
  ( BitmapData(..)
  , PixelFormat(..)
  , RowOrder(..)
  ) where

import Foreign (ForeignPtr, Word8)

data PixelFormat = PxRGBA | PxABGR deriving (Eq, Show)
data RowOrder = BottomToTop | TopToBottom deriving (Eq, Show)

data BitmapData = BitmapData
  { bitmapWidth   :: !Int
  , bitmapHeight  :: !Int
  , bitmapPixFmt  :: !PixelFormat
  , bitmapRowOrd  :: !RowOrder
  , bitmapCacheMe :: !Bool
  , bitmapPtr     :: !(ForeignPtr Word8)
  }

instance Show BitmapData where
  show bd = "BitmapData " ++ show (bitmapWidth bd) ++ "x" ++ show (bitmapHeight bd)
