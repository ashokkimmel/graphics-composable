{-# LANGUAGE TemplateHaskell #-}
module Graphics.Compose.Internal.JuicyPixels.Font
  ( defaultFont
  , textBoundingBox
  ) where

import Graphics.Compose.Internal.JuicyPixels.FontTH (loadSystemFont)
import Graphics.Text.TrueType (Font, stringBoundingBox, PointSize(..), BoundingBox(..))
import System.IO.Unsafe (unsafePerformIO)

-- | The default system font, loaded once on first use.
--
-- This is safe: 'loadSystemFont' is idempotent and read-only.
-- Using a system font (rather than a bundled one) gives full Unicode
-- coverage — CJK, emoji, and other scripts — via whatever fonts the
-- OS has installed.
{-# NOINLINE defaultFont #-}
defaultFont :: Font
defaultFont = unsafePerformIO loadSystemFont

-- | Pixel-space bounding box for a string at the given point size.
-- Uses 72 DPI (1 pt = 1 px), matching Rasterific's rendering scale.
textBoundingBox :: Float -> Font -> String -> BoundingBox
textBoundingBox sz font = stringBoundingBox font 72 (PointSize sz)
