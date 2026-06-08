{-# LANGUAGE ViewPatterns #-}
module Graphics.Compose.Internal.Picture.Color 
    (module Graphics.Compose.Internal.Picture.Color,Color)
    where
import Graphics.Compose.Internal.Picture.Data (Color(Color))

pattern RGBA01 :: Float -> Float -> Float -> Float -> Color
pattern RGBA01 r g b a = Color r g b a
{-# COMPLETE RGBA01 #-}
pattern Divide255 :: Float -> Float 
pattern Divide255 x <- ((* 255)->x) where
  Divide255 x = x / 255
{-# COMPLETE Divide255 #-}
pattern RGBA255 :: Float -> Float -> Float -> Float -> Color
pattern RGBA255 r g b a = Color (Divide255 r) (Divide255 g) (Divide255 b) (Divide255 a)
{-# COMPLETE RGBA255 #-}
pattern RGB01 :: Float -> Float -> Float -> Color
pattern RGB01 r g b <- RGBA01 r g b _ where 
    RGB01 r g b = RGBA01 r g b 1
{-# COMPLETE RGB01 #-}
pattern RGB255 :: Float -> Float -> Float -> Color
pattern RGB255 r g b <- RGBA255 r g b _ where 
    RGB255 r g b = RGBA255 r g b 255
{-# COMPLETE RGB255 #-}
setA :: Float -> Color -> Color
setA a (Color r g b _) = Color r g b a