module Graphics.Compose.Internal.Gloss.Gloss (circleColor,arcColor) where 
import qualified Graphics.Gloss as G
import Graphics.Gloss (Color)
arc :: Float -> Float -> Float -> G.Picture
arc start end radius =  G.thickArc start end (radius / 2) radius 

circle :: Float -> G.Picture
circle radius = G.thickCircle (radius / 2) radius 

circleColor :: Color -> Color -> Maybe Float -> Float -> G.Picture
circleColor fillColor outlineColor Nothing radius = 
    G.pictures [G.color i j | (i,j) <- [(fillColor, (circle radius)), (outlineColor, (G.circle radius))], i /= G.withAlpha 0 i]
circleColor fillColor outlineColor (Just thickness) radius = 
    G.pictures [G.color i j | (i,j) <- [(fillColor, (circle (radius - thickness / 2))), (outlineColor, (G.thickCircle radius thickness))], i /= G.withAlpha 0 i]
arcColor :: Color -> Color -> Maybe Float -> Float -> Float -> Float -> G.Picture
arcColor fillColor outlineColor Nothing start end radius =
    G.pictures [G.color i j | (i,j) <- [(fillColor, (arc start end radius)), (outlineColor, (G.arc start end radius))], i /= G.withAlpha 0 i]
arcColor fillColor outlineColor (Just thickness) start end radius =
    G.pictures [G.color i j | (i,j) <- [(fillColor, (arc start end radius)), (outlineColor, (G.thickArc start end radius thickness))], i /= G.withAlpha 0 i]
