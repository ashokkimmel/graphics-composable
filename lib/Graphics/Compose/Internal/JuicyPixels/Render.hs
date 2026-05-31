{-# LANGUAGE ScopedTypeVariables #-}
module Graphics.Compose.Internal.JuicyPixels.Render
  ( renderImage
  , renderShape
  ) where

import Graphics.Compose.Internal.Picture.Data
import Graphics.Compose.Internal.Picture.Section (sectionCenter)
import Graphics.Compose.Internal.JuicyPixels.Font (defaultFont, textBoundingBox)
import Codec.Picture hiding (Image)
import Codec.Picture qualified as JP
import Codec.Picture.Types (MutableImage(..), createMutableImage, unsafeFreezeImage)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.List (sort)
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import qualified Graphics.Rendering.OpenGL as GL
import qualified Graphics.Rasterific as Rast
import Graphics.Rasterific.Texture (uniformTexture)
import Graphics.Text.TrueType (PointSize(..), BoundingBox(..))

-- ---------------------------------------------------------------------------
-- Transform
-- ---------------------------------------------------------------------------

-- Maps shape-space coords to pixel coords:
--   px = ox + x * sx
--   py = oy - y * sy   (y-axis flipped)
data Transform = Transform !Float !Float !Float !Float

toPixel :: Transform -> Point -> (Int, Int)
toPixel (Transform ox oy sx sy) (Point x y) =
  (round (ox + x * sx), round (oy - y * sy))

translateT :: Transform -> Float -> Float -> Transform
translateT (Transform ox oy sx sy) dx dy =
  Transform (ox + dx * sx) (oy - dy * sy) sx sy

scaleT :: Transform -> Float -> Float -> Transform
scaleT (Transform ox oy sx sy) fx fy =
  Transform ox oy (sx * fx) (sy * fy)

scaleFactor :: Transform -> (Float, Float)
scaleFactor (Transform _ _ sx sy) = (sx, sy)

-- ---------------------------------------------------------------------------
-- Color helpers
-- ---------------------------------------------------------------------------

colorToPixel :: Color -> PixelRGBA8
colorToPixel (GL.Color4 r g b a) =
  PixelRGBA8 (clamp r) (clamp g) (clamp b) (clamp a)
  where clamp c = round (c * 255) `min` 255 `max` 0

-- Porter-Duff "src over dst" alpha compositing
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

-- ---------------------------------------------------------------------------
-- Top-level render entry points
-- ---------------------------------------------------------------------------

-- | Render an 'Image' into a JuicyPixels 'JP.Image' 'PixelRGBA8'.
renderImage :: Int -> Int -> Color -> Image -> JP.Image PixelRGBA8
renderImage w h bgColor (Image sect shape) = runST $ do
  img <- createMutableImage w h bgPixel
  let Vector cx cy = sectionCenter sect
      t = translateT (Transform (fromIntegral w / 2) (fromIntegral h / 2) 1 1) (-cx) (-cy)
  renderShapeST img t shape
  unsafeFreezeImage img
  where
    bgPixel = colorToPixel bgColor

-- | Render a 'Shape' without bounding-box centering (origin at image center).
renderShape :: Int -> Int -> Color -> Shape -> JP.Image PixelRGBA8
renderShape w h bgColor shape = runST $ do
  img <- createMutableImage w h (colorToPixel bgColor)
  let t = Transform (fromIntegral w / 2) (fromIntegral h / 2) 1 1
  renderShapeST img t shape
  unsafeFreezeImage img

-- ---------------------------------------------------------------------------
-- Shape rendering
-- ---------------------------------------------------------------------------

renderShapeST :: MutableImage s PixelRGBA8 -> Transform -> Shape -> ST s ()
renderShapeST img t shape = case shape of
  EmptyShape _ -> return ()

  Overlay s1 s2 -> do
    renderShapeST img t s2
    renderShapeST img t s1

  Translate (WithTranslate dx dy s) ->
    renderShapeST img (translateT t dx dy) s

  Scale (WithScale sx sy s) ->
    renderShapeST img (scaleT t sx sy) s

  Crop polygon s -> do
    let imgW = mutableImageWidth img
        imgH = mutableImageHeight img
        pixelPoly = map (toPixel t) (NE.toList polygon)
    tmp <- createMutableImage imgW imgH (PixelRGBA8 0 0 0 0)
    renderShapeST tmp t s
    forM_ [0 .. imgH - 1] $ \y ->
      forM_ [0 .. imgW - 1] $ \x ->
        when (pointInPolygon x y pixelPoly) $ do
          src <- readPixel tmp x y
          writeBlend img x y src

  AtomicShape (WithAntiAlias _ atomicShape) ->
    drawAtomicShapeST img t atomicShape

drawAtomicShapeST :: MutableImage s PixelRGBA8 -> Transform -> AtomicShape -> ST s ()
drawAtomicShapeST img t atomicShape = case atomicShape of
  Polygon (ShapeColors fill outline) points -> do
    let pixelPts = map (toPixel t . point) (NE.toList points)
    fillPolygon img pixelPts (colorToPixel fill)
    drawPolyline img pixelPts True (colorToPixel outline)

  Line color p1 p2 -> do
    let (x1, y1) = toPixel t p1
        (x2, y2) = toPixel t p2
    drawLine img x1 y1 x2 y2 (colorToPixel color)

  -- Approximate cubic Bezier as a polyline sampled at 32 segments
  Curve color (CurveSegment s sA sP e eA eP) -> do
    let pts = bezierSamples 32 s sA sP e eA eP
        pixelPts = map (toPixel t) pts
    forM_ (consecutivePairs pixelPts) $ \((x1,y1),(x2,y2)) ->
      drawLine img x1 y1 x2 y2 (colorToPixel color)

  NP (WithAngle ang npShape) ->
    drawNPShapeST img t ang npShape

drawNPShapeST :: MutableImage s PixelRGBA8 -> Transform -> Angle -> NPAtomicShape -> ST s ()
drawNPShapeST img t ang npShape = case npShape of
  Ellipse (WithShapeColors fill outline (WithThickness _ (EllipseShape w h mWedge))) -> do
    let (cx, cy) = toPixel t (Point 0 0)
        (sx, sy) = scaleFactor t
        rx = round (w / 2 * sx) :: Int
        ry = round (h / 2 * sy) :: Int
    fillEllipse img cx cy rx ry ang mWedge (colorToPixel fill)
    drawEllipseOutline img cx cy rx ry ang mWedge (colorToPixel outline)

  Text (WithLineColor color (TextShape txt _yScl sz _)) ->
    drawText img t color sz (T.unpack txt)

  Bitmap _ -> return ()

-- ---------------------------------------------------------------------------
-- Text rendering (Rasterific + FontyFruity)
-- ---------------------------------------------------------------------------

drawText :: MutableImage s PixelRGBA8 -> Transform -> Color -> Float -> String -> ST s ()
drawText img t color sz str = do
  let imgW    = mutableImageWidth img
      imgH    = mutableImageHeight img
      fgPixel = colorToPixel color
      BoundingBox{_xMin=xMin, _yMin=yMin, _xMax=_, _yMax=_} = textBoundingBox sz defaultFont str
      -- Offset the baseline so the text's bounding box starts at the
      -- section origin instead of at the image center.
      (bx, by) = toPixel t (Point (-xMin) (-yMin))
      overlay  = Rast.renderDrawing imgW imgH (PixelRGBA8 0 0 0 0) $
        Rast.withTexture (uniformTexture fgPixel) $
          Rast.printTextAt defaultFont (PointSize sz)
            (Rast.V2 (fromIntegral bx) (fromIntegral by))
            str
  forM_ [0 .. imgH - 1] $ \y ->
    forM_ [0 .. imgW - 1] $ \x -> do
      let src = pixelAt overlay x y
      when (src /= PixelRGBA8 0 0 0 0) $
        writeBlend img x y src

-- ---------------------------------------------------------------------------
-- Bezier curve sampling
-- ---------------------------------------------------------------------------

bezierSamples :: Int -> Point -> Angle -> Float -> Point -> Angle -> Float -> [Point]
bezierSamples n (Point sx sy) sA sP (Point ex ey) eA eP =
  [ evalCubic (fromIntegral i / fromIntegral n) | i <- [0 .. n] ]
  where
    cpSx = sx + sP * cosAngle sA
    cpSy = sy + sP * sinAngle sA
    cpEx = ex - eP * cosAngle eA
    cpEy = ey - eP * sinAngle eA

    evalCubic t =
      let u  = 1 - t
          b0 = u * u * u
          b1 = 3 * u * u * t
          b2 = 3 * u * t * t
          b3 = t * t * t
      in Point (b0*sx + b1*cpSx + b2*cpEx + b3*ex)
               (b0*sy + b1*cpSy + b2*cpEy + b3*ey)

consecutivePairs :: [a] -> [(a, a)]
consecutivePairs xs = zip xs (drop 1 xs)

-- ---------------------------------------------------------------------------
-- Bresenham line drawing
-- ---------------------------------------------------------------------------

drawLine :: MutableImage s PixelRGBA8 -> Int -> Int -> Int -> Int -> PixelRGBA8 -> ST s ()
drawLine img x0 y0 x1 y1 color = go x0 y0 err0
  where
    dx   = abs (x1 - x0)
    dy   = abs (y1 - y0)
    sx   = if x0 < x1 then 1 else -1
    sy   = if y0 < y1 then 1 else -1
    err0 = dx - dy

    go x y err
      | x == x1 && y == y1 = writeBlend img x y color
      | otherwise = do
          writeBlend img x y color
          let e2 = 2 * err
              (nx, ne1) = if e2 > (-dy) then (x + sx, err - dy) else (x, err)
              (ny, ne2) = if e2 <   dx  then (y + sy, ne1 + dx) else (y, ne1)
          go nx ny ne2

-- ---------------------------------------------------------------------------
-- Polygon fill (scanline)
-- ---------------------------------------------------------------------------

fillPolygon :: MutableImage s PixelRGBA8 -> [(Int, Int)] -> PixelRGBA8 -> ST s ()
fillPolygon img pts color
  | null pts  = return ()
  | otherwise = do
      let imgH = mutableImageHeight img
          imgW = mutableImageWidth img
          ys   = map snd pts
          yMin = max 0          (minimum ys)
          yMax = min (imgH - 1) (maximum ys)
      forM_ [yMin .. yMax] $ \y -> do
        let xs = sort (scanlineIntersections y pts)
        forM_ (pairs xs) $ \(x1, x2) ->
          forM_ [max 0 x1 .. min (imgW - 1) x2] $ \x ->
            writeBlend img x y color

-- | X-intersections of a horizontal scanline with a closed polygon's edges.
scanlineIntersections :: Int -> [(Int, Int)] -> [Int]
scanlineIntersections y pts =
  [ round xf
  | ((x1, y1), (x2, y2)) <- closedEdges pts
  , let lo = min y1 y2
        hi = max y1 y2
  , y >= lo && y < hi
  , let xf = fromIntegral x1 +
               fromIntegral (y - y1) *
               fromIntegral (x2 - x1) /
               fromIntegral (y2 - y1) :: Float
  ]

-- | Pair up a list into consecutive non-overlapping pairs.
pairs :: [a] -> [(a, a)]
pairs (a : b : rest) = (a, b) : pairs rest
pairs _              = []

-- | Edges of a closed polygon (last vertex connects back to first).
closedEdges :: [(Int, Int)] -> [((Int, Int), (Int, Int))]
closedEdges [] = []
closedEdges pts@(first : _) = zip pts (drop 1 pts ++ [first])

drawPolyline :: MutableImage s PixelRGBA8 -> [(Int, Int)] -> Bool -> PixelRGBA8 -> ST s ()
drawPolyline _   []           _      _     = return ()
drawPolyline img pts@(first:_) closed color =
  let openEdges  = consecutivePairs pts
      closeEdge  = [(last pts, first) | closed]
  in forM_ (openEdges ++ closeEdge) $ \((x1, y1), (x2, y2)) ->
       drawLine img x1 y1 x2 y2 color

-- ---------------------------------------------------------------------------
-- Ellipse rendering
-- ---------------------------------------------------------------------------

ellipsePoints :: Int -> Int -> Int -> Int -> Angle -> Maybe Float -> [(Int, Int)]
ellipsePoints cx cy rx ry ang mWedge =
  [ ( cx + round (fromIntegral rx * cosA * cosAngle ang - fromIntegral ry * sinA * sinAngle ang)
    , cy - round (fromIntegral rx * cosA * sinAngle ang + fromIntegral ry * sinA * cosAngle ang)
    )
  | i <- [0 .. n - 1 :: Int]
  , let a    = 2 * pi * fromIntegral i / fromIntegral n
  , let cosA = cos a :: Float
  , let sinA = sin a :: Float
  , maybe True (\wedge -> a <= wedge) mWedge
  ]
  where n = max 64 (2 * (rx + ry))

fillEllipse :: MutableImage s PixelRGBA8
            -> Int -> Int -> Int -> Int
            -> Angle -> Maybe Float -> PixelRGBA8 -> ST s ()
fillEllipse img cx cy rx ry ang mWedge color =
  let pts = case mWedge of
              Nothing -> ellipsePoints cx cy rx ry ang Nothing
              Just w  -> (cx, cy) : ellipsePoints cx cy rx ry ang (Just w)
  in fillPolygon img pts color

drawEllipseOutline :: MutableImage s PixelRGBA8
                   -> Int -> Int -> Int -> Int
                   -> Angle -> Maybe Float -> PixelRGBA8 -> ST s ()
drawEllipseOutline img cx cy rx ry ang mWedge color = do
  let pts = ellipsePoints cx cy rx ry ang mWedge
  drawPolyline img pts (mWedge == Nothing) color
  case (mWedge, pts) of
    (Just _, first : _) -> do
      drawLine img cx cy (fst first) (snd first) color
      let lst = last pts
      drawLine img cx cy (fst lst) (snd lst) color
    _ -> return ()

-- ---------------------------------------------------------------------------
-- Point-in-polygon (ray casting)
-- ---------------------------------------------------------------------------

pointInPolygon :: Int -> Int -> [(Int, Int)] -> Bool
pointInPolygon px py pts = odd crossings
  where
    fx = fromIntegral px + 0.5 :: Float
    fy = fromIntegral py + 0.5 :: Float
    crossings = length
      [ ()
      | ((x1, y1), (x2, y2)) <- closedEdges pts
      , let fy1 = fromIntegral y1 :: Float
            fy2 = fromIntegral y2 :: Float
            fx1 = fromIntegral x1 :: Float
            fx2 = fromIntegral x2 :: Float
      , (fy1 <= fy && fy < fy2) || (fy2 <= fy && fy < fy1)
      , fx < fx1 + (fy - fy1) / (fy2 - fy1) * (fx2 - fx1)
      ]
