{-# LANGUAGE PatternSynonyms #-}

module Graphics.Compose.Internal.OpenGL.Picture where

import Control.Monad (forM_)
import Data.List (find)
import Data.List.NonEmpty qualified as NE
import Foreign (withForeignPtr)
import GHC.StableName
import Graphics.Compose.Internal.OpenGL.State
import Graphics.Compose.Internal.Picture
import Graphics.Compose.Internal.Picture.Bitmap (BitmapData(..), PixelFormat(..), RowOrder(..))
import Graphics.Rendering.OpenGL (HasGetter (get), ($=))
import Graphics.Rendering.OpenGL qualified as GL
import Graphics.Compose.Internal.OpenGL.Text (renderTextToTexture)
import Numeric.Geometry.Angle qualified as A

import Graphics.Compose.Internal.OpenGL.Color (toGLColor)

renderImage :: State -> Image -> IO State
renderImage st (Image sect a) =
  renderShape st (Translate a (Translation (-cx) (-cy)))
  where
    Vector cx cy = sectionCenter sect

renderShape :: State -> Shape -> IO State
renderShape st shape = do
  GL.blend     $= GL.Enabled
  GL.blendFunc $= (GL.SrcAlpha, GL.OneMinusSrcAlpha)
  case shape of
    EmptyShape _ -> return st

    AtomicShape antiAlias atomicShape -> do
      GL.lineSmooth $= if antiAlias == AntiAlias then GL.Enabled else GL.Disabled
      drawAtomicShape st atomicShape

    Overlay _ s1 _ s2 -> do
      st' <- renderShape st  s2
      renderShape st' s1

    Translate s (Translation x y) ->
      GL.preservingMatrix $ do
        GL.translate (GL.Vector3 x y 0)
        renderShape st s

    Scale s (ScaleFactor x y) ->
      GL.preservingMatrix $ do
        GL.scale x y 1
        renderShape st s

    Rotate s angle ->
      GL.preservingMatrix $ do
        GL.rotate (A.toDeg angle) (GL.Vector3 0 0 1)
        renderShape st s

    Crop polygon s -> do
      GL.stencilTest $= GL.Enabled
      GL.clearStencil $= 0
      GL.clear [GL.StencilBuffer]
      GL.stencilFunc $= (GL.Always, 0, 0xFF)
      GL.stencilOp $= (GL.OpKeep, GL.OpKeep, GL.OpIncr)
      GL.colorMask $= GL.Color4 GL.Disabled GL.Disabled GL.Disabled GL.Disabled
      GL.renderPrimitive GL.Polygon $
        mapM_ (\(Point x y) -> GL.vertex (GL.Vertex2 x y)) (NE.toList polygon)
      GL.colorMask $= GL.Color4 GL.Enabled GL.Enabled GL.Enabled GL.Enabled
      GL.stencilFunc $= (GL.Notequal, 0, 0xFF)
      GL.stencilOp $= (GL.OpKeep, GL.OpKeep, GL.OpKeep)
      st' <- renderShape st s
      GL.stencilTest $= GL.Disabled
      return st'

drawAtomicShape :: State -> AtomicShape -> IO State
drawAtomicShape st atomicShape =
  case atomicShape of
    Polygon (ShapeColors fill outline) points -> do
      let glossPoints = [GL.Vertex2 x y | PulledPoint _ _ _ _ (Point x y) <- NE.toList points]
      case fill of
        Just c  -> GL.color (toGLColor c) >> GL.renderPrimitive GL.Polygon  (mapM_ GL.vertex glossPoints)
        Nothing -> return ()
      case outline of
        Just c  -> GL.color (toGLColor c) >> GL.lineWidth $= 1 >> GL.renderPrimitive GL.LineLoop (mapM_ GL.vertex glossPoints)
        Nothing -> return ()
      return st

    Line color (Point x1 y1) (Point x2 y2) -> do
      GL.color $ toGLColor color
      GL.renderPrimitive GL.Lines $ do
        GL.vertex (GL.Vertex2 x1 y1)
        GL.vertex (GL.Vertex2 x2 y2)
      return st

    Curve color (CurveSegment (Point sx sy) _ _ (Point ex ey) _ _) -> do
      GL.color $ toGLColor color
      GL.renderPrimitive GL.Lines $ do
        GL.vertex (GL.Vertex2 sx sy)
        GL.vertex (GL.Vertex2 ex ey)
      return st

    NP a m -> drawNPAtomicShape st m a

-- ---------------------------------------------------------------------------
-- NP (non-polygon) shapes
-- ---------------------------------------------------------------------------

m2x2ToGLMatrix :: M2x2 -> IO (GL.GLmatrix GL.GLfloat)
m2x2ToGLMatrix (M2x2 (Vector a c) (Vector b d)) =
  GL.newMatrix GL.ColumnMajor
    [ a, c, 0, 0
    , b, d, 0, 0
    , 0, 0, 1, 0
    , 0, 0, 0, 1
    ]

scaleM2x2Scalar :: Float -> M2x2 -> M2x2
scaleM2x2Scalar k (M2x2 (Vector a c) (Vector b d)) =
  M2x2 (Vector (a*k) (c*k)) (Vector (b*k) (d*k))

detM2x2 :: M2x2 -> Float
detM2x2 (M2x2 (Vector a c) (Vector b d)) = a*d - b*c

drawNPAtomicShape :: State -> M2x2 -> NPAtomicShape -> IO State
drawNPAtomicShape st m (Ellipse Nothing colors) =
  drawNPAtomicShape st m (Ellipse (Just (A.fromRad (2 * pi))) colors)
drawNPAtomicShape st m (Ellipse (Just wedgeAngle) (ShapeColors filled outline)) = do
  GL.preservingMatrix $ do
    glMat <- m2x2ToGLMatrix m
    GL.multMatrix glMat
    let n = round $ A.toDeg wedgeAngle :: Int
        fullCircle = A.fromRad (2 * pi)
        unitV angle = GL.Vertex2 (A.cos angle) (A.sin angle)
    case filled of
      Just c -> do
        GL.color $ toGLColor c
        if wedgeAngle >= fullCircle A.- A.fromRad 0.0001
          then GL.renderPrimitive GL.Polygon    $ mapM_ (\i -> GL.vertex (unitV (wedgeAngle A.* (fromIntegral i / fromIntegral n)))) [0..n]
          else GL.renderPrimitive GL.TriangleFan $ do
                 GL.vertex (GL.Vertex2 (0::Float) 0)
                 mapM_ (\i -> GL.vertex (unitV (wedgeAngle A.* (fromIntegral i / fromIntegral n)))) [0..n]
      Nothing -> return ()
    case outline of
      Just c -> do
        GL.color $ toGLColor c
        GL.lineWidth $= 1
        GL.renderPrimitive GL.LineStrip $ mapM_ (\i -> GL.vertex (unitV (wedgeAngle A.* (fromIntegral i / fromIntegral n)))) [0..n]
      Nothing -> return ()
  return st

drawNPAtomicShape st m (Text ts color) = do
  let k = sqrt (abs (detM2x2 m))
      rasterSize = referenceTextSize * k
      m' = if k == 0 then m else scaleM2x2Scalar (1/k) m
  bmpData <- renderTextToTexture rasterSize color ts
  let w = bitmapWidth bmpData
      h = bitmapHeight bmpData
      eps = 0.001 :: Float
      defTexCoords = [(eps,eps),(1-eps,eps),(1-eps,1-eps),(eps,1-eps)] :: [(Float,Float)]
      rowInfo = case bitmapRowOrd bmpData of { BottomToTop -> defTexCoords; TopToBottom -> reverse defTexCoords }
  (tex, st') <- loadTexture st bmpData False
  GL.textureWrapMode GL.Texture2D GL.S $= (GL.Repeated, GL.Repeat)
  GL.textureWrapMode GL.Texture2D GL.T $= (GL.Repeated, GL.Repeat)
  GL.textureFilter GL.Texture2D $= ((GL.Nearest, Nothing), GL.Nearest)
  GL.texture GL.Texture2D $= GL.Enabled
  GL.textureFunction $= GL.Combine
  GL.textureBinding GL.Texture2D $= Just (texObject tex)
  oldColor <- get GL.currentColor
  GL.currentColor $= GL.Color4 1.0 1.0 1.0 1.0
  GL.preservingMatrix $ do
    glMat <- m2x2ToGLMatrix m'
    GL.multMatrix glMat
    GL.translate (GL.Vector3 (fromIntegral w / 2) (fromIntegral h / 2) 0 :: GL.Vector3 GL.GLfloat)
    GL.renderPrimitive GL.Polygon $
      forM_ (bitmapPath (fromIntegral w) (fromIntegral h) `zip` rowInfo) $
        \((px, py), (tx, ty)) -> GL.texCoord (GL.TexCoord2 tx ty) >> GL.vertex (GL.Vertex2 px py)
  GL.currentColor $= oldColor
  GL.texture GL.Texture2D $= GL.Disabled
  freeTexture tex
  return st'

drawNPAtomicShape st m (Bitmap imgData) = do
  let width  = bitmapWidth imgData
      height = bitmapHeight imgData
      eps = 0.001 :: Float
      defTexCoords = [(eps,eps),(1-eps,eps),(1-eps,1-eps),(eps,1-eps)] :: [(Float,Float)]
      rowInfo = case bitmapRowOrd imgData of { BottomToTop -> defTexCoords; TopToBottom -> reverse defTexCoords }
  (tex, st') <- loadTexture st imgData (bitmapCacheMe imgData)
  GL.textureWrapMode GL.Texture2D GL.S $= (GL.Repeated, GL.Repeat)
  GL.textureWrapMode GL.Texture2D GL.T $= (GL.Repeated, GL.Repeat)
  GL.textureFilter GL.Texture2D $= ((GL.Nearest, Nothing), GL.Nearest)
  GL.texture GL.Texture2D $= GL.Enabled
  GL.textureFunction $= GL.Combine
  GL.textureBinding GL.Texture2D $= Just (texObject tex)
  oldColor <- get GL.currentColor
  GL.currentColor $= GL.Color4 1.0 1.0 1.0 1.0
  GL.preservingMatrix $ do
    glMat <- m2x2ToGLMatrix m
    GL.multMatrix glMat
    GL.renderPrimitive GL.Polygon $
      forM_ (bitmapPath (fromIntegral width) (fromIntegral height) `zip` rowInfo) $
        \((px, py), (tx, ty)) -> GL.texCoord (GL.TexCoord2 tx ty) >> GL.vertex (GL.Vertex2 px py)
  GL.currentColor $= oldColor
  GL.texture GL.Texture2D $= GL.Disabled
  freeTexture tex
  return st'

-- ---------------------------------------------------------------------------
-- Texture cache
-- ---------------------------------------------------------------------------

loadTexture :: State -> BitmapData -> Bool -> IO (Texture, State)
loadTexture st imgData cacheMe = do
  name <- makeStableName imgData
  let width  = bitmapWidth imgData
      height = bitmapHeight imgData
      mCached = find (\t -> texName t == name && texWidth t == width && texHeight t == height)
                     (stTextures st)
  case mCached of
    Just tex -> return (tex, st)
    Nothing  -> do
      tex <- installTexture imgData
      let st' = if cacheMe then st{ stTextures = tex : stTextures st } else st
      return (tex, st')

installTexture :: BitmapData -> IO Texture
installTexture bitmapData = do
  let width   = bitmapWidth bitmapData
      height  = bitmapHeight bitmapData
      cacheMe = bitmapCacheMe bitmapData
      fptr    = bitmapPtr bitmapData
      glFmt   = case bitmapPixFmt bitmapData of { PxABGR -> GL.ABGR; PxRGBA -> GL.RGBA }
  [tex] <- GL.genObjectNames 1
  GL.textureBinding GL.Texture2D $= Just tex
  withForeignPtr fptr $ \ptr ->
    GL.texImage2D GL.Texture2D GL.NoProxy 0 GL.RGBA8
      (GL.TextureSize2D (fromIntegral width) (fromIntegral height))
      0 (GL.PixelData glFmt GL.UnsignedByte ptr)
  name <- makeStableName bitmapData
  return Texture{ texName=name, texWidth=width, texHeight=height, texData=fptr, texObject=tex, texCacheMe=cacheMe }

freeTexture :: Texture -> IO ()
freeTexture tex
  | texCacheMe tex = return ()
  | otherwise      = GL.deleteObjectNames [texObject tex]

bitmapPath :: Float -> Float -> [(Float, Float)]
bitmapPath width height =
  [(-w', -h'), (w', -h'), (w', h'), (-w', h')]
  where w' = width/2; h' = height/2
