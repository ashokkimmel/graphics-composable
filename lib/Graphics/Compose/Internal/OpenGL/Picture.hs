{-# LANGUAGE PatternSynonyms #-}

module Graphics.Compose.Internal.OpenGL.Picture where

import Control.Monad (forM_, when)
import Data.IORef (IORef, readIORef, writeIORef)
import Data.List (find)
import Data.List.NonEmpty qualified as NE
import Foreign (ForeignPtr, Word8, withForeignPtr)
import GHC.StableName
import Graphics.Compose.Internal.OpenGL.State
import Graphics.Compose.Internal.Picture
import Graphics.Gloss (BitmapData (bitmapSize))
import Graphics.Gloss.Data.Bitmap (BitmapFormat(..), PixelFormat (..), RowOrder (..))
import Graphics.Rendering.OpenGL (HasGetter (get), ($=))
import Graphics.Rendering.OpenGL qualified as GL
import Unsafe.Coerce
import Graphics.Compose.Internal.OpenGL.Text (renderTextToTexture)
import Numeric.Geometry.Angle qualified as A
renderImage :: State -> Float -> Image -> IO ()
renderImage s f (Image sect a) = renderShape s f (Translate (WithTranslate (-cx) (-cy) a))
  where
    Vector cx cy = sectionCenter sect

renderShape :: State -> Float -> Shape -> IO ()
renderShape state f shape' = do
  GL.blend $= GL.Enabled
  GL.blendFunc $= (GL.SrcAlpha, GL.OneMinusSrcAlpha)
  case shape' of
    EmptyShape _ -> return () -- Don't render anything for an empty shape
    AtomicShape (WithAntiAlias antiAlias atomicShape) -> do
      GL.lineSmooth $= if antiAlias == AntiAlias then GL.Enabled else GL.Disabled
      drawAtomicShape (stateTextures state) atomicShape
    Overlay shape1 shape2 -> do
      renderShape state f shape2
      -- Shape1 is on top of shape2, so we want to render it second so that it appears on top.
      renderShape state f shape1
    Translate (WithTranslate x y shape) -> do
      GL.preservingMatrix $ do
        GL.translate (GL.Vector3 x y 0)
        renderShape state f shape
    Scale (WithScale x y shape) -> do
      GL.preservingMatrix $ do
        GL.scale x y 1
        renderShape state f shape
    Rotate (With angle shape) -> do
      GL.preservingMatrix $ do
        GL.rotate (A.toDeg angle) (GL.Vector3 0 0 1)
        renderShape state f shape
    Crop polygon shape -> do
      GL.stencilTest $= GL.Enabled
      GL.clearStencil $= 0
      GL.clear [GL.StencilBuffer]
      -- Fill stencil buffer with polygon
      GL.stencilFunc $= (GL.Always, 0, 0xFF)
      GL.stencilOp $= (GL.OpKeep, GL.OpKeep, GL.OpIncr)
      GL.colorMask $= GL.Color4 GL.Disabled GL.Disabled GL.Disabled GL.Disabled
      GL.renderPrimitive GL.Polygon $
        mapM_ (\(Point x y) -> GL.vertex (GL.Vertex2 x y)) (NE.toList polygon)
      GL.colorMask $= GL.Color4 GL.Enabled GL.Enabled GL.Enabled GL.Enabled
      -- Render shape only within polygon
      GL.stencilFunc $= (GL.Notequal, 0, 0xFF)
      GL.stencilOp $= (GL.OpKeep, GL.OpKeep, GL.OpKeep)
      renderShape state f shape
      GL.stencilTest $= GL.Disabled

drawAtomicShape :: IORef [Texture] -> AtomicShape -> IO ()
drawAtomicShape ref atomicShape = do
  case atomicShape of
    Polygon (ShapeColors fill outline) points -> do
      let pointList = NE.toList points
          glossPoints = [GL.Vertex2 x y | PulledPoint _ _ _ _ (Point x y) <- pointList]
      -- Draw filled polygon
      case fill of 
        Just fillColor -> do
          GL.color fillColor
          GL.renderPrimitive GL.Polygon $ mapM_ GL.vertex glossPoints
        Nothing -> return ()
      -- Draw outline
      case outline of 
        Just outlineColor -> do
          GL.color outlineColor
          GL.lineWidth $= 1
          GL.renderPrimitive GL.LineLoop $ mapM_ GL.vertex glossPoints
        Nothing -> return ()
    Line color (Point x1 y1) (Point x2 y2) -> do
      let (GL.Color4 r g b a) = color
      GL.color (GL.Color4 r g b a :: GL.Color4 GL.GLfloat)
      GL.renderPrimitive GL.Lines $ do
        GL.vertex (GL.Vertex2 x1 y1)
        GL.vertex (GL.Vertex2 x2 y2)
    Curve color (CurveSegment (Point sx sy) _ _ (Point ex ey) _ _) -> do
      let (GL.Color4 r g b a) = color
      GL.color (GL.Color4 r g b a :: GL.Color4 GL.GLfloat)
      GL.renderPrimitive GL.Lines $ do
        GL.vertex (GL.Vertex2 sx sy)
        GL.vertex (GL.Vertex2 ex ey)
    NP (WithAngle ang a) -> do
      GL.preservingMatrix $ do
        GL.rotate (A.toDeg ang) (GL.Vector3 0 0 1)
        drawNPAtomicShape ref a

drawNPAtomicShape :: IORef [Texture] -> NPAtomicShape -> IO ()
drawNPAtomicShape x (Ellipse (WithShapeColors filled outline (EllipseShape w h Nothing))) = 
  drawNPAtomicShape x (Ellipse (WithShapeColors filled outline (EllipseShape w h (Just (A.fromRad (2 * pi))))))
drawNPAtomicShape _ (Ellipse (WithShapeColors filled outline  (EllipseShape w h (Just wedgeAngle)))) = do
  GL.preservingMatrix $ do
    GL.scale 1 (h / w) 1
    let n = round $ A.toDeg wedgeAngle :: Int  -- Higher tessellation for smoother circles
        fullCircle = A.fromRad (2 * pi)
    case filled of 
      Just filledColor -> do 
        GL.color filledColor
        if wedgeAngle >= fullCircle A.- A.fromRad 0.0001
          then GL.renderPrimitive GL.Polygon $ do
                 mapM_
                   (\i ->
                     let angle = wedgeAngle A.* (fromIntegral i / fromIntegral n)
                      in GL.vertex (GL.Vertex2 (w / 2 * A.cos angle) (w / 2 * A.sin angle))
                   )
                   [0 .. n]
          else GL.renderPrimitive GL.TriangleFan $ do
                 GL.vertex (GL.Vertex2 (0 :: Float) 0)
                 mapM_
                   (\i ->
                     let angle = wedgeAngle A.* (fromIntegral i / fromIntegral n)
                      in GL.vertex (GL.Vertex2 (w / 2 * A.cos angle) (w / 2 * A.sin angle))
                   )
                   [0 .. n]
      Nothing -> return ()
    case outline of
      Just outlineColor -> do
        GL.color outlineColor
        GL.lineWidth $= 1
        GL.renderPrimitive GL.LineStrip $ do
          mapM_ (\i -> let angle = wedgeAngle A.* (fromIntegral i / fromIntegral n) in GL.vertex (GL.Vertex2 (w / 2 * A.cos angle) (w / 2 * A.sin angle))) [0 .. n]
      Nothing -> return ()
  
drawNPAtomicShape ref (Text (WithLineColor color ts)) = do
  -- Rasterise the text into an RGBA image and draw it as a bitmap texture.
  (bmpData, (w, h)) <- renderTextToTexture color ts

  -- Reuse the bitmap drawing path: load texture and draw textured polygon
  let eps = 0.001 :: Float
      defTexCoords = [(eps, eps), (1 - eps, eps), (1 - eps, 1 - eps), (eps, 1 - eps)] :: [(Float, Float)]
      rowInfo =
        case rowOrder (bitmapFormat bmpData) of
          BottomToTop -> defTexCoords
          TopToBottom  -> reverse defTexCoords

  tex <- loadTexture ref bmpData False

  GL.textureWrapMode GL.Texture2D GL.S $= (GL.Repeated, GL.Repeat)
  GL.textureWrapMode GL.Texture2D GL.T $= (GL.Repeated, GL.Repeat)
  GL.textureFilter GL.Texture2D $= ((GL.Nearest, Nothing), GL.Nearest)

  GL.texture GL.Texture2D $= GL.Enabled
  GL.textureFunction $= GL.Combine
  GL.textureBinding GL.Texture2D $= Just (texObject tex)

  oldColor <- get GL.currentColor
  GL.currentColor $= GL.Color4 1.0 1.0 1.0 1.0

  GL.preservingMatrix $ do
    -- Offset by the section center so the bounding-box bottom-left aligns
    -- with the shape-space origin, matching the JuicyPixels backend.
    GL.translate (GL.Vector3 (fromIntegral w / 2) (fromIntegral h / 2 * yScale ts) 0)
    GL.scale (1 :: GL.GLfloat) (yScale ts :: GL.GLfloat) (1 :: GL.GLfloat)
    GL.renderPrimitive GL.Polygon $
      forM_ (bitmapPath (fromIntegral w) (fromIntegral h) `zip` rowInfo) $
        \((polygonCoordX, polygonCoordY), (textureCoordX, textureCoordY)) -> do
          GL.texCoord $ GL.TexCoord2 textureCoordX textureCoordY
          GL.vertex $ GL.Vertex2 polygonCoordX polygonCoordY

  GL.currentColor $= oldColor
  GL.texture GL.Texture2D $= GL.Disabled
  freeTexture tex
drawNPAtomicShape ref (Bitmap (WithScale xs ys imgData)) = do
  let (width, height) = bitmapSize imgData
      eps = 0.001 :: Float
      defTexCoords =
        [ (eps, eps),
          (1 - eps, eps),
          (1 - eps, 1 - eps),
          (eps, 1 - eps)
        ] ::
          [(Float, Float)]
      rowInfo =
        case rowOrder (bitmapFormat imgData) of
          BottomToTop -> defTexCoords
          TopToBottom -> reverse defTexCoords

  -- Load the image data into a texture,
  -- or grab it from the cache if we've already done that before.
  tex <- loadTexture ref imgData (bitmapCacheMe imgData)

  -- Set up wrap and filtering mode
  GL.textureWrapMode GL.Texture2D GL.S $= (GL.Repeated, GL.Repeat)
  GL.textureWrapMode GL.Texture2D GL.T $= (GL.Repeated, GL.Repeat)
  GL.textureFilter GL.Texture2D $= ((GL.Nearest, Nothing), GL.Nearest)

  -- Enable texturing
  GL.texture GL.Texture2D $= GL.Enabled
  GL.textureFunction $= GL.Combine

  -- Set current texture
  GL.textureBinding GL.Texture2D $= Just (texObject tex)

  -- Set to opaque
  oldColor <- get GL.currentColor
  GL.currentColor $= GL.Color4 1.0 1.0 1.0 1.0

  -- Apply scaling and draw textured polygon
  GL.preservingMatrix $ do
    GL.scale xs ys 1
    GL.renderPrimitive GL.Polygon $
      forM_ (bitmapPath (fromIntegral width) (fromIntegral height) `zip` rowInfo) $
        \((polygonCoordX, polygonCoordY), (textureCoordX, textureCoordY)) -> do
          GL.texCoord $ GL.TexCoord2 textureCoordX textureCoordY
          GL.vertex $ GL.Vertex2 polygonCoordX polygonCoordY

  -- Restore color
  GL.currentColor $= oldColor

  -- Disable texturing
  GL.texture GL.Texture2D $= GL.Disabled

  -- Free uncachable texture objects.
  freeTexture tex

-- | Load a texture into the OpenGL context, or retrieve the existing handle
--   from our own cache.
loadTexture ::
  -- | Existing texture cache.
  IORef [Texture] ->
  -- | Texture data.
  BitmapData ->
  -- | Force cache for newly loaded textures.
  Bool ->
  IO Texture
loadTexture refTextures imgData cacheMe = do
  let (width, height) = bitmapSize imgData
  textures <- readIORef refTextures

  -- Try and find this same texture in the cache.
  name <- makeStableName imgData
  let mTexCached =
        find
          ( \tex ->
              texName tex == name
                && texWidth tex == width
                && texHeight tex == height
          )
          textures

  case mTexCached of
    Just tex -> return tex
    Nothing -> do
      tex <- installTexture imgData
      when cacheMe $
        writeIORef refTextures (tex : textures)
      return tex

getBitmapData ::
  BitmapData ->
  ( Int, -- length (in bytes)
    BitmapFormat,
    (Int, Int),
    -- \^ width, height in pixels
    Bool,
    (ForeignPtr Word8)
  )
getBitmapData = unsafeCoerce

bitmapCacheMe :: BitmapData -> Bool
bitmapCacheMe b = let (_, _, _, cacheMe, _) = getBitmapData b in cacheMe

bitmapPtr :: BitmapData -> ForeignPtr Word8
bitmapPtr b = let (_, _, _, _, ptr) = getBitmapData b in ptr

bitmapFormat :: BitmapData -> BitmapFormat
bitmapFormat b = let (_, fmt, _, _, _) = getBitmapData b in fmt

-- | Install a texture into the OpenGL context,
--   returning the new texture handle.
installTexture :: BitmapData -> IO Texture
installTexture bitmapData = do
  let (_, fmt, (width, height), cacheMe, fptr) = getBitmapData bitmapData
      glFormat =
        case pixelFormat fmt of
          PxABGR -> GL.ABGR
          PxRGBA -> GL.RGBA

  -- Allocate texture handle for texture
  [tex] <- GL.genObjectNames 1
  GL.textureBinding GL.Texture2D $= Just tex

  -- Sets the texture in imgData as the current texture
  -- This copies the data from the pointer into OpenGL texture memory,
  -- so it's ok if the foreignptr gets garbage collected after this.
  withForeignPtr fptr $
    \ptr ->
      GL.texImage2D
        GL.Texture2D
        GL.NoProxy
        0
        GL.RGBA8
        ( GL.TextureSize2D
            (fromIntegral width)
            (fromIntegral height)
        )
        0
        (GL.PixelData glFormat GL.UnsignedByte ptr)

  -- Make a stable name that we can use to identify this data again.
  -- If the user gives us the same texture data at the same size then we
  -- can avoid loading it into texture memory again.
  name <- makeStableName bitmapData

  return
    Texture
      { texName = name,
        texWidth = width,
        texHeight = height,
        texData = fptr,
        texObject = tex,
        texCacheMe = cacheMe
      }

-- | If this texture does not have its `cacheMe` flag set then delete it from
--   OpenGL and free the GPU memory.
freeTexture :: Texture -> IO ()
freeTexture tex
  | texCacheMe tex = return ()
  | otherwise = GL.deleteObjectNames [texObject tex]

-- | Generates the point path to display the bitmap centred
bitmapPath :: Float -> Float -> [(Float, Float)]
bitmapPath width height =
  [(-width', -height'), (width', -height'), (width', height'), (-width', height')]
  where
    width' = width / 2
    height' = height / 2
