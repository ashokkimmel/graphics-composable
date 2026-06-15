{-# LANGUAGE PatternSynonyms #-}

module Graphics.Compose.Internal.OpenGL.Picture where

import Control.Monad (forM_, when)
import Data.IORef (IORef, readIORef, writeIORef)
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
renderImage :: State -> Float -> Image -> IO ()
renderImage s f (Image sect a) = renderShape s f (Translate a (Translation (-cx) (-cy)))
  where
    Vector cx cy = sectionCenter sect

renderShape :: State -> Float -> Shape -> IO ()
renderShape state f shape' = do
  GL.blend $= GL.Enabled
  GL.blendFunc $= (GL.SrcAlpha, GL.OneMinusSrcAlpha)
  case shape' of
    EmptyShape _ -> return () -- Don't render anything for an empty shape
    AtomicShape atomicShape antiAlias -> do
      GL.lineSmooth $= if antiAlias == AntiAlias then GL.Enabled else GL.Disabled
      drawAtomicShape (stateTextures state) atomicShape
    Overlay shape1 shape2 -> do
      renderShape state f shape2
      -- Shape1 is on top of shape2, so we want to render it second so that it appears on top.
      renderShape state f shape1
    Translate shape (Translation x y) -> do
      GL.preservingMatrix $ do
        GL.translate (GL.Vector3 x y 0)
        renderShape state f shape
    Scale shape (ScaleFactor x y) -> do
      GL.preservingMatrix $ do
        GL.scale x y 1
        renderShape state f shape
    Rotate shape angle -> do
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
          GL.color $ toGLColor fillColor
          GL.renderPrimitive GL.Polygon $ mapM_ GL.vertex glossPoints
        Nothing -> return ()
      -- Draw outline
      case outline of 
        Just outlineColor -> do
          GL.color $ toGLColor outlineColor
          GL.lineWidth $= 1
          GL.renderPrimitive GL.LineLoop $ mapM_ GL.vertex glossPoints
        Nothing -> return ()
    Line color (Point x1 y1) (Point x2 y2) -> do
      GL.color $ toGLColor color
      GL.renderPrimitive GL.Lines $ do
        GL.vertex (GL.Vertex2 x1 y1)
        GL.vertex (GL.Vertex2 x2 y2)
    Curve color (CurveSegment (Point sx sy) _ _ (Point ex ey) _ _) -> do
      GL.color $ toGLColor color
      GL.renderPrimitive GL.Lines $ do
        GL.vertex (GL.Vertex2 sx sy)
        GL.vertex (GL.Vertex2 ex ey)
    NP a m -> drawNPAtomicShape ref m a

-- | Build a 4x4 column-major OpenGL matrix that applies the given 2x2 linear
-- transform to X/Y, leaving Z/W untouched.
m2x2ToGLMatrix :: M2x2 -> IO (GL.GLmatrix GL.GLfloat)
m2x2ToGLMatrix (M2x2 (Vector a c) (Vector b d)) =
  GL.newMatrix GL.ColumnMajor
    [ a, c, 0, 0
    , b, d, 0, 0
    , 0, 0, 1, 0
    , 0, 0, 0, 1
    ]

-- | Scale both columns of a 2x2 matrix by a scalar.
scaleM2x2Scalar :: Float -> M2x2 -> M2x2
scaleM2x2Scalar k (M2x2 (Vector a c) (Vector b d)) = M2x2 (Vector (a * k) (c * k)) (Vector (b * k) (d * k))

-- | The determinant of a 2x2 matrix, i.e. the factor by which it scales area.
detM2x2 :: M2x2 -> Float
detM2x2 (M2x2 (Vector a c) (Vector b d)) = a * d - b * c

drawNPAtomicShape :: IORef [Texture] -> M2x2 -> NPAtomicShape -> IO ()
drawNPAtomicShape x m (Ellipse Nothing colors) =
  drawNPAtomicShape x m (Ellipse (Just (A.fromRad (2 * pi))) colors)
drawNPAtomicShape _ m (Ellipse (Just wedgeAngle) (ShapeColors filled outline)) = do
  GL.preservingMatrix $ do
    glMat <- m2x2ToGLMatrix m
    GL.multMatrix glMat
    let n = round $ A.toDeg wedgeAngle :: Int  -- Higher tessellation for smoother circles
        fullCircle = A.fromRad (2 * pi)
        unitCircleVertex angle = GL.Vertex2 (A.cos angle) (A.sin angle)
    case filled of
      Just filledColor -> do
        GL.color $ toGLColor filledColor
        if wedgeAngle >= fullCircle A.- A.fromRad 0.0001
          then GL.renderPrimitive GL.Polygon $ do
                 mapM_
                   (\i ->
                     let angle = wedgeAngle A.* (fromIntegral i / fromIntegral n)
                      in GL.vertex (unitCircleVertex angle)
                   )
                   [0 .. n]
          else GL.renderPrimitive GL.TriangleFan $ do
                 GL.vertex (GL.Vertex2 (0 :: Float) 0)
                 mapM_
                   (\i ->
                     let angle = wedgeAngle A.* (fromIntegral i / fromIntegral n)
                      in GL.vertex (unitCircleVertex angle)
                   )
                   [0 .. n]
      Nothing -> return ()
    case outline of
      Just outlineColor -> do
        GL.color $ toGLColor outlineColor
        GL.lineWidth $= 1
        GL.renderPrimitive GL.LineStrip $ do
          mapM_ (\i -> let angle = wedgeAngle A.* (fromIntegral i / fromIntegral n) in GL.vertex (unitCircleVertex angle)) [0 .. n]
      Nothing -> return ()

drawNPAtomicShape ref m (Text ts color) = do
  -- Rasterise the text at a point size derived from the area scaling of `m`,
  -- so the residual matrix `m'` is close to identity for the common
  -- (uniformly-scaled, unrotated) case, then draw it as a bitmap texture.
  let k = sqrt (abs (detM2x2 m))
      rasterSize = referenceTextSize * k
      m' = if k == 0 then m else scaleM2x2Scalar (1 / k) m
  bmpData <- renderTextToTexture rasterSize color ts
  let w = bitmapWidth bmpData
      h = bitmapHeight bmpData

  -- Reuse the bitmap drawing path: load texture and draw textured polygon
  let eps = 0.001 :: Float
      defTexCoords = [(eps, eps), (1 - eps, eps), (1 - eps, 1 - eps), (eps, 1 - eps)] :: [(Float, Float)]
      rowInfo =
        case bitmapRowOrd bmpData of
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
    glMat <- m2x2ToGLMatrix m'
    GL.multMatrix glMat
    -- Offset by the section center so the bounding-box bottom-left aligns
    -- with the shape-space origin, matching the JuicyPixels backend.
    GL.translate (GL.Vector3 (fromIntegral w / 2) (fromIntegral h / 2) 0 :: GL.Vector3 GL.GLfloat)
    GL.renderPrimitive GL.Polygon $
      forM_ (bitmapPath (fromIntegral w) (fromIntegral h) `zip` rowInfo) $
        \((polygonCoordX, polygonCoordY), (textureCoordX, textureCoordY)) -> do
          GL.texCoord $ GL.TexCoord2 textureCoordX textureCoordY
          GL.vertex $ GL.Vertex2 polygonCoordX polygonCoordY

  GL.currentColor $= oldColor
  GL.texture GL.Texture2D $= GL.Disabled
  freeTexture tex
drawNPAtomicShape ref m (Bitmap imgData) = do
  let width  = bitmapWidth imgData
      height = bitmapHeight imgData
      eps = 0.001 :: Float
      defTexCoords =
        [ (eps, eps),
          (1 - eps, eps),
          (1 - eps, 1 - eps),
          (eps, 1 - eps)
        ] ::
          [(Float, Float)]
      rowInfo =
        case bitmapRowOrd imgData of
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

  -- Apply the NP transform and draw textured polygon
  GL.preservingMatrix $ do
    glMat <- m2x2ToGLMatrix m
    GL.multMatrix glMat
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
  let width  = bitmapWidth imgData
      height = bitmapHeight imgData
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

-- | Install a texture into the OpenGL context,
--   returning the new texture handle.
installTexture :: BitmapData -> IO Texture
installTexture bitmapData = do
  let width    = bitmapWidth bitmapData
      height   = bitmapHeight bitmapData
      cacheMe  = bitmapCacheMe bitmapData
      fptr     = bitmapPtr bitmapData
      glFormat = case bitmapPixFmt bitmapData of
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
