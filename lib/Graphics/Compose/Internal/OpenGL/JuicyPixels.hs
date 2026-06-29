module Graphics.Compose.Internal.OpenGL.JuicyPixels where
import Control.Exception (finally)
import Control.Monad (unless, when, forM_)
import Graphics.Compose.Internal.OpenGL.State qualified as RS
import Graphics.Compose.Internal.Picture
import Graphics.Rendering.OpenGL (($=))
import Graphics.Rendering.OpenGL qualified as GL
import Graphics.UI.GLFW (WindowHint (..))
import Graphics.UI.GLFW qualified as GLFW
import Codec.Picture qualified as JP
import Data.Vector.Storable qualified as VS
import Data.Vector.Storable.Mutable qualified as VSM
import Foreign.ForeignPtr (mallocForeignPtrBytes, castForeignPtr)
import Foreign.ForeignPtr qualified as FP
import Foreign (withForeignPtr, nullPtr)
import Data.Word (Word8)
import Graphics.Compose.Internal.OpenGL.Render
import Data.Int (Int32)

-- | Render an 'Image' using the OpenGL renderer into a JuicyPixels image.
renderToJPImage :: (Int, Int) -> Color -> RS.Settings -> Image -> IO (JP.Image JP.PixelRGBA8)
renderToJPImage (w, h) bgColor settings picture = do
  let w32, h32 :: Int32
      w32 = fromIntegral w
      h32 = fromIntegral h
  GLFW.setErrorCallback $ Just $ \err msg ->
    putStrLn $ "GLFW error (" <> show err <> "): " <> msg
  inited <- GLFW.init
  unless inited $ fail "Failed to initialize GLFW"
  flip finally GLFW.terminate $ do
    GLFW.defaultWindowHints
    GLFW.windowHint (WindowHint'Visible False)
    GLFW.windowHint (WindowHint'DoubleBuffer True)
    maybeWin <- GLFW.createWindow w h "offscreen" Nothing Nothing
    win <- maybe (fail "Failed to create GLFW window") return maybeWin
    flip finally (GLFW.destroyWindow win) $ do
      GLFW.makeContextCurrent (Just win)
      [fbo] <- GL.genObjectNames 1 :: IO [GL.FramebufferObject]
      GL.bindFramebuffer GL.Framebuffer $= fbo
      [tex] <- GL.genObjectNames 1 :: IO [GL.TextureObject]
      GL.textureBinding GL.Texture2D $= Just tex
      GL.textureFilter GL.Texture2D $= ((GL.Nearest, Nothing), GL.Nearest)
      GL.textureWrapMode GL.Texture2D GL.S $= (GL.Repeated, GL.Repeat)
      GL.textureWrapMode GL.Texture2D GL.T $= (GL.Repeated, GL.Repeat)
      GL.texImage2D GL.Texture2D GL.NoProxy 0 GL.RGBA8 (GL.TextureSize2D w32 h32) 0
        (GL.PixelData GL.RGBA GL.UnsignedByte nullPtr)
      GL.framebufferTexture2D GL.Framebuffer (GL.ColorAttachment 0) GL.Texture2D tex 0
      [depthStencil] <- GL.genObjectNames 1 :: IO [GL.RenderbufferObject]
      GL.bindRenderbuffer GL.Renderbuffer $= depthStencil
      GL.renderbufferStorage GL.Renderbuffer GL.Depth24Stencil8 (GL.RenderbufferSize w32 h32)
      GL.framebufferRenderbuffer GL.Framebuffer GL.DepthStencilAttachment GL.Renderbuffer depthStencil
      status <- GL.get (GL.framebufferStatus GL.Framebuffer)
      when (status /= GL.Complete) $
        fail ("Framebuffer incomplete: " <> show status)
      let sz  = GL.Size w32 h32
          p00 = GL.Position 0 0
      GL.viewport $= (p00, sz)
      _ <- displayPicture (w, h) bgColor settings RS.emptyState (const picture)
      let nbytes = w * h * 4
      fptr <- mallocForeignPtrBytes nbytes
      withForeignPtr fptr $
        GL.readPixels p00 sz . GL.PixelData GL.RGBA GL.UnsignedByte
      let srcVec  = VS.unsafeFromForeignPtr0 (castForeignPtr fptr :: FP.ForeignPtr Word8) nbytes
          rowBytes = w * 4
      mv <- VSM.new nbytes
      forM_ [0 .. h - 1] $ \r -> do
        let srcOff = r * rowBytes
            dstOff = (h - 1 - r) * rowBytes
        forM_ [0 .. rowBytes - 1] $ \i ->
          VSM.unsafeWrite mv (dstOff + i) (VS.unsafeIndex srcVec (srcOff + i))
      frozen <- VS.unsafeFreeze mv
      GL.textureBinding GL.Texture2D $= Nothing
      GL.deleteObjectNames [tex]
      GL.bindRenderbuffer GL.Renderbuffer $= GL.noRenderbufferObject
      GL.deleteObjectNames [depthStencil]
      GL.bindFramebuffer GL.Framebuffer $= GL.defaultFramebufferObject
      GL.deleteObjectNames [fbo]
      return $ JP.Image w h frozen

-- | Like 'renderToJPImage' but uses default 'RS.Settings'.
renderToJPImageSimple :: (Int, Int) -> Color -> Image -> IO (JP.Image JP.PixelRGBA8)
renderToJPImageSimple sz bgColor = renderToJPImage sz bgColor RS.defaultSettings
