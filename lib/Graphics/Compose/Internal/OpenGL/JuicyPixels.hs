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
-- This creates a hidden GLFW window/context, renders into an FBO, reads
-- back RGBA bytes with 'glReadPixels' and returns a 'JP.Image PixelRGBA8'.
renderToJPImage :: (Int, Int) -> Color -> RS.State -> Float -> Image -> IO (JP.Image JP.PixelRGBA8)
renderToJPImage (w, h) bgColor state scale picture = do
  let   w32,h32 :: Int32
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

      -- Create FBO and texture
      [fbo] <- GL.genObjectNames 1 :: IO [GL.FramebufferObject]
      GL.bindFramebuffer GL.Framebuffer $= fbo

      [tex] <- GL.genObjectNames 1 :: IO [GL.TextureObject]
      GL.textureBinding GL.Texture2D $= Just tex
      GL.textureFilter GL.Texture2D $= ((GL.Nearest, Nothing), GL.Nearest)
      GL.textureWrapMode GL.Texture2D GL.S $= (GL.Repeated, GL.Repeat)
      GL.textureWrapMode GL.Texture2D GL.T $= (GL.Repeated, GL.Repeat)

      -- Allocate texture storage
      GL.texImage2D GL.Texture2D GL.NoProxy 0 GL.RGBA8 (GL.TextureSize2D w32 h32) 0 (GL.PixelData GL.RGBA GL.UnsignedByte nullPtr)

      -- Attach to framebuffer
      GL.framebufferTexture2D GL.Framebuffer (GL.ColorAttachment 0) GL.Texture2D tex 0

      -- Attach a depth/stencil renderbuffer so that stencil-based cropping works.
      [depthStencil] <- GL.genObjectNames 1 :: IO [GL.RenderbufferObject]
      GL.bindRenderbuffer GL.Renderbuffer $= depthStencil
      GL.renderbufferStorage GL.Renderbuffer GL.Depth24Stencil8 (GL.RenderbufferSize w32 h32)
      GL.framebufferRenderbuffer GL.Framebuffer GL.DepthStencilAttachment GL.Renderbuffer depthStencil

      -- Check framebuffer completeness
      status <- GL.get (GL.framebufferStatus GL.Framebuffer)

      when (status /= GL.Complete) $ 
        fail ("Framebuffer incomplete: " <> show status)
      let sz = GL.Size w32 h32
          p00 = GL.Position 0 0 
      -- Set viewport and render
      GL.viewport $= (p00, sz)
      displayPicture (w, h) bgColor state scale picture

      -- Read back pixels (RGBA, UnsignedByte)
      let nbytes = w * h * 4
      fptr <- mallocForeignPtrBytes nbytes
      withForeignPtr fptr $ 
        GL.readPixels p00 sz . GL.PixelData GL.RGBA GL.UnsignedByte

      -- Convert ForeignPtr Word8 into Vector (bottom-to-top from GL)
      let srcVec = VS.unsafeFromForeignPtr0 (castForeignPtr fptr :: FP.ForeignPtr Word8) (nbytes)

      -- Flip rows: OpenGL returns bottom-to-top, JuicyPixels expects top-to-bottom.
      let rowBytes = w * 4
      mv <- VSM.new nbytes
      forM_ [0 .. h - 1] $ \r -> do
        let srcOff = r * rowBytes
            dstOff = (h - 1 - r) * rowBytes
        forM_ [0 .. rowBytes - 1] $ \i -> do
          let v = VS.unsafeIndex srcVec (srcOff + i)
          VSM.unsafeWrite mv (dstOff + i) v
      frozen <- VS.unsafeFreeze mv

      -- Cleanup GPU resources we created (texture, renderbuffer and framebuffer).
      GL.textureBinding GL.Texture2D $= Nothing
      GL.deleteObjectNames [tex]
      GL.bindRenderbuffer GL.Renderbuffer $= GL.noRenderbufferObject
      GL.deleteObjectNames [depthStencil]
      GL.bindFramebuffer GL.Framebuffer $= GL.defaultFramebufferObject
      GL.deleteObjectNames [fbo]

      return $ JP.Image w h frozen
