module Graphics.Compose.Internal.OpenGL.Render where

-- Use actual rendering instead of gloss's display function, so that we can support cropping and other features gloss doesn't support.
-- we'll still use some gloss functionality for now, and we might not implement every feature of our picture type
-- but this is a good start.
-- Every step, stuff should work
import Data.Function (fix)
import Control.Exception (finally)
import Control.Monad (unless, when)
import Graphics.Compose.Internal.OpenGL.Picture (renderImage,)
import Graphics.Compose.Internal.OpenGL.State qualified as RS
import Graphics.Compose.Internal.Picture
import Graphics.Rendering.OpenGL (($=))
import Graphics.Rendering.OpenGL qualified as GL
import Graphics.UI.GLFW (Key (..), KeyState (..), WindowHint (..))
import Graphics.UI.GLFW qualified as GLFW
import Control.Concurrent (isCurrentThreadBound)
import Data.IORef
import Graphics.Compose.Internal.OpenGL.Color (toGLColor)
-- | Create a temporary GLFW window/context, render the picture using
-- the library's OpenGL renderer, then destroy the window.
{-# INLINABLE whileM #-}
whileM :: Monad m => m Bool -> m ()
whileM act = do
    b <- act
    when b $ whileM act
displayGL' ::
  -- | Window width and height.
  (Int, Int) ->
  -- | Color to clear the window with.
  Color ->
  -- | Current rendering state.
  IORef [RS.Texture] ->
  -- | View port scale
  Float ->
  -- | Picture to draw
  Image ->
  IO ()
displayGL' (w, h) colorClear state scale picture = do
    GLFW.setErrorCallback $ Just $ \err msg ->
      putStrLn $ "GLFW error (" <> show err <> "): " <> msg

    initialized <- GLFW.init
    unless initialized $ fail "Failed to initialize GLFW"

    flip finally GLFW.terminate $ do
        GLFW.defaultWindowHints
        GLFW.windowHint (WindowHint'Resizable True)
        GLFW.windowHint (WindowHint'DoubleBuffer True)
        -- 5 secionds should be more than enough to create a window.
        bound <- isCurrentThreadBound
        unless bound $ fail "Current thread must be bound to create a GLFW window"
        maybeWindow <- GLFW.createWindow w h "Compose Window" Nothing Nothing
        win <- maybe (fail "Failed to create GLFW window") return maybeWindow
        flip finally (GLFW.destroyWindow win) $ do
            GLFW.makeContextCurrent (Just win)
            GLFW.swapInterval 1

            GLFW.setKeyCallback win $ Just $
                \window key _ keyState _ -> when
                    (key == Key'Escape && keyState == KeyState'Pressed)
                    (GLFW.setWindowShouldClose window True)

            let render = do
                    (fbW, fbH) <- GLFW.getFramebufferSize win
                    (winW, winH) <- GLFW.getWindowSize win
                    GL.viewport $= (GL.Position 0 0, GL.Size (fromIntegral fbW) (fromIntegral fbH))
                    displayPicture (winW, winH) colorClear state scale picture
                    GLFW.swapBuffers win

            fix $ \loop -> do
                  -- threadDelay 1000000 -- 1 second
                  shouldClose <- GLFW.windowShouldClose win
                  unless shouldClose $ do
                      render
                      GLFW.pollEvents
                      loop
            
withModelview ::
  -- | Width and height of window.
  (Int, Int) ->
  -- | Action to perform.
  IO () ->
  IO ()
withModelview (sizeX, sizeY) action = do
    GL.matrixMode $= GL.Projection
    GL.preservingMatrix $ do
        -- setup the co-ordinate system on the Projection matrix
        GL.loadIdentity
        let (sx, sy) = (fromIntegral sizeX / 2, fromIntegral sizeY / 2)
        GL.ortho (-sx) sx (-sy) sy 0 (-100)

        -- Switch to Modelview and ensure we start with identity for
        -- each frame so per-shape translations (which use
        -- `preservingMatrix`) don't accumulate unexpectedly.
        GL.matrixMode $= GL.Modelview 0
        GL.preservingMatrix $ do
            GL.loadIdentity
            action

        GL.matrixMode $= GL.Projection

    GL.matrixMode $= GL.Modelview 0

-- | Clear the OpenGL buffer with the given background color and run
--   an action to draw the model.
withClearBuffer ::
  -- | Background color
  Color ->
  -- | Action to perform
  IO () ->
  IO ()
withClearBuffer clearColor action = do
    -- initialization (done every time in this case)
    -- we don't need the depth buffer for 2d.
    GL.depthFunc GL.$= Just GL.Always

    -- always clear the buffer to white
    GL.clearColor GL.$= toGLColor clearColor

    -- on every loop
    GL.clear [GL.ColorBuffer, GL.DepthBuffer]
    GL.color $ GL.Color4 0 0 0 (1 :: GL.GLfloat)

    action

displayPicture ::
  -- | Window width and height.
  (Int, Int) ->
  -- | Color to clear the window with.
  Color ->
  -- | Current rendering state.
  IORef [RS.Texture] ->
  -- | View port scale, which controls the level of detail.
  --   Use 1.0 to start with.
  Float ->
  -- | Picture to draw.
  Image ->
  IO ()
displayPicture windowSize colorClear state scale picture =
  withModelview windowSize $
    withClearBuffer colorClear $
      renderImage state scale picture
