module Graphics.Compose.Internal.OpenGL.Render where

import Control.Exception (finally)
import Control.Monad (unless, when)
import Graphics.Compose.Internal.OpenGL.Picture (renderImage)
import Graphics.Compose.Internal.OpenGL.State qualified as RS
import Graphics.Compose.Internal.Picture
import Graphics.Rendering.OpenGL (($=))
import Graphics.Rendering.OpenGL qualified as GL
import Graphics.UI.GLFW (Key (..), KeyState (..), WindowHint (..))
import Graphics.UI.GLFW qualified as GLFW
import Control.Concurrent (isCurrentThreadBound)
import Graphics.Compose.Internal.OpenGL.Color (toGLColor)

displayGL' ::
  (Int, Int) ->
  Color ->
  RS.Settings ->
  Dynamic ->
  IO ()
displayGL' (w, h) colorClear settings picture = do
    GLFW.setErrorCallback $ Just $ \err msg ->
      putStrLn $ "GLFW error (" <> show err <> "): " <> msg

    initialized <- GLFW.init
    unless initialized $ fail "Failed to initialize GLFW"

    flip finally GLFW.terminate $ do
        GLFW.defaultWindowHints
        GLFW.windowHint (WindowHint'Resizable True)
        GLFW.windowHint (WindowHint'DoubleBuffer True)
        bound <- isCurrentThreadBound
        when (RS.errorBoundThread settings) $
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

            let loop st = do
                    shouldClose <- GLFW.windowShouldClose win
                    unless shouldClose $ do
                        (fbW, fbH) <- GLFW.getFramebufferSize win
                        (winW, winH) <- GLFW.getWindowSize win
                        GL.viewport $= (GL.Position 0 0, GL.Size (fromIntegral fbW) (fromIntegral fbH))
                        st' <- displayPicture (winW, winH) colorClear settings st picture
                        GLFW.swapBuffers win
                        GLFW.pollEvents
                        loop st'
            loop RS.emptyState

withModelview :: (Int, Int) -> IO a -> IO a
withModelview (sizeX, sizeY) action = do
    GL.matrixMode $= GL.Projection
    result <- GL.preservingMatrix $ do
        GL.loadIdentity
        let (sx, sy) = (fromIntegral sizeX / 2, fromIntegral sizeY / 2)
        GL.ortho (-sx) sx (-sy) sy 0 (-100)
        GL.matrixMode $= GL.Modelview 0
        result <- GL.preservingMatrix $ do
            GL.loadIdentity
            action
        GL.matrixMode $= GL.Projection
        return result
    GL.matrixMode $= GL.Modelview 0
    return result

withClearBuffer :: Color -> IO a -> IO a
withClearBuffer clearColor action = do
    GL.depthFunc GL.$= Just GL.Always
    GL.clearColor GL.$= toGLColor clearColor
    GL.clear [GL.ColorBuffer, GL.DepthBuffer]
    GL.color $ GL.Color4 0 0 0 (1 :: GL.GLfloat)
    action

displayPicture ::
  (Int, Int) ->
  Color ->
  RS.Settings ->
  RS.State ->
  Dynamic ->
  IO RS.State
displayPicture windowSize@(w, h) colorClear settings st dynamic = do
  when (RS.useAlphaBlend settings) $ do
    GL.blend $= GL.Enabled
    GL.blendFunc $= (GL.SrcAlpha, GL.OneMinusSrcAlpha)
  withModelview windowSize $
    withClearBuffer colorClear $
      renderImage st (dynamic (fromIntegral w, fromIntegral h))
