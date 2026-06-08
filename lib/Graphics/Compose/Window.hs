module Graphics.Compose.Window where 
import Graphics.Compose.Internal.Picture
import qualified Graphics.Compose.Internal.OpenGL.Render as GLRender
import Graphics.Compose.Internal.OpenGL.Render (displayGL')
import Graphics.Compose.Internal.OpenGL.State qualified as RS
import Prelude hiding (maximum, minimum)


-- | Open a hardware-accelerated OpenGL window of the given size.
--
-- @displayGL (w, h) background frameLimit img@

displayGL :: (Int, Int) -> Color -> Float -> Image -> IO ()
displayGL sz col fl img = do
    state <- RS.initState
    displayGL' sz col state fl img
-- Notably, this doesn't continue to scale the iamge as the window is resized, but that's a feature for another day.
-- | Like 'displayGL', but scales @img@ to fill the window.
displayGLFull :: (Int, Int) -> Color -> Float -> Image -> IO ()
displayGLFull (w, h) col fl img = do
    state <- RS.initState
    GLRender.displayGL' (w, h) col state fl $ scaleImageTo (fromIntegral w) (fromIntegral h) img