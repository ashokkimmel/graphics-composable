module Graphics.Compose.Window where
import Graphics.Compose.Internal.Picture
import qualified Graphics.Compose.Internal.OpenGL.Render as GLRender
import Graphics.Compose.Internal.OpenGL.Render (displayGL')
import Graphics.Compose.Internal.OpenGL.State qualified as RS
import Prelude hiding (maximum, minimum)

-- | Open a hardware-accelerated OpenGL window of the given size.
displayGL :: (Int, Int) -> Color -> Image -> IO ()
displayGL sz col img = displayGL' sz col RS.defaultSettings (const img)

-- | Like 'displayGL', but scales @img@ to fill the window on every frame,
-- including after resizes.
displayGLFull :: (Int, Int) -> Color -> Image -> IO ()
displayGLFull sz col img =
    GLRender.displayGL' sz col RS.defaultSettings $
      \(w, h) -> scaleImageTo w h img
