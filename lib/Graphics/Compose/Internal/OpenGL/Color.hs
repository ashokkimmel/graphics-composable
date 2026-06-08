module Graphics.Compose.Internal.OpenGL.Color where
import Graphics.Compose.Internal.Picture.Data (Color(Color))
import Graphics.Rendering.OpenGL qualified as GL
toGLColor :: Color -> GL.Color4 GL.GLfloat
toGLColor (Color r g b a) = GL.Color4 r g b a