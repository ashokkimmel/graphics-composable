module Graphics.Compose.Internal.OpenGL.Shader where

import Graphics.Rendering.OpenGL qualified as GL
import Graphics.Rendering.OpenGL (($=))
import Graphics.Compose.Internal.Picture.Data (Color(..))
import Numeric.Geometry.Matrix (M2x3, V3(..), toRows)

-- | Compiled shader program with cached uniform/attribute locations.
data RenderContext = RenderContext
  { rcProgram  :: !GL.Program
  , rcRow0Loc  :: !GL.UniformLocation  -- ^ First row  of the 3×2 affine transform
  , rcRow1Loc  :: !GL.UniformLocation  -- ^ Second row of the 3×2 affine transform
  , rcColorLoc :: !GL.UniformLocation
  , rcPosLoc   :: !GL.AttribLocation
  }

-- GLSL 1.20 (OpenGL 2.1 compatibility profile)
vertSrc :: String
vertSrc = unlines
  [ "#version 120"
  , "attribute vec2 position;"
  , "uniform vec3 row0;"   -- [a, c, tx]
  , "uniform vec3 row1;"   -- [b, d, ty]
  , "void main() {"
  , "    float x = dot(row0.xy, position) + row0.z;"
  , "    float y = dot(row1.xy, position) + row1.z;"
  , "    gl_Position = vec4(x, y, 0.0, 1.0);"
  , "}"
  ]

fragSrc :: String
fragSrc = unlines
  [ "#version 120"
  , "uniform vec4 color;"
  , "void main() {"
  , "    gl_FragColor = color;"
  , "}"
  ]

compileShader :: GL.ShaderType -> String -> IO GL.Shader
compileShader shType src = do
  sh <- GL.createShader shType
  GL.shaderSourceBS sh $= GL.packUtf8 src
  GL.compileShader sh
  ok <- GL.get (GL.compileStatus sh)
  if ok
    then return sh
    else do
      errLog <- GL.get (GL.shaderInfoLog sh)
      GL.deleteObjectName sh
      fail $ "Shader compile error:\n" <> errLog

buildProgram :: String -> String -> IO GL.Program
buildProgram vs fs = do
  vert <- compileShader GL.VertexShader   vs
  frag <- compileShader GL.FragmentShader fs
  prog <- GL.createProgram
  GL.attachShader prog vert
  GL.attachShader prog frag
  GL.linkProgram prog
  GL.deleteObjectName vert
  GL.deleteObjectName frag
  ok <- GL.get (GL.linkStatus prog)
  if ok
    then return prog
    else do
      errLog <- GL.get (GL.programInfoLog prog)
      GL.deleteObjectName prog
      fail $ "Program link error:\n" <> errLog

initRenderContext :: IO RenderContext
initRenderContext = do
  prog  <- buildProgram vertSrc fragSrc
  r0    <- GL.get (GL.uniformLocation prog "row0")
  r1    <- GL.get (GL.uniformLocation prog "row1")
  col   <- GL.get (GL.uniformLocation prog "color")
  pos   <- GL.get (GL.attribLocation  prog "position")
  return $ RenderContext prog r0 r1 col pos

-- | Send the two rows of a 2x3 affine matrix as vec3 uniforms.
-- The implicit third row of the corresponding 3×3 matrix, [0,0,1], is never sent.
setTransform :: RenderContext -> M2x3 -> IO ()
setTransform rc m = do
  let (r0, r1) = toRows m
      toV3 (V3 a b c) = GL.Vertex3 (realToFrac a) (realToFrac b) (realToFrac c :: GL.GLfloat)
  GL.uniform (rcRow0Loc rc) $= toV3 r0
  GL.uniform (rcRow1Loc rc) $= toV3 r1

setColor :: RenderContext -> Color -> IO ()
setColor rc (Color r g b a) =
  GL.uniform (rcColorLoc rc) $=
    GL.Color4 (realToFrac r) (realToFrac g) (realToFrac b) (realToFrac a :: GL.GLfloat)