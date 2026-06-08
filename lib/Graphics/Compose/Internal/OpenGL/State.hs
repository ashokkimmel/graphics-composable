module Graphics.Compose.Internal.OpenGL.State where
-- | Unfortunately, gloss doesn't let me use functions from hidden modules, so I'm copy pasting their code. 
-- Since I'll change it later, I don't think it's plagarism.
import Data.IORef
import qualified Graphics.Rendering.OpenGL as GL
import Foreign (ForeignPtr, Word8)
import GHC.StableName (StableName)
import Graphics.Compose.Internal.Picture.Bitmap (BitmapData)

-- | Stolen from gloss
data Texture
        = Texture
        { -- | Stable name derived from the `BitmapData` that the user gives us.
          texName       :: StableName BitmapData

        -- | Width of the image, in pixels.
        , texWidth      :: Int

        -- | Height of the image, in pixels.
        , texHeight     :: Int

        -- | Pointer to the Raw texture data.
        , texData       :: ForeignPtr Word8
        
        -- | The OpenGL texture object.
        , texObject     :: GL.TextureObject

        -- | Whether we want to leave this in OpenGL texture memory between frames.
        , texCacheMe    :: Bool }
isBitmapOf :: StableName BitmapData -> Texture -> Bool
isBitmapOf name Texture{texName} = name == texName


type State = IORef [Texture]
stateTextures :: IORef [Texture] -> IORef [Texture]
stateTextures = id 
initState :: IO State
initState = newIORef [] 