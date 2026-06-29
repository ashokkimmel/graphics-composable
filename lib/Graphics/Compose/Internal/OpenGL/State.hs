module Graphics.Compose.Internal.OpenGL.State where

import qualified Graphics.Rendering.OpenGL as GL
import Foreign (ForeignPtr, Word8)
import GHC.StableName (StableName)
import Graphics.Compose.Internal.Picture.Bitmap (BitmapData)

data Texture
        = Texture
        { texName    :: StableName BitmapData
        , texWidth   :: Int
        , texHeight  :: Int
        , texData    :: ForeignPtr Word8
        , texObject  :: GL.TextureObject
        , texCacheMe :: Bool
        }

isBitmapOf :: StableName BitmapData -> Texture -> Bool
isBitmapOf name Texture{texName} = name == texName

-- | Runtime state threaded through a single render call.
data State = State
  { stTextures :: [Texture]
  }

data Settings = Settings
  { useAlphaBlend    :: !Bool
  , errorBoundThread :: !Bool
  }

emptyState :: State
emptyState = State []

defaultSettings :: Settings
defaultSettings = Settings
  { useAlphaBlend    = True
  , errorBoundThread = True
  }
