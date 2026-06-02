module Graphics.Compose.Text where 
import qualified Data.Text as T
import Graphics.Compose ( Color, Image, textWith )
import Graphics.Compose.Internal.JuicyPixels.LoadFont (defaultTextInfo)
text :: Color -> Float -> T.Text -> Image
text = textWith defaultTextInfo