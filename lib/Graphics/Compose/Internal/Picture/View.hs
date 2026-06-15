module Graphics.Compose.Internal.Picture.View 
    (module Graphics.Compose.Internal.Picture.Data
    ,data Image)where
import Graphics.Compose.Internal.Picture.Data qualified as D 
import Graphics.Compose.Internal.Picture.Data hiding (data Image) 

pattern Image :: D.AxisBox -> D.Shape -> D.Image
pattern Image a b <- D.Image a b 
