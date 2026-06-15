module Graphics.Compose.Game where
data Picture f 
data Event
data GameF e m a = GameF { mkPicture :: m (Picture m), handleEvent :: Event -> m (Either e a)}
newtype Game e m = Game { runGame :: GameF e m (Game e m) }
mkGame :: Functor m => worldState -> (worldState -> m (Picture m)) -> (worldState -> Event -> m (Either e worldState)) -> Game e m
mkGame initialState mkPic handleEv = go initialState where 
    go state = Game $ GameF (mkPic state) $ fmap (fmap go) . handleEv state