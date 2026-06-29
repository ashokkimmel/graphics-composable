module Graphics.Compose.Game where
import Data.IORef
import GHC.Clock (getMonotonicTime)
import Graphics.Compose (Image)
import qualified Graphics.UI.GLFW as GLFW
import Control.Monad
import Control.Exception
import Graphics.UI.GLFW (WindowHint(..), KeyState (..), Key (..))
import Control.Concurrent (isCurrentThreadBound)
import qualified Graphics.Rendering.OpenGL as GL
import Graphics.Compose.Internal.OpenGL.Render (displayPicture)
import Graphics.Compose.Internal.OpenGL.State (defaultSettings, emptyState)
import Graphics.Rendering.OpenGL (($=))
import Graphics.Compose.Internal.Picture (data RGBA01)
type WinLength = Int
data WindowData = WindowData { windowName :: String, windowSize :: WindowSize }
data WindowSize = NonFull { startWidth,endWidth, width, height  :: WinLength} | FullScreen deriving Show
-- | Events delivered to a running 'Game'.
data Event
  = Tick Double -- ^ Fired once per frame; the time in seconds elapsed since the previous tick.
data GameF e m a = GameF { mkPicture :: WinLength -> WinLength -> m Image, handleEvent :: Event -> m (Either e a)}
newtype Game e m = Game { getGameF :: GameF e m (Game e m) }
mkGame :: Functor m => worldState -> (worldState -> WinLength -> WinLength -> m Image) -> (worldState -> Event -> m (Either e worldState)) -> Game e m
mkGame initialState mkPic handleEv = go initialState where
    go state = Game $ GameF (mkPic state) $ fmap (fmap go) . handleEv state
runGame :: WindowData -> Game e IO -> IO (Maybe e) 
runGame WindowData{windowName,windowSize} (Game (GameF mkPic handleEv)) = do
    GLFW.setErrorCallback $ Just $ \err msg ->
      putStrLn $ "GLFW error (" <> show err <> "): " <> msg

    initialized <- GLFW.init
    unless initialized $ fail "Failed to initialize GLFW"

    flip finally GLFW.terminate $ do
        GLFW.defaultWindowHints
        GLFW.windowHint (WindowHint'Resizable True)
        GLFW.windowHint (WindowHint'DoubleBuffer True)
        -- 5 secionds should be more than enough to create a window.
        bound <- isCurrentThreadBound
        unless bound $ fail "Current thread must be bound to create a GLFW window"
        let (w, h) = case windowSize of
                       NonFull{width,height} -> (width, height)
                       FullScreen            -> (1920, 1080)
        maybeWindow <- GLFW.createWindow w h windowName Nothing Nothing
        win <- maybe (fail "Failed to create GLFW window") return maybeWindow
        flip finally (GLFW.destroyWindow win) $ do
            GLFW.makeContextCurrent (Just win)
            GLFW.swapInterval 1

            GLFW.setKeyCallback win $ Just $
                \window key _ keyState _ -> when
                    (key == Key'Escape && keyState == KeyState'Pressed)
                    (GLFW.setWindowShouldClose window True)

            tickHandler <- newTickHandler
            let loop st (Game (GameF mkPic' handleEv')) = do
                    shouldClose <- GLFW.windowShouldClose win
                    tick <- tickHandler
                    result <- handleEv' tick
                    case result of
                      Left e -> return $ Just e
                      Right nextGame ->
                        if shouldClose
                          then return Nothing 
                          else do
                            (fbW, fbH) <- GLFW.getFramebufferSize win
                            (winW, winH) <- GLFW.getWindowSize win
                            GL.viewport $= (GL.Position 0 0, GL.Size (fromIntegral fbW) (fromIntegral fbH))
                            pic <- mkPic' winW winH
                            st' <- displayPicture (winW, winH) (RGBA01 1 1 1 1) defaultSettings st (const pic)
                            GLFW.swapBuffers win
                            GLFW.pollEvents
                            loop st' nextGame
            loop emptyState (Game (GameF mkPic handleEv))
-- | Create a tick source: an 'IO' action which, each time it is run,
-- produces a 'Tick' event carrying the time in seconds elapsed since the
-- previous call. Timing is measured with a monotonic clock, so it is
-- unaffected by changes to the system clock. The first tick reports a
-- delta of @0@.
newTickHandler :: IO (IO Event)
newTickHandler = do
    lastTime <- newIORef =<< getMonotonicTime
    pure $ do
        now <- getMonotonicTime
        prev <- readIORef lastTime
        writeIORef lastTime now
        pure (Tick (now - prev))
