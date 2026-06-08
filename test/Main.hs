{-# LANGUAGE MultiWayIf #-}
-- | Golden-image test suite for the JuicyPixels renderer.
--
-- Each test renders a fixed 'Image' to @test\/out\/<name>.png@ and compares
-- it byte-for-byte against the reference image in @test\/golden\/<name>.png@.
--
-- == First run / updating references
--
-- If a golden file does not yet exist (or you intentionally changed
-- rendering), run:
--
-- > cabal test --test-options="--accept"
--
-- This writes the current output as the new golden and future runs will
-- compare against it.
module Main (main) where

import Graphics.Compose
import Graphics.Compose.Translate qualified as T
import Graphics.Compose.Color as C
import Graphics.Compose.Internal.OpenGL.State qualified as RS
import Codec.Picture qualified as JP
import Graphics.Compose.Text (text)
import Test.Tasty (defaultMain, testGroup, TestTree)
import Test.Tasty.Golden (goldenVsFile)

import System.Directory (createDirectoryIfMissing, removeDirectoryRecursive)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as Txt
import Control.Exception (catch, try)
import qualified Data.ByteString as BS
import Test.Tasty.Runners

goldenDir, outDir,combineDir :: FilePath
goldenDir = "test" </> "golden"
outDir    = "test" </> "out"
combineDir = "test" </> "combined"
-- -- | Render @img@ to @outDir\/<name>.png@ and diff against @goldenDir\/<name>.png@.
-- -- Old CPU JuicyPixels renderer golden test
-- golden :: String -> Image -> TestTree
-- golden name img =
--   goldenVsFile name
--     (goldenDir </> name <> ".png")
--     (outDir    </> name <> ".png")
--     (renderToPNG (outDir </> name <> ".png") (round $ imageWidth img) (round $ imageHeight img) C.white img)

-- New OpenGL offscreen renderer golden test
goldenGL :: String -> Image -> TestTree
goldenGL name img =  
  goldenVsFile name
    goldenFile 
    outFile 
    (do
       state <- RS.initState
       jpimg <- renderToJPImage (round $ imageWidth img, round $ imageHeight img) C.white state 1.0 img
       JP.savePngImage outFile (JP.ImageRGBA8 jpimg)
    )  where 
      goldenFile = goldenDir </> name <> ".png"
      outFile    = outDir    </> name <> ".png"
-- | This function puts two images besides each other. This allows for me to visually inspect the differences between the golden and the output images. 

createCombine' :: FilePath -> FilePath -> FilePath -> IO ()
createCombine' name f1 f2 = do 
  imgg <- JP.readImage $ f1 
  imgo <- JP.readImage $ f2
  case (imgg, imgo) of
    (Right (JP.ImageRGBA8 i1), Right (JP.ImageRGBA8 i2)) -> do 
      let combined = JP.generateImage 
            (\x y -> if 
              | x < JP.imageWidth i1 
              , y < JP.imageHeight i1 -> JP.pixelAt i1 x y
              | x >= 10 + JP.imageWidth i1
              , y < JP.imageHeight i1 -> JP.pixelAt i2 (x - 10 - JP.imageWidth i1) y
              | otherwise -> JP.PixelRGBA8 0 0 0 0
            )
            (JP.imageWidth i1 + 10 + JP.imageWidth i2) 
            (JP.imageHeight i1 `max` JP.imageHeight i2)
      JP.savePngImage (combineDir </> name <> ".png") (JP.ImageRGBA8 combined)
    _ -> putStrLn $ "Error reading images for " ++ name

createCombine :: FilePath -> FilePath -> FilePath -> IO ()
createCombine name f1 f2 = createCombine' name f1 f2 `catch` \e -> putStrLn $ "Error creating combined image for " ++ name ++ ": " ++ show (e :: IOError)

combineIfDifferent :: String -> IO ()
combineIfDifferent name = do
  let goldenFile = goldenDir </> name <> ".png"
      outFile    = outDir    </> name <> ".png"
  g <- try (BS.readFile goldenFile) :: IO (Either IOError BS.ByteString)
  o <- try (BS.readFile outFile)    :: IO (Either IOError BS.ByteString)
  case (g, o) of
    (Right gb, Right ob) | gb /= ob -> createCombine name goldenFile outFile
    _                               -> return ()

main :: IO ()
main = do
  createDirectoryIfMissing True goldenDir
  createDirectoryIfMissing True outDir
  removeDirectoryRecursive combineDir `catch` (\e -> return (e :: IOError) >> return ())
  createDirectoryIfMissing True combineDir
  carpet5 <- carpet 5
  exitCode <- (defaultMain (tests carpet5) >> return ExitSuccess)
              `catch` (\e -> return (e :: ExitCode))
  let allNames = map (\(n, _) -> n ++ "-gl") cases ++ ["carpet5-gl"]
  mapM_ combineIfDifferent allNames
  exitWith exitCode
  

carpet :: Int -> IO Image
carpet 0 = pure $ rectangle black black 1 1
carpet n = do 
  c <- carpet (n-1)
  let 
    ccc = beside [c, c, c]
    cic = beside [c, i, c]
    i = rectangle white white (imageWidth c) (imageHeight c)
  pure $ above [ccc, cic, ccc]
cases :: [(String, Image)]
cases =
    [ ("basic-shapes",       testBasicShapes)
    , ("transforms",         testTransforms)
    , ("overlays",           testOverlays)
    , ("outlines",           testOutlines)
    , ("alpha-blend",        testAlphaBlend)
    , ("underlay-centering", testUnderlayCentering)
    , ("line-and-polygon",   testLineAndPolygon)
    , ("add-translated",     testAddTranslated)
    , ("layout-nesting",     testLayoutNesting)
    , ("scale",              testScale)
    , ("rotate",             testRotate)
    , ("crop-all",           testCropAll)
    , ("crop-polygon",       testCropPolygon)
    , ("text-only",          testTextOnly)
    , ("text-over-shape",    testTextOverShape)
    , ("chinese-text",       testChineseText)
    , ("chess-board",         chessBoard)
    ]
tests :: Image -> TestTree
tests carpet5 = testGroup "Renderers" $ concatMap (\(n,img) -> [goldenGL (n ++ "-gl") img]) cases
     ++ [goldenGL "carpet5-gl" carpet5]

-- ---------------------------------------------------------------------------
-- Test images
-- ---------------------------------------------------------------------------

-- | Three solid circles arranged vertically with 'above'.
-- Verifies that 'circle' renders and that 'above' stacks images correctly.
testBasicShapes :: Image
testBasicShapes =
  let redCircle   = circle C.red   50
      blueCircle  = circle C.blue  30
      greenCircle = circle C.green 40
  in above [redCircle, blueCircle, greenCircle]

-- | Three circles placed at explicit offsets using 'Translate'.
-- Verifies that manual translation positions shapes correctly.
testTransforms :: Image
testTransforms =
  let c1 = circle C.red   30
      c2 = circle C.blue  30
      c3 = circle C.green 30
      t1 = T.fromImageT   0    50  c1
      t2 = T.fromImageT (-50) (-50) c2
      t3 = T.fromImageT   50  (-50) c3
  in T.toImage (t1 <> t2 <> t3)

-- | A small red circle overlaid on a larger blue one.
-- Verifies that 'overlay' centres the front image on the back image.
testOverlays :: Image
testOverlays =
  let c1 = circle C.red  30
      c2 = circle C.blue 60
  in unList overlay c1 c2

-- | A filled triangle with a contrasting outline.
-- Verifies that 'polygon' fills the interior and strokes the perimeter.
testOutlines :: Image
testOutlines =
  polygon C.red C.blue
    [ Point   0    100
    , Point (-50) (-50)
    , Point   50  (-50)
    ]

-- | Three semi-transparent circles (R, G, B) overlapping on a grey rectangle.
-- Verifies correct Porter-Duff alpha compositing for all overlap regions.
testAlphaBlend :: Image
testAlphaBlend =
  let bg     = rectangle (RGBA01 0.8 0.8 0.8 0.3) C.black 180 180
      c1     = circle (RGBA01 1 0 0 0.5) 55
      c2     = circle (RGBA01 0 1 0 0.5) 55
      c3     = circle (RGBA01 0 0 1 0.5) 55
      layers = T.toImage (T.fromImageT (-30) 20 c1 <> T.fromImageT 30 20 c2 <> T.fromImageT 0 (-25) c3)
  in unList overlay layers bg

-- | A small yellow circle underlaid by a larger blue one.
-- Verifies that 'underlay' keeps the first argument in the foreground.
testUnderlayCentering :: Image
testUnderlayCentering =
  let back  = circle C.blue   70
      front = circle C.yellow 25
  in unList underlay front back

-- | A filled triangle with crossing diagonal axis lines.
-- Verifies 'line' rendering and that 'overlay' composites multiple layers.
testLineAndPolygon :: Image
testLineAndPolygon =
  let axisColor = C.black
      cross = unList overlay
                      (line axisColor (subPoints (Point (-90) 0)    (Point 90 0)))
                      (line axisColor (subPoints (Point 0    (-90)) (Point 0  90)))
      tri   = polygon (RGBA01 1 0.2 0.2 0.5) C.blue
                [ Point (-70) (-40), Point 0 85, Point 70 (-40) ]
  in unList overlay tri cross

-- | Three circles placed via 'T.addTranslated' and centred on a rectangle.
-- Verifies that 'addTranslated' anchors translated images relative to a base.
testAddTranslated :: Image
testAddTranslated =
  let c1 = circle C.red   25
      c2 = circle C.green 25
      c3 = circle C.blue  25
      ts = T.fromImageT (-60) 0 c1 <> T.fromImageT 0 0 c2 <> T.fromImageT 60 0 c3
  in T.addTranslated ts (rectangle C.transparent C.black 180 100)

-- | A 2×2 grid built with nested 'beside' and 'above' calls.
-- Verifies that layout nesting computes bounding boxes correctly.
testLayoutNesting :: Image
testLayoutNesting =
  let a      = rectangle (RGBA01 1 0 0 0.35) C.red   70 40
      b      = rectangle (RGBA01 0 1 0 0.35) C.green 40 70
      c      = rectangle (RGBA01 0 0 1 0.35) C.blue  90 35
  in above [beside [a,b] 
            , beside [c, circle C.magenta 25]]

-- | A 2× horizontally-scaled red bar next to a taller blue bar.
-- Verifies that 'scale' affects width and height independently.
testScale :: Image
testScale =
  beside [(scale 2 50 (rectangle C.red  C.red  50   3)), (rectangle C.blue C.blue 100 150)]

-- | A composite scene that is translated, scaled, cropped, clipped, then rotated.
-- Verifies that transform composition remains stable across renderer backends.
testRotate :: Image
testRotate =
  let bg = rectangle C.green C.black 280 220
      e1 = scale 1.35 0.75 (ellipse (RGBA01 1.0 0.2 0.2 0.55) 90 50)
      e2 = scale 0.8 1.4 (ellipse (RGBA01 0.2 0.3 1.0 0.45) 60 35)
      bars = rectangle (RGBA01 0.1 0.8 0.4 0.5) C.green 120 16
      moved = T.toImage
        ( T.fromImageT (-55)   28 e1
       <> T.fromImageT   42  (-22) e2
       <> T.fromImageT   20    0 bars
        )
      withGuides =
        overlay 
          [ (line C.black (subPoints (Point (-130) 0) (Point 130 0)))
          , (line C.black (subPoints (Point 0 (-95)) (Point 0 95)))
          , moved
          , bg]
      trimmed = withGuides
      octagon =
          Point (-90)   0 NE.:|
        [ Point (-60)  60
        , Point   0    90
        , Point  60    60
        , Point  90     0
        , Point  60  (-60)
        , Point   0  (-90)
        , Point (-60) (-60)
        ]
  in rotate 30 $ crop octagon trimmed

-- | A panel with two diagonal lines, cropped on all four sides.
-- Verifies that 'cropAll' trims a fixed margin from every edge.
testCropAll :: Image
testCropAll =
  let panel = rectangle (RGBA01 0.2 0.65 1.0 0.55) C.black 240 160
      diag1 = line C.red   (subPoints (Point 0 0)     (Point 240 160))
      diag2 = line C.green (subPoints (Point 0 160)   (Point 240 0))
  in cropAll (30, 50, 20, 35) (overlay [diag1,diag2,panel])

-- | Two overlapping semi-transparent circles clipped to a diamond polygon.
-- Verifies that 'crop' clips to an arbitrary convex shape.
testCropPolygon :: Image
testCropPolygon =
  let bg      = rectangle (RGBA01 1 1 0.8 0.25) C.black 220 220
      circle1 = circle (RGBA01 0.9 0.1 0.1 0.6) 90
      circle2 = circle (RGBA01 0.1 0.1 0.9 0.6) 65
      layers  = overlay [circle2, circle1, bg]
      diamond = NE.fromList
        [ Point   0    100
        , Point 100      0
        , Point   0   (-100)
        , Point (-100)   0
        ]
  in crop diamond layers
chessBoard :: Image
chessBoard = grid $ take 8 $ take 8 <$> iterate (drop 1) (cycle [blackSquare, whiteSquare]) where 
  blackSquare = rectangle C.brown C.black 50 50
  whiteSquare = rectangle C.white C.black 50 50
  
-- | Black text "Salve" on a white background.
-- Verifies that the font embeds correctly, text renders, and the bounding
-- box centres the string in the canvas.
testTextOnly :: Image
testTextOnly = text C.black 24 (Txt.pack "Salve")
testChineseText :: Image
testChineseText = text C.black 24 (Txt.pack "你好")
-- | Red text "Lingua" overlaid on a semi-transparent blue circle.
-- Verifies that text composites correctly over a shape using alpha blending.
testTextOverShape :: Image
testTextOverShape =
  let base = circle (RGBA01 0.15 0.55 1.0 0.6) 95
      txt  = text C.red 28 (Txt.pack "Lingua")
  in overlay [txt, base]
