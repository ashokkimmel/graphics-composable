-- | Runtime system-font discovery.
-- This module exists as a separate compilation unit so its definitions
-- are available to Template Haskell splices in Font.hs without violating
-- GHC's stage restriction.
module Graphics.Compose.Internal.JuicyPixels.LoadFont
  (defaultFont,defaultTextInfo) where

import Control.Exception (SomeException, try)
import Control.Monad (filterM)
import Graphics.Text.TrueType (Font, loadFontFile)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.Process (readProcess)
import Graphics.Compose.Internal.Picture.Data
import GHC.IO (unsafePerformIO)
-- | Find and load a system font with broad Unicode coverage.
--
-- Resolution order:
--   1. @COMPOSE_FONT_PATH@ environment variable  (explicit user override)
--   2. @fc-match@ with a Unicode-coverage hint    (fontconfig systems)
--   3. Known platform paths for wide-coverage fonts (CJK-capable first)
--
-- Throws 'IOError' if no font can be found or decoded.
loadSystemFont :: IO Font
loadSystemFont = do
  envPath <- lookupEnv "COMPOSE_FONT_PATH"
  -- Ask fontconfig for a plain TTF that contains U+4E2D (中).
  -- The :fontformat=TrueType filter excludes TTC/OTF collections, which
  -- FontyFruity cannot parse.  Falls back to a plain sans TTF if the
  -- Unicode query fails.
  fcUnicode <- fcMatch ":charset=0x4e2d:fontformat=TrueType"
  fcSans    <- fcMatch "sans:fontformat=TrueType"
  let candidates =
        concatMap (maybe [] (:[])) [envPath, fcUnicode, fcSans]
        ++ wideCoveragePaths
  existing <- filterM doesFileExist candidates
  tryLoad existing candidates

tryLoad :: [FilePath] -> [FilePath] -> IO Font
tryLoad [] checked =
  ioError . userError $ unlines
    [ "Compose: no usable system font found."
    , "Set COMPOSE_FONT_PATH to a .ttf or .ttc file with the Unicode"
    , "coverage you need (e.g. a Noto Sans or PingFang variant)."
    , "Checked: " ++ show checked
    ]
tryLoad (p : ps) checked = do
  result <- loadFontFile p
  case result of
    Right font -> return font
    Left  _    -> tryLoad ps checked

fcMatch :: String -> IO (Maybe FilePath)
fcMatch query = do
  result <- try (readProcess "fc-match" ["--format=%{file}", query] "")
              :: IO (Either SomeException String)
  return $ case result of
    Left  _   -> Nothing
    Right raw -> let p = filter (/= '\n') raw
                 in if null p then Nothing else Just p

-- | Platform-specific paths for fonts with broad Unicode (including CJK)
-- coverage, in preference order.
wideCoveragePaths :: [FilePath]
wideCoveragePaths =
  -- macOS – Arial Unicode is a plain TTF with ~50k glyphs (CJK, Latin, …).
  -- FontyFruity cannot parse TTC/OTF, so PingFang/Hiragino are skipped here.
  [ "/System/Library/Fonts/Supplemental/Arial Unicode.ttf"
  , "/Library/Fonts/Arial Unicode.ttf"
  , "/System/Library/Fonts/Supplemental/AppleGothic.ttf"
  -- Linux – Noto Sans CJK (Debian/Ubuntu)
  , "/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc"
  , "/usr/share/fonts/noto-cjk/NotoSansCJKsc-Regular.otf"
  -- Linux – Noto Sans CJK (Fedora/RHEL)
  , "/usr/share/fonts/google-noto-cjk/NotoSansCJK-Regular.ttc"
  -- Linux – WQY (Wen Quan Yi), common CJK fallback
  , "/usr/share/fonts/truetype/wqy/wqy-zenhei.ttc"
  , "/usr/share/fonts/wqy-zenhei/wqy-zenhei.ttc"
  -- Linux – general wide-coverage fonts
  , "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"
  , "/usr/share/fonts/truetype/liberation/LiberationSans-Regular.ttf"
  -- Windows – Segoe UI has broad coverage; CJK fallback to MingLiU
  , "C:/Windows/Fonts/segoeui.ttf"
  , "C:/Windows/Fonts/mingliu.ttc"
  , "C:/Windows/Fonts/arial.ttf"
  ]

{-# NOINLINE defaultFont #-}
defaultFont :: Font
defaultFont = unsafePerformIO loadSystemFont

defaultTextInfo :: TextInfo
defaultTextInfo = TextInfo 
  {fontOf = defaultFont
  , fontWeight = Regular
  , fontStyle = Normal
  , underline = False
  }
