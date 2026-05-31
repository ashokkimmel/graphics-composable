{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
module Graphics.Compose.Color (module Graphics.Compose.Color,module Graphics.Compose.Internal.Picture.Color) where 
import Graphics.Compose.Internal.Picture.Color 
import Data.Char (isSpace)

import Language.Haskell.TH
import Language.Haskell.TH.Syntax 
transparent :: Color
transparent = RGBA255 0 0 0 0
$(do 
    root <- getPackageRoot
    let newFile = root ++ "/lib/Graphics/Compose/Internal/Picture/ColorDataBase.txt"
    addDependentFile $ newFile 
    colorDataBase <- runIO $ readFile newFile 
    let colorLines = lines colorDataBase
        dropWhileEnd f = reverse . dropWhile f . reverse
        strip = dropWhileEnd isSpace . dropWhile isSpace
        parseColorLine line = 
            let (name,('|':rest)) = break (== '|') line
                (r:g:b:_) = (map read $ words rest) :: [Float]
                in if length (words name) > 1 then pure [] else 
                    let properName = mkName $ strip name
                        sig = SigD properName (ConT ''Color)
                    in (sig:) <$> [d|  $(varP properName) = RGB255 $(lift r) $(lift g) $(lift b) |]
    colorDecs <- traverse parseColorLine colorLines
    return $ concat colorDecs
    )