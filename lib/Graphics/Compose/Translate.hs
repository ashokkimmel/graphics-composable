module Graphics.Compose.Translate 
    -- The type 
    (Image
    -- The only way to combine translated images is to overlay them
    ,overlay
    -- The transformation functions 
    ,translate,rotate,scale
    -- Conversion and translation
    ,fromImageT
    -- Conversion from
    ,fromImage
    -- Conversion to 
    ,addTranslated,toImage)
    where 
    
import Graphics.Compose.Internal.Image qualified as I
import Graphics.Compose.Internal.Picture.Transform qualified as T 
 
import Graphics.Compose.Internal.Picture.Data qualified as D
import Graphics.Compose.Internal.Picture.Section qualified as S 
import qualified Data.List.NonEmpty as NE
import Graphics.Compose.Color qualified as C
import Data.Bifunctor
import Data.Coerce (coerce)
import Data.Foldable1
import qualified Numeric.Geometry.Angle as A
newtype Image = Image (NE.NonEmpty (D.Translated D.Image)) deriving (Semigroup)

fromImageT :: Float -> Float -> D.Image -> Image
fromImageT dx dy img = Image (D.WithTranslate dx dy img NE.:| [])
translate :: Float -> Float -> Image -> Image
translate dx dy (Image ts) = Image (fmap (\(D.With (D.Translation x y) img) -> D.With (D.Translation (x + dx) (y + dy)) img) ts)    
addTranslated :: Image -> D.Image -> D.Image
addTranslated (Image ts) img = 
        (foldr 
            (\(D.With translation newimg) acc -> acc `D.combineImage` 
                T.translateImage translation (I.align2Image' (I.CenterAlign,I.CenterAlign) (I.MiddleAlign,I.MiddleAlign) newimg acc)) img ts)
toSection :: Image -> S.Section
toSection (Image ts) = foldMap1 (D.uncurryWith (\a b -> S.translateSection a (S.getSection b))) ts
toImage :: Image -> D.Image
toImage imglike = addTranslated imglike (I.rectangle C.transparent C.transparent (S.sectionWidth $ toSection imglike) (S.sectionHeight $ toSection imglike))
overlay :: Image -> Image -> Image
overlay = (<>)
fromImage :: D.Image -> Image
fromImage img = Image (D.WithTranslate 0 0 img NE.:| [])
rotate :: Float -> Image -> Image
rotate deg (Image ts) =
    let ang = A.fromDeg deg
        in Image (fmap (bimap (T.rotateTranslation ang) (T.rotateImage ang)) ts)
scale :: Float -> Float -> Image -> Image
scale x y (Image ts) = Image (fmap (bimap @D.With (coerce $ D.mapPoint (*x) (*y)) (I.scale x y)) ts)