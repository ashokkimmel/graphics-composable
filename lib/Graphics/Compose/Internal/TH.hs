{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
module Graphics.Compose.Internal.TH where 
import Language.Haskell.TH
-- Should define 
-- newtype name = name' typeVar deriving (Eq)
-- pattern name :: (typeOf otherPat) -> name
-- {-# COMPLETE name #-}
-- instance Show name where show (name args) = "name" ++ unwords (map show args)
{-
mkNewtype :: String -> Name -> Name -> Q [Dec]
mkNewtype name otherPat typeVar = do
    let newTypeName = mkName name
        newTypeCon = mkName (name ++ "'")
        newPatName = mkName name
        
    newTypeDec <- reify otherPat 
    (pat,patType) <- case newTypeDec of 
        DataConI name' t _ -> pure (pat,t)
        PatSynI  name' t   -> pure (pat,t)
        _ -> fail "Expected a data constructor or pattern synonym"
    let 
        getArity :: Int -> Type -> Maybe (Int, Type) 
        getArity n t | t == ConT typeVar = Just (n,t)
        getArity n (ForallT _ _ t) = getArity n t
        getArity n (AppT (AppT ArrowT _) t) = getArity (1 + n) t
        getArity n (AppT (AppT MulArrowT _) t) = getArity (1 + n) t
        getArity n (ForallVisT _ t) = 1 + getArity n t
        getArity n (AppKindT a _) = getArity n a
        getArity n (SigT a _) = getArity n a
        getArity n (ParensT t) = getArity n t
        getArity _ = 0
        nobangs :: Bang 
        noBangs = Bang NoSourceUnpackedness NoSourceStrictness
    arity <- maybe (fail "pattern does not have the expected type") pure (getArity patType)
    let names = replicate arity (newName "x")    
    [d|
        newtype $(pure newTypeName) = X Int deriving (Eq)
        pattern $(conP (varP newPatName) names) = $(conP newPatName (map varP names))
        {-# COMPLETE $(varP newPatName) #-} 
        instance Show $(conT newTypeName) where 
            show ($(conP newPatName names)) = nameBase newName ++ unwords (map show names)
    |]
-}