{-# LANGUAGE TemplateHaskellQuotes #-}
-- | Template Haskell functions for the test program TemplateHaskell.curly.
module Gen (power, mkConst, describe) where

import Language.Haskell.TH

-- | @power n@ is @\\x -> x * … * x@ with @n@ factors.
power :: Int -> Q Exp
power n = do
  x <- newName "x"
  lamE [varP x] (foldr (\_ acc -> [| $(varE x) * $acc |]) [| 1 |] [1 .. n])

-- | @mkConst name value@ declares @name :: Integer@.
mkConst :: String -> Integer -> Q [Dec]
mkConst name value = do
  let n = mkName name
  sig <- sigD n (conT ''Integer)
  def <- valD (varP n) (normalB (litE (integerL value))) []
  pure [sig, def]

-- | The unqualified name, as a string literal.
describe :: Name -> Q Exp
describe = litE . stringL . nameBase
