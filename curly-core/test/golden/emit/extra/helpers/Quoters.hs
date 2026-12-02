{-# LANGUAGE TemplateHaskellQuotes #-}
-- | Quasi-quoters for the test program QuasiQuotes.curly.
module Quoters (text, named, constant) where

import Data.Char (isSpace)
import Language.Haskell.TH
import Language.Haskell.TH.Quote

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

unsupported :: String -> String -> Q a
unsupported quoter place = fail (quoter ++ " cannot be used as " ++ place)

-- | The text as it stands: a string expression or a string pattern.
text :: QuasiQuoter
text = QuasiQuoter
  { quoteExp = litE . stringL
  , quotePat = litP . stringL
  , quoteType = const (unsupported "text" "a type")
  , quoteDec = const (unsupported "text" "a declaration")
  }

-- | The type with the given name.
named :: QuasiQuoter
named = QuasiQuoter
  { quoteExp = const (unsupported "named" "an expression")
  , quotePat = const (unsupported "named" "a pattern")
  , quoteType = conT . mkName . trim
  , quoteDec = const (unsupported "named" "a declaration")
  }

-- | @name value@: an 'Int' constant.
constant :: QuasiQuoter
constant = QuasiQuoter
  { quoteExp = const (unsupported "constant" "an expression")
  , quotePat = const (unsupported "constant" "a pattern")
  , quoteType = const (unsupported "constant" "a type")
  , quoteDec = \s -> case words s of
      [name, value] -> do
        let n = mkName name
        sig <- sigD n (conT ''Int)
        def <- valD (varP n) (normalB (litE (integerL (read value)))) []
        pure [sig, def]
      _ -> fail "constant: expected a name and a number"
  }
