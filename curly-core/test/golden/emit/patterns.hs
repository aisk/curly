{-# LINE 1 "patterns.curly" #-}
{-# LANGUAGE LexicalNegation #-}{{-# COLUMN 5 #-}it =
  case  (lookup k  env ) of {
    Just v  | v > 0 -> v
            | otherwise -> 0;
    Nothing -> def
      where {     def = fallback k  }
  }
}
