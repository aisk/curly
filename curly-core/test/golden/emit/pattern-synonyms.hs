{-# LINE 1 "pattern-synonyms.curly" #-}
{-# LANGUAGE LexicalNegation, PatternSynonyms, ViewPatterns #-}{{-# COLUMN 1 #-}pattern Pair x  y  = (x, y);
pattern Head x  <- x :  _;
pattern Pos n  <- (positive -> Just n ) where {
     Pos n  = abs n
};
pattern Point { px, py } = (px, py);
pattern Pair ::a -> b -> (a, b);
{-# COMPLETE Pair #-}
}
