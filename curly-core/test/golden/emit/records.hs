{-# LINE 1 "records.curly" #-}
{-# LANGUAGE LexicalNegation #-}{{-# COLUMN 1 #-}data Person = Person {
  name::String,
  age::{-# COLUMN 8 #-}!Int,
  x, y::Double
} deriving (Show, Eq);

data Stats ={-# COLUMN 6 #-}Stats { steps::Int, maxDepth::Int }
  deriving (Show);
newtype Age ={-# COLUMN 9 #-}Age { unAge::Int }
}
