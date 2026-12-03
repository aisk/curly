{-# LINE 1 "Haddock.curly" #-}
{-# LANGUAGE GADTSyntax, LexicalNegation #-}{-# COLUMN 1 #-}{-# OPTIONS_GHC -haddock -Winvalid-haddock #-}


-- | Module header documentation.
-- Second line.
module Main (
  -- | The entry point.
  main,
  T(..), R(..), C(..),
  -- | Functions.
  f, g, N(..), G(..), h, S
) where {

-- | A data type.
data T
  -- | first constructor
  = A {-| the number -} Int  {-| the flag -} Bool
  -- | second
  | B
  | D;-- ^ third, documented after it

-- | Record.
data R = R {
  -- | field one
  one::Int,
  two::Bool  -- ^ field two
};

-- | A class.
class C a where {
  -- | a method
  meth ::a -> Int;
  -- | another
  other ::a -> a;
     other x  = x
};

-- | An instance.
instance C Int where {{-# COLUMN 22 #-}meth x  = x };

-- | Function with argument docs.
f ::Int -- ^ the argument
  -> Bool -- ^ the flag
  -> Int;-- ^ the result
   f x  _  = x;

-- | Inline.
   g ::                Int ->Int;{-# COLUMN 4 #-}g                x            = x;

-- | A newtype.
newtype N = N Int; -- ^ con

-- | GADT.
data G where {
  -- | con doc
  MkG ::Int -> G
};

-- | type synonym
type S = Int;

{-| Block doc
    for h. -}
h ::S;
    h = 1;

   main :: IO ();{-# COLUMN 4 #-}main           = print(f(g(meth (1 ::Int)))  True  + h)
}
