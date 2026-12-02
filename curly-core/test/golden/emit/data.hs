{-# LINE 1 "data.curly" #-}
{-# LANGUAGE EmptyDataDecls, ExistentialQuantification, KindSignatures, LexicalNegation #-}{{-# COLUMN 1 #-}data Maybe a  = Nothing | Just a;

data Tree a
  = Leaf
  | Node(Tree a)  a (Tree a)
  deriving (Show, Functor);

data P = P !Int  {-# UNPACK #-} !Double;
data Complex = !Double :+ !Double;
data Void;
data Proxy(a::k) = Proxy;
data Some = forall a. Show a  => Some a
}
