{-# LINE 1 "classes.curly" #-}
{-# LANGUAGE DefaultSignatures, KindSignatures, LexicalNegation #-}{{-# COLUMN 1 #-}class Show a  => Pretty a where {
  pretty ::a -> String;
     pretty x  = show x;
  prettyList ::[a] -> String;
  {-# MINIMAL pretty | prettyList #-}
};

class Monad m  => MonadState s  m  | m -> s where {
  get ::m s;
  put ::s -> m ()
};

class Collection c where {
  type Elem c  ::Type;
  data Cursor c;
  cinsert ::Elem c  -> c -> c;
  default cinsert ::Monoid c  => Elem c  -> c -> c;
     cinsert _  c  = c <> mempty
};

instance Collection [a] where {
  type Elem [a]  = a;
  data Cursor [a]  = ListCursor Int;
     cinsert x  xs  = x :  xs
};

instance Show a  => Show(Tree a) where {
     show Leaf  = ".";
     show(Node l  v  r)  = show l  ++ show v  ++ show r
};

instance {-# OVERLAPPING #-} Pretty String where {
     pretty s  = s
};
instance Pretty Bool where {{-# COLUMN 24 #-}}
}
