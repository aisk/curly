{-# LINE 1 "bindings-1.curly" #-}
{-# LANGUAGE ExplicitForAll, LexicalNegation #-}{{-# COLUMN 1 #-}lookupOr ::forall k v. Ord k  => v -> k -> Map k  v  -> v;
   lookupOr def  k  m  = fromMaybe def (M.lookup k  m)
}
