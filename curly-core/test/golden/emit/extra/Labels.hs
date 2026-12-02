{-# LINE 1 "Labels.curly" #-}
{-# LANGUAGE ExplicitForAll, LexicalNegation #-}{-# COLUMN 1 #-}{-# LANGUAGE OverloadedLabels, DataKinds #-}
{-| Overloaded labels. -}
module Main (main) where {

import Data.Proxy (Proxy(..));
import GHC.OverloadedLabels (IsLabel(..));
import GHC.TypeLits (KnownSymbol, symbolVal);

-- | A field name; every label is one.
newtype Field = Field String  deriving (Eq, Show);

instance forall name. KnownSymbol name  => IsLabel name  Field where {
      fromLabel = Field(symbolVal (Proxy ::Proxy name ))
};

   nameOf :: Field ->String;{-# COLUMN 4 #-}nameOf f                 = case  (f) of {
  Field s  -> s
};

-- | The operator `#` is still there, with whitespace on both sides.
   ({-# COLUMN 5 #-}#) :: Field ->  Field ->Field;{-# COLUMN 4 #-}(#) a         b                = Field(nameOf a  ++ "#" ++ nameOf b);

   main :: IO ();{-# COLUMN 4 #-}main           = do {
  print ({-# COLUMN 10 #-}#width ::Field);
  putStrLn(nameOf #height);
  print(map nameOf  [#a, #b, #c']);
  print ({-# COLUMN 9 #-}#x == ({-# COLUMN 16 #-}#x ::Field));
  putStrLn(nameOf ({-# COLUMN 19 #-}#left # #right));
  let{pair = ({-# COLUMN 15 #-}#fst, #snd) };
  putStrLn(nameOf(fst pair)  ++ nameOf(snd pair))
}
}
