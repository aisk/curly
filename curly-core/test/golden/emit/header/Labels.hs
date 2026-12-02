{-# LINE 1 "Labels.curly" #-}
{-# LANGUAGE ExplicitForAll, LexicalNegation #-}{-# LANGUAGE OverloadedLabels, DataKinds #-}
{-| Overloaded labels. -}
module Main (main) where {

import Data.Proxy (Proxy(..));
import GHC.OverloadedLabels (IsLabel(..));
import GHC.TypeLits (KnownSymbol, symbolVal);

-- | A field name; every label is one.
newtype Field = Field String  deriving (Eq, Show);

instance forall name. KnownSymbol name  => IsLabel name  Field where {
      fromLabel = Field(symbolVal (Proxy ::Proxy name ))
}; nameOf :: Field -> String;

   nameOf f                 = case  (f) of {
  Field s  -> s
};

-- | The operator `#` is still there, with whitespace on both sides.
( #) :: Field -> Field -> Field; (#) a b = Field (nameOf a ++ "#" ++ nameOf b); main :: IO ();

   main           = do {
  print ( #width::Field);
  putStrLn(nameOf #height);
  print(map nameOf  [#a, #b, #c']);
  print ( #x == ( #x :: Field));
  putStrLn(nameOf ( #left # #right));
  let{pair = ( #fst,#snd) };
  putStrLn(nameOf(fst pair)  ++ nameOf(snd pair))
}
}
