{-# LINE 1 "Imports.curly" #-}
{-# LANGUAGE ExplicitNamespaces, KindSignatures, LexicalNegation, PackageImports, PatternSynonyms, TypeOperators #-}{-# COLUMN 1 #-}{-# LANGUAGE Trustworthy, PatternSynonyms, TypeFamilies, PackageImports #-}
-- | Imports and exports: package imports, safe imports, namespaces,
-- operators and backtick names in lists.
module Main {-# WARNING "an example" #-} (
  main,
  type (+++), T(.., Zero), module Data.Maybe,
  (<+>), match  , C(F, meth)
) where {

import "base" Data.List (sortOn);
import qualified "base" Data.Char as C;
import Data.Type.Equality (type (~~));
import Data.Maybe (fromMaybe);
import safe qualified Data.Ord as O;
import safe Data.Functor.Const (Const(..));
import Data.Functor.Identity (Identity(Identity, runIdentity));
import Prelude hiding (lookup, (^));
import Data.Kind (type Type);
import qualified Data.List.NonEmpty as NE (NonEmpty((:|)), head);
import Data.Function ((&), on);
import Data.Bits ();

type a +++ b = Either a  b;
data T = MkT Int;
pattern Zero ::T;
pattern Zero = MkT 0;

class C a where {{-# COLUMN 14 #-}type F a  ::Type; meth ::a -> F a  };

infixl 6 <+>;
   (<+>) :: Int ->  Int ->Int;{-# COLUMN 4 #-}(<+>) a       b            = a + b;
   match ::   Int ->Int;{-# COLUMN 4 #-}match   a            = a;

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  print(sortOn O.Down  [C.ord 'a' , 2]);
  print(runIdentity(Identity(1 <+> (match  ) 2))  & (+ 1));
  print(NE.head((1 ::Int) NE.:| []) + ((+) `on` negate) 1  2);
  print(getConst (Const(fromMaybe 1  Nothing)  ::Const Int  (Int ~~ Int) ));
  case  (Zero) of {{-# COLUMN 18 #-}MkT n  -> print n  }
}
}
