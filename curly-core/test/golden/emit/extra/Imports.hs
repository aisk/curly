{-# LINE 1 "Imports.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{-# COLUMN 1 #-}-- | Imports: aliases, entity lists, hiding, operators.
module Main (Main.main) where {

import Data.Bits ();
import qualified{-# COLUMN 8 #-}Data.Char as C;
import Data.Function ( (&), on);
import Data.Functor.Identity ( Identity(Identity, runIdentity));
import Data.Kind ( type Type);
import Data.List ( sortOn);
import qualified{-# COLUMN 8 #-}Data.List.NonEmpty as NE;
import Data.Maybe;
import qualified{-# COLUMN 8 #-}Data.Ord as O;
import Data.Traversable ( for);
import Data.Type.Equality ( type (~~));
import Prelude hiding ( lookup, (^));

   (^) :: Int ->  Int ->Int;{-# COLUMN 4 #-}(^) a       b            = a + b;
   lookup :: Int ->Int;{-# COLUMN 4 #-}lookup a            = a;
   same :: forall{-# COLUMN 9 #-}a (b::Type).                     a ~~ b =>{-# COLUMN 24 #-}a ->  b ->a;{-# COLUMN 4 #-}same             x     _                     = x;

    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = do {
  print(sortOn O.Down  [C.ord 'a' , 2]);
  print(runIdentity(Identity(1 ^ lookup 2))  & (\{-# COLUMN 49 #-}x -> x + 1));
  print(NE.head((1 ::Int) NE.:| []) + on (+)  negate  1  2);
  print(fromMaybe (1 ::Int)  Nothing);
      units <-(for [1, (2 ::Int)]  (\n -> do {{-# COLUMN 43 #-}print n  }){-# COLUMN 53 #-});
  print(length units);
  print(same 'a'  'b')
}
}
