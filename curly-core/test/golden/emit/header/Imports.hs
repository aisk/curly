{-# LINE 1 "Imports.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}-- | Imports: aliases, entity lists, hiding, operators.
module Main (Main.main) where {

import Data.Bits ();
import qualified Data.Char as C;
import Data.Function ( (&), on);
import Data.Functor.Identity ( Identity(Identity, runIdentity));
import Data.Kind ( type Type);
import Data.List ( sortOn);
import qualified Data.List.NonEmpty as NE;
import Data.Maybe;
import qualified Data.Ord as O;
import Data.Traversable ( for);
import Data.Type.Equality ( type (~~));
import Prelude hiding ( lookup, (^)); (^) :: Int -> Int -> Int;

   (^) a       b            = a + b; lookup :: Int -> Int;
   lookup a            = a; same :: forall a (b :: Type). a ~~ b => a -> b -> a;
   same             x     _                     = x; main :: IO ();

    main           = do {
  print(sortOn O.Down  [C.ord 'a' , 2]);
  print(runIdentity(Identity(1 ^ lookup 2))  & (\x ->x + 1));
  print(NE.head((1 ::Int) NE.:| []) + on (+)  negate  1  2);
  print(fromMaybe (1 ::Int)  Nothing);
      units <-(for [1, (2 ::Int)]  (\n -> do { print n }));
  print(length units);
  print(same 'a'  'b')
}
}
