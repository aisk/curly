{-# LINE 1 "Overloaded.curly" #-}
{-# LANGUAGE LexicalNegation #-}{-# LANGUAGE OverloadedStrings, OverloadedLists #-}

module Main (main) where {
import Data.String (IsString(..));
import qualified Data.Map as M;
import qualified Data.Set as S;

newtype Name = Name String  deriving (Show);
instance IsString Name where { fromString s= Name s  }; isAbc :: Name -> Bool;

   isAbc n              = case  (n) of { Name "abc" -> True; _ -> False }; table :: M.Map Int String;
   table                       = [(1, "a"), (2, "b")]; set :: S.Set Int;
   set               = [3, 1 .. -3]; pat :: S.Set Int -> Int;
   pat xs                   = case  (xs) of { [] -> 0; [x] -> x; _ -> -1 }; str :: String -> Int;
   str x               = case  (x) of { "lit" -> 1; 'c' : _ -> 2; _ -> 3 }; main :: IO ();

   main       = do{
  print ("abc" ::Name);
  print (isAbc "abc" , table  , set  , pat [] , pat [5] , pat [5, 6] , str "lit" )
}
}
