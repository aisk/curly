{-# LINE 1 "Conveniences.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}module Main (Main.main) where { import qualified Data.Monoid as Curly;

import Data.Char ( toUpper);
import Data.Int ( Int32);
import Data.List ( sortOn);

data City = City        { name::String, zip::Int } deriving stock (Show);
data Addr = Addr        { city::City, street::String } deriving stock (Show);
data Person = Person      { age::Int, addr::Addr } deriving stock (Show);
data Shape = Circle Double | Square Double | Dot |Line Double  Double; foreign import ccall "math.h sin" csin :: Double -> Double; foreign import ccall "stdlib.h abs" cabs :: Int32 -> IO Int32; size :: Shape -> Double;





   size s                 = case  (s) of {
  Circle r |             r > 100 -> 100 |
                         otherwise -> r; Square r | r > 100 -> 100 | otherwise -> r;
  Dot             -> 0; Line _ _ -> 0
}; kind :: Int -> String;

   kind n = (curly'join (\
      k ->




 ("kind " Curly.<> k)) (\curly'k1 -> case (n) of { 0 -> curly'k1 ("small"); 1 -> curly'k1 ("small"); 2 -> curly'k1 ("small"); 3 -> "three"; _ -> curly'k1 ("big") })
); older :: Person -> Person;

   older p                  =
     p {
  age = p.age + 1,
  addr = p.addr { city = p.addr.city { name = map toUpper p.addr.city.name,

            zip = 7 }, street = "x" } }; mk :: IO Person;


    mk             = pure
  Person { age = 1, addr = Addr { city = City { name = "ab", zip = 1 }, street = "s" } }; main :: IO ();


    main           = do {
 let {who = "ann";
      n = 3 };
  putStrLn("hello " Curly.<> who Curly.<> ", " Curly.<> show (n + 1) Curly.<> ("!" ++ "?") Curly.<> " $5 ${x} $");
  putStrLn("" Curly.<> who);
  putStrLn("a" Curly.<> (if (n > 2) then "b" else "c") Curly.<> "d " Curly.<> map (\c -> toUpper c) ("nested " Curly.<> who));
  putStrLn("usage: " Curly.<>
             who Curly.<> " \"quoted\"\n  --flag \t tab\n\nend");




  putStrLn "one line";
  putStrLn "trailing\n";



                                                      print (map (\x -> x * 10) (sortOn (\x -> -x) [3, 1, 2]));
                           putStrLn (map toUpper "abc");
                                          print ((\x -> x + 1) (sum ([1, 2] ++ [3])));
  print(kind 1);  print(kind 3);  print(kind 9);
  print [size(Circle 2) , size(Square 200) , size Dot , size(Line 1  2) ];
      p <-mk;
  print(older p);
  print (case older p of { curly'r1 -> curly'r1 { addr = curly'r1.addr { city = curly'r1.addr.city { zip = 99 } } } });
  print(csin 0);
      a <-cabs(-4);
  print a
}; curly'join :: k -> (k -> r) -> r; curly'join curly'k curly'f = curly'f curly'k; {-# INLINE curly'join #-}
}
