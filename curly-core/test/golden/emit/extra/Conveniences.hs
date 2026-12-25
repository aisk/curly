{-# LINE 1 "Conveniences.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{-# COLUMN 1 #-}module Main (Main.main) where { import qualified Data.Monoid as Curly;

import Data.Char ( toUpper);
import Data.Int ( Int32);
import Data.List ( sortOn);

data City ={-# COLUMN 6 #-}City               { name::String, zip::Int } deriving stock ({-# COLUMN 20 #-}Show);
data Addr ={-# COLUMN 6 #-}Addr               { city::City, street::String } deriving stock ({-# COLUMN 20 #-}Show);
data Person ={-# COLUMN 6 #-}Person               { age::Int, addr::Addr } deriving stock ({-# COLUMN 22 #-}Show);
data Shape = Circle Double | Square Double | Dot |Line Double  Double; foreign import ccall "math.h sin"

                          csin :: Double ->Double; foreign import ccall "stdlib.h abs"

   cabs :: Int32 ->IO Int32;

   size :: Shape ->Double;{-# COLUMN 4 #-}size s                 = case  (s) of {
  Circle r |             r > 100 -> 100 |
                         otherwise -> r;
{-# LINE 17 "Conveniences.curly" #-}
             Square r |  r > 100 -> 100 |
                         otherwise -> r;
  Dot             -> 0;{-# COLUMN 8 #-}Line _  _  -> 0
};

   kind :: Int ->String;{-# COLUMN 4 #-}kind n = (curly'join (\
      k ->




 ("kind " Curly.<>{-# COLUMN 11 #-}k)) (\curly'k1 ->
{-# LINE 23 "Conveniences.curly" #-}
          case  (n) of {
    0       -> curly'k1 ({-# COLUMN 16 #-}"small");{-# COLUMN 8 #-}1    -> curly'k1 ({-# COLUMN 16 #-}"small");{-# COLUMN 11 #-}2 -> curly'k1 ({-# COLUMN 16 #-}"small");
    3 ->        "three";
    _ -> curly'k1 ({-# COLUMN 10 #-}"big")
  })

);

   older :: Person ->Person;{-# COLUMN 4 #-}older p                  =
     p {
  age = p.age + 1,
  addr =
{-# LINE 32 "Conveniences.curly" #-}
     p.addr {

       city =
{-# LINE 32 "Conveniences.curly" #-}
     p.addr.city {

            name = map toUpper  p.addr.city.name,

            zip = 7 },
{-# LINE 35 "Conveniences.curly" #-}
       street = "x" } };



    mk ::{-# COLUMN 9 #-}IO Person;{-# COLUMN 5 #-}mk             = pure
  Person { age = 1, addr = Addr { city = City { name = "ab", zip = 1 }, street = "s" } };


    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = do {
 let {who = "ann";
      n = 3 };
  putStrLn("hello " Curly.<>{-# COLUMN 21 #-}who Curly.<>{-# COLUMN 24 #-}", " Curly.<>{-# COLUMN 29 #-}show(n + 1) Curly.<> ({-# COLUMN 43 #-}"!" ++ "?") Curly.<>{-# COLUMN 53 #-}" $5 ${x} $");
  putStrLn("" Curly.<>{-# COLUMN 15 #-}who);
  putStrLn("a" Curly.<> ({-# COLUMN 16 #-}if (n > 2) then{-# COLUMN 27 #-}"b" else "c") Curly.<>{-# COLUMN 39 #-}"d " Curly.<>{-# COLUMN 44 #-}map (\{-# COLUMN 48 #-}c -> toUpper c) ("nested " Curly.<>{-# COLUMN 75 #-}who));
  putStrLn("usage: " Curly.<>
             who Curly.<>{-# COLUMN 17 #-}" \"quoted\"\n  --flag \t tab\n\nend");




  putStrLn "one line";
  putStrLn "trailing\n";



                                                      print ({-# COLUMN 35 #-}map (\{-# COLUMN 39 #-}x -> x * 10) ({-# COLUMN 16 #-}sortOn (\{-# COLUMN 23 #-}x -> -x){-# COLUMN 3 #-}[3, 1, 2]));
                           putStrLn ({-# COLUMN 12 #-}map toUpper{-# COLUMN 3 #-}"abc");
                                          print ({-# COLUMN 27 #-}(\{-# COLUMN 28 #-}x -> x + 1) ({-# COLUMN 20 #-}sum ({-# COLUMN 3 #-}[1, 2] ++ [3])));
  print(kind 1);  print(kind 3);  print(kind 9);
  print [size(Circle 2) , size(Square 200) , size Dot , size(Line 1  2) ];
      p <-mk;
  print(older p);
  print (case{-# COLUMN 14 #-}older p of { curly'r1 -> curly'r1 {{-# COLUMN 24 #-}addr = curly'r1.addr {{-# COLUMN 29 #-}city = curly'r1.addr.city {{-# COLUMN 34 #-}zip = 99 } } } });
  print(csin 0);
      a <-cabs(-4);
  print a
}; curly'join :: k -> (k -> r) -> r; curly'join curly'k curly'f = curly'f curly'k; {-# INLINE curly'join #-}
}
