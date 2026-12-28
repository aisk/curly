{-# LINE 1 "Shows.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{ import qualified Data.Foldable as Curly; import qualified Data.List as Curly (reverse); import qualified Data.Monoid as Curly; import qualified Data.String as Curly (IsString, String, fromString); import qualified Text.Show as Curly (Show, show); import qualified Data.Char as Curly (Char); import qualified GHC.TypeLits as Curly (TypeError, ErrorMessage (Text));

import Data.IORef ( IORef, modifyIORef, newIORef, readIORef);
import qualified{-# COLUMN 8 #-}Data.Map as Map;
import Numeric ( showFFloat);

data Order ={-# COLUMN 6 #-}Order               { item::String, count::Int } deriving stock ({-# COLUMN 21 #-}Show);

data Colour =                   Red |Green deriving stock ({-# COLUMN 22 #-}Show, Eq);

newtype Celsius = Celsius Double;


instance Show Celsius where {
     show(Celsius d)  = showFFloat(Just 1)  d  ""  ++ " C"
};


   line ::    String ->    Int ->String;{-# COLUMN 4 #-}line name          age               =("" Curly.<>{-# COLUMN 46 #-}name Curly.<>{-# COLUMN 50 #-}" is " Curly.<>{-# COLUMN 55 #-}curly'show{-# COLUMN 57 #-}age Curly.<>{-# COLUMN 60 #-}"; next year " Curly.<>{-# COLUMN 73 #-}curly'show ({-# COLUMN 75 #-}age + 1));

   sizes ::  [Int] ->String;{-# COLUMN 4 #-}sizes xs                 =("" Curly.<>{-# COLUMN 32 #-}curly'show ({-# COLUMN 34 #-}length xs) Curly.<>{-# COLUMN 44 #-}" numbers, sum " Curly.<>{-# COLUMN 59 #-}curly'show ({-# COLUMN 61 #-}sum xs) Curly.<>{-# COLUMN 68 #-}", largest " Curly.<>{-# COLUMN 79 #-}curly'show ({-# COLUMN 81 #-}maximum xs));



   values :: Order ->[String];{-# COLUMN 4 #-}values o                   = [
 ("" Curly.<>{-# COLUMN 4 #-}curly'show{-# COLUMN 6 #-}0.01 Curly.<>{-# COLUMN 10 #-}" " Curly.<>{-# COLUMN 12 #-}curly'show ({-# COLUMN 14 #-}0.1 + 0.2) Curly.<>{-# COLUMN 23 #-}" " Curly.<>{-# COLUMN 25 #-}curly'show{-# COLUMN 27 #-}2.5 Curly.<>{-# COLUMN 30 #-}" " Curly.<>{-# COLUMN 32 #-}curly'show{-# COLUMN 34 #-}1.0e7) ,
 ("" Curly.<>{-# COLUMN 4 #-}curly'show{-# COLUMN 6 #-}o) ,
 ("" Curly.<>{-# COLUMN 4 #-}curly'show{-# COLUMN 6 #-}Red Curly.<>{-# COLUMN 9 #-}" " Curly.<>{-# COLUMN 11 #-}curly'show{-# COLUMN 13 #-}[Red, Green] Curly.<>{-# COLUMN 25 #-}" " Curly.<>{-# COLUMN 27 #-}curly'show ({-# COLUMN 29 #-}Just Green)) ,
 ("" Curly.<> (let { curly'sh1 = {-# COLUMN 6 #-}Just o.item  } in{-# COLUMN 4 #-}curly'show{-# COLUMN 4 #-}curly'sh1) Curly.<>{-# COLUMN 18 #-}" " Curly.<> (let { curly'sh2 = {-# COLUMN 22 #-}(o.item, o.count)  } in{-# COLUMN 20 #-}curly'show{-# COLUMN 20 #-}curly'sh2) Curly.<>" " Curly.<>{-# COLUMN 41 #-}curly'show ({-# COLUMN 43 #-}words "a b")) ,
 ("" Curly.<>{-# COLUMN 4 #-}curly'show ({-# COLUMN 6 #-}Celsius 21.55) Curly.<>{-# COLUMN 20 #-}" " Curly.<>{-# COLUMN 22 #-}curly'show ({-# COLUMN 24 #-}Map.fromList [(1, "one")])) ,
 ("" Curly.<>{-# COLUMN 4 #-}curly'show ({-# COLUMN 6 #-}-3) Curly.<>{-# COLUMN 8 #-}" " Curly.<>{-# COLUMN 10 #-}curly'show ({-# COLUMN 12 #-}negate 3) Curly.<>{-# COLUMN 21 #-}" " Curly.<>{-# COLUMN 23 #-}curly'show ({-# COLUMN 25 #-}True && False) Curly.<>{-# COLUMN 38 #-}" " Curly.<>{-# COLUMN 40 #-}curly'show{-# COLUMN 42 #-}(  ))
];


    open ::{-# COLUMN 11 #-}String;{-# COLUMN 5 #-}open         =("" Curly.<>{-# COLUMN 21 #-}curly'show{-# COLUMN 23 #-}([] ::[Int]) Curly.<>{-# COLUMN 35 #-}" " Curly.<>{-# COLUMN 37 #-}curly'show{-# COLUMN 39 #-}(Nothing ::Maybe Bool ) Curly.<>{-# COLUMN 62 #-}" " Curly.<>{-# COLUMN 64 #-}curly'show ({-# COLUMN 66 #-}1 + 2) Curly.<>{-# COLUMN 71 #-}" " Curly.<>{-# COLUMN 73 #-}curly'show ({-# COLUMN 75 #-}2 ^ 70) Curly.<>{-# COLUMN 81 #-}" " Curly.<>{-# COLUMN 83 #-}curly'show ({-# COLUMN 85 #-}7 / 2));


   label :: forall{-# COLUMN 10 #-}a.                     Show a =>{-# COLUMN 16 #-}a ->String;{-# COLUMN 4 #-}label    x                           =("<" Curly.<>{-# COLUMN 45 #-}curly'show{-# COLUMN 47 #-}x Curly.<>{-# COLUMN 48 #-}">");

    labels ::{-# COLUMN 13 #-}[String];{-# COLUMN 5 #-}labels           = [label 3 , label "ann" , label 'c' , label [Red] ];


   quoted ::    String ->  Char ->String;{-# COLUMN 4 #-}quoted name          c                =("" Curly.<>{-# COLUMN 47 #-}name Curly.<>{-# COLUMN 51 #-}" " Curly.<>{-# COLUMN 55 #-}show name Curly.<>{-# COLUMN 65 #-}" " Curly.<>{-# COLUMN 69 #-}[c] Curly.<>{-# COLUMN 72 #-}" " Curly.<>{-# COLUMN 76 #-}show c);


   plain :: Int ->String;{-# COLUMN 4 #-}plain n               =("#{n} # #1 a#b #" Curly.<>{-# COLUMN 45 #-}curly'show{-# COLUMN 47 #-}n Curly.<>{-# COLUMN 48 #-}" $" Curly.<>{-# COLUMN 51 #-}curly'show{-# COLUMN 53 #-}n Curly.<>{-# COLUMN 54 #-}" #" Curly.<>{-# COLUMN 59 #-}show n Curly.<>{-# COLUMN 66 #-}" {" Curly.<>{-# COLUMN 69 #-}curly'show{-# COLUMN 71 #-}n Curly.<>{-# COLUMN 72 #-}"} \\" Curly.<>{-# COLUMN 77 #-}curly'show{-# COLUMN 79 #-}n);


   nested ::  [Int] ->     String ->String;{-# COLUMN 4 #-}nested xs         name                  =
 ("" Curly.<>{-# COLUMN 4 #-}curly'show ({-# COLUMN 6 #-}length("a " Curly.<>{-# COLUMN 18 #-}name)) Curly.<>{-# COLUMN 25 #-}" " Curly.<>{-# COLUMN 27 #-}curly'show ({-# COLUMN 29 #-}map (\{-# COLUMN 33 #-}x ->("<" Curly.<>{-# COLUMN 40 #-}curly'show{-# COLUMN 42 #-}x Curly.<>{-# COLUMN 43 #-}">"))xs) Curly.<>{-# COLUMN 51 #-}" " Curly.<>{-# COLUMN 55 #-}concat [({-# COLUMN 63 #-}"" Curly.<>{-# COLUMN 64 #-}curly'show{-# COLUMN 66 #-}x Curly.<>{-# COLUMN 67 #-}";") |    x <- xs]);


   choice :: Int ->String;{-# COLUMN 4 #-}choice n               =
 ("" Curly.<>{-# COLUMN 4 #-}curly'show ({-# COLUMN 6 #-}if (n > 0) then{-# COLUMN 17 #-}n else 0) Curly.<>{-# COLUMN 25 #-}" " Curly.<>{-# COLUMN 27 #-}curly'show ({-# COLUMN 29 #-}case  (n) of {{-# COLUMN 41 #-}0 -> Red; _ -> Green }) Curly.<>{-# COLUMN 63 #-}" " Curly.<>{-# COLUMN 65 #-}curly'show (let {{-# COLUMN 76 #-}m = n * 2 } in{-# COLUMN 87 #-}m + 1 ));


   card :: Order ->String;{-# COLUMN 4 #-}card o                 =("item:  " Curly.<>
           o.item Curly.<>{-# COLUMN 18 #-}"\ncount: " Curly.<>
(let { curly'sh3 = {-# COLUMN 12 #-}o.count  } in{-# COLUMN 10 #-}curly'show{-# COLUMN 10 #-}curly'sh3) Curly.<>{-# COLUMN 19 #-}"\n  twice: " Curly.<>
(let { curly'sh4 = {-# COLUMN 14 #-}o.count * 2  } in{-# COLUMN 12 #-}curly'show{-# COLUMN 12 #-}curly'sh4) Curly.<>{-# COLUMN 25 #-}" #{o}");



   next ::       IORef Int -> IO Int;{-# COLUMN 4 #-}next counter = do {
  modifyIORef counter(\n -> n + 1);
  readIORef counter
};

   counted ::       IORef Int -> IO (  );{-# COLUMN 4 #-}counted counter = do {
         curly'b1 <-next counter;curly'b2 <-next counter;{-# COLUMN 3 #-}putStrLn("first " Curly.<>{-# COLUMN 19 #-}curly'show{-# COLUMN 21 #-}curly'b1 Curly.<>{-# COLUMN 35 #-}", then " Curly.<>{-# COLUMN 43 #-}curly'show ({-# COLUMN 45 #-}curly'b2       * 10));
       curly'b3 <-readIORef counter;{-# COLUMN 3 #-}putStrLn("now " Curly.<>{-# COLUMN 17 #-}curly'show{-# COLUMN 19 #-}curly'b3)
};


   rows ::     [String] ->[String];{-# COLUMN 4 #-}rows names                      = case [] of { !curly'acc5 -> curly'for ({-# COLUMN 60 #-}zip [1 ..]  names) (\{-# COLUMN 47 #-}(i, name) curly'next1 -> curly'var curly'acc5 (\ !curly'acc5 ->
  if (i == 2) then curly'next1 curly'acc5 else case
  curly'yield curly'acc5 ({-# COLUMN 9 #-}"" Curly.<>{-# COLUMN 10 #-}curly'show{-# COLUMN 12 #-}(i ::Int) Curly.<>{-# COLUMN 21 #-}": " Curly.<>{-# COLUMN 26 #-}name) of { !curly'acc5 -> curly'next1 curly'acc5 })) (\ !curly'acc5 ->
{-# LINE 75 "Shows.curly" #-}
                                     curly'collect{-# COLUMN 38 #-}curly'acc5) curly'acc5 };




   grade :: Int ->String;{-# COLUMN 4 #-}grade n               = case  (n) of {
  _ |("" Curly.<>{-# COLUMN 8 #-}curly'show{-# COLUMN 10 #-}n)  == "100" -> "full" |
      length("" Curly.<>{-# COLUMN 15 #-}curly'show{-# COLUMN 17 #-}n)   == 1 -> "one digit";
  _ -> "other"
};

    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = do {
  putStrLn "1";
  putStrLn(line "Ada"  36);
  putStrLn(sizes [3, 1, 2]);
  putStrLn "2";
  mapM_ putStrLn (values Order { item = "tea", count = 2 });
  putStrLn "3";
  putStrLn open;
  putStrLn "4";
  mapM_ putStrLn  labels;
  putStrLn "5";
  putStrLn(quoted "Ada"  'x');
  putStrLn "6";
  putStrLn(plain 5);
  putStrLn "7";
  putStrLn(nested [1, 2]  "Ada");
  putStrLn "8";
  putStrLn(choice 3);
  putStrLn(choice 0);
  putStrLn "9";
  putStrLn(card Order { item = "tea", count = 2 });
  putStrLn "10";
      counter <-newIORef 0;
  counted counter;
  putStrLn "11";
  mapM_ putStrLn (rows ["ann", "bob", "cy"]);
  putStrLn("" Curly.<>{-# COLUMN 13 #-}curly'show ({-# COLUMN 15 #-}map grade  [100, 7, 42]))
}; curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r; curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's; {-# INLINE curly'for #-}; curly'var :: a -> (a -> r) -> a -> r; curly'var _ curly'f = curly'f; {-# INLINE curly'var #-}; curly'yield :: [a] -> a -> [a]; curly'yield curly's curly'x = curly'x : curly's; {-# INLINE curly'yield #-}; curly'collect :: [a] -> [a]; curly'collect curly's = Curly.reverse curly's; {-# INLINE curly'collect #-}; curly'show :: (Curly'Shown a, Curly.Show a, Curly.IsString s) => a -> s; curly'show curly'x = Curly.fromString (Curly.show (curly'shown curly'x)); {-# INLINE curly'show #-}; class Curly'Shown a where { curly'shown :: a -> a; curly'shown curly'x = curly'x }; instance {-# OVERLAPPABLE #-} Curly'Shown a; instance {-# INCOHERENT #-} Curly.TypeError ('Curly.Text "`#{…}` shows a value, and a string would be shown with its quotes: insert a string with `${…}`; if the quotes are wanted, `${show(…)}`") => Curly'Shown Curly.String; instance {-# INCOHERENT #-} Curly.TypeError ('Curly.Text "`#{…}` shows a value, and a character would be shown with its quotes: insert it as a string, `${[c]}`; if the quotes are wanted, `${show(…)}`") => Curly'Shown Curly.Char
}
