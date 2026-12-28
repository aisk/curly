{-# LINE 1 "Shows.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{ import qualified Data.Foldable as Curly; import qualified Data.List as Curly (reverse); import qualified Data.Monoid as Curly; import qualified Data.String as Curly (IsString, String, fromString); import qualified Text.Show as Curly (Show, show); import qualified Data.Char as Curly (Char); import qualified GHC.TypeLits as Curly (TypeError, ErrorMessage (Text));

import Data.IORef ( IORef, modifyIORef, newIORef, readIORef);
import qualified Data.Map as Map;
import Numeric ( showFFloat);

data Order = Order       { item::String, count::Int } deriving stock (Show);

data Colour =                   Red |Green deriving stock (Show, Eq);

newtype Celsius = Celsius Double;


instance Show Celsius where {
     show(Celsius d)  = showFFloat(Just 1)  d  ""  ++ " C"
}; line :: String -> Int -> String;


   line name          age               =("" Curly.<> name Curly.<> " is " Curly.<> curly'show age Curly.<> "; next year " Curly.<> curly'show (age + 1)); sizes :: [Int] -> String;

   sizes xs                 =("" Curly.<> curly'show (length xs) Curly.<> " numbers, sum " Curly.<> curly'show (sum xs) Curly.<> ", largest " Curly.<> curly'show (maximum xs)); values :: Order -> [String];



   values o                   = [
 ("" Curly.<> curly'show 0.01 Curly.<> " " Curly.<> curly'show (0.1 + 0.2) Curly.<> " " Curly.<> curly'show 2.5 Curly.<> " " Curly.<> curly'show 1.0e7),
 ("" Curly.<> curly'show o),
 ("" Curly.<> curly'show Red Curly.<> " " Curly.<> curly'show [Red, Green] Curly.<> " " Curly.<> curly'show (Just Green)),
 ("" Curly.<> (let { curly'sh1 = Just o.item  } in curly'show curly'sh1) Curly.<> " " Curly.<> (let { curly'sh2 = (o.item, o.count)  } in curly'show curly'sh2) Curly.<> " " Curly.<> curly'show (words "a b")),
 ("" Curly.<> curly'show (Celsius 21.55) Curly.<> " " Curly.<> curly'show (Map.fromList [(1, "one")])),
 ("" Curly.<> curly'show (-3) Curly.<> " " Curly.<> curly'show (negate 3) Curly.<> " " Curly.<> curly'show (True && False) Curly.<> " " Curly.<> curly'show ())
]; open :: String;


    open         =("" Curly.<> curly'show ([] :: [Int]) Curly.<> " " Curly.<> curly'show (Nothing :: Maybe Bool) Curly.<> " " Curly.<> curly'show (1 + 2) Curly.<> " " Curly.<> curly'show (2 ^ 70) Curly.<> " " Curly.<> curly'show (7 / 2)); label :: forall a. Show a => a -> String;


   label    x                           =("<" Curly.<> curly'show x Curly.<> ">"); labels :: [String];

    labels           = [label 3 , label "ann" , label 'c' , label [Red] ]; quoted :: String -> Char -> String;


   quoted name          c                =("" Curly.<> name Curly.<> " " Curly.<> show name Curly.<> " " Curly.<> [c] Curly.<> " " Curly.<> show c); plain :: Int -> String;


   plain n               =("#{n} # #1 a#b #" Curly.<> curly'show n Curly.<> " $" Curly.<> curly'show n Curly.<> " #" Curly.<> show n Curly.<> " {" Curly.<> curly'show n Curly.<> "} \\" Curly.<> curly'show n); nested :: [Int] -> String -> String;


   nested xs         name                  =
 ("" Curly.<> curly'show (length ("a " Curly.<> name)) Curly.<> " " Curly.<> curly'show (map (\x -> ("<" Curly.<> curly'show x Curly.<> ">")) xs) Curly.<> " " Curly.<> concat [("" Curly.<> curly'show x Curly.<> ";") | x <- xs]); choice :: Int -> String;


   choice n               =
 ("" Curly.<> curly'show (if (n > 0) then n else 0) Curly.<> " " Curly.<> curly'show (case (n) of { 0 -> Red; _ -> Green }) Curly.<> " " Curly.<> curly'show (let { m = n * 2 } in m + 1)); card :: Order -> String;


   card o                 =("item:  " Curly.<>
           o.item Curly.<> "\ncount: " Curly.<>
(let { curly'sh3 = o.count  } in curly'show curly'sh3) Curly.<> "\n  twice: " Curly.<>
(let { curly'sh4 = o.count * 2  } in curly'show curly'sh4) Curly.<> " #{o}"); next :: IORef Int -> IO Int;



   next counter = do {
  modifyIORef counter(\n -> n + 1);
  readIORef counter
}; counted :: IORef Int -> IO ();

   counted counter = do {
         curly'b1 <-next counter;curly'b2 <-next counter; putStrLn ("first " Curly.<> curly'show curly'b1 Curly.<> ", then " Curly.<> curly'show (curly'b2 * 10));
       curly'b3 <-readIORef counter; putStrLn ("now " Curly.<> curly'show curly'b3)
}; rows :: [String] -> [String];


   rows names                      = case [] of { !curly'acc5 -> curly'for (zip [1 ..] names) (\(i, name) curly'next1 -> curly'var curly'acc5 (\ !curly'acc5 ->
  if (i == 2) then curly'next1 curly'acc5 else case
  curly'yield curly'acc5 ("" Curly.<> curly'show (i :: Int) Curly.<> ": " Curly.<> name) of { !curly'acc5 -> curly'next1 curly'acc5 })) (\ !curly'acc5 -> curly'collect curly'acc5) curly'acc5 }; grade :: Int -> String;


   grade n               = case  (n) of {
  _ |("" Curly.<> curly'show n) == "100" -> "full" |
      length("" Curly.<> curly'show n) == 1 -> "one digit";
  _ -> "other"
}; main :: IO ();

    main           = do {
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
  putStrLn("" Curly.<> curly'show (map grade [100, 7, 42]))
}; curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r; curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's; {-# INLINE curly'for #-}; curly'var :: a -> (a -> r) -> a -> r; curly'var _ curly'f = curly'f; {-# INLINE curly'var #-}; curly'yield :: [a] -> a -> [a]; curly'yield curly's curly'x = curly'x : curly's; {-# INLINE curly'yield #-}; curly'collect :: [a] -> [a]; curly'collect curly's = Curly.reverse curly's; {-# INLINE curly'collect #-}; curly'show :: (Curly'Shown a, Curly.Show a, Curly.IsString s) => a -> s; curly'show curly'x = Curly.fromString (Curly.show (curly'shown curly'x)); {-# INLINE curly'show #-}; class Curly'Shown a where { curly'shown :: a -> a; curly'shown curly'x = curly'x }; instance {-# OVERLAPPABLE #-} Curly'Shown a; instance {-# INCOHERENT #-} Curly.TypeError ('Curly.Text "`#{…}` shows a value, and a string would be shown with its quotes: insert a string with `${…}`; if the quotes are wanted, `${show(…)}`") => Curly'Shown Curly.String; instance {-# INCOHERENT #-} Curly.TypeError ('Curly.Text "`#{…}` shows a value, and a character would be shown with its quotes: insert it as a string, `${[c]}`; if the quotes are wanted, `${show(…)}`") => Curly'Shown Curly.Char
}
