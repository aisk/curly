{-# LINE 1 "Yield.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{ import qualified Data.Foldable as Curly; import qualified Data.List as Curly (reverse); import qualified Control.Applicative as Curly;

import Control.Monad.State ( State, evalState, get, put);
import Data.Char ( isDigit, toUpper);
import Data.IORef ( modifyIORef, newIORef, readIORef);




   squares ::  [Int] ->[Int];{-# COLUMN 4 #-}squares xs                = case [] of { !curly'acc1 -> curly'for{-# COLUMN 46 #-}xs (\{-# COLUMN 41 #-}x curly'next1 -> curly'var curly'acc1 (\ !curly'acc1 -> if{-# COLUMN 50 #-}x > 0 then case{-# COLUMN 59 #-}curly'yield curly'acc1 ({-# COLUMN 65 #-}x * x) of { !curly'acc1 -> curly'next1 curly'acc1 } else curly'next1 curly'acc1)) (\ !curly'acc1 ->{-# COLUMN 32 #-}curly'collect{-# COLUMN 32 #-}curly'acc1) curly'acc1 };


   pairs :: Int ->[(Int, Int)];{-# COLUMN 4 #-}pairs n                     = case [] of { !curly'acc2 -> curly'for

                [1 .. n] (\{-# COLUMN 12 #-}i curly'next1 -> curly'var curly'acc2 (\ !curly'acc2 -> let {{-# COLUMN 31 #-}k = i * 10 } in curly'for{-# COLUMN 52 #-}[1 .. i] (\{-# COLUMN 47 #-}j curly'next2 -> curly'var curly'acc2 (\ !curly'acc2 -> if{-# COLUMN 62 #-}odd(i + j) then case
    curly'yield curly'acc2{-# COLUMN 11 #-}(k, j) of { !curly'acc2 -> curly'next2 curly'acc2 } else curly'next2 curly'acc2)) curly'next1 curly'acc2)) (\ !curly'acc2 ->
{-# LINE 15 "Yield.curly" #-}
  curly'collect{-# COLUMN 3 #-}curly'acc2) curly'acc2 };




   spread ::  [Int] ->[Int];{-# COLUMN 4 #-}spread xs =
(let {ys = case [] of { !curly'acc3 -> curly'for{-# COLUMN 26 #-}xs (\{-# COLUMN 21 #-}x curly'next1 -> curly'var curly'acc3 (\ !curly'acc3 ->
    if (x == 0) then curly'next1 curly'acc3 else case
    curly'yield curly'acc3{-# COLUMN 11 #-}x of { !curly'acc3 ->
    if (even x ) then case
      curly'yield curly'acc3 ({-# COLUMN 13 #-}x * 10) of { !curly'acc3 -> case
      curly'yield curly'acc3 ({-# COLUMN 13 #-}x * 100) of { !curly'acc3 -> curly'next1 curly'acc3 } } else curly'next1 curly'acc3 })) (\ !curly'acc3 ->
{-# LINE 21 "Yield.curly" #-}
           curly'collect{-# COLUMN 12 #-}curly'acc3) curly'acc3 } } in







  ys
);


   collatz ::     Int ->[Int];{-# COLUMN 4 #-}collatz start = (case
          start of {{-# COLUMN 6 #-}!n -> curly'join (\
      steps -> curly'var n (\ !n ->



  steps ++ [n])) (\curly'k1 -> case [] of { !curly'acc4 -> curly'while (\curly'next2 -> curly'var curly'acc4 (\ !curly'acc4 -> curly'var n (\ !n -> if
{-# LINE 35 "Yield.curly" #-}
                    (n /= 1) then case
    curly'yield curly'acc4{-# COLUMN 11 #-}n of { !curly'acc4 -> case curly'set n
       (if (even n ) then{-# COLUMN 22 #-}div n  2  else 3 * n + 1) of {{-# COLUMN 4 #-}!n -> curly'next2 curly'acc4 n } } else curly'k1
{-# LINE 35 "Yield.curly" #-}
             (curly'collect{-# COLUMN 15 #-}curly'acc4) n))) curly'acc4 n }) }




);


   firstWords ::     Int ->   [String] ->[String];{-# COLUMN 4 #-}firstWords limit       ws = (case
              0 of {{-# COLUMN 6 #-}!count -> curly'join (\
      out -> curly'var count (\ !count ->





  out ++ [show count ])) (\curly'k1 -> case [] of { !curly'acc5 -> curly'for
{-# LINE 45 "Yield.curly" #-}
                          ws (\{-# COLUMN 22 #-}w curly'next2 -> curly'var count (\ !count -> curly'var curly'acc5 (\ !curly'acc5 ->
    if (null w ) then curly'next2 count curly'acc5 else
    if (count == limit) then curly'k1
{-# LINE 45 "Yield.curly" #-}
           (curly'collect{-# COLUMN 13 #-}curly'acc5) count else case curly'set count


           (count + 1) of {{-# COLUMN 4 #-}!count -> case
    curly'yield curly'acc5 ({-# COLUMN 11 #-}map toUpper  w) of { !curly'acc5 -> curly'next2 count curly'acc5 } }))) (\ !count !curly'acc5 -> curly'k1
{-# LINE 45 "Yield.curly" #-}
           (curly'collect{-# COLUMN 13 #-}curly'acc5) count) count curly'acc5 }) }






);


   digits :: String ->Either String  [Int];{-# COLUMN 4 #-}digits s = (curly'join (\
      ds ->




  Right ds) (\curly'k1 -> case [] of { !curly'acc6 -> curly'for
{-# LINE 56 "Yield.curly" #-}
                         s (\{-# COLUMN 21 #-}c curly'next2 -> curly'var curly'acc6 (\ !curly'acc6 ->
    if (c == ' ') then curly'next2 curly'acc6 else
    if (not(isDigit c) ) then     Left("not a digit: " ++ [c]) else case
    curly'yield curly'acc6 ({-# COLUMN 11 #-}fromEnum c  - fromEnum '0') of { !curly'acc6 -> curly'next2 curly'acc6 })) (\ !curly'acc6 -> curly'k1
{-# LINE 56 "Yield.curly" #-}
          (curly'collect{-# COLUMN 12 #-}curly'acc6)) curly'acc6 })





);


   runs ::  [Int] ->      Int ->Either String  ([Int], Int);{-# COLUMN 4 #-}runs xs         limit = (case
              0 of {{-# COLUMN 6 #-}!count -> curly'join (\
      out -> curly'var count (\ !count ->






  Right (out, count))) (\curly'k1 -> case [] of { !curly'acc7 -> curly'for
{-# LINE 67 "Yield.curly" #-}
                          xs (\{-# COLUMN 22 #-}x curly'next2 -> curly'var count (\ !count -> curly'var curly'acc7 (\ !curly'acc7 ->
    if (x < 0) then     Left "negative" else
    if (count >= limit) then curly'k1
{-# LINE 67 "Yield.curly" #-}
           (curly'collect{-# COLUMN 13 #-}curly'acc7) count else case


            x of {{-# COLUMN 8 #-}!n -> curly'while (\curly'next4 -> curly'var curly'acc7 (\ !curly'acc7 -> curly'var n (\ !n -> if
          (n > 0) then case{-# COLUMN 21 #-}curly'yield curly'acc7{-# COLUMN 27 #-}n of { !curly'acc7 -> case curly'set n ({-# COLUMN 34 #-}n - 1) of {{-# COLUMN 29 #-}!n -> curly'next4 curly'acc7 n } } else case curly'set count
           (count + 1) of {{-# COLUMN 4 #-}!count -> curly'next2 count curly'acc7 }))) curly'acc7 n }))) (\ !count !curly'acc7 -> curly'k1
{-# LINE 67 "Yield.curly" #-}
           (curly'collect{-# COLUMN 13 #-}curly'acc7) count) count curly'acc7 }) }







);



   triangle :: Int ->[[Int]];{-# COLUMN 4 #-}triangle n                = case [] of { !curly'acc8 -> curly'for{-# COLUMN 46 #-}[1 .. n] (\{-# COLUMN 41 #-}i curly'next1 -> curly'var curly'acc8 (\ !curly'acc8 -> case
          1 of {{-# COLUMN 6 #-}!j -> curly'join (\
      row -> case



  curly'yield curly'acc8{-# COLUMN 9 #-}row of { !curly'acc8 -> curly'next1 curly'acc8 }) (\curly'k3 -> case [] of { !curly'acc9 -> curly'while (\curly'next4 -> curly'var curly'acc9 (\ !curly'acc9 -> curly'var j (\ !j -> if
{-# LINE 81 "Yield.curly" #-}
                  (j <= i) then case
    curly'yield curly'acc9 ({-# COLUMN 11 #-}i * j) of { !curly'acc9 -> case curly'set j
       (j + 1) of {{-# COLUMN 4 #-}!j -> curly'next4 curly'acc9 j } } else curly'k3
{-# LINE 81 "Yield.curly" #-}
           (curly'collect{-# COLUMN 13 #-}curly'acc9)))) curly'acc9 j }) })) (\ !curly'acc8 ->
{-# LINE 79 "Yield.curly" #-}
                               curly'collect{-# COLUMN 32 #-}curly'acc8) curly'acc8 };









   total ::  [Int] ->(Int, [Int], Int);{-# COLUMN 4 #-}total xs =
(let {s = sum (case [] of { !curly'acc10 -> curly'for{-# COLUMN 29 #-}xs (\{-# COLUMN 24 #-}x curly'next1 -> curly'var curly'acc10 (\ !curly'acc10 -> let {{-# COLUMN 39 #-}d = x * 2 } in case{-# COLUMN 50 #-}curly'yield curly'acc10{-# COLUMN 56 #-}d of { !curly'acc10 -> curly'next1 curly'acc10 })) (\ !curly'acc10 ->{-# COLUMN 15 #-}curly'collect{-# COLUMN 15 #-}curly'acc10) curly'acc10 });
      l = [0] ++ case [] of { !curly'acc11 -> curly'for{-# COLUMN 32 #-}xs (\{-# COLUMN 27 #-}x curly'next1 -> curly'var curly'acc11 (\ !curly'acc11 ->{-# COLUMN 38 #-}if (x > 1) then case{-# COLUMN 51 #-}curly'yield curly'acc11{-# COLUMN 57 #-}x of { !curly'acc11 -> curly'next1 curly'acc11 } else curly'next1 curly'acc11)) (\ !curly'acc11 ->{-# COLUMN 18 #-}curly'collect{-# COLUMN 18 #-}curly'acc11) curly'acc11 } } in
  (s, l, length (case [] of { !curly'acc12 -> curly'for{-# COLUMN 32 #-}xs (\{-# COLUMN 27 #-}x curly'next1 -> curly'var curly'acc12 (\ !curly'acc12 ->{-# COLUMN 38 #-}if (x > 2) then case{-# COLUMN 51 #-}curly'yield curly'acc12{-# COLUMN 57 #-}(()) of { !curly'acc12 -> curly'next1 curly'acc12 } else curly'next1 curly'acc12)) (\ !curly'acc12 ->{-# COLUMN 18 #-}curly'collect{-# COLUMN 18 #-}curly'acc12) curly'acc12 }                     ) )
);


data Shape = Dot |Line Int | Box Int  Int;

   cells :: Shape ->[(Int, Int)];{-# COLUMN 4 #-}cells s                       = case  (s) of {
  Dot -> [(0, 0)];
  Line n  -> (case [] of { !curly'acc13 -> curly'for{-# COLUMN 29 #-}[0 .. n - 1] (\{-# COLUMN 24 #-}i curly'next1 -> curly'var curly'acc13 (\ !curly'acc13 -> case{-# COLUMN 45 #-}curly'yield curly'acc13{-# COLUMN 51 #-}(i, 0) of { !curly'acc13 -> curly'next1 curly'acc13 })) (\ !curly'acc13 ->{-# COLUMN 15 #-}curly'collect{-# COLUMN 15 #-}curly'acc13) curly'acc13 }                  );
  Box w  h  ->
  (let {all = case [] of { !curly'acc14 -> curly'for{-# COLUMN 29 #-}[0 .. h - 1] (\{-# COLUMN 24 #-}j curly'next1 -> curly'var curly'acc14 (\ !curly'acc14 -> curly'for
                    [0 .. w - 1] (\{-# COLUMN 16 #-}i curly'next3 -> curly'var curly'acc14 (\ !curly'acc14 -> case{-# COLUMN 37 #-}curly'yield curly'acc14{-# COLUMN 43 #-}(i, j) of { !curly'acc14 -> curly'next3 curly'acc14 })) (\ !curly'acc14 -> curly'next1 curly'acc14) curly'acc14)) (\ !curly'acc14 ->
{-# LINE 102 "Yield.curly" #-}
              curly'collect{-# COLUMN 15 #-}curly'acc14) curly'acc14 } } in


    all
  )
};


   evens ::  [Maybe Int ] ->[String];{-# COLUMN 4 #-}evens ms =
(let {out = case [] of { !curly'acc15 -> curly'for{-# COLUMN 27 #-}ms (\{-# COLUMN 22 #-}m curly'next1 -> curly'var curly'acc15 (\ !curly'acc15 -> case
                  m of {{-# COLUMN 9 #-}Just n ->
    case  (mod n  3) of {
      0 -> case{-# COLUMN 12 #-}curly'yield curly'acc15{-# COLUMN 18 #-}"fizz" of { !curly'acc15 -> curly'next1 curly'acc15 };
      1 -> case{-# COLUMN 14 #-}curly'yield curly'acc15 ({-# COLUMN 20 #-}show n) of { !curly'acc15 -> case{-# COLUMN 29 #-}curly'yield curly'acc15{-# COLUMN 35 #-}"!" of { !curly'acc15 -> curly'next1 curly'acc15 } };
      _ -> curly'next1 curly'acc15
    }; _ -> curly'next1 curly'acc15 })) (\ !curly'acc15 ->
{-# LINE 111 "Yield.curly" #-}
            curly'collect{-# COLUMN 13 #-}curly'acc15) curly'acc15 } } in







  out
);


   echo ::     [String] ->IO [Int];{-# COLUMN 4 #-}echo names = do {
      lengths <- case [] of { !curly'acc16 -> curly'for{-# COLUMN 35 #-}names (\{-# COLUMN 27 #-}name curly'next1 -> curly'var curly'acc16 (\ !curly'acc16 -> do {
    putStrLn("hello " ++ name); case
    curly'yield curly'acc16 ({-# COLUMN 11 #-}length name) of { !curly'acc16 -> curly'next1 curly'acc16 } })) (\ !curly'acc16 ->
{-# LINE 124 "Yield.curly" #-}
                 Curly.pure{-# COLUMN 18 #-}({-# COLUMN 18 #-}curly'collect{-# COLUMN 18 #-}curly'acc16)) curly'acc16 };



  pure lengths
};


   readUntil ::    Int ->   [Int] ->IO ([Int], Int);{-# COLUMN 4 #-}readUntil stop       xs = (do {
      ref <- newIORef 0; case
             0 of {{-# COLUMN 6 #-}!seen -> curly'join (\
      taken -> curly'var seen (\ !seen -> do {






      r <- readIORef ref;
  pure (taken ++ [r], seen) })) (\curly'k1 -> case [] of { !curly'acc17 -> curly'for
{-# LINE 135 "Yield.curly" #-}
                             xs (\{-# COLUMN 25 #-}x curly'next2 -> curly'var curly'acc17 (\ !curly'acc17 -> curly'var seen (\ !seen -> case curly'set seen
          (seen + 1) of {{-# COLUMN 4 #-}!seen ->
    if (x == stop) then curly'k1
{-# LINE 135 "Yield.curly" #-}
              (curly'collect{-# COLUMN 16 #-}curly'acc17) seen else


    if (x < 0) then     pure ([], -1) else do {
    modifyIORef ref(\r -> r + x); case
    curly'yield curly'acc17{-# COLUMN 11 #-}x of { !curly'acc17 -> curly'next2 curly'acc17 seen } } }))) (\ !curly'acc17 !seen -> curly'k1
{-# LINE 135 "Yield.curly" #-}
              (curly'collect{-# COLUMN 16 #-}curly'acc17) seen) curly'acc17 seen }) } }








);


   labels ::     [String] ->State Int  [String];{-# COLUMN 4 #-}labels names = do {
      out <- case [] of { !curly'acc18 -> curly'for{-# COLUMN 31 #-}names (\{-# COLUMN 23 #-}name curly'next1 -> curly'var curly'acc18 (\ !curly'acc18 -> do {
        n <- get;
    put(n + 1);
    if (null name ) then curly'next1 curly'acc18 else case
    curly'yield curly'acc18 ({-# COLUMN 11 #-}show n  ++ ":" ++ name) of { !curly'acc18 -> curly'next1 curly'acc18 } })) (\ !curly'acc18 ->
{-# LINE 148 "Yield.curly" #-}
             Curly.pure{-# COLUMN 14 #-}({-# COLUMN 14 #-}curly'collect{-# COLUMN 14 #-}curly'acc18)) curly'acc18 };





  pure out
};


   halves ::  [Int] ->Maybe [Int];{-# COLUMN 4 #-}halves xs = do {
      hs <- case [] of { !curly'acc19 -> curly'for{-# COLUMN 27 #-}xs (\{-# COLUMN 22 #-}x curly'next1 -> curly'var curly'acc19 (\ !curly'acc19 -> do {
        h <- if (even x ) then{-# COLUMN 27 #-}Just(div x  2)  else Nothing; case
    curly'yield curly'acc19{-# COLUMN 11 #-}h of { !curly'acc19 -> curly'next1 curly'acc19 } })) (\ !curly'acc19 ->
{-# LINE 159 "Yield.curly" #-}
            Curly.pure{-# COLUMN 13 #-}({-# COLUMN 13 #-}curly'collect{-# COLUMN 13 #-}curly'acc19)) curly'acc19 };



  Just hs
};


   yield :: Int ->IO ();{-# COLUMN 4 #-}yield x               = putStrLn("yield " ++ show x);

   library ::  [Int] ->IO [Int];{-# COLUMN 4 #-}library xs = do { curly'for
                xs (\{-# COLUMN 12 #-}x curly'next1 -> do { _ <-{-# COLUMN 23 #-}yield x; curly'next1 }) (Curly.pure ());
      out <- case [] of { !curly'acc20 -> curly'for{-# COLUMN 28 #-}xs (\{-# COLUMN 23 #-}x curly'next1 -> curly'var curly'acc20 (\ !curly'acc20 -> do {
    yield  (x + 1); case
    curly'yield curly'acc20 ({-# COLUMN 11 #-}x + 2) of { !curly'acc20 -> curly'next1 curly'acc20 } })) (\ !curly'acc20 ->
{-# LINE 171 "Yield.curly" #-}
             Curly.pure{-# COLUMN 14 #-}({-# COLUMN 14 #-}curly'collect{-# COLUMN 14 #-}curly'acc20)) curly'acc20 };



  pure out
};


   nothing ::  [Int] ->(Int, [Int]);{-# COLUMN 4 #-}nothing xs = (case case [] of { !curly'acc21 -> curly'for
                          xs (\{-# COLUMN 22 #-}x curly'next1 -> curly'var curly'acc21 (\ !curly'acc21 ->{-# COLUMN 33 #-}if (x > 100) then case{-# COLUMN 48 #-}curly'yield curly'acc21{-# COLUMN 54 #-}x of { !curly'acc21 -> curly'next1 curly'acc21 } else curly'next1 curly'acc21)) (\ !curly'acc21 ->{-# COLUMN 13 #-}curly'collect{-# COLUMN 13 #-}curly'acc21) curly'acc21 } of {{-# COLUMN 6 #-}!acc -> case curly'set acc
        (length xs :    acc) of {{-# COLUMN 2 #-}!acc -> curly'join (\
     !more -> case curly'set more



         (0 :   more) of {{-# COLUMN 2 #-}!more ->
  (length more , more) }) (\curly'k1 -> case [] of { !curly'acc22 -> curly'for
{-# LINE 182 "Yield.curly" #-}
                           xs (\{-# COLUMN 23 #-}x curly'next2 -> curly'var curly'acc22 (\ !curly'acc22 ->
    if (x > 2) then     (0, acc) else case
    curly'yield curly'acc22{-# COLUMN 11 #-}x of { !curly'acc22 -> curly'next2 curly'acc22 })) (\ !curly'acc22 -> curly'k1
{-# LINE 182 "Yield.curly" #-}
            (curly'collect{-# COLUMN 14 #-}curly'acc22)) curly'acc22 }) } }





);


   forms ::  [Int] ->[[Int]];{-# COLUMN 4 #-}forms xs                  = case [] of { !curly'acc23 -> curly'for{-# COLUMN 46 #-}xs (\{-# COLUMN 41 #-}x curly'next1 -> curly'var curly'acc23 (\ !curly'acc23 -> case
  curly'yield curly'acc23{-# COLUMN 9 #-}[x] of { !curly'acc23 -> case
  curly'yield curly'acc23{-# COLUMN 9 #-}(if (x > 1) then{-# COLUMN 21 #-}[x, x] else []) of { !curly'acc23 -> case
  curly'yield curly'acc23 ({-# COLUMN 15 #-}replicate 1 ({-# COLUMN 9 #-}-x)) of { !curly'acc23 -> case
  curly'yield curly'acc23 ({-# COLUMN 9 #-}if (x > 1) then{-# COLUMN 20 #-}[1] else [0]) of { !curly'acc23 -> case
  curly'yield curly'acc23 ({-# COLUMN 9 #-}case  (x) of {{-# COLUMN 21 #-}1 -> [11]; _ -> [] }) of { !curly'acc23 -> case
  curly'yield curly'acc23 ({-# COLUMN 9 #-}map (\{-# COLUMN 13 #-}y -> y + x) [x]) of { !curly'acc23 -> case
  curly'yield curly'acc23 (case [] of { !curly'acc24 -> curly'for{-# COLUMN 23 #-}[1 .. x] (\{-# COLUMN 18 #-}y curly'next3 -> curly'var curly'acc24 (\ !curly'acc24 -> case{-# COLUMN 35 #-}curly'yield curly'acc24{-# COLUMN 41 #-}y of { !curly'acc24 -> curly'next3 curly'acc24 })) (\ !curly'acc24 ->{-# COLUMN 9 #-}curly'collect{-# COLUMN 9 #-}curly'acc24) curly'acc24 }) of { !curly'acc23 -> curly'next1 curly'acc23 } } } } } } })) (\ !curly'acc23 ->
{-# LINE 191 "Yield.curly" #-}
                               curly'collect{-# COLUMN 32 #-}curly'acc23) curly'acc23 };











   firsts :: Int ->[Int];{-# COLUMN 4 #-}firsts x =
(let {ys = case [] of { !curly'acc25 -> curly'for{-# COLUMN 26 #-}[1 .. x] (\{-# COLUMN 21 #-}i curly'next1 -> curly'var curly'acc25 (\ !curly'acc25 -> case
                0 of {{-# COLUMN 8 #-}!steps -> curly'join (curly'var steps (\ !steps -> curly'join (curly'var steps (\ !steps ->









    case  (i) of {
      3 -> curly'next1 curly'acc25;
      _ -> case curly'set steps ({-# COLUMN 22 #-}steps * 2) of {{-# COLUMN 13 #-}!steps -> curly'join (case




    curly'yield curly'acc25{-# COLUMN 11 #-}steps of { !curly'acc25 -> curly'next1 curly'acc25 }) (\curly'k3 -> curly'while (\curly'next4 -> if
{-# LINE 219 "Yield.curly" #-}
          (steps > 100) then
      if (steps > 0) then curly'k3 else curly'next4 else curly'k3)) }
{-# LINE 218 "Yield.curly" #-}
    })) (\curly'k3 ->
{-# LINE 210 "Yield.curly" #-}
    if (i > 1) then case
              i of {{-# COLUMN 10 #-}!t -> case curly'set t
         (t + steps) of {{-# COLUMN 6 #-}!t -> case curly'set steps
              t of {{-# COLUMN 6 #-}!steps -> curly'k3 steps } } } else curly'k3 steps))) (\curly'k3 -> curly'for
{-# LINE 206 "Yield.curly" #-}
                  [1 .. 3] (\{-# COLUMN 14 #-}j curly'next4 -> curly'var steps (\ !steps ->
      if (j > i) then curly'k3 steps else case curly'set steps
             (steps + j) of {{-# COLUMN 6 #-}!steps -> curly'next4 steps })) (\ !steps -> curly'k3 steps) steps) })) (\ !curly'acc25 ->
{-# LINE 204 "Yield.curly" #-}
           curly'collect{-# COLUMN 12 #-}curly'acc25) curly'acc25 } } in



















  ys
);


   count :: Int ->Int;{-# COLUMN 4 #-}count x = (case
          0 of {{-# COLUMN 6 #-}!n -> curly'for
                [1 .. x] (\{-# COLUMN 12 #-}i curly'next1 -> curly'var n (\ !n -> curly'join (curly'join (curly'var n (\ !n -> case curly'set n








       (n + i) of {{-# COLUMN 4 #-}!n -> curly'next1 n })) (\curly'k3 ->
{-# LINE 234 "Yield.curly" #-}
    if (i > 100) then case
              i of {{-# COLUMN 10 #-}!t -> case curly'set t
         (t + 1) of {{-# COLUMN 6 #-}!t -> case curly'set n
          t of {{-# COLUMN 6 #-}!n -> curly'k3 n } } } else curly'k3 n)) (\curly'k3 -> curly'for
{-# LINE 231 "Yield.curly" #-}
                  [1 .. 3 * i] (\{-# COLUMN 14 #-}j curly'next4 ->
      if (j == 2) then curly'k3 else curly'next4) (curly'k3)))) (\ !n ->








  n) n }
);


   noisy :: Int ->IO [Int];{-# COLUMN 4 #-}noisy x = (do {
      ys <- case [] of { !curly'acc26 -> curly'for{-# COLUMN 27 #-}[1 .. x] (\{-# COLUMN 22 #-}i curly'next1 -> curly'var curly'acc26 (\ !curly'acc26 -> curly'join (do {



    print i; case
    curly'yield curly'acc26{-# COLUMN 11 #-}i of { !curly'acc26 -> curly'next1 curly'acc26 } }) (\curly'k3 -> curly'for
{-# LINE 247 "Yield.curly" #-}
                  [1 .. 3 * i] (\{-# COLUMN 14 #-}j curly'next4 ->
      if (j == 2) then curly'k3 else curly'next4) (curly'k3)))) (\ !curly'acc26 ->
{-# LINE 246 "Yield.curly" #-}
            Curly.pure{-# COLUMN 13 #-}({-# COLUMN 13 #-}curly'collect{-# COLUMN 13 #-}curly'acc26)) curly'acc26 }; curly'join









 (pure ys) (\curly'k1 -> curly'for
{-# LINE 253 "Yield.curly" #-}
                [1 .. x] (\{-# COLUMN 12 #-}j curly'next2 ->
    if (j == 2) then curly'k1 else curly'next2) (curly'k1)) }


);


   firstNegative ::  [Int] ->Either [Int]  [Int];{-# COLUMN 4 #-}firstNegative xs = (curly'join (\
      seen ->









  Right seen) (\curly'k1 -> case [] of { !curly'acc27 -> curly'for
{-# LINE 261 "Yield.curly" #-}
                           xs (\{-# COLUMN 23 #-}x curly'next2 -> curly'var curly'acc27 (\ !curly'acc27 -> curly'join (curly'var curly'acc27 (\ !curly'acc27 ->

    if (x < 0) then case

      curly'yield curly'acc27{-# COLUMN 13 #-}x of { !curly'acc27 -> curly'join

            (Left [x]) (\curly'k4 ->
{-# LINE 266 "Yield.curly" #-}
      if (x < -100) then case{-# COLUMN 23 #-}curly'yield curly'acc27{-# COLUMN 29 #-}x of { _ -> curly'k4 } else curly'k4) } else case


    curly'yield curly'acc27{-# COLUMN 11 #-}x of { !curly'acc27 -> curly'next2 curly'acc27 })) (\curly'k4 ->
{-# LINE 262 "Yield.curly" #-}
    if (x > 100) then case{-# COLUMN 20 #-}curly'yield curly'acc27{-# COLUMN 26 #-}x of { !curly'acc27 -> curly'k4 curly'acc27 } else curly'k4 curly'acc27))) (\ !curly'acc27 -> curly'k1
{-# LINE 261 "Yield.curly" #-}
            (curly'collect{-# COLUMN 14 #-}curly'acc27)) curly'acc27 })










);

   main :: IO ();{-# COLUMN 4 #-}main = do {
  print(squares [3, -1, 0, 2]);
  print(pairs 3);
  print(spread [1, 0, 2, 3]);
  print(collatz 6);
  print(firstWords 2  ["a", "", "bc", "d", "e"]);
  print(digits "4 2");
  print(digits "4x2");
  print(runs [2, 0, 3, 1]  3);
  print(runs [2, -1]  3);
  print(triangle 3);
  print(total [1, 2, 3]);
  print(map cells  [Dot, Line 2 , Box 2  2 ]);
  print(evens [Just 3 , Nothing, Just 4 , Just 5 ]);
      ls <- echo ["ann", "bo"];
  print ls;
      r1 <- readUntil 3  [1, 2, 3, 4];
  print r1;
      r2 <- readUntil 3  [1, -2, 3];
  print r2;
  print(evalState(labels ["a", "", "b"])  1);
  print(halves [2, 4]);
  print(halves [2, 3]);
      o <- library [1, 2];
  print o;
  print(nothing [1, 2]);
  print(nothing [1, 2, 3]);
  print(forms [1, 2]);
  print (firsts 4 , count 3 );
curly'b1 <-{-# COLUMN 9 #-}noisy 2;{-# COLUMN 3 #-}print curly'b1;
  print (firstNegative [1, 200, 2] , firstNegative [1, -2, 3] , firstNegative [-200] )
}; curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r; curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's; {-# INLINE curly'for #-}; curly'join :: k -> (k -> r) -> r; curly'join curly'k curly'f = curly'f curly'k; {-# INLINE curly'join #-}; curly'while :: (r -> r) -> r; curly'while curly'f = let { curly'go = curly'f curly'go } in curly'go; {-# INLINE curly'while #-}; curly'set :: a -> a -> a; curly'set _ curly'x = curly'x; {-# INLINE curly'set #-}; curly'var :: a -> (a -> r) -> a -> r; curly'var _ curly'f = curly'f; {-# INLINE curly'var #-}; curly'yield :: [a] -> a -> [a]; curly'yield curly's curly'x = curly'x : curly's; {-# INLINE curly'yield #-}; curly'collect :: [a] -> [a]; curly'collect curly's = Curly.reverse curly's; {-# INLINE curly'collect #-}
}
