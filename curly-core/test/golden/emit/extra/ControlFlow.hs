{-# LINE 1 "ControlFlow.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{-# COLUMN 1 #-}module Main (Main.main) where { import qualified Data.Foldable as Curly; import qualified Control.Applicative as Curly;

import Data.Map (        Map); import qualified{-# COLUMN 8 #-}Data.Map as Map;

import Control.Monad.State ( State, get, put, runState, modify);

data Account ={-# COLUMN 6 #-}Account               { owner::String, balance::Int } deriving stock ({-# COLUMN 23 #-}Show);
data TxError =               NotFound String | Insufficient String  Int deriving stock ({-# COLUMN 23 #-}Show);
data Point = Point Int  Int;

   withdraw ::
        Map String  Account ->     String ->       Int ->
   Either TxError (Map String  Account);
{-# LINE 11 "ControlFlow.curly" #-}
   withdraw
  bank                        who          amount = (case

                  Map.lookup who  bank of {{-# COLUMN 7 #-}Just acc ->
  if (acc.balance < amount) then
           Left(Insufficient who  acc.balance) else

  Right(Map.insert who       acc {balance = acc.balance - amount }  bank); _ ->
{-# LINE 14 "ControlFlow.curly" #-}
                                                      Left(NotFound who) }




);

   total ::    Map String  Account -> Int;{-# COLUMN 4 #-}total bank = (case
            0 of {{-# COLUMN 6 #-}!sum -> curly'for
                 (Map.elems bank) (\{-# COLUMN 12 #-}acc curly'next1 -> curly'var sum (\ !sum ->
    if (acc.balance < 0) then curly'next1 sum else case curly'set sum
         (sum + acc.balance) of {{-# COLUMN 4 #-}!sum -> curly'next1 sum })) (\ !sum ->

  sum) sum }
);

   collatz ::     Int ->Int;{-# COLUMN 4 #-}collatz start = (case
          start of {{-# COLUMN 6 #-}!n -> case
              0 of {{-# COLUMN 6 #-}!count -> curly'while (\curly'next1 -> curly'var count (\ !count -> curly'var n (\ !n -> if
        (n /= 1) then case curly'set count
           (count + 1) of {{-# COLUMN 4 #-}!count ->
    if (even n ) then case curly'set n
         (div n  2) of {{-# COLUMN 6 #-}!n -> curly'next1 count n } else case curly'set n


       (3 * n + 1) of {{-# COLUMN 4 #-}!n -> curly'next1 count n } } else

  count))) count n } }
);

   find2 ::  [Int] ->   [Int] ->     Int ->Maybe (Int, Int);{-# COLUMN 4 #-}find2 xs         ys         want = (curly'for
                xs (\{-# COLUMN 12 #-}x curly'next1 -> if{-# COLUMN 21 #-}odd x then curly'for{-# COLUMN 38 #-}ys (\{-# COLUMN 33 #-}y curly'next2 -> let {{-# COLUMN 46 #-}s = x + y } in if{-# COLUMN 57 #-}s == want then
           Just (x, y) else curly'next2) curly'next1 else curly'next1)

 (Nothing)
);

   sumPoints ::  [Point] ->Int;{-# COLUMN 4 #-}sumPoints ps = (case
               0 of {{-# COLUMN 6 #-}!({-# COLUMN 7 #-}t::Int) -> curly'for
                          ps (\curly'x1 curly'next1 -> curly'var t (\ !t -> case curly'x1 of {{-# COLUMN 12 #-}Point x  y | Curly.null [] -> case curly'set t ({-# COLUMN 37 #-}t + x * y) of {{-# COLUMN 32 #-}!t -> curly'next1 t }; _ -> curly'next1 t })) (\ !t ->
  t) t }
);

   justs ::  [Maybe Int ] ->Int;{-# COLUMN 4 #-}justs ms = (case
          0 of {{-# COLUMN 6 #-}!t -> case
             0 of {{-# COLUMN 6 #-}!seen -> curly'join (curly'var seen (\ !seen -> curly'var t (\ !t ->





  t * 1000 + seen))) (\curly'k1 -> curly'for
{-# LINE 60 "ControlFlow.curly" #-}
                      ms (\curly'x2 curly'next2 -> curly'var seen (\ !seen -> curly'var t (\ !t -> case curly'x2 of {{-# COLUMN 12 #-}Just x | Curly.null [] -> case curly'set seen
          (seen + 1) of {{-# COLUMN 4 #-}!seen ->
    if (x > 100) then curly'k1 seen t else case curly'set t
       (t + x) of {{-# COLUMN 4 #-}!t -> curly'next2 seen t } }; _ -> curly'next2 seen t }))) (\ !seen !t -> curly'k1 seen t) seen t) } }


);

   parse :: String ->Either String  Int;{-# COLUMN 4 #-}parse s = (curly'join (\
      n ->




  if (n > 8) then     Left "long"    else if (n == 4) then     Left "four" else
  Right n) (\curly'k1 ->
{-# LINE 69 "ControlFlow.curly" #-}
          case  (s) of {
    "" ->        Left "empty";
    "one" -> curly'k1 ({-# COLUMN 14 #-}1);
    _ ->  let {k = length s } in curly'k1 ({-# COLUMN 31 #-}k * 2)
  })


);

   act :: Maybe Int -> IO Int;{-# COLUMN 4 #-}act m = (curly'join (\
      v -> do {



  putStrLn "got";
  print v;
  pure(v + 1) }) (\curly'k1 ->
{-# LINE 79 "ControlFlow.curly" #-}
           case  (m) of {
    Just x  -> do { curly'v1 <-{-# COLUMN 16 #-}pure x; curly'k1 (curly'v1) };
    Nothing -> do {{-# COLUMN 18 #-}putStrLn "none";         pure(-1) }
  })



);

    st ::{-# COLUMN 9 #-}State Int  String;{-# COLUMN 5 #-}st                     = (do {
      s <-get;
  if (s > 3) then     pure "big" else do { curly'for
                [1, 2, 3] (\{-# COLUMN 12 #-}i curly'next1 ->
    if (i == 3) then{-# COLUMN 19 #-}Curly.pure{-# COLUMN 19 #-}() else do { _ <-
    modify (\{-# COLUMN 12 #-}x -> x + i); curly'next1 })
 (Curly.pure{-# COLUMN 3 #-}());
  put 99;
  pure "small" } }
);

    guess ::{-# COLUMN 12 #-}Int;{-# COLUMN 5 #-}guess      = (case
          0 of {{-# COLUMN 6 #-}!i -> curly'while (\curly'next1 -> curly'var i (\ !i -> case curly'set i

       (i + 1) of {{-# COLUMN 4 #-}!i ->
    if (i * i > 200) then     i else curly'next1 i })) i }

);

   both :: Bool ->  Bool ->Int;{-# COLUMN 4 #-}both c        d = (case
          1 of {{-# COLUMN 6 #-}!x -> curly'join (curly'var x (\ !x -> case

          x of {{-# COLUMN 6 #-}!y -> curly'join (curly'var y (\ !y ->

  x * 100 + y)) (\curly'k1 -> case () of { _ |
{-# LINE 111 "ControlFlow.curly" #-}
          Just z <- lookup x  [(2, 5)],  z > 1 -> case curly'set y{-# COLUMN 55 #-}z of {{-# COLUMN 50 #-}!y -> curly'k1 y }; _ -> curly'k1 y }) })) (\curly'k1 ->
{-# LINE 109 "ControlFlow.curly" #-}
  if (c) then case curly'set x{-# COLUMN 16 #-}2 of {{-# COLUMN 11 #-}!x -> curly'k1 x }{-# COLUMN 20 #-}else   if (d) then case curly'set x ({-# COLUMN 40 #-}x + 10) of {{-# COLUMN 35 #-}!x -> curly'k1 x } else curly'k1 x) }



);

   popAll ::  [Int] ->[Int];{-# COLUMN 4 #-}popAll q0 = (case
          q0 of {{-# COLUMN 6 #-}!q -> case
            [] of {{-# COLUMN 6 #-}!out -> curly'while (\curly'next1 -> curly'var out (\ !out -> curly'var q (\ !q -> case () of { _ |
             (x :   rest) <-q -> case curly'set q
        rest of {{-# COLUMN 4 #-}!q ->
    if (x == 0) then curly'next1 out q else case curly'set out
          (x :   out) of {{-# COLUMN 4 #-}!out -> curly'next1 out q } }; _ ->

  out }))) out q } }
);

    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = (do {
 let {bank = Map.fromList [("ann", Account { owner = "Ann", balance = 100 })] }; curly'for
                       [("ann", 30), ("bob", 5), ("ann", 500)] (\{-# COLUMN 12 #-}(who, n) curly'next1 -> do { _ <-
    case  (withdraw bank  who  n) of {
      Left e  -> putStrLn("failed: " ++ show e);
      Right b  -> putStrLn("left: " ++ show(total b))
    }; curly'next1 })
 (Curly.pure{-# COLUMN 3 #-}());
  print(collatz 27);
  print(find2 [2, 3, 5]  [4, 6, 8]  11);
  print(sumPoints [Point 1  2 , Point 3  4 ]);
  print(justs [Just 1 , Nothing, Just 5 , Just 101 , Just 7 ]);
  print(map parse  ["", "one", "ab", "abc", "abcdefgh"]);
      a <-act(Just 3);
  print a;
      b <-act Nothing;
  print b;
  print(runState st  2);
  print(runState st  7);
  print guess;
  print (both True  False , both False  True , both False  False );
  print(popAll [1, 0, 2, 3]); curly'for
                [1, 2, 3, 4] (\{-# COLUMN 12 #-}x curly'next1 ->
    if (x == 2) then curly'next1 else do { curly'for
                  "ab" (\{-# COLUMN 14 #-}y curly'next3 ->
      if (y == 'b') then{-# COLUMN 23 #-}Curly.pure{-# COLUMN 23 #-}() else do { _ <-
      print (x, y); curly'next3 })
   (Curly.pure{-# COLUMN 5 #-}());
    if (x == 3) then{-# COLUMN 19 #-}Curly.pure{-# COLUMN 19 #-}() else do { _ <-
    pure x; curly'next1 } })
 (Curly.pure{-# COLUMN 3 #-}());
  if (a > 100) then do {{-# COLUMN 18 #-}putStrLn "never"  } else Curly.pure (); case
          0 of {{-# COLUMN 6 #-}!i -> curly'while (\curly'next1 -> curly'var i (\ !i -> if
        (i < 3) then do {
    putStr(show i); case curly'set i
       (i + 1) of {{-# COLUMN 4 #-}!i -> curly'next1 i } } else do {

  putStrLn "";
  if (i == 3) then     putStrLn "done" else
  putStrLn "not reached" })) i } }
); curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r; curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's; {-# INLINE curly'for #-}; curly'join :: k -> (k -> r) -> r; curly'join curly'k curly'f = curly'f curly'k; {-# INLINE curly'join #-}; curly'while :: (r -> r) -> r; curly'while curly'f = let { curly'go = curly'f curly'go } in curly'go; {-# INLINE curly'while #-}; curly'set :: a -> a -> a; curly'set _ curly'x = curly'x; {-# INLINE curly'set #-}; curly'var :: a -> (a -> r) -> a -> r; curly'var _ curly'f = curly'f; {-# INLINE curly'var #-}
}
