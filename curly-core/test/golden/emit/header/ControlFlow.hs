{-# LINE 1 "ControlFlow.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}module Main (Main.main) where { import qualified Data.Foldable as Curly; import qualified Control.Applicative as Curly;

import Data.Map (        Map); import qualified Data.Map as Map;

import Control.Monad.State ( State, get, put, runState, modify);

data Account = Account     { owner::String, balance::Int } deriving stock (Show);
data TxError =               NotFound String | Insufficient String  Int deriving stock (Show);
data Point = Point Int  Int; withdraw :: Map String Account -> String -> Int -> Either TxError (Map String Account);

   withdraw
  bank                        who          amount = (case

                  Map.lookup who  bank of { Just acc ->
  if (acc.balance < amount) then
           Left(Insufficient who  acc.balance) else

  Right(Map.insert who       acc {balance = acc.balance - amount }  bank); _ -> Left (NotFound who) }
); total :: Map String Account -> Int;

   total bank = (case
            0 of { !sum -> curly'for
                 (Map.elems bank) (\acc curly'next1 -> curly'var sum (\ !sum ->
    if (acc.balance < 0) then curly'next1 sum else case curly'set sum
         (sum + acc.balance) of { !sum -> curly'next1 sum })) (\ !sum ->

  sum) sum }
); collatz :: Int -> Int;

   collatz start = (case
          start of { !n -> case
              0 of { !count -> curly'while (\curly'next1 -> curly'var count (\ !count -> curly'var n (\ !n -> if
        (n /= 1) then case curly'set count
           (count + 1) of { !count ->
    if (even n ) then case curly'set n
         (div n  2) of { !n -> curly'next1 count n } else case curly'set n


       (3 * n + 1) of { !n -> curly'next1 count n } } else

  count))) count n } }
); find2 :: [Int] -> [Int] -> Int -> Maybe (Int, Int);

   find2 xs         ys         want = (curly'for
                xs (\x curly'next1 -> if odd x then curly'for ys (\y curly'next2 -> let { s = x + y } in if s == want then
           Just (x, y) else curly'next2) curly'next1 else curly'next1)

 (Nothing)
); sumPoints :: [Point] -> Int;

   sumPoints ps = (case
               0 of { !(t :: Int) -> curly'for
                          ps (\curly'x1 curly'next1 -> curly'var t (\ !t -> case curly'x1 of { Point x y | Curly.null [] -> case curly'set t (t + x * y) of { !t -> curly'next1 t }; _ -> curly'next1 t })) (\ !t ->
  t) t }
); justs :: [Maybe Int] -> Int;

   justs ms = (case
          0 of { !t -> case
             0 of { !seen -> curly'join (curly'var seen (\ !seen -> curly'var t (\ !t ->





  t * 1000 + seen))) (\curly'k1 -> curly'for ms (\curly'x2 curly'next2 -> curly'var seen (\ !seen -> curly'var t (\ !t -> case curly'x2 of { Just x | Curly.null [] -> case curly'set seen (seen + 1) of { !seen -> if (x > 100) then curly'k1 seen t else case curly'set t (t + x) of { !t -> curly'next2 seen t } }; _ -> curly'next2 seen t }))) (\ !seen !t -> curly'k1 seen t) seen t) } }
); parse :: String -> Either String Int;

   parse s = (curly'join (\
      n ->




  if (n > 8) then     Left "long"    else if (n == 4) then     Left "four" else
  Right n) (\curly'k1 -> case (s) of { "" -> Left "empty"; "one" -> curly'k1 (1); _ -> let { k = length s } in curly'k1 (k * 2) })
); act :: Maybe Int -> IO Int;

   act m = (curly'join (\
      v -> do {



  putStrLn "got";
  print v;
  pure(v + 1) }) (\curly'k1 -> case (m) of { Just x -> do { curly'v1 <- pure x; curly'k1 (curly'v1) }; Nothing -> do { putStrLn "none"; pure (-1) } })
); st :: State Int String;

    st                     = (do {
      s <-get;
  if (s > 3) then     pure "big" else do { curly'for
                [1, 2, 3] (\i curly'next1 ->
    if (i == 3) then Curly.pure () else do { _ <-
    modify (\x -> x + i); curly'next1 })
 (Curly.pure ());
  put 99;
  pure "small" } }
); guess :: Int;

    guess      = (case
          0 of { !i -> curly'while (\curly'next1 -> curly'var i (\ !i -> case curly'set i

       (i + 1) of { !i ->
    if (i * i > 200) then     i else curly'next1 i })) i }

); both :: Bool -> Bool -> Int;

   both c        d = (case
          1 of { !x -> curly'join (curly'var x (\ !x -> case

          x of { !y -> curly'join (curly'var y (\ !y ->

  x * 100 + y)) (\curly'k1 -> case () of { _ | Just z <- lookup x [(2, 5)], z > 1 -> case curly'set y z of { !y -> curly'k1 y }; _ -> curly'k1 y }) })) (\curly'k1 -> if (c) then case curly'set x 2 of { !x -> curly'k1 x } else if (d) then case curly'set x (x + 10) of { !x -> curly'k1 x } else curly'k1 x) }
); popAll :: [Int] -> [Int];

   popAll q0 = (case
          q0 of { !q -> case
            [] of { !out -> curly'while (\curly'next1 -> curly'var out (\ !out -> curly'var q (\ !q -> case () of { _ |
             (x :   rest) <-q -> case curly'set q
        rest of { !q ->
    if (x == 0) then curly'next1 out q else case curly'set out
          (x :   out) of { !out -> curly'next1 out q } }; _ ->

  out }))) out q } }
); main :: IO ();

    main           = (do {
 let {bank = Map.fromList [("ann", Account { owner = "Ann", balance = 100 })] }; curly'for
                       [("ann", 30), ("bob", 5), ("ann", 500)] (\(who, n) curly'next1 -> do { _ <-
    case  (withdraw bank  who  n) of {
      Left e  -> putStrLn("failed: " ++ show e);
      Right b  -> putStrLn("left: " ++ show(total b))
    }; curly'next1 })
 (Curly.pure ());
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
                [1, 2, 3, 4] (\x curly'next1 ->
    if (x == 2) then curly'next1 else do { curly'for
                  "ab" (\y curly'next3 ->
      if (y == 'b') then Curly.pure () else do { _ <-
      print (x, y); curly'next3 })
   (Curly.pure ());
    if (x == 3) then Curly.pure () else do { _ <-
    pure x; curly'next1 } })
 (Curly.pure ());
  if (a > 100) then do { putStrLn "never" } else Curly.pure (); case
          0 of { !i -> curly'while (\curly'next1 -> curly'var i (\ !i -> if
        (i < 3) then do {
    putStr(show i); case curly'set i
       (i + 1) of { !i -> curly'next1 i } } else do {

  putStrLn "";
  if (i == 3) then     putStrLn "done" else
  putStrLn "not reached" })) i } }
); curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r; curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's; {-# INLINE curly'for #-}; curly'join :: k -> (k -> r) -> r; curly'join curly'k curly'f = curly'f curly'k; {-# INLINE curly'join #-}; curly'while :: (r -> r) -> r; curly'while curly'f = let { curly'go = curly'f curly'go } in curly'go; {-# INLINE curly'while #-}; curly'set :: a -> a -> a; curly'set _ curly'x = curly'x; {-# INLINE curly'set #-}; curly'var :: a -> (a -> r) -> a -> r; curly'var _ curly'f = curly'f; {-# INLINE curly'var #-}
}
