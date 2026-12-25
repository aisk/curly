{-# LINE 1 "Yield.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{ import qualified Data.Foldable as Curly; import qualified Data.List as Curly (reverse); import qualified Control.Applicative as Curly;

import Control.Monad.State ( State, evalState, get, put);
import Data.Char ( isDigit, toUpper);
import Data.IORef ( modifyIORef, newIORef, readIORef); squares :: [Int] -> [Int];




   squares xs                = case [] of { !curly'acc1 -> curly'for xs (\x curly'next1 -> curly'var curly'acc1 (\ !curly'acc1 -> if x > 0 then case curly'yield curly'acc1 (x * x) of { !curly'acc1 -> curly'next1 curly'acc1 } else curly'next1 curly'acc1)) (\ !curly'acc1 -> curly'collect curly'acc1) curly'acc1 }; pairs :: Int -> [(Int, Int)];


   pairs n                     = case [] of { !curly'acc2 -> curly'for

                [1 .. n] (\i curly'next1 -> curly'var curly'acc2 (\ !curly'acc2 -> let { k = i * 10 } in curly'for [1 .. i] (\j curly'next2 -> curly'var curly'acc2 (\ !curly'acc2 -> if odd (i + j) then case
    curly'yield curly'acc2 (k, j) of { !curly'acc2 -> curly'next2 curly'acc2 } else curly'next2 curly'acc2)) curly'next1 curly'acc2)) (\ !curly'acc2 -> curly'collect curly'acc2) curly'acc2 }; spread :: [Int] -> [Int];



   spread xs =
(let {ys = case [] of { !curly'acc3 -> curly'for xs (\x curly'next1 -> curly'var curly'acc3 (\ !curly'acc3 ->
    if (x == 0) then curly'next1 curly'acc3 else case
    curly'yield curly'acc3 x of { !curly'acc3 ->
    if (even x ) then case
      curly'yield curly'acc3 (x * 10) of { !curly'acc3 -> case
      curly'yield curly'acc3 (x * 100) of { !curly'acc3 -> curly'next1 curly'acc3 } } else curly'next1 curly'acc3 })) (\ !curly'acc3 -> curly'collect curly'acc3) curly'acc3 } } in


  ys
); collatz :: Int -> [Int];


   collatz start = (case
          start of { !n -> curly'join (\
      steps -> curly'var n (\ !n ->



  steps ++ [n])) (\curly'k1 -> case [] of { !curly'acc4 -> curly'while (\curly'next2 -> curly'var curly'acc4 (\ !curly'acc4 -> curly'var n (\ !n -> if (n /= 1) then case curly'yield curly'acc4 n of { !curly'acc4 -> case curly'set n (if (even n) then div n 2 else 3 * n + 1) of { !n -> curly'next2 curly'acc4 n } } else curly'k1 (curly'collect curly'acc4) n))) curly'acc4 n }) }
); firstWords :: Int -> [String] -> [String];


   firstWords limit       ws = (case
              0 of { !count -> curly'join (\
      out -> curly'var count (\ !count ->





  out ++ [show count ])) (\curly'k1 -> case [] of { !curly'acc5 -> curly'for ws (\w curly'next2 -> curly'var count (\ !count -> curly'var curly'acc5 (\ !curly'acc5 -> if (null w) then curly'next2 count curly'acc5 else if (count == limit) then curly'k1 (curly'collect curly'acc5) count else case curly'set count (count + 1) of { !count -> case curly'yield curly'acc5 (map toUpper w) of { !curly'acc5 -> curly'next2 count curly'acc5 } }))) (\ !count !curly'acc5 -> curly'k1 (curly'collect curly'acc5) count) count curly'acc5 }) }
); digits :: String -> Either String [Int];


   digits s = (curly'join (\
      ds ->




  Right ds) (\curly'k1 -> case [] of { !curly'acc6 -> curly'for s (\c curly'next2 -> curly'var curly'acc6 (\ !curly'acc6 -> if (c == ' ') then curly'next2 curly'acc6 else if (not (isDigit c)) then Left ("not a digit: " ++ [c]) else case curly'yield curly'acc6 (fromEnum c - fromEnum '0') of { !curly'acc6 -> curly'next2 curly'acc6 })) (\ !curly'acc6 -> curly'k1 (curly'collect curly'acc6)) curly'acc6 })
); runs :: [Int] -> Int -> Either String ([Int], Int);


   runs xs         limit = (case
              0 of { !count -> curly'join (\
      out -> curly'var count (\ !count ->






  Right (out, count))) (\curly'k1 -> case [] of { !curly'acc7 -> curly'for xs (\x curly'next2 -> curly'var count (\ !count -> curly'var curly'acc7 (\ !curly'acc7 -> if (x < 0) then Left "negative" else if (count >= limit) then curly'k1 (curly'collect curly'acc7) count else case x of { !n -> curly'while (\curly'next4 -> curly'var curly'acc7 (\ !curly'acc7 -> curly'var n (\ !n -> if (n > 0) then case curly'yield curly'acc7 n of { !curly'acc7 -> case curly'set n (n - 1) of { !n -> curly'next4 curly'acc7 n } } else case curly'set count (count + 1) of { !count -> curly'next2 count curly'acc7 }))) curly'acc7 n }))) (\ !count !curly'acc7 -> curly'k1 (curly'collect curly'acc7) count) count curly'acc7 }) }
); triangle :: Int -> [[Int]];



   triangle n                = case [] of { !curly'acc8 -> curly'for [1 .. n] (\i curly'next1 -> curly'var curly'acc8 (\ !curly'acc8 -> case
          1 of { !j -> curly'join (\
      row -> case



  curly'yield curly'acc8 row of { !curly'acc8 -> curly'next1 curly'acc8 }) (\curly'k3 -> case [] of { !curly'acc9 -> curly'while (\curly'next4 -> curly'var curly'acc9 (\ !curly'acc9 -> curly'var j (\ !j -> if (j <= i) then case curly'yield curly'acc9 (i * j) of { !curly'acc9 -> case curly'set j (j + 1) of { !j -> curly'next4 curly'acc9 j } } else curly'k3 (curly'collect curly'acc9)))) curly'acc9 j }) })) (\ !curly'acc8 -> curly'collect curly'acc8) curly'acc8 }; total :: [Int] -> (Int, [Int], Int);



   total xs =
(let {s = sum (case [] of { !curly'acc10 -> curly'for xs (\x curly'next1 -> curly'var curly'acc10 (\ !curly'acc10 -> let { d = x * 2 } in case curly'yield curly'acc10 d of { !curly'acc10 -> curly'next1 curly'acc10 })) (\ !curly'acc10 -> curly'collect curly'acc10) curly'acc10 });
      l = [0] ++ case [] of { !curly'acc11 -> curly'for xs (\x curly'next1 -> curly'var curly'acc11 (\ !curly'acc11 -> if (x > 1) then case curly'yield curly'acc11 x of { !curly'acc11 -> curly'next1 curly'acc11 } else curly'next1 curly'acc11)) (\ !curly'acc11 -> curly'collect curly'acc11) curly'acc11 } } in
  (s, l, length (case [] of { !curly'acc12 -> curly'for xs (\x curly'next1 -> curly'var curly'acc12 (\ !curly'acc12 -> if (x > 2) then case curly'yield curly'acc12 () of { !curly'acc12 -> curly'next1 curly'acc12 } else curly'next1 curly'acc12)) (\ !curly'acc12 -> curly'collect curly'acc12) curly'acc12 }))
);


data Shape = Dot |Line Int | Box Int  Int; cells :: Shape -> [(Int, Int)];

   cells s                       = case  (s) of {
  Dot -> [(0, 0)];
  Line n  -> (case [] of { !curly'acc13 -> curly'for [0 .. n - 1] (\i curly'next1 -> curly'var curly'acc13 (\ !curly'acc13 -> case curly'yield curly'acc13 (i, 0) of { !curly'acc13 -> curly'next1 curly'acc13 })) (\ !curly'acc13 -> curly'collect curly'acc13) curly'acc13 });
  Box w  h  ->
  (let {all = case [] of { !curly'acc14 -> curly'for [0 .. h - 1] (\j curly'next1 -> curly'var curly'acc14 (\ !curly'acc14 -> curly'for
                    [0 .. w - 1] (\i curly'next3 -> curly'var curly'acc14 (\ !curly'acc14 -> case curly'yield curly'acc14 (i, j) of { !curly'acc14 -> curly'next3 curly'acc14 })) (\ !curly'acc14 -> curly'next1 curly'acc14) curly'acc14)) (\ !curly'acc14 -> curly'collect curly'acc14) curly'acc14 } } in

    all
  )
}; evens :: [Maybe Int] -> [String];


   evens ms =
(let {out = case [] of { !curly'acc15 -> curly'for ms (\m curly'next1 -> curly'var curly'acc15 (\ !curly'acc15 -> case
                  m of { Just n ->
    case  (mod n  3) of {
      0 -> case curly'yield curly'acc15 "fizz" of { !curly'acc15 -> curly'next1 curly'acc15 };
      1 -> case curly'yield curly'acc15 (show n) of { !curly'acc15 -> case curly'yield curly'acc15 "!" of { !curly'acc15 -> curly'next1 curly'acc15 } };
      _ -> curly'next1 curly'acc15
    }; _ -> curly'next1 curly'acc15 })) (\ !curly'acc15 -> curly'collect curly'acc15) curly'acc15 } } in

  out
); echo :: [String] -> IO [Int];


   echo names = do {
      lengths <-(case [] of { !curly'acc16 -> curly'for names (\name curly'next1 -> curly'var curly'acc16 (\ !curly'acc16 -> do {
    putStrLn("hello " ++ name); case
    curly'yield curly'acc16 (length name) of { !curly'acc16 -> curly'next1 curly'acc16 } })) (\ !curly'acc16 -> Curly.pure (curly'collect curly'acc16)) curly'acc16 }
   );
  pure lengths
}; readUntil :: Int -> [Int] -> IO ([Int], Int);


   readUntil stop       xs = (do {
      ref <-newIORef 0; case
             0 of { !seen -> curly'join (\
      taken -> curly'var seen (\ !seen -> do {






      r <-readIORef ref;
  pure (taken ++ [r], seen) })) (\curly'k1 -> case [] of { !curly'acc17 -> curly'for xs (\x curly'next2 -> curly'var curly'acc17 (\ !curly'acc17 -> curly'var seen (\ !seen -> case curly'set seen (seen + 1) of { !seen -> if (x == stop) then curly'k1 (curly'collect curly'acc17) seen else if (x < 0) then pure ([], -1) else do { modifyIORef ref (\r -> r + x); case curly'yield curly'acc17 x of { !curly'acc17 -> curly'next2 curly'acc17 seen } } }))) (\ !curly'acc17 !seen -> curly'k1 (curly'collect curly'acc17) seen) curly'acc17 seen }) } }
); labels :: [String] -> State Int [String];


   labels names = do {
      out <-(case [] of { !curly'acc18 -> curly'for names (\name curly'next1 -> curly'var curly'acc18 (\ !curly'acc18 -> do {
        n <-get;
    put(n + 1);
    if (null name ) then curly'next1 curly'acc18 else case
    curly'yield curly'acc18 (show n ++ ":" ++ name) of { !curly'acc18 -> curly'next1 curly'acc18 } })) (\ !curly'acc18 -> Curly.pure (curly'collect curly'acc18)) curly'acc18 }
   );
  pure out
}; halves :: [Int] -> Maybe [Int];


   halves xs = do {
      hs <-(case [] of { !curly'acc19 -> curly'for xs (\x curly'next1 -> curly'var curly'acc19 (\ !curly'acc19 -> do {
        h <-(if (even x ) then Just (div x 2) else Nothing); case
    curly'yield curly'acc19 h of { !curly'acc19 -> curly'next1 curly'acc19 } })) (\ !curly'acc19 -> Curly.pure (curly'collect curly'acc19)) curly'acc19 }
   );
  Just hs
}; yield :: Int -> IO ();


   yield x                 = putStrLn("yield " ++ show x); library :: [Int] -> IO [Int];

   library xs = do { curly'for
                xs (\x curly'next1 -> do { _ <- yield x; curly'next1 }) (Curly.pure ());
      out <-(case [] of { !curly'acc20 -> curly'for xs (\x curly'next1 -> curly'var curly'acc20 (\ !curly'acc20 -> do {
    yield  (x + 1); case
    curly'yield curly'acc20 (x + 2) of { !curly'acc20 -> curly'next1 curly'acc20 } })) (\ !curly'acc20 -> Curly.pure (curly'collect curly'acc20)) curly'acc20 }
   );
  pure out
}; nothing :: [Int] -> (Int, [Int]);


   nothing xs = (case case [] of { !curly'acc21 -> curly'for
                          xs (\x curly'next1 -> curly'var curly'acc21 (\ !curly'acc21 -> if (x > 100) then case curly'yield curly'acc21 x of { !curly'acc21 -> curly'next1 curly'acc21 } else curly'next1 curly'acc21)) (\ !curly'acc21 -> curly'collect curly'acc21) curly'acc21 } of { !acc -> case curly'set acc
        (length xs :    acc) of { !acc -> curly'join (\
     !more -> case curly'set more



         (0 :   more) of { !more ->
  (length more , more) }) (\curly'k1 -> case [] of { !curly'acc22 -> curly'for xs (\x curly'next2 -> curly'var curly'acc22 (\ !curly'acc22 -> if (x > 2) then (0, acc) else case curly'yield curly'acc22 x of { !curly'acc22 -> curly'next2 curly'acc22 })) (\ !curly'acc22 -> curly'k1 (curly'collect curly'acc22)) curly'acc22 }) } }
); forms :: [Int] -> [[Int]];


   forms xs                  = case [] of { !curly'acc23 -> curly'for xs (\x curly'next1 -> curly'var curly'acc23 (\ !curly'acc23 -> case
  curly'yield curly'acc23 [x] of { !curly'acc23 -> case
  curly'yield curly'acc23 (if (x > 1) then [x, x] else []) of { !curly'acc23 -> case
  curly'yield curly'acc23 (replicate 1 (-x)) of { !curly'acc23 -> case
  curly'yield curly'acc23 (if (x > 1) then [1] else [0]) of { !curly'acc23 -> case
  curly'yield curly'acc23 (case (x) of { 1 -> [11]; _ -> [] }) of { !curly'acc23 -> case
  curly'yield curly'acc23 (map (\y -> y + x) [x]) of { !curly'acc23 -> case
  curly'yield curly'acc23 (case [] of { !curly'acc24 -> curly'for [1 .. x] (\y curly'next3 -> curly'var curly'acc24 (\ !curly'acc24 -> case curly'yield curly'acc24 y of { !curly'acc24 -> curly'next3 curly'acc24 })) (\ !curly'acc24 -> curly'collect curly'acc24) curly'acc24 }) of { !curly'acc23 -> curly'next1 curly'acc23 } } } } } } })) (\ !curly'acc23 -> curly'collect curly'acc23) curly'acc23 }; firsts :: Int -> [Int];




   firsts x =
(let {ys = case [] of { !curly'acc25 -> curly'for [1 .. x] (\i curly'next1 -> curly'var curly'acc25 (\ !curly'acc25 -> case
                0 of { !steps -> curly'join (curly'var steps (\ !steps -> curly'join (curly'var steps (\ !steps ->









    case  (i) of {
      3 -> curly'next1 curly'acc25;
      _ -> case curly'set steps (steps * 2) of { !steps -> curly'join (case




    curly'yield curly'acc25 steps of { !curly'acc25 -> curly'next1 curly'acc25 }) (\curly'k3 -> curly'while (\curly'next4 -> if (steps > 100) then if (steps > 0) then curly'k3 else curly'next4 else curly'k3)) } })) (\curly'k3 -> if (i > 1) then case i of { !t -> case curly'set t (t + steps) of { !t -> case curly'set steps t of { !steps -> curly'k3 steps } } } else curly'k3 steps))) (\curly'k3 -> curly'for [1 .. 3] (\j curly'next4 -> curly'var steps (\ !steps -> if (j > i) then curly'k3 steps else case curly'set steps (steps + j) of { !steps -> curly'next4 steps })) (\ !steps -> curly'k3 steps) steps) })) (\ !curly'acc25 -> curly'collect curly'acc25) curly'acc25 } } in

  ys
); count :: Int -> Int;


   count x = (case
          0 of { !n -> curly'for
                [1 .. x] (\i curly'next1 -> curly'var n (\ !n -> curly'join (curly'join (curly'var n (\ !n -> case curly'set n








       (n + i) of { !n -> curly'next1 n })) (\curly'k3 -> if (i > 100) then case i of { !t -> case curly'set t (t + 1) of { !t -> case curly'set n t of { !n -> curly'k3 n } } } else curly'k3 n)) (\curly'k3 -> curly'for [1 .. 3 * i] (\j curly'next4 -> if (j == 2) then curly'k3 else curly'next4) (curly'k3)))) (\ !n ->

  n) n }
); noisy :: Int -> IO [Int];


   noisy x = (do {
      ys <-(case [] of { !curly'acc26 -> curly'for [1 .. x] (\i curly'next1 -> curly'var curly'acc26 (\ !curly'acc26 -> curly'join (do {



    print i; case
    curly'yield curly'acc26 i of { !curly'acc26 -> curly'next1 curly'acc26 } }) (\curly'k3 -> curly'for [1 .. 3 * i] (\j curly'next4 -> if (j == 2) then curly'k3 else curly'next4) (curly'k3)))) (\ !curly'acc26 -> Curly.pure (curly'collect curly'acc26)) curly'acc26 }
   ); curly'join



 (pure ys) (\curly'k1 -> curly'for [1 .. x] (\j curly'next2 -> if (j == 2) then curly'k1 else curly'next2) (curly'k1)) }
); firstNegative :: [Int] -> Either [Int] [Int];


   firstNegative xs = (curly'join (\
      seen ->









  Right seen) (\curly'k1 -> case [] of { !curly'acc27 -> curly'for xs (\x curly'next2 -> curly'var curly'acc27 (\ !curly'acc27 -> curly'join (curly'var curly'acc27 (\ !curly'acc27 -> if (x < 0) then case curly'yield curly'acc27 x of { !curly'acc27 -> curly'join (Left [x]) (\curly'k4 -> if (x < -100) then case curly'yield curly'acc27 x of { _ -> curly'k4 } else curly'k4) } else case curly'yield curly'acc27 x of { !curly'acc27 -> curly'next2 curly'acc27 })) (\curly'k4 -> if (x > 100) then case curly'yield curly'acc27 x of { !curly'acc27 -> curly'k4 curly'acc27 } else curly'k4 curly'acc27))) (\ !curly'acc27 -> curly'k1 (curly'collect curly'acc27)) curly'acc27 })
); main :: IO ();

    main           = do {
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
      ls <-echo ["ann", "bo"];
  print ls;
      r1 <-readUntil 3  [1, 2, 3, 4];
  print r1;
      r2 <-readUntil 3  [1, -2, 3];
  print r2;
  print(evalState(labels ["a", "", "b"])  1);
  print(halves [2, 4]);
  print(halves [2, 3]);
      o <-library [1, 2];
  print o;
  print(nothing [1, 2]);
  print(nothing [1, 2, 3]);
  print(forms [1, 2]);
  print (firsts 4 , count 3 );
curly'b1 <- noisy 2; print curly'b1;
  print (firstNegative [1, 200, 2] , firstNegative [1, -2, 3] , firstNegative [-200] )
}; curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r; curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's; {-# INLINE curly'for #-}; curly'join :: k -> (k -> r) -> r; curly'join curly'k curly'f = curly'f curly'k; {-# INLINE curly'join #-}; curly'while :: (r -> r) -> r; curly'while curly'f = let { curly'go = curly'f curly'go } in curly'go; {-# INLINE curly'while #-}; curly'set :: a -> a -> a; curly'set _ curly'x = curly'x; {-# INLINE curly'set #-}; curly'var :: a -> (a -> r) -> a -> r; curly'var _ curly'f = curly'f; {-# INLINE curly'var #-}; curly'yield :: [a] -> a -> [a]; curly'yield curly's curly'x = curly'x : curly's; {-# INLINE curly'yield #-}; curly'collect :: [a] -> [a]; curly'collect curly's = Curly.reverse curly's; {-# INLINE curly'collect #-}
}
