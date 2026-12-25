{-# LINE 1 "Marks.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{ import qualified Data.Foldable as Curly; import qualified Data.List as Curly (reverse); import qualified Data.Monoid as Curly; import qualified Control.Applicative as Curly;


import Control.Concurrent.STM ( STM, TVar, atomically, newTVarIO, readTVar, writeTVar);
import Control.Monad ( forM_);
import Control.Monad.State ( State, StateT, evalState, evalStateT, get, lift, modify, put);
import Data.Char ( isDigit);
import Data.IORef ( IORef, newIORef, readIORef, writeIORef);
import qualified{-# COLUMN 8 #-}Data.Map as Map;
import Data.Maybe ( fromMaybe);


   say :: forall{-# COLUMN 8 #-}a.       String ->      a ->IO a;{-# COLUMN 4 #-}say    name          value = do {
  putStrLn("  run " ++ name);
  pure value
};


   pop :: forall{-# COLUMN 8 #-}a.        IORef [a] -> IO(Maybe a);{-# COLUMN 4 #-}pop    queue = do {
      xs <-readIORef queue;
  case  (xs) of {
    [] -> pure Nothing;
    (x :   more) -> do {
      writeIORef queue  more;
      pure(Just x)
    }
  }
};

   left :: forall{-# COLUMN 9 #-}a.        IORef [a] -> IO Int;{-# COLUMN 4 #-}left    queue                       = fmap length (readIORef queue);


type Files = Map.Map String  String;

   doesFileExist ::     Files ->     String ->IO Bool;{-# COLUMN 4 #-}doesFileExist files         path                    = pure(Map.member path  files);

   readFile' ::     Files ->     String ->IO String;{-# COLUMN 4 #-}readFile' files         path                      = pure(Map.findWithDefault ""  path  files);



data Config ={-# COLUMN 6 #-}Config               { log::String, level::Int } deriving stock ({-# COLUMN 22 #-}Show);

   readLine ::     IORef [String] -> IO String;{-# COLUMN 4 #-}readLine input                               = do {    curly'b1 <-pop input;{-# COLUMN 51 #-}pure(fromMaybe ""  curly'b1) };

   parse :: String ->IO Int;{-# COLUMN 4 #-}parse s                   = pure(length(words s));

   load ::    String ->IO Config;{-# COLUMN 4 #-}load path                      = pure Config { log = path ++ ".log", level = 2 };

   first ::     IORef [String] ->       Files ->IO (  );{-# COLUMN 4 #-}first input                   files = do {
   curly'b2 <-readLine input; curly'b3 <-{-# COLUMN 9 #-}parse curly'b2;{-# COLUMN 3 #-}print curly'b3;
      curly'b4 <-readLine input; let {{-# COLUMN 7 #-}n = length curly'b4          + 1 };

      cfg <-load "app";
curly'b5 <-{-# COLUMN 7 #-}doesFileExist files  cfg.log;{-# COLUMN 3 #-}if (curly'b5                      ) then do {{-# COLUMN 41 #-}putStrLn "exists"  } else Curly.pure ();
  print (n, cfg.level)
};



   field ::    String ->     String ->Either String  String;{-# COLUMN 4 #-}field name          line                                  =
  case  (lookup
    name
    [(k, drop 1  v ) |     w <- words line,      (k, v) <- [{-# COLUMN 59 #-}break (\{-# COLUMN 65 #-}c -> c == '=') w]]) of {

    Just v  -> Right v;
    Nothing -> Left("no field " ++ name ++ " in " ++ show line)
  };

   number :: String ->Either String  Int;{-# COLUMN 4 #-}number s                               =
  if (not(null s)  && all isDigit  s ) then{-# COLUMN 40 #-}Right(read s)  else Left("not a number: " ++ s);

   total ::    [String] ->      Int ->Either String  Int;{-# COLUMN 4 #-}total rows            limit = (case
            0 of {{-# COLUMN 6 #-}!sum -> curly'join (curly'var sum (\ !sum ->





  pure sum)) (\curly'k1 -> curly'for
{-# LINE 74 "Marks.curly" #-}
                rows (\{-# COLUMN 12 #-}l curly'next2 -> curly'var sum (\ !sum ->
    if (null l ) then     Left "empty line" else do {
            curly'b6 <-field "n"  l; curly'b7 <-{-# COLUMN 17 #-}number curly'b6; case curly'set sum ({-# COLUMN 11 #-}sum + curly'b7) of {{-# COLUMN 4 #-}!sum ->
    if (sum > limit) then curly'k1 sum else curly'next2 sum } })) (\ !sum -> curly'k1 sum) sum) }


);


type Handle = IORef [String];

   hIsEOF :: Handle ->IO Bool;{-# COLUMN 4 #-}hIsEOF h                    = fmap null (readIORef h);

   hGetLine :: Handle ->IO String;{-# COLUMN 4 #-}hGetLine h                      = readLine h;

   count :: Handle ->IO Int;{-# COLUMN 4 #-}count h = (case
          0 of {{-# COLUMN 6 #-}!n -> curly'while (\curly'next1 -> curly'var n (\ !n -> do {
  curly'b8 <-hIsEOF h; if{-# COLUMN 9 #-}(not curly'b8   ) then do { curly'b9 <-{-# COLUMN 44 #-}hGetLine h; case curly'set n ({-# COLUMN 33 #-}n + length curly'b9) of {{-# COLUMN 28 #-}!n -> curly'next1 n } } else
  pure n })) n }
);


   sizes ::     Files ->      [String] ->IO [Int];{-# COLUMN 4 #-}sizes files         paths = do {
      found <-(case [] of { !curly'acc1 -> curly'for{-# COLUMN 30 #-}paths (\{-# COLUMN 25 #-}p curly'next1 -> curly'var curly'acc1 (\ !curly'acc1 -> do { curly'b10 <-{-# COLUMN 37 #-}doesFileExist files  p; if{-# COLUMN 37 #-}curly'b10 then do {
           curly'b11 <-readFile' files  p; case{-# COLUMN 5 #-}curly'yield curly'acc1 ({-# COLUMN 11 #-}length(lines curly'b11)) of { !curly'acc1 -> curly'next1 curly'acc1 } } else curly'next1 curly'acc1 })) (\ !curly'acc1 ->
{-# LINE 97 "Marks.curly" #-}
               Curly.pure{-# COLUMN 16 #-}({-# COLUMN 16 #-}curly'collect{-# COLUMN 16 #-}curly'acc1)) curly'acc1 }

   );
  pure found
};




   minus :: Int ->  Int ->Int;{-# COLUMN 4 #-}minus a       b            = a - b;

    order ::{-# COLUMN 12 #-}IO (  );{-# COLUMN 5 #-}order           = do {
curly'b12 <-{-# COLUMN 11 #-}say "a"  1; curly'b13 <-say "c"  2; curly'b14 <-{-# COLUMN 26 #-}say "b" (curly'b13    * 10); curly'b15 <-{-# COLUMN 57 #-}say "d"  3; let {{-# COLUMN 7 #-}n = curly'b12    + curly'b14                    + curly'b15 };
  print (n ::Int);
curly'b16 <-{-# COLUMN 9 #-}say "x"  5; curly'b17 <-{-# COLUMN 31 #-}say "y"  1;{-# COLUMN 3 #-}print                (minus curly'b17{-# COLUMN 9 #-}curly'b16);
               curly'b18 <-say "log"  "l"; curly'b19 <-{-# COLUMN 54 #-}say "level"  7; let {{-# COLUMN 7 #-}cfg = Config { log = curly'b18       , level = curly'b19        } };
              curly'b20 <-say "update"  cfg.level;{-# COLUMN 3 #-}print      cfg {level = curly'b20                 + 1 };
  curly'b21 <-say "s1"  "one"; curly'b22 <-{-# COLUMN 40 #-}say "s2"  "two";{-# COLUMN 3 #-}putStrLn("" Curly.<>{-# COLUMN 15 #-}curly'b21 Curly.<>{-# COLUMN 32 #-}" and " Curly.<>{-# COLUMN 40 #-}curly'b22);
curly'b23 <-{-# COLUMN 10 #-}say "e1"  1; curly'b24 <-{-# COLUMN 28 #-}say "e3"  (3 ::Int);{-# COLUMN 3 #-}print [curly'b23    , 2, curly'b24            ];
curly'b25 <-{-# COLUMN 10 #-}say "t1"  'a'; curly'b26 <-{-# COLUMN 27 #-}say "t2"  True;{-# COLUMN 3 #-}print (curly'b25      , curly'b26       );
curly'b27 <-{-# COLUMN 10 #-}say "lo"  (1 ::Int); curly'b28 <-{-# COLUMN 35 #-}say "hi"  4;{-# COLUMN 3 #-}print [curly'b27             .. curly'b28    ];
curly'b29 <-{-# COLUMN 10 #-}say "typed"  3;curly'b30 <-say "negated"  4;{-# COLUMN 3 #-}print((curly'b29        ::Int) + -curly'b30);
curly'b31 <-{-# COLUMN 12 #-}load "srv";{-# COLUMN 3 #-}putStrLn (curly'b31 ).log;
curly'b32 <-{-# COLUMN 9 #-}say "function"(\(x::Int) -> x * 2);{-# COLUMN 3 #-}print(curly'b32                           21)
};




   classify :: Int ->IO String;{-# COLUMN 4 #-}classify n = (do {
curly'b33 <-{-# COLUMN 7 #-}say "negative" (n < 0);{-# COLUMN 3 #-}if (curly'b33              ) then{-# COLUMN 34 #-}pure "negative"
  else do { curly'b34 <-{-# COLUMN 12 #-}say "zero" (n == 0);{-# COLUMN 8 #-}if (curly'b34           ) then do {{-# COLUMN 36 #-}pure "zero"  }
  else do {{-# COLUMN 10 #-}pure "positive"  } } }
);

   branches ::     IORef [Int] ->   Bool ->IO (  );{-# COLUMN 4 #-}branches queue                c = (curly'join (do {

        curly'b35 <-pop queue; case () of { _ |{-# COLUMN 11 #-}Just n <- curly'b35,   n > 1 -> do {{-# COLUMN 43 #-}print(n * 100) }; _ -> do {{-# COLUMN 67 #-}putStrLn "small or none"  } } }) (\curly'k1 ->
{-# LINE 133 "Marks.curly" #-}
  if (c) then do { curly'b36 <-{-# COLUMN 16 #-}say "then"  (1 ::Int);{-# COLUMN 10 #-}print curly'b36; curly'k1 }    else do { curly'b37 <-{-# COLUMN 52 #-}say "else"  (2 ::Int);{-# COLUMN 46 #-}print curly'b37; curly'k1 })

);


   capped :: Int ->IO Int;{-# COLUMN 4 #-}capped n                = pure(min n  100);

   drain ::     IORef [Int] -> IO Int;{-# COLUMN 4 #-}drain queue = (do {
curly'b38 <-left queue; case{-# COLUMN 13 #-}curly'b38 of {{-# COLUMN 6 #-}!sum -> curly'join (curly'var sum (\ !sum ->





  pure sum)) (\curly'k1 -> curly'while (\curly'next2 -> curly'var sum (\ !sum -> do {
{-# LINE 143 "Marks.curly" #-}
      curly'b39 <-pop queue; case{-# COLUMN 19 #-}curly'b39 of {{-# COLUMN 9 #-}Just n ->
    if (n < 0) then do {curly'b40 <-left queue;{-# COLUMN 25 #-}pure(negate curly'b40) } else do {
curly'b41 <-{-# COLUMN 11 #-}capped(sum + n); case curly'set sum{-# COLUMN 11 #-}curly'b41 of {{-# COLUMN 4 #-}!sum -> curly'next2 sum } }; _ -> curly'k1 sum } })) sum) } }


);





   visible ::     Files ->     [[String]] ->IO [String];{-# COLUMN 4 #-}visible files         dirs = do {


   curly'b42 <-say "dirs"  dirs;
{-# LINE 155 "Marks.curly" #-}
      found <-
    (case [] of { !curly'acc2 -> curly'for
               curly'b42 (\{-# COLUMN 11 #-}d curly'next1 -> curly'var curly'acc2 (\ !curly'acc2 -> if
      not(null d) then do {
   curly'b43 <-say("a list of " ++ show(length d))  d; curly'for{-# COLUMN 16 #-}curly'b43 (\{-# COLUMN 11 #-}p curly'next2 -> curly'var curly'acc2 (\ !curly'acc2 -> do {
curly'b44 <-{-# COLUMN 7 #-}doesFileExist files  p; if{-# COLUMN 7 #-}curly'b44 then do {
     curly'b45 <-readFile' files  p; let {{-# COLUMN 11 #-}text = curly'b45 } in case

      curly'yield curly'acc2 ({-# COLUMN 13 #-}p ++ ":" ++ show(length text)) of { !curly'acc2 -> curly'next2 curly'acc2 } } else curly'next2 curly'acc2 })) curly'next1 curly'acc2 } else curly'next1 curly'acc2)) (\ !curly'acc2 ->
{-# LINE 156 "Marks.curly" #-}
     Curly.pure{-# COLUMN 6 #-}({-# COLUMN 6 #-}curly'collect{-# COLUMN 6 #-}curly'acc2)) curly'acc2 }







     );
  pure found
};



    lambdas ::{-# COLUMN 14 #-}IO (  );{-# COLUMN 5 #-}lambdas           = do {
 let {double   (x::Int) = do { curly'b46 <-{-# COLUMN 33 #-}say "double"  x;{-# COLUMN 28 #-}pure(curly'b46         * 2) };
      twice   (x::Int) = do {
curly'b47 <-double x; let {{-# COLUMN 9 #-}y = curly'b47  + 1 };
curly'b48 <-{-# COLUMN 10 #-}double y;{-# COLUMN 5 #-}pure(curly'b48  - 1)
  };
      pick = \case {
    Just k  -> do { curly'b49 <-{-# COLUMN 21 #-}say "just"  k;{-# COLUMN 16 #-}pure(curly'b49       + 1) };
    Nothing -> pure 0
  } };
curly'b50 <-{-# COLUMN 9 #-}twice 3;{-# COLUMN 3 #-}print curly'b50;
  forM_ [1, (2 ::Int)]  (\x -> do { curly'b51 <-{-# COLUMN 38 #-}say "item"  x;{-# COLUMN 32 #-}print(curly'b51       + 1) });
curly'b52 <-{-# COLUMN 10 #-}pick(Just (4 ::Int)); curly'b53 <-{-# COLUMN 34 #-}pick Nothing;{-# COLUMN 3 #-}print (curly'b52             , curly'b53     )
};



   describe ::     IORef [String] -> IO (  );{-# COLUMN 4 #-}describe input = (do {
curly'b54 <-{-# COLUMN 10 #-}readLine input;{-# COLUMN 3 #-}case  (curly'b54) of {
    "" -> putStrLn "nothing";
    "twice" -> do { curly'b55 <-{-# COLUMN 25 #-}readLine input; curly'b56 <-{-# COLUMN 45 #-}readLine input;{-# COLUMN 16 #-}putStrLn(curly'b55        ++ curly'b56) };
    other -> print(length other)
  } }
);

   step ::     IORef [Int] ->   Int ->IO Int;{-# COLUMN 4 #-}step queue                n                = case  (n) of {
  0 -> pure 0;
  _ -> do {   curly'b57 <-pop queue;{-# COLUMN 8 #-}pure(fromMaybe(-1) curly'b57    + n) }
};



    fresh ::{-# COLUMN 12 #-}State Int  Int;{-# COLUMN 5 #-}fresh                  = do {
      n <-get;
  put(n + 1);
  pure n
};

   label ::    String ->State Int  String;{-# COLUMN 4 #-}label name                              = do {  curly'b58 <-fresh;{-# COLUMN 46 #-}pure(name ++ show curly'b58) };

    labels ::{-# COLUMN 13 #-}State Int  [String];{-# COLUMN 5 #-}labels                       = do {
  curly'b59 <-label "a"; curly'b60 <-{-# COLUMN 28 #-}label "b"; let {{-# COLUMN 7 #-}pair = (curly'b59  , curly'b60  ) };
      more <-(case [] of { !curly'acc3 -> curly'for{-# COLUMN 29 #-}["x", "y"] (\{-# COLUMN 24 #-}n curly'next1 -> curly'var curly'acc3 (\ !curly'acc3 -> do { curly'b61 <-{-# COLUMN 49 #-}label n; case{-# COLUMN 43 #-}curly'yield curly'acc3{-# COLUMN 49 #-}curly'b61 of { !curly'acc3 -> curly'next1 curly'acc3 } })) (\ !curly'acc3 ->{-# COLUMN 15 #-}Curly.pure{-# COLUMN 15 #-}({-# COLUMN 15 #-}curly'collect{-# COLUMN 15 #-}curly'acc3)) curly'acc3 }                    );
                                   curly'b62 <-get;{-# COLUMN 3 #-}pure([fst pair , snd pair ] ++ more ++ [show curly'b62{-# COLUMN 53 #-}])
};

   counted ::     IORef [Int] -> StateT Int  IO  Int;{-# COLUMN 4 #-}counted queue = (curly'join





 (get) (\curly'k1 -> curly'while (\curly'next2 -> do {
{-# LINE 217 "Marks.curly" #-}
curly'b63 <-{-# COLUMN 10 #-}lift(left queue); if{-# COLUMN 9 #-}(curly'b63          > 0) then do {
      curly'b64 <-lift(pop queue); case{-# COLUMN 19 #-}curly'b64 of {{-# COLUMN 9 #-}Just n -> do {
    modify (\{-# COLUMN 12 #-}c -> c + 1);
    if (n == 0) then do {curly'b65 <-get;{-# COLUMN 26 #-}pure(negate curly'b65) } else curly'next2 }; _ -> curly'k1 } } else curly'k1 }))


);

   transfer ::    TVar Int ->    TVar Int ->        Int ->STM Bool;{-# COLUMN 4 #-}transfer from             to             amount = (do {
curly'b66 <-{-# COLUMN 7 #-}readTVar from;{-# COLUMN 3 #-}if (curly'b66       < amount) then     pure False else do {
      curly'b67 <-readTVar from;{-# COLUMN 3 #-}writeTVar from (curly'b67       - amount);
    curly'b68 <-readTVar to;{-# COLUMN 3 #-}writeTVar to (curly'b68     + amount);
  pure True } }
);

   sumOf ::     [(String, Int)] ->     [String] ->Maybe Int;{-# COLUMN 4 #-}sumOf table                   keys = (case
            0 of {{-# COLUMN 6 #-}!acc -> curly'join (curly'var acc (\ !acc ->





  Just acc)) (\curly'k1 -> curly'for
{-# LINE 234 "Marks.curly" #-}
                keys (\{-# COLUMN 12 #-}k curly'next2 -> curly'var acc (\ !acc ->
    if (k == "stop") then curly'k1 acc else
    if (k == "skip") then curly'next2 acc else do {
    curly'b69 <-lookup k  table; case curly'set acc ({-# COLUMN 11 #-}acc + curly'b69) of {{-# COLUMN 4 #-}!acc -> curly'next2 acc } })) (\ !acc -> curly'k1 acc) acc) }


);



infixr 2 ??;
   (??) :: forall{-# COLUMN 9 #-}a.    Maybe a ->   a ->a;{-# COLUMN 4 #-}(??)    m            d        = fromMaybe d  m;

infixl 9 ?.;
   (?.) :: forall{-# COLUMN 9 #-}a  b.    Maybe a ->  (a -> b) ->{-# COLUMN 40 #-}Maybe b;{-# COLUMN 4 #-}(?.)       m            f                    = fmap f  m;

   operators ::     IORef [Int] -> IO (  );{-# COLUMN 4 #-}operators queue = do {
curly'b70 <-{-# COLUMN 9 #-}pop queue;{-# COLUMN 3 #-}print(curly'b70   ?? 0);
curly'b71 <-{-# COLUMN 9 #-}pop queue;{-# COLUMN 3 #-}print(curly'b71   ?? 0);
 let {cfg = Just Config { log = "l", level = 3 } };
  print((cfg ?. level) ?? 0);
  print(Just (5 ::Int)  ?. Just)
};



   divide :: Int ->  Int ->IO (Int, Int);{-# COLUMN 4 #-}divide a       b                       = pure(divMod a  b);

    parts ::{-# COLUMN 12 #-}IO (  );{-# COLUMN 5 #-}parts           = do {
      (q, r) <-divide 17  5;

     (whole::Int)<-say "whole" (q * 5 + r);

      !strict <-say "strict" (whole + 1);
  print (q, r, whole, strict)
};

    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = do {
 let {files = Map.fromList [("app.log", "one\ntwo\n"), ("b.txt", "x\ny\nz\n"), ("c.txt", "")] };
  putStrLn "1";
      input <-newIORef ["two words", "four", "left over"];
  first input  files;
  putStrLn "2";
  print(total ["n=1", "m=7 n=2"]  10);
  print(total ["n=1", "", "n=2"]  10);
  print(total ["n=1", "m=2"]  10);
  print(total ["n=x"]  10);
  print(total ["n=5", "n=6", "n=7"]  10);
  putStrLn "3";
curly'b72 <-{-# COLUMN 9 #-}count input;{-# COLUMN 3 #-}print curly'b72;
curly'b73 <-{-# COLUMN 9 #-}count input;{-# COLUMN 3 #-}print curly'b73;
  putStrLn "4";
curly'b74 <-{-# COLUMN 9 #-}sizes files  ["a.txt", "b.txt", "app.log", "c.txt"];{-# COLUMN 3 #-}print curly'b74;
  putStrLn "5";
  order;
  putStrLn "6";
curly'b75 <-{-# COLUMN 12 #-}classify(-1);{-# COLUMN 3 #-}putStrLn curly'b75;
curly'b76 <-{-# COLUMN 12 #-}classify 5;{-# COLUMN 3 #-}putStrLn curly'b76;
      queue <-newIORef [7, 1];
  branches queue  True;
  branches queue  False;
  branches queue  False;
  putStrLn "7";
  curly'b77 <-newIORef [1, 2, 3]; curly'b78 <-{-# COLUMN 9 #-}drain curly'b77;{-# COLUMN 3 #-}print curly'b78;
  curly'b79 <-newIORef [50, 60, 70]; curly'b80 <-{-# COLUMN 9 #-}drain curly'b79;{-# COLUMN 3 #-}print curly'b80;
  curly'b81 <-newIORef [5, -1, 7, 8]; curly'b82 <-{-# COLUMN 9 #-}drain curly'b81;{-# COLUMN 3 #-}print curly'b82;
  putStrLn "8";
curly'b83 <-{-# COLUMN 9 #-}visible files  [["b.txt", "none"], [], ["c.txt"]];{-# COLUMN 3 #-}print curly'b83;
  putStrLn "9";
  lambdas;
  putStrLn "10";
      said <-newIORef ["", "twice", "a", "b", "word"];
  describe said;
  describe said;
  describe said;
      numbers <-newIORef [10];
curly'b84 <-{-# COLUMN 10 #-}step numbers  0; curly'b85 <-{-# COLUMN 29 #-}step numbers  1; curly'b86 <-{-# COLUMN 48 #-}step numbers  2;{-# COLUMN 3 #-}print (curly'b84        , curly'b85        , curly'b86        );
  putStrLn "11";
  print(evalState labels  0);
               curly'b87 <-newIORef [3, 4]; curly'b88 <-{-# COLUMN 9 #-}evalStateT(counted curly'b87)          0;{-# COLUMN 3 #-}print curly'b88;
               curly'b89 <-newIORef [3, 0, 9]; curly'b90 <-{-# COLUMN 9 #-}evalStateT(counted curly'b89)             0;{-# COLUMN 3 #-}print curly'b90;
      a <-newTVarIO 10;
      b <-newTVarIO 0;
curly'b91 <-{-# COLUMN 9 #-}atomically(transfer a  b  7);{-# COLUMN 3 #-}print curly'b91;
curly'b92 <-{-# COLUMN 9 #-}atomically(transfer a  b  7);{-# COLUMN 3 #-}print curly'b92;
curly'b93 <-{-# COLUMN 10 #-}atomically(readTVar a); curly'b94 <-{-# COLUMN 36 #-}atomically(readTVar b);{-# COLUMN 3 #-}print (curly'b93               , curly'b94               );
  print(sumOf [("a", 1), ("b", 2)]  ["a", "skip", "b", "stop", "zzz"]);
  print(sumOf [("a", 1), ("b", 2)]  ["a", "c", "b"]);
  putStrLn "12";
curly'b95 <-newIORef [9];{-# COLUMN 3 #-}operators curly'b95;
  putStrLn "13";
  parts
}; curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r; curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's; {-# INLINE curly'for #-}; curly'join :: k -> (k -> r) -> r; curly'join curly'k curly'f = curly'f curly'k; {-# INLINE curly'join #-}; curly'while :: (r -> r) -> r; curly'while curly'f = let { curly'go = curly'f curly'go } in curly'go; {-# INLINE curly'while #-}; curly'set :: a -> a -> a; curly'set _ curly'x = curly'x; {-# INLINE curly'set #-}; curly'var :: a -> (a -> r) -> a -> r; curly'var _ curly'f = curly'f; {-# INLINE curly'var #-}; curly'yield :: [a] -> a -> [a]; curly'yield curly's curly'x = curly'x : curly's; {-# INLINE curly'yield #-}; curly'collect :: [a] -> [a]; curly'collect curly's = Curly.reverse curly's; {-# INLINE curly'collect #-}
}
