{-# LINE 1 "Leaves.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{ import qualified Data.Foldable as Curly; import qualified Data.List as Curly (reverse); import qualified Control.Applicative as Curly;

import Control.Exception ( ErrorCall(..), catch, throwIO);
import Data.Char ( isDigit);



   untilZero ::  [Int] ->[Int];{-# COLUMN 4 #-}untilZero xs =
(let {ys = case [] of { !curly'acc1 -> curly'for{-# COLUMN 26 #-}xs (\{-# COLUMN 21 #-}x curly'next1 -> curly'var curly'acc1 (\ !curly'acc1 ->
    case  (compare x  0) of {
      GT -> case{-# COLUMN 15 #-}curly'yield curly'acc1{-# COLUMN 21 #-}x of { !curly'acc1 -> case






    curly'yield curly'acc1 ({-# COLUMN 11 #-}x * 10) of { !curly'acc1 -> curly'next1 curly'acc1 } };
{-# LINE 12 "Leaves.curly" #-}
      LT -> curly'next1 curly'acc1;
      EQ -> case
        curly'yield curly'acc1{-# COLUMN 15 #-}0 of { !curly'acc1 ->
        curly'collect{-# COLUMN 9 #-}curly'acc1 }

    })) (\ !curly'acc1 ->
{-# LINE 9 "Leaves.curly" #-}
           curly'collect{-# COLUMN 12 #-}curly'acc1) curly'acc1 } } in










  ys
);



   positives ::  [Int] ->Int;{-# COLUMN 4 #-}positives xs = (case
              0 of {{-# COLUMN 6 #-}!total -> curly'join (curly'var total (\ !total ->








  total)) (\curly'k1 -> curly'for
{-# LINE 27 "Leaves.curly" #-}
                xs (\{-# COLUMN 12 #-}x curly'next2 -> curly'var total (\ !total -> curly'join (\
        v -> case curly'set total




           (total + v) of {{-# COLUMN 4 #-}!total -> curly'next2 total }) (\curly'k4 ->
{-# LINE 28 "Leaves.curly" #-}
            case  (compare x  0) of {
      LT -> curly'next2 total;
      EQ -> curly'k1 total;
      GT -> curly'k4 ({-# COLUMN 13 #-}x * 2)
    }))) (\ !total -> curly'k1 total) total) }



);


   numbers ::  [String] ->[(String, String)];{-# COLUMN 4 #-}numbers ws =
(let {ps = case [] of { !curly'acc2 -> curly'for{-# COLUMN 26 #-}ws (\{-# COLUMN 21 #-}w curly'next1 -> curly'var curly'acc2 (\ !curly'acc2 ->
    if (null w ) then{-# COLUMN 20 #-}curly'collect{-# COLUMN 20 #-}curly'acc2 else
   let {(digits, rest) = break (\{-# COLUMN 32 #-}c -> not(isDigit c))  w } in case
    curly'yield curly'acc2{-# COLUMN 11 #-}(digits, rest) of { !curly'acc2 -> curly'next1 curly'acc2 })) (\ !curly'acc2 ->
{-# LINE 40 "Leaves.curly" #-}
           curly'collect{-# COLUMN 12 #-}curly'acc2) curly'acc2 } } in




  ps ++ map (\{-# COLUMN 13 #-}w -> uncurry break  (\({-# COLUMN 35 #-}c::Char) -> c == '-', w)) (take 1  ws)
);



   checked :: Int ->IO Int;{-# COLUMN 4 #-}checked n =
 (if (n > 9) then     pure(-1)   else do {{-# COLUMN 39 #-}if (n < 0) then do {{-# COLUMN 52 #-}throwIO(ErrorCall "negative")  } else Curly.pure ();
  if (n == 0) then     pure 0    else do { _ <-{-# COLUMN 41 #-}throwIO(ErrorCall("positive: " ++ show n)); do {
  putStrLn "not reached";
  pure 1 } } }
);


   sorted :: Int ->IO String;{-# COLUMN 4 #-}sorted n = (curly'join (do {






  putStrLn "  behind the match";
  pure "many" }) (\curly'k1 ->
{-# LINE 59 "Leaves.curly" #-}
  case  (n) of {
    0 ->          pure "zero";
    1 -> do { _ <-{-# COLUMN 12 #-}ioError(userError "one"); curly'k1 };
    2 -> do { _ <-{-# COLUMN 12 #-}fail "two"; curly'k1 };
    _ -> do {{-# COLUMN 12 #-}putStrLn("  other: " ++ show n); curly'k1 }
  })


);


   each ::  [Int] ->IO (  );{-# COLUMN 4 #-}each xs = do { curly'for
                xs (\{-# COLUMN 12 #-}x curly'next1 ->
    if (x > 2) then{-# COLUMN 18 #-}Curly.pure{-# COLUMN 18 #-}() else do { _ <-
    putStrLn("  turn " ++ show x); curly'next1 })
 (Curly.pure{-# COLUMN 3 #-}())
};


   countdown :: Int ->IO (  );{-# COLUMN 4 #-}countdown n = (case
          n of {{-# COLUMN 6 #-}!k -> curly'while (\curly'next1 -> curly'var k (\ !k -> if
        (k > 0) then
    if (k == 2) then     putStrLn "  two left" else case curly'set k
       (k - 1) of {{-# COLUMN 4 #-}!k -> curly'next1 k } else
  Curly.pure{-# COLUMN 3 #-}())) k }
);

   caught :: forall{-# COLUMN 11 #-}a.      IO a ->      (a -> String) ->{-# COLUMN 47 #-}IO String;{-# COLUMN 4 #-}caught    act         shown                           =
  catch(fmap shown  act)(\(e::ErrorCall) -> pure("error: " ++ show e));

    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = do {
  putStrLn("1: " ++ show(untilZero [3, -1, 4, 0, 5]));
  putStrLn("2: " ++ show (positives [1, -2, 3, 0, 100] , positives [] ));
  putStrLn("3: " ++ show(numbers ["12ab", "x-y", "", "34"]));
      a <-caught(checked 10)  show;
      b <-caught(checked(-1)) show;
      c <-caught(checked 0)  show;
      d <-caught(checked 5)  show;
  putStrLn("4: " ++ show [a, b, c, d]);
  putStrLn "5:";
      e <-sorted 0;
      f <-catch(sorted 1)(\(err::IOError) -> pure("caught " ++ show err));
      g <-catch(sorted 2)(\(err::IOError) -> pure("caught " ++ show err));
      h <-sorted 3;
  putStrLn("  " ++ show [e, f, g, h]);
  putStrLn "6:";
  each [1, 2, 3, 4];
  putStrLn "7:";
  countdown 4;
  countdown 1
}; curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r; curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's; {-# INLINE curly'for #-}; curly'join :: k -> (k -> r) -> r; curly'join curly'k curly'f = curly'f curly'k; {-# INLINE curly'join #-}; curly'while :: (r -> r) -> r; curly'while curly'f = let { curly'go = curly'f curly'go } in curly'go; {-# INLINE curly'while #-}; curly'set :: a -> a -> a; curly'set _ curly'x = curly'x; {-# INLINE curly'set #-}; curly'var :: a -> (a -> r) -> a -> r; curly'var _ curly'f = curly'f; {-# INLINE curly'var #-}; curly'yield :: [a] -> a -> [a]; curly'yield curly's curly'x = curly'x : curly's; {-# INLINE curly'yield #-}; curly'collect :: [a] -> [a]; curly'collect curly's = Curly.reverse curly's; {-# INLINE curly'collect #-}
}
