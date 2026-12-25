{-# LINE 1 "Statements.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}
module Main (Main.main) where {

import Control.Monad ( forM_, when, unless);
import Data.IORef; counter :: IO Int;

    counter          = do {
      ref <-newIORef (0 ::Int);
  forM_ [1 .. 10]  (\i -> do {
    modifyIORef' ref(\n -> n + i)
  });
  forM_ [(1 ::Int), 2, 3](\i -> do {
    when(even i) (do {
      modifyIORef' ref(\n -> n + 100)
    });
    unless(even i) (do { modifyIORef' ref (\n -> n + 1000) })
  });
  readIORef ref
};

-- | Consecutive declarations form one group, and its functions may refer to each other.
groups :: Int -> IO Int; groups n = do {
 let {b = n * 2;
      a = b + 1 };
  print a; let { isEven :: Int -> Bool;
     isEven k             = if (k == 0) then True else isOdd (k - 1); isOdd :: Int -> Bool;
     isOdd k             = if (k == 0) then False else isEven (k - 1) };
  print(isEven a);
 let {(q, r) = divMod a  3; total :: Int;
      total      = q + r };
  pure total
}; loop :: Int -> IO ();

   loop n = do {
let {go i = do {
    if (i > n) then pure () else do {
      putStr(show i  ++ " ");
      go(i + 1)
    }
  } };
  go 1;
  putStrLn ""
}; binds :: IO Int;

    binds          = do {
     (n::Int)<-pure 41;
      (a, _) <-pure (n, 'x');
let { (Just m::Maybe Int) = Just(a + 1) };
  pure m
}; withValue :: forall a. Int -> (Int -> Int -> IO a) -> IO a;

   withValue    x       k                              = k x (x + 1); main :: IO ();

    main           = do {
      c <-counter;
  print c;
      g <-groups 4;
  print g;
  loop 5;
      b <-binds;
  print b;
  withValue 1   (\x  y -> do {
    print x;
    print y
  });
 let {result =
  (let {x = 20;
        y = 22 } in
    x + y
  ) };
  print (result ::Int)
}
}
