{-# LINE 1 "Statements.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}
module Main (Main.main) where {

import Control.Monad ( forM_, when, unless);
import Data.IORef;

    counter ::{-# COLUMN 14 #-}IO Int;{-# COLUMN 5 #-}counter          = do {
      ref <-newIORef (0 ::Int);
  forM_ [1 .. 10]  (\i -> do {
    modifyIORef' ref(\n -> n + i)
  });
  forM_ [(1 ::Int), 2, 3](\i -> do {
    when(even i) (do {
      modifyIORef' ref(\n -> n + 100)
    });
    unless(even i) (do {{-# COLUMN 23 #-}modifyIORef' ref(\n -> n + 1000) })
  });
  readIORef ref
};

-- | Consecutive declarations form one group, and its functions may refer to each other.
   groups :: Int ->IO Int;{-# COLUMN 4 #-}groups n = do {
 let {b = n * 2;
      a = b + 1 };
  print a;
let {isEven :: Int ->Bool;{-# COLUMN 6 #-}isEven k             = if (k == 0) then{-# COLUMN 41 #-}True else isOdd(k - 1);
     isOdd :: Int ->Bool;{-# COLUMN 6 #-}isOdd k             = if (k == 0) then{-# COLUMN 40 #-}False else isEven(k - 1) };
  print(isEven a);
 let {(q, r) = divMod a  3;
      total ::{-# COLUMN 14 #-}Int;{-# COLUMN 7 #-}total      = q + r };
  pure total
};

   loop :: Int ->IO (  );{-# COLUMN 4 #-}loop n = do {
let {go i = do {
    if (i > n) then{-# COLUMN 16 #-}pure (  )  else do {
      putStr(show i  ++ " ");
      go(i + 1)
    }
  } };
  go 1;
  putStrLn ""
};

    binds ::{-# COLUMN 12 #-}IO Int;{-# COLUMN 5 #-}binds          = do {
     (n::Int)<-pure 41;
      (a, _) <-pure (n, 'x');
let { ({-# COLUMN 7 #-}Just m ::Maybe Int) = Just(a + 1) };
  pure m
};

   withValue :: forall{-# COLUMN 14 #-}a.    Int ->  (Int ->{-# COLUMN 34 #-}Int  -> IO a) ->IO a;{-# COLUMN 4 #-}withValue    x       k                              = k x (x + 1);

    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = do {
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
