{-# LINE 1 "Statements.curly" #-}
{-# LANGUAGE ExplicitForAll, LexicalNegation, RecursiveDo #-}
module Main (main) where {

import Control.Monad (forM_, when, unless);
import Control.Monad.Fix (MonadFix);
import Data.IORef;

   counter :: IO Int;{-# COLUMN 4 #-}counter        = do{
      ref <- newIORef (0 ::Int);
  forM_ [1 .. 10] (do { \{-# COLUMN 22 #-}i ->
    modifyIORef' ref  (+ i)
  });
  forM_ [(1 ::Int), 2, 3](\i -> do {
    when(even i) (do {
      modifyIORef' ref  (+ 100)
    });
    unless(even i) (do {{-# COLUMN 23 #-}modifyIORef' ref  (+ 1000)  })
  });
  readIORef ref
};

-- | Consecutive declarations form one group and may refer to each other.
   groups :: Int ->IO Int;{-# COLUMN 4 #-}groups n            = do{
  let{a = b + 1;
      b = n * 2 };
  print a;
let {{-# COLUMN 3 #-}isEven ::Int -> Bool;
     isEven 0  = True;
     isEven k  = isOdd(k - 1);
     isOdd 0  = False;
     isOdd k  = isEven(k - 1) };
  print(isEven a);
  let{(q, r) = a `divMod` 3;
      total::Int;{-# COLUMN 7 #-}total      = q + r };
  pure total
};

   loop :: Int ->IO ();{-# COLUMN 4 #-}loop n           = do{
let {go i = do {
    if (i > n) then{-# COLUMN 16 #-}pure ()  else do {
      putStr(show i  ++ " ");
      go(i + 1)
    }
  } };
  go 1;
  putStrLn ""
};

   knot :: forall{-# COLUMN 9 #-}m.                   MonadFix m =>{-# COLUMN 15 #-}m [Int];{-# COLUMN 4 #-}knot                                  = mdo {
      xs <- pure(1 :  map (* 2) (take 4  xs));
  pure xs
};

   recBlock :: IO [Int];{-# COLUMN 4 #-}recBlock          = do{
  rec {
        ys <- pure(1 :  map (+ 1) (take 3  ys))
  };
  pure ys
};

   annotatedBind :: IO Int;{-# COLUMN 4 #-}annotatedBind        = do{
     (n::Int)<- pure 41;
  let { ({-# COLUMN 7 #-}Just m  ::Maybe Int) = Just(n + 1) };
  pure m
};

   main :: IO ();{-# COLUMN 4 #-}main       = do{
      c <- counter;
  print c;
      g <- groups 4;
  print g;
  loop 5;
      k <- knot;
  print k;
      r <- recBlock;
  print r;
      a <- annotatedBind;
  print a;
  let{result = (
    let{x = 20;
        y = 22 } in
    x + y
  ) };
  print (result ::Int)
}
}
