{-# LINE 1 "Statements.curly" #-}
{-# LANGUAGE ExplicitForAll, LexicalNegation, RecursiveDo #-}
module Main (main) where {

import Control.Monad (forM_, when, unless);
import Control.Monad.Fix (MonadFix);
import Data.IORef; counter :: IO Int;

   counter        = do{
      ref <- newIORef (0 ::Int);
  forM_ [1 .. 10] (do { \i ->
    modifyIORef' ref  (+ i)
  });
  forM_ [(1 ::Int), 2, 3](\i -> do {
    when(even i) (do {
      modifyIORef' ref  (+ 100)
    });
    unless(even i) (do { modifyIORef' ref (+ 1000)})
  });
  readIORef ref
};

-- | Consecutive declarations form one group and may refer to each other.
groups :: Int -> IO Int; groups n = do {
  let{a = b + 1;
      b = n * 2 };
  print a;
let { isEven :: Int -> Bool;
     isEven 0  = True;
     isEven k  = isOdd(k - 1);
     isOdd 0  = False;
     isOdd k  = isEven(k - 1) };
  print(isEven a);
  let{(q, r) = a `divMod` 3; total :: Int;
      total      = q + r };
  pure total
}; loop :: Int -> IO ();

   loop n           = do{
let {go i = do {
    if (i > n) then pure () else do {
      putStr(show i  ++ " ");
      go(i + 1)
    }
  } };
  go 1;
  putStrLn ""
}; knot :: forall m. MonadFix m => m [Int];

   knot                                  = mdo {
      xs <- pure(1 :  map (* 2) (take 4  xs));
  pure xs
}; recBlock :: IO [Int];

   recBlock          = do{
  rec {
        ys <- pure(1 :  map (+ 1) (take 3  ys))
  };
  pure ys
}; annotatedBind :: IO Int;

   annotatedBind        = do{
     (n::Int)<- pure 41;
  let { (Just m :: Maybe Int) = Just (n + 1) };
  pure m
}; main :: IO ();

   main       = do{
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
