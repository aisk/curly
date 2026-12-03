{-# LINE 1 "Control.curly" #-}
{-# LANGUAGE ExplicitForAll, LambdaCase, LexicalNegation, MultiWayIf, NamedFieldPuns, ParallelListComp, QualifiedDo, RecordWildCards, RecursiveDo, ViewPatterns #-}{-# COLUMN 1 #-}{-# LANGUAGE ParallelListComp, MonadComprehensions #-}



module Main (main) where {

import Control.Monad.Fix (MonadFix);
import qualified Data.Functor.Identity as I;
import qualified Indexed as M;

data P = P { px::Int, py::Int } deriving (Show);

   mw :: Int ->String;{-# COLUMN 4 #-}mw n               = if {
  | n < 0 -> "neg"
  |     Just k  <- lookup n  [(1, "one")] , let{l = length k }{-# COLUMN 62 #-}, l > 0 -> k
  | otherwise -> "other"
};

   lc :: Maybe Int -> Int;{-# COLUMN 4 #-}lc m                   = (\case { Just x  -> x; Nothing -> 0 }) m;

    cs::Int -> Int -> Int;{-# COLUMN 5 #-}cs                    = \cases {{-# COLUMN 35 #-}0  m  -> m;  n  m  | n > m -> n - m
                                                     | otherwise -> n + m };

   vp ::  [Int] ->Int;{-# COLUMN 4 #-}vp xs              = case  (xs) of {
  (length -> 0) -> 0;
  (sum -> s) | s > 10 -> s;
  (map (* 2)  -> (y :  _)) -> y;
  _ -> -1
};

   ps ::         Int ->          Int ->Int;{-# COLUMN 4 #-}ps (x ::Int)       (y ::Int)            = x + y;

   pun ::                P ->Int;{-# COLUMN 4 #-}pun P { px, py = q }          = px + q;
   wild ::        P ->Int;{-# COLUMN 4 #-}wild P { .. }          = px * py;
   mk ::  Int ->P;{-# COLUMN 4 #-}mk px          = ( let{py = px + 1 } in{-# COLUMN 40 #-}P { .. } );
   mk2 ::  Int ->   Int ->P;{-# COLUMN 4 #-}mk2 px       py          = P { px, py };
   up :: P ->   Int ->P;{-# COLUMN 4 #-}up p     px          =      p{ px };
   part ::            P ->Int;{-# COLUMN 4 #-}part P { px, .. }          = px + py;

   comp :: [Int];{-# COLUMN 4 #-}comp          = [x |     x <- [1 .. 3] |     _y <- "ab"];
   mcomp :: Maybe Int -> Maybe Int;{-# COLUMN 4 #-}mcomp m                          = [x + y |     x <- m,     y <- Just 1 , x > 0];



   knot :: IO [Int];{-# COLUMN 4 #-}knot              = mdo {
      xs <- pure(1 :  map (* 2) (take 3  xs));
  pure xs
};

   knot2 :: forall{-# COLUMN 10 #-}m.                   MonadFix m =>{-# COLUMN 16 #-}m [Int];{-# COLUMN 4 #-}knot2                              = do{
  rec {
        ys <- pure(1 :  zs);
        zs <- pure(take 2  ys)
  };
  pure ys
};

   knot3 :: IO Int;{-# COLUMN 4 #-}knot3        = do{
  rec { let{a = b + 1 }{-# COLUMN 22 #-};     b <- pure 1  };
  pure a
};



   qdo :: M.Ix Int;{-# COLUMN 4 #-}qdo              = M.do {
      x <- M.ret 1;
  M.ret ();
  let{y = x + 1 };
  M.ret y
};



   scc1 :: Int ->Int;{-# COLUMN 4 #-}scc1 x            = {-# SCC "f_body" #-} x + 1;
   scc2 :: Int ->Int;{-# COLUMN 4 #-}scc2 x            = {-# SCC g_body #-} (x * 2);
   scc3 :: Int ->Int;{-# COLUMN 4 #-}scc3 x            = 1 + {-# SCC "inner" #-} x;

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  putStrLn(mw(-1) ++ mw 1  ++ mw 5);
  print(lc(Just 2)  + cs 0  1  + cs 5  2  + cs 1  2);
  print(map vp  [[], [20], [1, 2], [0]]);
  print(ps 1  2  + pun(P 1  2)  + wild(P 3  4)  + part(P 5  6));
  print (mk 1 , mk2 1  2 , up(P 0  0)  9 , comp  );
  print (mcomp(Just 1) , mcomp(Just 0) , mcomp Nothing );
  knot   >>= print;
  knot2   >>= print;
  print(I.runIdentity knot2);
  knot3   >>= print;
  print(M.run qdo);
  print(scc1 1  + scc2 2  + scc3 3)
}
}
