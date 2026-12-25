{-# LINE 1 "Variables.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}module Main (Main.Op(..), Main.capture, Main.y, Main.run, Main.grid, Main.firstPair, Main.Scorer(..), Main.letElse, Main.down, Main.main) where { import qualified Data.Foldable as Curly; import qualified Control.Applicative as Curly;

import Control.Monad ( forM_, when);

data Op = Add Int | Mul Int | Stop; capture :: Int -> Bool -> Int;


   capture x       c = (curly'join




(let {z = y } in
  z + 1) (\curly'k1 -> if (c) then let { y = x * 2 } in if (y > 10) then y else curly'k1 else curly'k1)
); y :: Int;

    y      = 100; run :: [Op] -> (Int, Int);

   run ops = (case
            1 of { !acc -> case
              0 of { !steps -> curly'join (curly'var acc (\ !acc -> curly'var steps (\ !steps ->











  (acc, steps)))) (\curly'k1 -> curly'for ops (\op curly'next2 -> curly'var acc (\ !acc -> curly'var steps (\ !steps -> case curly'set steps (steps + 1) of { !steps -> curly'join (\next -> curly'var acc (\ !acc -> curly'var steps (\ !steps -> case curly'set acc next of { !acc -> curly'next2 acc steps }))) (\curly'k4 -> case (op) of { Add n -> curly'k4 (acc + n) acc steps; Mul 0 -> case curly'set acc 0 of { !acc -> curly'k1 acc steps }; Mul n | n > 100 -> curly'next2 acc steps | otherwise -> case curly'set steps (steps + 10) of { !steps -> curly'k4 (acc * n) acc steps }; Stop -> (acc, -steps) }) }))) (\ !acc !steps -> curly'k1 acc steps) acc steps) } }
); grid :: Int -> [(Int, Int)];

   grid n = (case
              [] of { !found -> curly'for
                [1..n] (\i curly'next1 -> curly'var found (\ !found -> curly'for
                  [1..n] (\j curly'next3 -> curly'var found (\ !found ->
      if (j > i) then curly'next1 found else
      if (i * j == 6) then case curly'set found ((i, j) : found) of { !found -> curly'next3 found } else
      if (i + j > 9) then     found else curly'next3 found)) (\ !found -> curly'next1 found) found)) (\ !found ->


  found) found }
); firstPair :: [Maybe Int] -> IO Int;

   firstPair xs = (curly'for
                [0..3] (\i curly'next1 -> curly'join (\curly'v3 -> do {
        Just v <- Curly.pure curly'v3; do {
    putStrLn("v " ++ show v);
    if (v > 1) then     pure v else curly'next1 } }) (\curly'k3 -> if (i > 2) then pure 0 else do { curly'v3 <- pure (xs !! i); curly'k3 (curly'v3) }))

 (pure(-1))
);

class Scorer a where { score :: a -> Int };
instance Scorer [b] where {
     score xs = (case
            0 of { !n -> curly'for
                  xs (\_ curly'next1 -> curly'var n (\ !n -> case curly'set n (n + 1) of { !n -> curly'next1 n })) (\ !n ->
    n) n }
  )
}; letElse :: Maybe (Int, Int) -> String;

   letElse m = (case
                     m of { Just (a, b) -> case


          show a of { !s -> curly'join (curly'var s (\ !s ->

  s)) (\curly'k1 -> if (a > b) then case curly'set s ("gt " ++ s) of { !s -> curly'k1 s } else if (a < b) then case curly'set s ("lt " ++ s) of { !s -> curly'k1 s } else curly'k1 s) }; _ -> "none" }
); down :: Int -> IO ();

   down n = (case
          n of { !i -> curly'join





 (putStrLn "lift off") (\curly'k1 -> curly'while (\curly'next2 -> curly'var i (\ !i -> if (i <= 0) then curly'k1 else do { putStr (show i ++ " "); case curly'set i (i - 1) of { !i -> curly'next2 i } })) i) }
); main :: IO ();

    main           = (do {
  print (capture 3  True , capture 6  True , capture 6  False );
  print(run [Add 2 , Mul 3 ]);
  print(run [Add 2 , Mul 101 , Add 1 , Stop, Add 5 ]);
  print(run [Add 2 , Mul 0 , Add 1 ]);
  print(grid 6);
      r <-firstPair [Just 0 , Just 5 ];
  print r;
  print(score "abcd");
  putStrLn(letElse Nothing);
  putStrLn(letElse(Just (2, 1)));
  putStrLn(letElse(Just (1, 2)));
  down 3;
  forM_ [1, 2, 3]  (\x ->
   (if (x == 2) then     pure () else
    print x
  ));
  when(r > 3) (do { putStrLn "big" }); case
              0 of { !total -> curly'for
                [1, 2, 3] (\x curly'next1 -> curly'var total (\ !total -> let { k = x * x } in if odd k then do {
    print k; case curly'set total
           (total + k) of { !total -> curly'next1 total } } else curly'next1 total)) (\ !total ->

  print total) total } }
); curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r; curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's; {-# INLINE curly'for #-}; curly'join :: k -> (k -> r) -> r; curly'join curly'k curly'f = curly'f curly'k; {-# INLINE curly'join #-}; curly'while :: (r -> r) -> r; curly'while curly'f = let { curly'go = curly'f curly'go } in curly'go; {-# INLINE curly'while #-}; curly'set :: a -> a -> a; curly'set _ curly'x = curly'x; {-# INLINE curly'set #-}; curly'var :: a -> (a -> r) -> a -> r; curly'var _ curly'f = curly'f; {-# INLINE curly'var #-}
}
