{-# LINE 1 "Branches.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}module Main (main, apply, clamp, Op(..), Describe(..)) where { import qualified Data.Foldable as Curly; import qualified Control.Applicative as Curly;


data Op =               Add Int | Skip |Reset |Double deriving stock (Show); apply :: Op -> Int -> Int;


   apply op      n = (case
          n of { !x -> curly'join (curly'var x (\ !x ->






  x)) (\curly'k1 -> case (op) of { Add k -> case curly'set x (x + k) of { !x -> curly'k1 x }; Skip -> curly'k1 x; Reset -> case curly'set x 0 of { !x -> curly'k1 x }; Double -> case curly'set x (x * 2) of { !x -> curly'k1 x } }) }
); clamp :: Int -> Int -> Int -> Int;


   clamp lo       hi       n = (case
          n of { !x -> curly'join (curly'var x (\ !x -> curly'join (curly'var x (\ !x -> curly'join



 (x) (\curly'k1 -> if (x == 13) then curly'k1 else curly'k1))) (\curly'k1 -> if (x <= hi) then curly'k1 x else case curly'set x hi of { !x -> curly'k1 x }))) (\curly'k1 -> if (x < lo) then case curly'set x lo of { !x -> curly'k1 x } else curly'k1 x) }
); total :: [Op] -> Int;


   total ops = (case
          0 of { !x -> case
                0 of { !skipped -> curly'for
                 ops (\op curly'next1 -> curly'var skipped (\ !skipped -> curly'var x (\ !x ->
    case  (op) of {
      Add k  ->
        if (k < 0) then curly'next1 skipped x else case curly'set x (x + k) of { !x -> curly'next1 skipped x };

      Skip -> case curly'set skipped (skipped + 1) of { !skipped -> curly'next1 skipped x };
      Reset -> curly'next1 skipped x;
      Double -> curly'next1 skipped x
    }))) (\ !skipped !x ->

  x * 100 + skipped) skipped x } }
); same :: Bool -> Int -> Int;


   same c        n = (curly'join (curly'join





 (n) (\curly'k1 -> case (n) of { 0 -> curly'k1; _ -> curly'k1 })) (\curly'k1 -> if (c) then curly'k1 else curly'k1)
); report :: Op -> IO ();


   report op = (curly'join (curly'join (curly'join








 (putStrLn "--") (\curly'k1 -> if (isSkip op) then do { putStrLn "skipped"; curly'k1 } else curly'k1)) (\curly'k1 -> if (isSkip op) then curly'k1 else do { putStrLn ("done " ++ show op); curly'k1 })) (\curly'k1 -> case (op) of { Add k -> do { putStrLn ("add " ++ show k); curly'k1 }; Skip -> curly'k1; Reset -> do { putStrLn "reset"; curly'k1 }; Double -> curly'k1 })
); isSkip :: Op -> Bool;

   isSkip op            = case  (op) of {
  Skip -> True;
  _ -> False
}; step :: Op -> Int -> Int;


   step op      n            = case  (op) of {
  Add k  ->
    if (k > 100) then     n else
   let {m = n + k } in
    if (m > 90) then     90 else
    m;

  Skip ->        n;
  Reset -> 0;
  Double -> case
            n of { !x -> curly'for
                  [1 .. 3] (\i curly'next1 -> curly'var x (\ !x ->
      if (x > 50) then     x + i else case curly'set x
         (x * 2) of { !x -> curly'next1 x })) (\ !x ->

    x) x }

}; sign :: Int -> String;


   sign n               =
  if (n == 0) then
           "zero"
    else
    if (n < 0) then     "negative" else case
            "" of { !s -> curly'while (\curly'next1 -> curly'var s (\ !s -> case curly'set s

         (s ++ "+") of { !s ->
      if (length s  >= min n  3 ) then     s else curly'next1 s })) s }; find :: [String] -> String -> IO Int;




   find names            wanted                   = case  (names) of {
  [] -> do {
    putStrLn "nothing to look at";
           pure(-1) };

  _ -> case
            0 of { !i -> curly'for
                     names (\name curly'next1 -> curly'var i (\ !i ->
      if (name == wanted) then do {
        putStrLn("found " ++ name);
               pure i } else case curly'set i

         (i + 1) of { !i -> curly'next1 i })) (\_ -> do {

    putStrLn("no " ++ wanted);
    pure(-1) }) i }

}; nested :: Maybe Int -> Maybe Int -> Int;


   nested a              b                   = case  (a) of {
  Nothing -> case  (b) of {
    Nothing ->        0;
    Just y  -> y
  };
  Just x  -> if (x > 9) then     9   else x
};

class                   Show a => Describe a where { describe :: a -> String;
     describe x             = case  (show x) of {
    "" ->        "empty";
    s ->
      if (length s  > 5) then     take 5  s  ++ "…" else
      s

  }; name :: a -> String

};

instance Describe Op where {
     name x  = if (isSkip x ) then     "skip"   else   show x
}; main :: IO ();

    main           = do {
  print(map (\op -> apply op 5) [Add 2 , Skip, Reset, Double]);
  print(map(clamp 0  10)  [-5, 5, 13, 50]);
  print(total [Add 3 , Skip, Add(-7), Reset, Skip, Double, Add 4 ]);
  print(same True  4); curly'for
                 [Add 1 , Skip, Reset, Double] (\op curly'next1 -> do { _ <- report op; curly'next1 }) (Curly.pure ());
  print(map (\op -> step op 40) [Add 2 , Add 200 , Add 60 , Skip, Reset, Double]);
  print(step Double  3);
  print(map sign  [0, -4, 1, 2, 7]);
      a <-find ["ann", "bob", "cy"]  "bob";
      b <-find ["ann"]  "dee";
      c <-find []  "ann";
  print (a, b, c);
  print [
    nested Nothing  Nothing ,
    nested Nothing (Just 3) ,
    nested(Just 4)  Nothing ,
    nested(Just 40)  Nothing
  ];
  putStrLn
   (describe Reset  ++ " " ++ describe(Add 1000)  ++ " " ++ name Skip  ++ " " ++ name Double)

}; curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r; curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's; {-# INLINE curly'for #-}; curly'join :: k -> (k -> r) -> r; curly'join curly'k curly'f = curly'f curly'k; {-# INLINE curly'join #-}; curly'while :: (r -> r) -> r; curly'while curly'f = let { curly'go = curly'f curly'go } in curly'go; {-# INLINE curly'while #-}; curly'set :: a -> a -> a; curly'set _ curly'x = curly'x; {-# INLINE curly'set #-}; curly'var :: a -> (a -> r) -> a -> r; curly'var _ curly'f = curly'f; {-# INLINE curly'var #-}








}
