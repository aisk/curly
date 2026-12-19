{-# LINE 1 "expressions.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{{-# COLUMN 5 #-}calls = [f  , f a , f a  b , M.f a , (g) x ,(x.f y).z, read{-# COLUMN 64 #-}@({-# COLUMN 65 #-}Int) s , maxBound{-# COLUMN 82 #-}@({-# COLUMN 83 #-}Word)];
    operators = -x + a * b - (-c) == d && not e  || match   f;
    lambdas = (\{-# COLUMN 16 #-}x -> x + 1, \x  y ->  x, \(a, b) ->  a,\(x::Int) -> x,\_ -> 0, do { \{-# COLUMN 82 #-}k  v ->  k });
    data' = (
  (1 :2 :   xs),
  [1 .. 3],
  [1, 3 .. 7],
  [5 ..],
  (),
  (a, b),
  "s\n",
  'c',
  0xFF,
  1_000,
  1.5e3
);
    comprehension = [(a, b) |     a <- xs,let {b = a * a },{-# COLUMN 59 #-}odd a ];
    records = (P { x = 1, y },      p {x = 1 },      p.q {x = 1, y = 2 }, M.P { x = 1 });
    typed = (f x  ::Map k (Maybe v) );
    hole = f _  _named;
    branches = if (a) then{-# COLUMN 23 #-}b else case () of { _ |{-# COLUMN 38 #-}Just x <- m, x > 0 ->{-# COLUMN 58 #-}x; _ ->c };
    alternatives = case  (a, b) of {
  (Just x , _) | x > 0,let {y = x } ->{-# COLUMN 38 #-}y |     Just z <- g x ->  z;
  (Nothing, (x :   rest)) ->
  (let {n = length rest } in
    n + x
  );
  (_, P { x, y = 1 }) -> x;
  (_, all@({-# COLUMN 11 #-}Q !x (-1)){-# COLUMN 20 #-}) -> x;
  _ -> 0
};
    function = \case { 0 -> "zero"; _ -> "many" };

   block ::  [Int] ->IO Int;{-# COLUMN 4 #-}block xs = do {
      first <- readLn;
 let {a = b + 1;
      b = 2;
     go n  = n + 1 };
  forM_ xs  (\x -> do {{-# COLUMN 20 #-}print x;  print first  });
  forever (do {{-# COLUMN 13 #-}step   });
  when(a > b) (do {
    print a
  });
let { ({-# COLUMN 7 #-}(c, d)::(Int, Int))= (1, 2) };
  pure(c + d)
};
   higher :: forall a b c as.
     (a ->{-# COLUMN 10 #-}b  -> c) ->
    (((a, b)) -> c) ->
    (A -> (B -> C)) -> (forall
            s (t::K).{-# COLUMN 22 #-}ST s  t) ->
     Proxy  (A ':  as) ->
   ();
{-# LINE 47 "expressions.curly" #-}
   higher
  f
  g
  h
  t
  l
      = ()
}
