{-# LINE 1 "Overview.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{-# COLUMN 1 #-}{-# OPTIONS_GHC -Wno-unused-top-binds #-}
module Main (Main.Shape(..), Main.area, Main.largest, Main.bucket, Main.tick, Main.report, Main.main) where {

import Control.Monad ( when, forM_);
import Control.Monad.State.Strict ( MonadState, modify', evalStateT, StateT);
import Data.Function ( (&));
import Data.List ( sortOn, intercalate);
import Data.Kind ( Type);
import Data.Map.Strict (        Map); import qualified{-# COLUMN 8 #-}Data.Map.Strict as Map;
import qualified{-# COLUMN 8 #-}Data.Char as Char;

-- | 平面图形。
       data Shape =
  Circle Double |
  Rect { width::Double, height::Double } deriving stock (
{-# LINE 13 "Overview.curly" #-}
                           Show, Eq);




          area :: Shape ->Double;{-# COLUMN 11 #-}area s                 = case  (s) of {
  Circle r  -> pi * r * r;
  Rect { width, height } -> width * height
};


          largest ::      [Shape] ->Maybe Shape;{-# COLUMN 11 #-}largest shapes                         =
  case  (shapes & sortOn (\{-# COLUMN 26 #-}s -> -({-# COLUMN 32 #-}area s))) of {
    [] -> Nothing;
    (s :   _) -> Just s
  };{-# INLINE largest #-};

          bucket ::   Map String  Int ->   String ->String;{-# COLUMN 11 #-}bucket env                    k                  =
  case  (Map.lookup k  env) of {
    Just v |
        v > 10 -> "big" |
        v > 5 -> "mid";
    _ -> "other"
  };

          tick :: forall{-# COLUMN 16 #-}m.                MonadState Int  m =>{-# COLUMN 22 #-}m ();{-# COLUMN 11 #-}tick                                      = modify' (\{-# COLUMN 63 #-}n -> n + 1);

          report ::      [Shape] ->IO ();{-# COLUMN 11 #-}report shapes = do {
 let {total = shapes & map area  & sum };
  when(total /= 0) (do {
    putStrLn("total: " ++ show total)
  });
      name <- pure "x";
  putStrLn("bye, " ++ name)
};

class                 Show a =>{-# COLUMN 7 #-}Pretty a where {
     pretty :: a ->String;{-# COLUMN 6 #-}pretty x             = show x;
     both :: forall{-# COLUMN 11 #-}b.                           Show b =>{-# COLUMN 17 #-}a ->  b ->String;{-# COLUMN 6 #-}both   (x::a)(y::b) =
  (let {s ::{-# COLUMN 12 #-}b;{-# COLUMN 9 #-}s    = y } in
    pretty x  ++ show s
  )
};

instance Pretty Int;

instance                   Pretty a =>{-# COLUMN 10 #-}Pretty [a] where {
     pretty xs  = "[" ++ intercalate ", " (map pretty  xs)  ++ "]"
};

data Expr a where {
  IntE ::{-# COLUMN 8 #-}Int ->Expr Int;
  BoolE ::{-# COLUMN 9 #-}Bool ->Expr Bool;
  If ::{-# COLUMN 6 #-}Expr Bool ->Expr a ->Expr a -> Expr a
};

data Showable = forall   a.           Show a =>{-# COLUMN 17 #-}Showable    a;

   eval :: forall{-# COLUMN 9 #-}a.    Expr a -> a;{-# COLUMN 4 #-}eval    e              = case  (e) of {
  IntE n  -> n;
  BoolE b  -> b;
  If c  t  f  -> if (eval c ) then{-# COLUMN 31 #-}eval t  else eval f
};

newtype Age ={-# COLUMN 9 #-}Age Int deriving stock ({-# COLUMN 27 #-}Show, Eq, Ord) deriving newtype ({-# COLUMN 58 #-}Num);
newtype Score ={-# COLUMN 9 #-}Score Int deriving stock ({-# COLUMN 29 #-}Show) deriving ({-# COLUMN 44 #-}Semigroup, Monoid) via SumI;
newtype SumI ={-# COLUMN 9 #-}SumI Int;
instance Semigroup SumI where {{-# COLUMN 31 #-}(<>) a  b  = case  (a, b) of {{-# COLUMN 59 #-}(SumI x , SumI y ) -> SumI(x + y) } };
instance Monoid SumI where {mempty = SumI 0  };

data Config ={-# COLUMN 6 #-}Config               { port::{-# COLUMN 35 #-}!Int, host::String, inner::Inner } deriving stock ({-# COLUMN 22 #-}Show);
data Inner ={-# COLUMN 6 #-}Inner Int  Int deriving stock ({-# COLUMN 31 #-}Show);
data Cx = !Double :+ !Double |Other;
deriving stock instance{-# COLUMN 19 #-}Show Cx;
data Fix(f::Type -> Type) = Fix(f(Fix f));

data Ph a =  Ph; type role Ph nominal;

type family Elem c where {{-# COLUMN 23 #-}Elem [a]  = a };
class Container f where {
  type Key f;
     get :: f ->  Key f -> Maybe(Key f);
      none ::{-# COLUMN 13 #-}f
};
instance Container [Int] where {
  type Key [Int]  = Int;
     get :: [Int] ->  Int ->Maybe Int;{-# COLUMN 6 #-}get x         k                   = lookup k (zip [0..]  x);
      none = []
};

   firstElem :: forall a.{-# COLUMN 18 #-}[a] ->Maybe a;{-# COLUMN 4 #-}firstElem xs =
(let {{-# COLUMN 6 #-}go ::  [a] ->Maybe a;{-# COLUMN 6 #-}go ys                 = case  (ys) of { ({-# COLUMN 44 #-}y :   _) -> Just y;  _ -> Nothing } } in
  go xs
);

   zipW :: forall a b c. ({-# COLUMN 13 #-}a ->{-# COLUMN 16 #-}b  -> c) -> (a, b) ->c;{-# COLUMN 4 #-}zipW f               p             = f(fst p) (snd p);
   adder :: Int ->Int -> (Int -> Int);{-# COLUMN 4 #-}adder x                            = \{-# COLUMN 41 #-}y -> \{-# COLUMN 46 #-}z -> x + y + z;
   viaT :: forall a b c. ({-# COLUMN 12 #-}((a, b)) -> c) -> a ->  b ->c;{-# COLUMN 4 #-}viaT f                 x     y        = f (x, y);
   (<+>) :: Int ->  Int ->Int;{-# COLUMN 4 #-}(<+>) a       b            = a * 10 + b;
infixl 6 <+>;

   cond :: Maybe Int ->   Int ->String;{-# COLUMN 4 #-}cond m              k               = case () of { _ |
          Just x <- m, x > k ->{-# COLUMN 31 #-}"big" ++ show x; _ -> if (k == 0) then{-# COLUMN 65 #-}"zero" else "no" };

   main :: IO ();{-# COLUMN 4 #-}main = do {
  report [Circle 1 , Rect { width = 2, height = 3 }];
  print(largest [Circle 1 , Circle 2 ]);
  putStrLn(bucket(Map.fromList [("a", 11)])  "a");
  evalStateT (do {{-# COLUMN 17 #-}tick;   tick   } ::StateT Int  IO  () )  0;
  putStrLn(both [(1 ::Int)]  'c');
  print(eval(If(BoolE True) (IntE 3) (IntE 4)));
  print(Age 1  + Age 2);
  print(Score 1  <> mempty);
 let {c = Config { port = 80, host = "h", inner = Inner 1  2  } };
  print      c {port = c.port + 1 };
  forM_ [1, (2 ::Int)]  (\x -> do {
   let {y = x * 2 };
    print y;
    print(y - 1)
  });
  print(1.5 :+ -2);
  print(firstElem "abc");
  print(zipW(\a  b ->  a + b) ((1 ::Int), 2));
  print(adder 1  2  3  <+> 4);
  print(viaT (\{-# COLUMN 14 #-}p -> fst p)  'a'  'b');
  putStrLn(cond(Just 4)  2  ++ cond Nothing  0);
  print [a * b |     a <- [1 .. (3 ::Int)],let {b = a + 1 },{-# COLUMN 60 #-}odd a ];
  print(read{-# COLUMN 13 #-}@({-# COLUMN 14 #-}Int) "3"  + maxBound{-# COLUMN 34 #-}@({-# COLUMN 35 #-}Int));
  print(map Char.toUpper  "abc");
  print (1 :2 :   [(3 ::Int)]);
  print(case  (length "a",  'x') of {{-# COLUMN 36 #-}(1, ch) -> ch; _ -> ' ' });
  print(get [5, (6 ::Int)]  1)
}
}
