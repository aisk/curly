{-# LINE 1 "program.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{-# COLUMN 1 #-}module Main (Main.main) where {

import Control.Monad ( forM_, when);
import Data.List ( intercalate);
import qualified{-# COLUMN 8 #-}Data.Map as M;

-- | 算术表达式。
data Expr =
  Num Double |
  Var String |
  BinOp Op  Expr  Expr |
  Let String  Expr  Expr deriving stock (
{-# LINE 8 "program.curly" #-}
                   Show, Eq);






data Op =                                  Add |Sub |Mul |Div deriving stock ({-# COLUMN 18 #-}Show, Eq, Enum, Bounded);

data EvalError = Unbound String | DivByZero;

instance Show EvalError where {
     show e  = case  (e) of {
    Unbound x  -> "unbound variable " ++ x;
    DivByZero -> "division by zero"
  }
};

type Env = M.Map String  Double;

-- | 求值过程中的统计信息。
data Stats ={-# COLUMN 6 #-}Stats               { steps::Int, maxDepth::Int } deriving stock ({-# COLUMN 21 #-}Show);

-- | 手写的 State + Either monad。
newtype Eval a ={-# COLUMN 9 #-}Eval    { runEval::Stats -> Either EvalError  (a, Stats)  };

instance Functor Eval where {
     fmap f  m  = Eval (\{-# COLUMN 24 #-}s -> case  (runEval m  s) of {
    Left e  -> Left e;
    Right (a, s1)  -> Right (f a , s1)
  })
};

instance Applicative Eval where {
     pure a  = Eval (\{-# COLUMN 21 #-}s -> Right (a, s));
     (<*>) mf  ma = do {
        f <-mf;
        a <-ma;
    pure(f a)
  }
};

instance Monad Eval where {
     (>>=) m  k  = Eval (\{-# COLUMN 25 #-}s -> case  (runEval m  s) of {
    Left e  -> Left e;
    Right (a, s1)  -> runEval(k a)  s1
  })
};

class                 Show a =>{-# COLUMN 7 #-}Pretty a where {
     pretty :: a ->String;{-# COLUMN 6 #-}pretty x             = show x;
     prettyList ::  [a] ->String;{-# COLUMN 6 #-}prettyList xs               = "[" ++ intercalate ", " (map pretty  xs)  ++ "]"
};

instance Pretty Op where {
     pretty op  = case  (op) of {
    Add -> "+";
    Sub -> "-";
    Mul -> "*";
    Div -> "/"
  }
};

instance Pretty Expr where {
     pretty e  = case  (e) of {
    Num n  -> show n;
    Var x  -> x;
    BinOp op  l  r  -> "(" ++ pretty l  ++ " " ++ pretty op  ++ " " ++ pretty r  ++ ")";
    Let x  v  body  -> "let " ++ x ++ " = " ++ pretty v  ++ " in " ++ pretty body
  }
};

instance Pretty EvalError;

   showAll :: forall{-# COLUMN 12 #-}a.                        Pretty a =>{-# COLUMN 19 #-}[a] ->String;{-# COLUMN 4 #-}showAll    xs                               = prettyList xs;

    tick ::{-# COLUMN 11 #-}Eval (  );{-# COLUMN 5 #-}tick             = Eval (\{-# COLUMN 29 #-}s -> Right ((  ),      s {steps = s.steps + 1 }));

   throwE :: forall{-# COLUMN 11 #-}a.    EvalError ->Eval a;{-# COLUMN 4 #-}throwE    e                      = Eval (\{-# COLUMN 44 #-}_ -> Left e);

   withDepth :: forall{-# COLUMN 14 #-}a.    Int ->  Eval a -> Eval a;{-# COLUMN 4 #-}withDepth    d       m = do {
  Eval (\{-# COLUMN 8 #-}s -> Right ((  ),      s {maxDepth = max d  s.maxDepth } ));
  m
};

   applyOp ::  Op ->  Double ->  Double ->Eval Double;{-# COLUMN 4 #-}applyOp op      x          y                        = case  (op, y) of {
  (Div, 0) -> throwE DivByZero;
  (Add, _) -> pure(x + y);
  (Sub, _) -> pure(x - y);
  (Mul, _) -> pure(x * y);
  (Div, _) -> pure(x / y)
};

   eval ::   Env ->  Int ->     Expr ->Eval Double;{-# COLUMN 4 #-}eval env       d       expr                      = case  (expr) of {
  Num n  -> pure n;
  Var x  -> case  (M.lookup x  env) of {
    Just v  -> pure v;
    Nothing -> throwE(Unbound x)
  };
  BinOp op  l  r  -> withDepth d (do {
    tick;
        x <-eval env (d + 1) l;
        y <-eval env (d + 1) r;
    applyOp op  x  y
  });
  Let x  e  body  -> do {
        v <-eval env (d + 1) e;
   let {env1 = M.insert x  v  env };
    eval env1 (d + 1) body
  }
};

   simplify ::    Expr ->Expr;{-# COLUMN 4 #-}simplify expr              = case  (expr) of {
  BinOp Mul (Num 0)  _  -> Num 0;
  BinOp Add (Num 0)  e  -> simplify e;
  BinOp op  l  r  ->
  (let {l1 = simplify l;
        r1 = simplify r } in
    if (l1 == l && r1 == r) then{-# COLUMN 29 #-}expr else simplify(BinOp op  l1  r1)
  );
  _ -> expr
};

   runExpr ::   Env ->  Expr ->Either EvalError  (Double, Stats);{-# COLUMN 4 #-}runExpr env       e                                            =
  runEval(eval env  0 (simplify e))  Stats { steps = 0, maxDepth = 0 };

    examples ::{-# COLUMN 15 #-}[Expr];{-# COLUMN 5 #-}examples         = [
  BinOp Add (Num 1) (BinOp Mul (Num 2) (Num 3)) ,
  Let "x" (Num 5) (BinOp Div (Var "x") (BinOp Sub (Var "x") (Num 5))) ,
  BinOp Add (Var "y") (Num 0.5) ,
  Var "z"
];

   report :: Expr ->String;{-# COLUMN 4 #-}report e                =
  case  (runExpr(M.fromList [("y", 41)])  e) of {
    Left err  -> pretty e  ++ " => error: " ++ pretty err;
    Right (v, st)  ->
    (let {line = pretty e  ++ " => " ++ show v } in
      if (st.steps > 1) then
        line ++ " (" ++ show st.steps  ++ " steps, depth " ++ show st.maxDepth  ++ ")"
      else line
    )
  };

    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = do {
  forM_ examples(\e -> putStrLn(report e));
 let {results = map (\{-# COLUMN 21 #-}e -> runExpr M.empty  e)  examples;
      total = sum [s.steps |     Right (_, s)  <- results] };
  when(total > 0) (do {
    putStrLn("total steps: " ++ show total)
  });
  putStrLn(showAll(map (\{-# COLUMN 24 #-}op -> BinOp op (Num 1) (Num 2))  [minBound .. maxBound]))
}
}
