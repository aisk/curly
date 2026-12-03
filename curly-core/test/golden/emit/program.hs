{-# LINE 1 "program.curly" #-}
{-# LANGUAGE ExplicitForAll, LexicalNegation, OverloadedRecordDot #-}{-# COLUMN 1 #-}module Main (main) where {

import Control.Monad (forM_, when);
import Data.List (intercalate);
import qualified Data.Map as M;

-- | 算术表达式。
data Expr
  = Num Double
  | Var String
  | BinOp Op  Expr  Expr
  | Let String  Expr  Expr
  deriving (Show, Eq);

data Op = Add | Sub | Mul | Div
  deriving (Show, Eq, Enum, Bounded);

data EvalError = Unbound String  | DivByZero;

instance Show EvalError where {
     show(Unbound x)  = "unbound variable " ++ x;
     show DivByZero  = "division by zero"
};

type Env = M.Map String  Double;

-- | 求值过程中的统计信息。
data Stats ={-# COLUMN 6 #-}Stats { steps::Int, maxDepth::Int }
  deriving (Show);

-- | 手写的 State + Either monad。
newtype Eval a  = Eval { runEval::Stats -> Either EvalError  (a, Stats)  };

instance Functor Eval where {
     fmap f (Eval g)  = Eval (\{-# COLUMN 30 #-}s -> case  (g s ) of {
    Left e  -> Left e;
    Right (a, s1)  -> Right (f a , s1)
  })
};

instance Applicative Eval where {
     pure a  = Eval (\{-# COLUMN 21 #-}s -> Right (a, s));
     (<*>) mf  ma = do {
        f <- mf;
        a <- ma;
    pure(f a)
  }
};

instance Monad Eval where {
     (>>=)(Eval g)  k  = Eval (\{-# COLUMN 31 #-}s -> case  (g s ) of {
    Left e  -> Left e;
    Right (a, s1)  -> runEval(k a)  s1
  })
};

class Show a  => Pretty a where {
  pretty ::a -> String;
     pretty x  = show x;

  prettyList ::[a] -> String;
     prettyList xs  = "[" ++ intercalate ", " (map pretty  xs)  ++ "]"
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
     pretty(Num n)  = show n;
     pretty(Var x)  = x;
     pretty(BinOp op  l  r)  = "(" ++ pretty l  ++ " " ++ pretty op  ++ " " ++ pretty r  ++ ")";
     pretty(Let x  e  body)  = "let " ++ x ++ " = " ++ pretty e  ++ " in " ++ pretty body
};

instance Pretty EvalError where {{-# COLUMN 29 #-}};

   showAll :: forall{-# COLUMN 12 #-}a.                        Pretty a =>{-# COLUMN 19 #-}[a] ->String;{-# COLUMN 4 #-}showAll    xs                               = prettyList xs;

   tick :: Eval ();{-# COLUMN 4 #-}tick             = Eval (\{-# COLUMN 28 #-}s -> Right ((),      s{ steps = s.steps + 1 }));

   throwE :: forall{-# COLUMN 11 #-}a.    EvalError ->Eval a;{-# COLUMN 4 #-}throwE    e                      = Eval (\{-# COLUMN 44 #-}_ -> Left e);

   withDepth :: forall{-# COLUMN 14 #-}a.    Int ->  Eval a -> Eval a;{-# COLUMN 4 #-}withDepth    d       m                = do{
  Eval (\{-# COLUMN 8 #-}s -> Right ((),      s{ maxDepth = max d  s.maxDepth  }));
  m
};

applyOp ::Op -> Double -> Double -> Eval Double;
   applyOp Div  _  0  = throwE DivByZero;
   applyOp op  x  y  = pure(f x  y)
  where {
        f = case  (op) of {
      Add -> (+);
      Sub -> (-);
      Mul -> (*);
      Div -> (/)
    }
  };

eval ::Env -> Int -> Expr -> Eval Double;
   eval _  _ (Num n)  = pure n;
   eval env  _ (Var x)  = case  (M.lookup x  env ) of {
  Just v  -> pure v;
  Nothing -> throwE(Unbound x)
};
   eval env  d (BinOp op  l  r)  = withDepth d (do {
  tick;
      x <- eval env (d + 1) l;
      y <- eval env (d + 1) r;
  applyOp op  x  y
});
   eval env  d (Let x  e  body) = do {
      v <- eval env (d + 1) e;
  let{env1 = M.insert x  v  env };
  eval env1 (d + 1) body
};

simplify ::Expr -> Expr;
   simplify(BinOp Mul (Num 0)  _)  = Num 0;
   simplify(BinOp Add (Num 0)  e)  = simplify e;
   simplify e@({-# COLUMN 15 #-}BinOp op  l  r)
  | l1 == l && r1 == r = e
  | otherwise = simplify(BinOp op  l1  r1)
  where {
        l1 = simplify l;
        r1 = simplify r
  };
   simplify e  = e;

   runExpr ::   Env ->  Expr ->Either EvalError  (Double, Stats);{-# COLUMN 4 #-}runExpr env       e                                            =
  runEval(eval env  0 (simplify e))  Stats { steps = 0, maxDepth = 0 };

    examples::[Expr];{-# COLUMN 5 #-}examples         = [
  BinOp Add (Num 1) (BinOp Mul (Num 2) (Num 3)) ,
  Let "x" (Num 5) (BinOp Div (Var "x") (BinOp Sub (Var "x") (Num 5))) ,
  BinOp Add (Var "y") (Num 0.5) ,
  Var "z"
];

   report :: Expr ->String;{-# COLUMN 4 #-}report e                =
  case  (runExpr(M.fromList [("y", 41)])  e ) of {
    Left err  -> pretty e  ++ " => error: " ++ pretty err;
    Right (v, st)
      | st.steps > 1 ->
        line ++ " (" ++ show st.steps  ++ " steps, depth " ++ show st.maxDepth  ++ ")"
      | otherwise -> line
      where {     line = pretty e  ++ " => " ++ show v  }
  };

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  forM_ examples(\e -> putStrLn(report e));
  let{results = map (\__arg1 ->{-# COLUMN 21 #-}runExpr M.empty  __arg1){-# COLUMN 42 #-}examples;
      total = sum [s.steps |     Right (_, s)  <- results] };
  when(total > 0) (do {
    putStrLn("total steps: " ++ show total)
  });
  putStrLn(showAll(map (\__arg2 ->{-# COLUMN 24 #-}BinOp __arg2 ({-# COLUMN 33 #-}Num 1) (Num 2))  [minBound .. maxBound]))
}
}
