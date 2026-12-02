{-# LINE 1 "gadts.curly" #-}
{-# LANGUAGE GADTSyntax, KindSignatures, LexicalNegation, StandaloneDeriving #-}{{-# COLUMN 1 #-}data Expr a  where {
  IntE  ::Int -> Expr Int;
  BoolE ::Bool -> Expr Bool;
  If    ::Expr Bool  -> Expr a  -> Expr a  -> Expr a;

  Pair  ::{ l::Expr a , r::Expr b  } -> Expr (a, b);

  Lit   ::{-# COLUMN 11 #-}!Int -> Expr Int;
  (:+:) ::Expr Int  -> Expr Int  -> Expr Int
};
deriving instance Show(Expr a);

data Vec ::Nat -> Type -> Type where {
  VNil  ::Vec 'Z  a;
  VCons ::a -> Vec n  a  -> Vec('S n)  a
}
}
