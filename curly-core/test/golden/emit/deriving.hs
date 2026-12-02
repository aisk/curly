{-# LINE 1 "deriving.curly" #-}
{-# LANGUAGE DerivingStrategies, DerivingVia, LexicalNegation, StandaloneDeriving #-}{{-# COLUMN 1 #-}newtype T = MkT Int
  deriving (Show, Eq)
  deriving stock (Generic)
  deriving anyclass (ToJSON)
  deriving (Semigroup, Monoid) via(Sum Int);

deriving instance Show T;
deriving          stock instance{-# COLUMN 25 #-}Eq a  => Eq(Box a);
deriving          newtype instance{-# COLUMN 27 #-}Num Age;
deriving          via(Sum Int) instance{-# COLUMN 32 #-}Monoid Score
}
