{-# LINE 1 "newtypes.curly" #-}
{-# LANGUAGE DerivingStrategies, ExplicitForAll, LexicalNegation, TypeOperators #-}{{-# COLUMN 1 #-}newtype Age = Age Int
  deriving newtype (Eq, Ord, Num);
newtype Parser a  = Parser {
  runParser::String -> Maybe (a, String)
};
type Name = String;
type Pair a  = (a, a);
type f ~> g = forall x. f x  -> g x
}
