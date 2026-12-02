{-# LINE 1 "type-families.curly" #-}
{-# LANGUAGE KindSignatures, LexicalNegation #-}{{-# COLUMN 1 #-}type family Elem c  ::Type;
type instance Elem [a]  = a;

type family If(c::Bool)(t::k)(e::k) ::k where {
  If 'True  t  _  = t;
  If 'False  _  e  = e
};

type family F a  = r | r -> a;

data family Vec a;
data instance Vec Bool  = VBool Integer  Int;
newtype instance Vec ()  = VUnit Int
}
