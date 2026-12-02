{-# LINE 1 "Families.curly" #-}
{-# LANGUAGE ExplicitForAll, ExplicitNamespaces, GADTSyntax, KindSignatures, LexicalNegation, TypeOperators #-}{-# COLUMN 1 #-}{-# LANGUAGE TypeFamilies, DataKinds, PolyKinds, TypeFamilyDependencies, RoleAnnotations, UndecidableInstances #-}
{-| Type families, data families, their instances, and role annotations. -}
module Main (main) where {

import Data.Kind (Type);
import Data.Proxy (Proxy(..));
import GHC.TypeLits (Nat, natVal, type (+));

-- | An open type family with a kind.
type family Elem c  ::Type;
type instance Elem [a]  = a;
type instance forall a. Elem(Maybe a)  = a;

lastElem ::[a] -> Elem [a];
   lastElem xs  = last xs;

-- | A closed family with kinded binders.
type family If(c::Bool)(t::k)(e::k) ::k where {
  If 'True  t  _  = t;
  If 'False  _  e  = e
};

-- | A closed family written with an operator, and explicit binders in an equation.
type family Count(xs::[Type]) ::Nat where {
  Count '[]  = 0;
  forall x rest. Count(x ':  rest) = 1 + Count rest
};

-- | An injective family.
type family Wrapped a  = r | r -> a;
type instance Wrapped Int  = Maybe Int;
type instance Wrapped Bool  = [Bool];

type family Named a  = (r ::Type) | r -> a where {
  Named Int  = String
};

unwrapInt ::Wrapped Int  -> Int;
   unwrapInt m  = maybe 0  id  m;

-- | A data family and its instances.
data family Vec a;
data instance Vec Bool  = VBool Integer  Int  deriving (Show);
newtype instance Vec ()  = VUnit Int  deriving (Show, Eq);
data instance Vec Int  where {
  VInt ::[Int] -> Vec Int;
  VNone ::Vec Int
} deriving (Show);
newtype instance Vec Char  where { VChar ::{ chars ::String } -> Vec Char  };
data instance Vec Double  ::Type where { VDouble ::Double -> Vec Double  };

data family Table k  ::Type -> Type;
data instance Table Int  v  = IntTable [(Int, v)]  deriving (Show);

-- | Associated types and data, with a default.
class Container f where {
  type Item f  ::Type;
  type Item f  = Int;
  data Cursor f;
  type family Index f;
  empty ::f;
  insert ::Item f  -> f -> f;
  toL ::f -> [Item f ];
  start ::f -> Cursor f
};

instance Container [a] where {
  type Item [a]  = a;
  data Cursor [a]  = ListCursor Int  deriving (Show);
  type instance Index [a]  = Int;
      empty = [];
     insert x  xs  = x :  xs;
     toL xs  = xs;
     start _  = ListCursor 0
};

newtype IntBag = IntBag [Int];

instance Container IntBag where {
  newtype Cursor IntBag  = BagCursor Bool  deriving (Show);
  type Index IntBag  = ();
      empty = IntBag [];
     insert x (IntBag xs)  = IntBag(x :  xs);
     toL(IntBag xs)  = xs;
     start _  = BagCursor True
};

-- | Role annotations.
type role Ptr2 nominal;
newtype Ptr2 a  = Ptr2 Int  deriving (Show);

type role Both representational phantom;
data Both a  b  = Both a  deriving (Show);

type role Open nominal _;
data Open a  b  = Open a  b;

openFst ::Open a  b  -> a;
   openFst(Open a  _)  = a;

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  print(lastElem "abc");
  print (3 ::If 'True  Int  Bool );
  print(natVal (Proxy ::Proxy(Count '[Int, Bool, Char]) ));
  print (unwrapInt(Just 4) , ("n" ::Named Int ));
  print (VBool 1  2 , VUnit 3 , VUnit 3  == VUnit 3 , VInt [1] , VNone);
  putStrLn(chars(VChar "cs"));
  print(case  (VDouble 1.5 ) of {{-# COLUMN 32 #-}VDouble d  -> d });
  print(IntTable [(1, 'x')]);
  print (toL(insert 'a'  (empty ::String)) , start "s" );
  print (toL(insert 1  (empty ::IntBag)) , start(IntBag []) );
  print (Ptr2 1  ::Ptr2 Bool );
  print (Both 'b'  ::Both Char  Int );
  print(openFst(Open 'o'  ()))
}
}
