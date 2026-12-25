{-# LINE 1 "Haddock.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{-# OPTIONS_GHC -haddock -Winvalid-haddock -Wno-unused-top-binds #-}


-- | Module header documentation.
-- Second line.
module Main ({-* Types -}Main.T(..), Main.R(..), {-* Classes -}Main.C(..), {-* Functions -}Main.f, Main.h, Main.main) where {



-- | A data type.
       data T =
  -- | first constructor
  A Int  Bool |
  -- | second
  B;


-- | Record.
       data R = R {
  -- | field one
  one::Int,
  -- | field two
  two::Bool
};



-- | A class.
       class C a where {
  -- | a method
meth :: a -> Int;
  -- | another
other :: a -> a; other x = x
};

-- | An instance.
instance C Int where { meth x= x };



-- | Function with argument docs.
f :: -- | the argument
Int -> -- | the flag
Bool -> Int; f x

  _
       = x;

-- | A newtype.
newtype N = N Int;

-- | type synonym
type S = Int;

-- | for h
h :: S;
           h    = 1;{-# NOINLINE h #-}; main :: IO ();

    main           = print(f(meth (1 ::Int))  True  + h)
}
