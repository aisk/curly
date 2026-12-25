{-# LINE 1 "Haddock.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{-# COLUMN 1 #-}{-# OPTIONS_GHC -haddock -Winvalid-haddock -Wno-unused-top-binds #-}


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
       data R ={-# COLUMN 13 #-}R {
  -- | field one
  one::Int,
  -- | field two
  two::Bool
};



-- | A class.
       class C a where {
  -- | a method
     meth :: a ->Int;
  -- | another
     other :: a ->a;{-# COLUMN 6 #-}other x        = x
};

-- | An instance.
instance C Int where {{-# COLUMN 22 #-}meth x  = x };



-- | Function with argument docs.
          f ::
  -- | the argument
     Int ->
  -- | the flag
     Bool ->
   Int;
{-# LINE 42 "Haddock.curly" #-}
          f

  x

  _
       = x;

-- | A newtype.
newtype N ={-# COLUMN 9 #-}N Int;

-- | type synonym
type S = Int;

-- | for h

           h ::{-# COLUMN 15 #-}S;{-# COLUMN 12 #-}h    = 1;{-# NOINLINE h #-};

    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = print(f(meth (1 ::Int))  True  + h)
}
