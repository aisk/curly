{-# LINE 1 "TemplateHaskell.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings, TemplateHaskell, QuasiQuotes #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{-# COLUMN 1 #-}-- | Template Haskell and quasi-quotes: splices, quotations, names.
module Main (Main.main) where {

import Gen ( describe, mkConst, power);
import Quoters ( constant, named, text);

data Colour =               Red |Green deriving stock ({-# COLUMN 22 #-}Show);

-- | A declaration splice, and a declaration quasi-quote.
$(mkConst "seven"  7 );

[constant|answer 42|];

   cube :: Int ->Int;{-# COLUMN 4 #-}cube x            = $(power 3 ) x;

-- | Name quotes: a function, a constructor, a type.
    names ::{-# COLUMN 12 #-}[String];{-# COLUMN 5 #-}names           = [$(describe 'cube ), $(describe 'Red ), $(describe ''Colour )];

-- | A type from a quotation.
    small ::{-# COLUMN 12 #-}$([t| Maybe Int  |]);{-# COLUMN 5 #-}small                       = Just(40 + 2);

-- | The text of a quasi-quote is not curly: it is copied as it stands.
    banner ::{-# COLUMN 13 #-}String;{-# COLUMN 5 #-}banner         = [text|== a banner // not a comment,
   over { two lines ==|];

   size :: String ->[named|Int|];{-# COLUMN 4 #-}size s                        = length s  + answer;

    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = do {
  print (seven, Green);
  print(cube 3);
  print names;
  print small;
  print $([| map (\{-# COLUMN 18 #-}x -> x + 1) [1, 2, (3 ::Int)]  |]);
  putStrLn banner;
  print(size [text|a | b |])
}
}
