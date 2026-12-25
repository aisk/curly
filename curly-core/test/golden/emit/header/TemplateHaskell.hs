{-# LINE 1 "TemplateHaskell.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings, TemplateHaskell, QuasiQuotes #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}-- | Template Haskell and quasi-quotes: splices, quotations, names.
module Main (Main.main) where {

import Gen ( describe, mkConst, power);
import Quoters ( constant, named, text);

data Colour =               Red |Green deriving stock (Show);

-- | A declaration splice, and a declaration quasi-quote.
$(mkConst "seven"  7 );

[constant|answer 42|]; cube :: Int -> Int;

   cube x            = $(power 3 ) x;

-- | Name quotes: a function, a constructor, a type.
names :: [String]; names = [$(describe 'cube), $(describe 'Red), $(describe ''Colour)];

-- | A type from a quotation.
small :: $([t| Maybe Int |]); small = Just (40 + 2);

-- | The text of a quasi-quote is not curly: it is copied as it stands.
banner :: String; banner ={-# COLUMN 22 #-}[text|== a banner // not a comment,
   over { two lines ==|]; size :: String -> [named|Int|];

   size s                        = length s  + answer; main :: IO ();

    main           = do {
  print (seven, Green);
  print(cube 3);
  print names;
  print small;
  print $([| map (\x -> x + 1) [1, 2, (3 :: Int)] |]);
  putStrLn banner;
  print(size [text|a | b |])
}
}
