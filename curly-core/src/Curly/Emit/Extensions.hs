-- |
-- Module      : Curly.Emit.Extensions
-- Description : The file header of the generated module
--
-- curly is one dialect: every file is compiled with the same language
-- extensions, whatever the package switches on.  The extensions that change
-- the meaning of a program are written with their state, so that the
-- @default-extensions@ of a package cannot reach the generated files.
--
-- Three extensions are added only to the files that use their syntax,
-- because they cost compile time or are unknown to some tools.
module Curly.Emit.Extensions
  ( fileExtensions
  , fileOptions
  ) where

import Data.Text (Text)

import Curly.Cst
import Curly.Token

-- | The extensions of the automatic @LANGUAGE@ pragma.  The flag is the
-- project's choice of the type of string literals.
fileExtensions :: Bool -> Node -> [Text]
fileExtensions overloadedStrings root =
  dialect
  ++ [if overloadedStrings then "OverloadedStrings" else "NoOverloadedStrings"]
  ++ [ e | (e, uses) <- onDemand, uses ]
  where
    nodes = every root
    onDemand =
      [ ("TemplateHaskell", any ((`elem` [KESplice, KTSplice, KEQuote, KENameQuote]) . nodeKind) nodes)
      , ("QuasiQuotes", any ((`elem` [KEQuasiQuote, KPQuasiQuote, KTQuasiQuote]) . nodeKind) nodes)
      , ("PatternSynonyms", any (\n -> nodeKind n == KEntity && any (tokIsKw "pattern") (childTokens n)) nodes)
      ]
    every n = n : concatMap every (childNodes n)

dialect :: [Text]
dialect =
  [ "GHC2021", "LambdaCase", "GADTs", "TypeFamilies", "DataKinds", "RoleAnnotations"
  , "DerivingStrategies", "DerivingVia", "DeriveAnyClass"
  , "UndecidableInstances", "AllowAmbiguousTypes", "NoStarIsType"
  , "LexicalNegation", "OverloadedRecordDot", "DuplicateRecordFields", "NamedFieldPuns"
  , "NoStrict", "NoStrictData", "NoRebindableSyntax", "NoOverloadedLists", "NoApplicativeDo", "NoMagicHash"
  ]

-- | The options of the automatic @OPTIONS_GHC@ pragma: a pattern in a @let@
-- that can fail is reported whatever the warning level of the package.  In a
-- file with variables the warning about shadowed names is off, because an
-- assignment is a new binding of the same name; so is a `yield`, of the list
-- of its loop.
fileOptions :: Node -> Text
fileOptions root
  | hasVariable root = "-Wincomplete-uni-patterns -Wno-name-shadowing"
  | otherwise = "-Wincomplete-uni-patterns"
  where hasVariable n = nodeKind n `elem` [KSVar, KECollect] || any hasVariable (childNodes n)
