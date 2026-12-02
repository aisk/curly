-- |
-- Module      : Curly.Emit.Extensions
-- Description : The automatic @LANGUAGE@ pragma
--
-- The emitter turns on the extensions whose only effect is to allow the
-- curly syntax the file actually uses.  'autoExtensions' finds them by
-- looking at the node kinds of the tree; nothing here depends on how a
-- construct is emitted.
--
-- @LexicalNegation@ is the exception: it is turned on for every file, whether
-- or not the file negates anything.
module Curly.Emit.Extensions
  ( autoExtensions
  ) where

import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Token

-- | The extensions for the automatic pragma, sorted.
autoExtensions :: Node -> [Text]
autoExtensions root = S.toAscList (S.insert "LexicalNegation" (go False root))
  where
    go inInstance n =
      let below = S.unions [go (nodeKind n == KDInstance && nodeKind c == KDeclBody) c | c <- childNodes n]
          instanceSig = [ "InstanceSigs" | inInstance, nodeKind n == KDeclBody
                        , any (\c -> nodeKind c == KDSig || annotated c) (childNodes n) ]
          -- the kind of a declaration: `data T : K`, `type family F<a> : K`
          declKind = [ "KindSignatures" | nodeKind n `elem` [KDData, KDNewtype, KDDataInstance, KDTypeFamily, KDDataFamily]
                                        , has KTypeAnn n ]
      in S.unions [ S.fromList (here n), S.fromList instanceSig, S.fromList declKind
                  , S.fromList (concatMap literal (childTokens n)), below ]

    annotated c = nodeKind c == KDFn && any ((== KTypeAnn) . nodeKind) (childNodes c)

    has k n = any ((== k) . nodeKind) (childNodes n)
    hasSym s n = any (tokIsSym s) (childTokens n)
    hasWord w n = any (\t -> tokKind t == TkVarId && tokText t == w) (childTokens n)
    hasKw w n = any (tokIsKw w) (childTokens n)

    here n = case nodeKind n of
      KEMatchLambda -> "LambdaCase" : [ "EmptyCase" | not (has KAlt n) ]
      KEFnCases -> ["LambdaCase"]
      KEMultiIf -> ["MultiWayIf"]
      KETuple | tupleSection (nodeChildren n) -> ["TupleSections"]
      KPBang -> ["BangPatterns"]
      KPView -> ["ViewPatterns"]
      KEField -> ["OverloadedRecordDot"]
      KEFieldSelector -> ["OverloadedRecordDot"]
      KFieldBind | not (hasSym "=" n) -> ["NamedFieldPuns"]
      KFieldPat | not (hasSym "=" n) -> ["NamedFieldPuns"]
      KERecordCon | hasSym ".." n -> ["RecordWildCards"]
      KPRecord | hasSym ".." n -> ["RecordWildCards"]
      KTKindSig -> ["KindSignatures"]
      KTypeArg | hasSym ":" n -> ["KindSignatures"]
      KTvBind | hasSym ":" n -> ["KindSignatures"]
      KTvBinder | hasSym ":" n -> ["KindSignatures"]
      KTForall -> ["ExplicitForAll"]
      KGenerics -> ["ExplicitForAll"]
      KETypeApp -> ["TypeApplications"]
      KTKindApp -> ["TypeApplications"]
      KPConApp | hasSym "@" n -> ["TypeApplications"]
      KTInfix | any typeOperator (childTokens n) -> ["TypeOperators"]
      KTOpRef | any typeOperator (childTokens n) -> ["TypeOperators"]
      KConstr | hasKw "forall" n || has KContext n -> ["ExistentialQuantification"]
      KGadtBody -> ["GADTSyntax"]
      KGadtCon -> [ "ExistentialQuantification" | hasKw "forall" n || has KContext n ]
                  ++ [ "ExplicitForAll" | hasKw "forall" n ]
      KDTypeInstance | hasKw "forall" n -> ["ExplicitForAll"]
      KDDeriving -> [ "StandaloneDeriving" ]
                    ++ [ "DerivingStrategies" | hasWord "stock" n || hasWord "anyclass" n || hasKw "newtype" n ]
                    ++ [ "DerivingVia" | hasWord "via" n ]
                    ++ [ "ExplicitForAll" | hasKw "forall" n ]
      KDDefaultSig -> ["DefaultSignatures"]
      KDPatSyn -> ["PatternSynonyms"]
      KDPatSynSig -> ["PatternSynonyms"]
      KDeriving -> [ "DerivingStrategies" | hasWord "stock" n || hasWord "anyclass" n || hasKw "newtype" n ]
                   ++ [ "DerivingVia" | hasWord "via" n ]
      KEMatch | not (has KAlt n) -> ["EmptyCase"]
      KDInstance | hasKw "forall" n -> ["ExplicitForAll"]
      KDData | not (hasSym "=" n) && not (has KFieldDeclList n) && not (has KGadtBody n) -> ["EmptyDataDecls"]
      KEntity | hasKw "type" n -> ["ExplicitNamespaces"]
              | hasKw "pattern" n -> ["PatternSynonyms"]
      KImport | any (tokIs TkString) (childTokens n) -> ["PackageImports"]
      KEMDo | any (tokIs TkQDo) (childTokens n) -> ["QualifiedDo"]
            | otherwise -> ["RecursiveDo"]
      KSRec -> ["RecursiveDo"]
      KEListComp | length (filter ((== KQuals) . nodeKind) (childNodes n)) > 1 -> ["ParallelListComp"]
      _ -> []

    -- a component between two separators (or a bracket and a separator) is missing
    tupleSection cs =
      let marks = [ case c of { CTok t -> Just (tokKind t); CNode _ -> Nothing } | c <- cs ]
          gap a b = a `elem` map Just [TkOpenParen, TkComma] && b `elem` map Just [TkComma, TkCloseParen]
      in or (zipWith gap marks (drop 1 marks))

    -- An operator in a type: a symbol, or a name in backticks.  `~` is one
    -- too: GHC wants TypeOperators for it since 9.4.
    typeOperator t = tokKind t == TkBacktick
                     || isSymbolKind (tokKind t) && tokText t `notElem` ["->", "=>", ":", "."]

    literal t = case tokKind t of
      TkInteger -> underscores t ++ [ "BinaryLiterals" | "0b" `T.isPrefixOf` T.toLower (tokText t) ]
      TkFloat -> underscores t ++ [ "HexFloatLiterals" | "0x" `T.isPrefixOf` T.toLower (tokText t) ]
      _ -> []
    underscores t = [ "NumericUnderscores" | T.any (== '_') (tokText t) ]
