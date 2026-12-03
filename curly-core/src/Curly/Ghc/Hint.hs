-- |
-- Module      : Curly.Ghc.Hint
-- Description : Hints in curly's terms for diagnostics of GHC
--
-- GHC reports a type error at the right place in the @.curly@ file, but in
-- Haskell notation, and some of the mistakes that are natural in curly
-- (@let x = action()@, @f()@, @xs.map(f)@, @a != b@) come out as messages
-- that do not point at the cause.  'ghcHints' looks at such a diagnostic
-- together with the syntax tree at its position and, for a known
-- combination of the two, returns a sentence to show after GHC's message.
-- A hint is added to the message and changes nothing in it.
--
-- A diagnostic is classified by its error code where the compiler prints
-- one (GHC 9.6 and later) and by the wording of the message otherwise; the
-- wording is also what tells the many errors apart that share the code
-- @GHC-83865@.  The quotation marks differ between the text output
-- (@‘x’@) and the JSON output (@`x'@); both are understood.
--
-- Every rule has an identifier (@hint/let-bind@) in the manner of the lint
-- rules.
module Curly.Ghc.Hint
  ( Hint (..)
  , ghcHints
  , hintRules
  , renderHint
  ) where

import Data.Char (isAlphaNum, isSpace, isUpper)
import Data.List (find)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Ghc.Output
import Curly.Parser (ParseResult (..))
import Curly.Position
import Curly.Token

data Hint = Hint
  { hintRule :: !Text   -- ^ @hint/let-bind@
  , hintText :: !Text
  } deriving (Eq, Show)

-- | The identifiers of all rules, in the order they are tried.
hintRules :: [Text]
hintRules = map fst rules ++ ["hint/generated-signature"]

-- | The line that carries a hint under a message: @curly: text@.
renderHint :: Hint -> Text
renderHint h = "curly: " <> hintText h

-- | The hints for a diagnostic of GHC about the given source, which has to
-- be the text the compiler saw.  Most diagnostics get none.
ghcHints :: ParseResult -> GhcDiagnostic -> [Hint]
ghcHints parsed d
  | isJust (ghcRule d) = []   -- one of curly's own
  | null specific = [Hint "hint/generated-signature" t | Just t <- [generatedSignature site]]
  | otherwise = specific
  where
    site = siteOf parsed d
    specific = [Hint name t | (name, rule) <- rules, Just t <- [rule site]]

-- ---------------------------------------------------------------------------
-- Where a diagnostic is

data Site = Site
  { siteDiag  :: GhcDiagnostic
  , siteToken :: Maybe Token   -- ^ the token at the start of the span
  , sitePath  :: [Node]        -- ^ the nodes around it, innermost first; the last is the root
  }

siteOf :: ParseResult -> GhcDiagnostic -> Site
siteOf parsed d = Site d token (maybe [] (pathTo (parseTree parsed)) token)
  where
    (line, col) = ghcStart d
    token = find covers (nodeTokens (parseTree parsed))
    covers t =
      let Span s e = tokSpan t
      in tokKind t /= TkEOF && not (tokAuto t)
         && (posLine s, posCol s) <= (line, col) && (line, col) < (posLine e, posCol e)

pathTo :: Node -> Token -> [Node]
pathTo root t = go root []
  where
    go n acc = case [c | CNode c <- nodeChildren n, holds c] of
      (c : _) -> go c (n : acc)
      [] -> n : acc
    holds c = case (firstToken c, lastToken c) of
      (Just a, Just b) -> tokIndex a <= tokIndex t && tokIndex t <= tokIndex b
      _ -> False

message :: Site -> Text
message = ghcMessage . siteDiag

says :: Text -> Site -> Bool
says t s = t `T.isInfixOf` message s

hasCode :: Int -> Site -> Bool
hasCode n s = ghcCode (siteDiag s) == Just n

-- | The first node of a kind around the site.
enclosing :: NodeKind -> Site -> Maybe Node
enclosing k s = find ((== k) . nodeKind) (sitePath s)

-- | Whether a node begins with the token of the site.
startsAtSite :: Site -> Node -> Bool
startsAtSite s n = case (siteToken s, firstToken n) of
  (Just t, Just f) -> tokIndex t == tokIndex f
  _ -> False

-- | The source of a node without the surrounding trivia.
text :: Node -> Text
text n = T.strip (T.concat [tokText t <> (if tokWsAfter t then " " else "") | t <- nodeTokens n])

-- | What a message quotes, in order: @‘x’@ in text output, @`x'@ in JSON.
quoted :: Text -> [Text]
quoted t = case T.break (\c -> c == '‘' || c == '`') t of
  (_, rest) | T.null rest -> []
  (_, rest) ->
    let close = if T.head rest == '‘' then '’' else '\''
        (inner, after) = T.break (== close) (T.drop 1 rest)
    in if T.null after then [] else inner : quoted (T.drop 1 after)

-- | A type mismatch, and the expected and the actual type if the message
-- states them.
mismatch :: Site -> Maybe (Maybe (Text, Text))
mismatch s
  | not (says "Couldn't match" s) = Nothing
  | Just e <- labelled "Expected:", Just a <- labelled "Actual:" = Just (Just (e, a))
  | (_, rest) <- T.breakOn "expected type" m, not (T.null rest), (e : a : _) <- quoted rest = Just (Just (e, a))
  | otherwise = Just Nothing
  where
    m = message s
    labelled l = listToMaybe [T.strip r | line <- T.lines m, Just r <- [T.stripPrefix l (T.strip line)]]

-- ---------------------------------------------------------------------------
-- The rules

rules :: [(Text, Site -> Maybe Text)]
rules =
  [ ("hint/let-bind", letBind)
  , ("hint/empty-call", emptyCall)
  , ("hint/field-access", fieldAccess)
  , ("hint/operator-name", operatorName)
  , ("hint/string-plus", stringPlus)
  , ("hint/constraint-arrow", constraintArrow)
  , ("hint/kind-annotation", kindAnnotation)
  , ("hint/binder-list", binderList)
  , ("hint/trailing-block", trailingBlock)
  , ("hint/hole-in-argument", holeInArgument)
  , ("hint/extension", extension)
  , ("hint/placeholder", placeholder)
  ]

-- A mismatch between @m a@ and @a@ at a use of a variable that
-- @let x = call(...)@ bound.
letBind :: Site -> Maybe Text
letBind s = do
  Just (expected, actual) <- mismatch s
  tok <- siteToken s
  use <- listToMaybe (sitePath s)
  if nodeKind use == KEVar && tokKind tok == TkVarId && wraps expected actual then Just () else Nothing
  rhs <- listToMaybe (mapMaybe (binding (tokText tok)) (concatMap childNodes (sitePath s)))
  pure (T.concat
    [ "`", tokText tok, "` is bound with `let ", tokText tok, " = ", rhs
    , "`, which names the action without running it. To run it and bind its result write `let "
    , tokText tok, " <- ", rhs, "`." ])
  where
    -- `let x = f(...)`: the right hand side
    binding name n
      | nodeKind n == KDLet
      , [p] <- [c | c <- childNodes n, isPatKind (nodeKind c)], nodeKind p == KPVar, text p == name
      , [r] <- [c | c <- childNodes n, nodeKind c == KEqRhs]
      , [call] <- childNodes r, nodeKind call == KECall
      = Just (text call)
      | otherwise = Nothing
    -- the actual type is some `m` applied to the expected one; with type
    -- synonyms in the way (String, [Char]) an action in IO is still taken
    wraps expected actual = case topWords actual of
      ws@(_ : _ : _) -> unparen (last ws) == unparen expected
                          || (listToMaybe ws == Just "IO" && listToMaybe (topWords expected) /= Just "IO")
      _ -> False
    unparen t = maybe t T.strip (T.stripPrefix "(" t >>= T.stripSuffix ")")

-- | The words of a type at its top level: @IO (Maybe a)@ is @IO@ and
-- @(Maybe a)@.  A function type is one word.
topWords :: Text -> [Text]
topWords t
  | hasTopArrow = [T.strip t]
  | otherwise = filter (not . T.null) (go (0 :: Int) "" (T.unpack (T.strip t)))
  where
    hasTopArrow = arrow (0 :: Int) (T.unpack t)
    arrow _ [] = False
    arrow n (c : cs)
      | c `elem` ("([" :: String) = arrow (n + 1) cs
      | c `elem` (")]" :: String) = arrow (n - 1) cs
      | n == 0, c == '-', ('>' : _) <- cs = True
      | otherwise = arrow n cs
    go _ acc [] = [T.pack (reverse acc)]
    go n acc (c : cs)
      | c `elem` ("([" :: String) = go (n + 1) (c : acc) cs
      | c `elem` (")]" :: String) = go (n - 1) (c : acc) cs
      | isSpace c, n == 0 = T.pack (reverse acc) : go n "" cs
      | otherwise = go n (c : acc) cs

-- A function where a value is expected, at a call with empty parentheses.
emptyCall :: Site -> Maybe Text
emptyCall s = do
  types <- mismatch s
  call <- find (startsAtSite s) [n | n <- sitePath s, nodeKind n == KECall]
  [callee, args] <- Just (childNodes call)
  if nodeKind args == KArgList && null (childNodes args)
       && (says "applied to too few arguments" s || maybe False (isFunction . snd) types)
    then Just (T.concat
      [ "`", text call, "` passes no argument: empty parentheses do nothing, so this is the function `"
      , text callee, "` itself. Pass the arguments it takes; the unit value is passed as `", text callee, "(())`." ])
    else Nothing
  where isFunction t = length (topWords t) == 1 && "->" `T.isInfixOf` t

-- A missing HasField instance at `e.x`.
fieldAccess :: Site -> Maybe Text
fieldAccess s = do
  if says "HasField" s && (says "No instance for" s || says "arising from selecting the field" s) then Just () else Nothing
  access <- find (startsAtSite s) [n | n <- sitePath s, nodeKind n == KEField]
  (receiver, name) <- case childNodes access of
    ns@(n : _ : _) -> Just (text n, text (last ns))
    _ -> Nothing
  pure (T.concat
    [ "`", receiver, ".", name, "` is record field access: it needs a field `", name, "` in the type of `", receiver
    , "`. There are no method calls; a function is applied as `", name, "(", receiver, ")`, or `", receiver, " & ", name
    , "` with `&` from Data.Function." ])

-- An operator that is not in scope and has another name in Haskell.
operatorName :: Site -> Maybe Text
operatorName s = do
  (_, rest) <- Just (T.breakOn "not in scope:" (message s))
  op <- T.stripPrefix "(" (T.stripStart (T.drop 13 rest)) >>= Just . T.takeWhile (/= ')')
  if hasCode 88464 s || says "Variable not in scope" s then Just () else Nothing
  tok <- siteToken s
  if tokText tok == op then lookup op operatorNames else Nothing

operatorNames :: [(Text, Text)]
operatorNames =
  [ ("!=", notEqual), ("!==", notEqual), ("<>=", notEqual)
  , ("===", "equality is `==`.")
  , ("%", "the remainder is a function: ``a `mod` b`` or ``a `rem` b`` (they differ for negative numbers); `mod(a, b)` works too.")
  , ("<<", "a left shift is `shiftL(a, n)` from Data.Bits.")
  , (">>>", "a right shift is `shiftR(a, n)` from Data.Bits.")
  , ("??", "a default for a `Maybe` is `fromMaybe(def, m)` from Data.Maybe; the first of two `Maybe`s is `a <|> b` from Control.Applicative.")
  , ("?.", "there is no optional chaining; apply a function inside a `Maybe` with `fmap(f, m)` or `f <$> m`.")
  , ("|>", "the pipe that passes a value to a function is `&` from Data.Function.")
  , ("<|", "application without parentheses is `$`.")
  ] ++ [(op, assignment) | op <- ["+=", "-=", "*=", "&&=", "||=", "??=", "++="]]
  where
    notEqual = "inequality is `/=`."
    assignment = "there is no assignment: a binding never changes. Bind the new value to a new name with `let`, or keep the state in a reference such as `IORef` and use `modifyIORef`."

-- `+` on strings or lists.
stringPlus :: Site -> Maybe Text
stringPlus s = do
  tok <- siteToken s
  if instanceCase tok || literalCase tok then Just advice else Nothing
  where
    advice = "`+` adds numbers only. Strings and lists are joined with `++`, or with `<>`; a number becomes a string with `show(n)`."
    -- No instance for ‘Num String’ arising from a use of ‘+’
    instanceCase tok =
      says "No instance for" s && tokIsSym "+" tok
        && maybe False textual (instanceType (message s))
    instanceType m = case T.breakOn "Num " m of
      (_, rest) | not (T.null rest) -> Just (T.strip (T.pack (balanced (0 :: Int) (T.unpack (T.drop 4 rest)))))
      _ -> Nothing
    -- up to the closing quote or the parenthesis that was opened before
    balanced _ [] = []
    balanced n (c : cs)
      | c `elem` ("’'\n" :: String) = []
      | c == '(' || c == '[' = c : balanced (n + 1) cs
      | c == ')' || c == ']' = if n == 0 then [] else c : balanced (n - 1) cs
      | otherwise = c : balanced n cs
    textual t = t `elem` ["String", "[Char]", "Text", "T.Text"] || "[" `T.isPrefixOf` t
    -- a mismatch at a string literal that is an operand of `+`
    literalCase tok =
      isJust (mismatch s) && tokKind tok == TkString
        && case sitePath s of
             (lit : sq : _) | nodeKind lit == KELit, nodeKind sq == KEOpSeq -> any (besidePlus tok) (pairs (nodeChildren sq))
             _ -> False
    pairs cs = zip cs (drop 1 cs)
    besidePlus tok = \case
      (CNode n, CTok op) -> tokIsSym "+" op && fmap tokIndex (lastToken n) == Just (tokIndex tok)
      (CTok op, CNode n) -> tokIsSym "+" op && fmap tokIndex (firstToken n) == Just (tokIndex tok)
      _ -> False

-- A type where a constraint is expected, on the left of `=>`.
constraintArrow :: Site -> Maybe Text
constraintArrow s = do
  if says "Expected a constraint" s then Just () else Nothing
  tok <- siteToken s
  qual <- enclosing KTQual s
  arrow <- find (\t -> tokKind t == TkReservedOp && tokText t == "=>") (childTokens qual)
  if tokIndex tok < tokIndex arrow then Just () else Nothing
  (left, right) <- case childNodes qual of
    [l, r] -> Just (text l, text r)
    _ -> Nothing
  pure (T.concat
    [ "in a type, `=>` puts class constraints in front of a type, so `", left, "` is read as a constraint. "
    , "A function type is written with `->`: `", left, " -> ", right, "`. (`=>` makes a lambda only in an expression.)" ])

-- A kind error at `a: K` in a binder list.
kindAnnotation :: Site -> Maybe Text
kindAnnotation s = do
  if any (`says` s) ["Expected a type, but", "Expecting one more argument", "Expected kind", "Expected a kind"]
    then Just () else Nothing
  bind <- enclosing KTvBind s
  _ <- enclosing KGenerics s
  (name, kind) <- case childNodes bind of
    [n, k] | nodeKind n == KName -> Just (text n, text k)
    _ -> Nothing
  pure (T.concat
    [ "`", name, ": ", kind, "` in a binder list gives `", name, "` the kind `", kind
    , "`. A class constraint goes in a `where` clause after the result type: `where ", kind, "<", name, ">`." ])

-- A type variable that the binder list of a `fn` does not name.
binderList :: Site -> Maybe Text
binderList s = do
  if says "Not in scope: type variable" s then Just () else Nothing
  var <- listToMaybe (quoted (message s))
  fn <- enclosing KDFn s
  generics <- listToMaybe [c | c <- childNodes fn, nodeKind c == KGenerics]
  let bound = [text n | b <- childNodes generics, nodeKind b == KTvBind, n <- take 1 (childNodes b)]
      name = maybe "" text (listToMaybe [c | c <- childNodes fn, nodeKind c == KName])
  if var `elem` bound then Nothing else Just ()
  pure (T.concat
    [ "`fn ", name, "<", T.intercalate ", " bound, ">` has a binder list, so its signature starts with `forall` "
    , "and the list has to name every type variable of the annotations. Add `", var, "`: `<"
    , T.intercalate ", " (bound ++ [var]), ">`, or leave the list out." ])

-- A value applied to a block: `p { ... }` meant as a record update.
trailingBlock :: Site -> Maybe Text
trailingBlock s = do
  _ <- mismatch s
  -- "one value argument" up to GHC 9.10, "one visible argument" after
  if (says "is applied to" s && says "but its type" s) || says "applied to too many arguments" s
    then Just () else Nothing
  trailing <- find (startsAtSite s) [n | n <- sitePath s, nodeKind n == KETrailing]
  callee <- listToMaybe (childNodes trailing)
  if nodeKind callee `elem` [KEVar, KEField] then Just () else Nothing
  pure (T.concat
    [ "`", text callee, " { ... }` is a call with a trailing block: the block is passed to `", text callee
    , "` as an argument. A record update is written `{ ...", text callee, ", field = value }`." ])

-- A typed hole from a `_` inside an argument.
holeInArgument :: Site -> Maybe Text
holeInArgument s = do
  if says "Found hole" s then Just () else Nothing
  tok <- siteToken s
  if tokKind tok == TkUnderscore then Just () else Nothing
  case sitePath s of
    (wild : parent : _)
      | nodeKind wild == KEWild, nodeKind parent /= KArgList, isJust (enclosing KArgList s) ->
          Just "`_` stands for a parameter only when it is a whole argument, as in `f(_, 1)`; inside a larger expression it is a typed hole. Write a section such as `(+ 1)` or a lambda such as `x => x + 1`."
    _ -> Nothing

-- A message that asks for a language extension.
extension :: Site -> Maybe Text
extension s = do
  ext <- listToMaybe (wanted (message s))
  let construct
        | ext /= "ScopedTypeVariables" = Nothing
        | Just _ <- enclosing KPSig s = Just "a type annotation inside a pattern"
        | Just _ <- enclosing KParam s, Just _ <- enclosing KELambda s = Just "a type annotation on a lambda parameter"
        | otherwise = Nothing
      included
        | ext `elem` ghc2021 = " The language `GHC2021` includes it."
        | otherwise = ""
  pure (T.concat
    [ maybe "this" id construct, " needs the extension `", ext, "`, which curly does not switch on by itself. "
    , "Put `{-# LANGUAGE ", ext, " #-}` at the top of the file, or name it under `default-extensions` in the cabal file."
    , included ])
  where
    -- the extension names in the sentences GHC uses to suggest one
    wanted m
      | any (`T.isInfixOf` m) cues = [w | w <- map (T.dropAround (not . isAlphaNum)) (T.words m), isExtensionName w]
      | otherwise = []
    cues = ["intended to use", "Use ", "use ", "Enable ", "enable ", "enabling ", " with ", "extension"]
    isExtensionName w = w `elem` extensionNames
    ghc2021 = ["ScopedTypeVariables", "TypeApplications", "KindSignatures", "FlexibleContexts", "FlexibleInstances"
              , "MultiParamTypeClasses", "RankNTypes", "TypeOperators", "ExistentialQuantification"
              , "StandaloneKindSignatures", "ConstraintKinds", "DeriveFunctor", "DeriveGeneric", "DeriveTraversable"
              , "DeriveFoldable", "GeneralizedNewtypeDeriving", "InstanceSigs", "PolyKinds", "ConstrainedClassMethods" ]

-- | The extensions curly leaves to the user (see the list of the automatic
-- @LANGUAGE@ pragma in the language description) and that GHC suggests in
-- its messages.
extensionNames :: [Text]
extensionNames =
  [ "ScopedTypeVariables", "RankNTypes", "GADTs", "TypeFamilies", "TypeFamilyDependencies", "DataKinds", "PolyKinds"
  , "MultiParamTypeClasses", "FunctionalDependencies", "FlexibleInstances", "FlexibleContexts", "UndecidableInstances"
  , "StandaloneKindSignatures", "RoleAnnotations", "OverloadedStrings", "OverloadedLists", "OverloadedLabels"
  , "ConstraintKinds", "AllowAmbiguousTypes", "DeriveFunctor", "DeriveFoldable", "DeriveTraversable", "DeriveGeneric"
  , "DeriveAnyClass", "DeriveDataTypeable", "DeriveLift", "GeneralizedNewtypeDeriving", "QuantifiedConstraints"
  , "ImpredicativeTypes", "LiberalTypeSynonyms", "TypeSynonymInstances", "ConstrainedClassMethods", "NamedWildCards"
  , "PartialTypeSignatures", "TemplateHaskell", "TemplateHaskellQuotes", "QuasiQuotes", "MagicHash", "UnboxedTuples"
  , "UnboxedSums", "ImplicitParams", "LinearTypes", "Arrows", "StaticPointers", "CPP", "ForeignFunctionInterface"
  , "CApiFFI", "UnliftedNewtypes", "UnliftedFFITypes", "NumDecimals", "NegativeLiterals", "DuplicateRecordFields"
  , "NoFieldSelectors", "OverloadedRecordUpdate", "RebindableSyntax", "ApplicativeDo", "MonadComprehensions"
  , "TransformListComp", "Strict", "StrictData", "TypeAbstractions", "RequiredTypeArguments", "TypeData"
  , "NullaryTypeClasses", "EmptyDataDeriving", "DefaultSignatures", "TypeInType", "TypeApplications", "KindSignatures"
  , "TypeOperators", "ExistentialQuantification", "InstanceSigs", "PatternSynonyms", "ViewPatterns", "BangPatterns"
  , "LambdaCase", "MultiWayIf", "TupleSections", "RecordWildCards", "NamedFieldPuns", "StandaloneDeriving"
  , "DerivingStrategies", "DerivingVia", "ExplicitForAll", "ExplicitNamespaces", "PackageImports", "RecursiveDo"
  , "ParallelListComp", "NumericUnderscores", "BinaryLiterals", "HexFloatLiterals", "EmptyCase", "GADTSyntax"
  , "OverloadedRecordDot", "QualifiedDo", "MultilineStrings", "OrPatterns" ]

-- A message that shows a parameter generated for a `_` placeholder.
placeholder :: Site -> Maybe Text
placeholder s = do
  if says "__arg" s then Just () else Nothing
  call <- find hasPlaceholder [n | n <- sitePath s, nodeKind n == KECall]
  pure (T.concat
    [ "`__arg1`, `__arg2`, ... in the message are the parameters curly generates for `_` placeholders: `", text call
    , "` is a function of its `_` arguments, `", lambda call, "`." ])
  where
    hasPlaceholder call = any ((== KEWild) . nodeKind) (arguments call)
    arguments call = concat [childNodes a | a <- childNodes call, nodeKind a == KArgList]
    lambda call =
      let wilds = length (filter ((== KEWild) . nodeKind) (arguments call))
          params = take wilds (map T.singleton ['x', 'y', 'z'] ++ ["p" <> T.pack (show n) | n <- [4 :: Int ..]])
          callee = maybe "" text (listToMaybe (childNodes call))
          fill (p : ps) (a : as) | nodeKind a == KEWild = p : fill ps as
          fill ps (a : as) = text a : fill ps as
          fill _ [] = []
          header = case params of
            [p] -> p
            _ -> "(" <> T.intercalate ", " params <> ")"
      in header <> " => " <> callee <> "(" <> T.intercalate ", " (fill params (arguments call)) <> ")"

-- A message that quotes a signature the user did not write as such: it was
-- generated from the inline annotations of a `fn` or a `let`.
generatedSignature :: Site -> Maybe Text
generatedSignature s = do
  if says "In the type signature" s || says "In the type signature for" s then Just () else Nothing
  decl <- find (\n -> nodeKind n `elem` [KDFn, KDLet]) (sitePath s)
  tok <- siteToken s
  -- the position is in the head of the declaration, not in its body
  let bodyStart = listToMaybe
        [ tokIndex f | c <- childNodes decl, nodeKind c `elem` [KEqRhs, KGuardRhs, KEBlock, KWhereClause]
        , Just f <- [firstToken c] ]
  if maybe True (tokIndex tok <) bodyStart then Just () else Nothing
  name <- case [c | c <- childNodes decl, nodeKind c `elem` [KName, KPVar]] of
    (n : _) | not (T.null (text n)), not (isUpper (T.head (text n))) -> Just (text n)
    _ -> Nothing
  if any ((== KTypeAnn) . nodeKind) (childNodes decl) then Just () else Nothing
  pure (T.concat
    [ "the signature `", name, " :: ...` in the message is generated from the annotations of `", keyword decl, " ", name
    , "`: the binder list, the parameter types, the result type and the `where` constraints, in Haskell notation." ])
  where keyword decl = if nodeKind decl == KDFn then "fn" else "let"
