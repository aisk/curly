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
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Ghc.Output
import Curly.Ghc.Site
import Curly.Parser (ParseResult (..))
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
  , ("hint/hole", hole)
  , ("hint/extension", extension)
  , ("hint/not-stock-derivable", notStockDerivable)
  , ("hint/failed-pattern", failedPattern)
  , ("hint/tuple-parameter", tupleParameter)
  , ("hint/interpolation", interpolation)
  , ("hint/return-value", returnValue)
  , ("hint/single-quotes", singleQuotes)
  , ("hint/for-collection", forCollection)
  , ("hint/tuple-argument", tupleArgument)
  , ("hint/if-without-else", ifWithoutElse)
  , ("hint/ambiguous-field", ambiguousField)
  , ("hint/block-value", blockValue)
  , ("hint/pure-block", pureBlock)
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

-- The second type is some `m` applied to the first one; with type synonyms
-- in the way (String, [Char]) an action in IO is still taken.
wraps :: Text -> Text -> Bool
wraps plain action = case topWords action of
  ws@(_ : _ : _) -> unparen (last ws) == unparen plain
                      || (listToMaybe ws == Just "IO" && listToMaybe (topWords plain) /= Just "IO")
  _ -> False
  where unparen t = maybe t T.strip (T.stripPrefix "(" t >>= T.stripSuffix ")")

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
    , "`. There are no method calls; a function is applied as `", name, "(", receiver, ")`, and composition is written with spaces, `"
    , receiver, " . ", name, "`." ])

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
  [ ("!==", notEqual), ("<>=", notEqual)
  , ("===", "equality is `==`.")
  , ("%", "the remainder is a function: `mod(a, b)` or `rem(a, b)` (they differ for negative numbers).")
  , ("<<", "a left shift is `shiftL(a, n)` from Data.Bits.")
  , (">>>", "a right shift is `shiftR(a, n)` from Data.Bits.")
  , ("??", "a default for a `Maybe` is `fromMaybe(def, m)` from Data.Maybe; the first of two `Maybe`s is `a <|> b` from Control.Applicative.")
  , ("?.", "there is no optional chaining; apply a function inside a `Maybe` with `fmap(f, m)` or `f <$> m`.")
  , ("|>", "the pipe that passes a value to a function is `&` from Data.Function.")
  , ("<|", "a function is applied with parentheses: `f(x)`.")
  ]
  where
    notEqual = "inequality is `!=`."

-- An inserted expression of a string that has another type than the string.
interpolation :: Site -> Maybe Text
interpolation s = do
  if says "‘(<>)’" s || says "`(<>)'" s then Just () else Nothing
  -- a string of another kind needs a conversion, not `show`
  case mismatch s of
    Just (Just (_, actual)) | actual `notElem` ["String", "[Char]", "Text", "T.Text", "Data.Text.Text"] -> Just ()
    Just Nothing -> Just ()
    _ -> Nothing
  whole <- enclosing KEInterp s
  part <- find (startsAtSite s) (childNodes whole)
  pure (T.concat
    [ "`${", text part, "}` is put into the string as it is and has to have the type of the string; there is no conversion. "
    , "For a number or another value that can be shown write `${show(", text part, ")}`." ])

-- `return e` in a function whose result is an action, with a plain value.
returnValue :: Site -> Maybe Text
returnValue s = do
  ret <- enclosing KEReturn s
  value <- find (startsAtSite s) (childNodes ret)
  if plainForAction || numberForAction then Just () else Nothing
  pure $ case container of
    Just (what, before, after) -> T.concat
      [ "`return` gives the result of the function as it is, and the result of this function is ", what, ": write `return "
      , before, text value, after, "`." ]
    Nothing -> T.concat
      [ "`return` gives the result of the function as it is, and the result of this function is an action: write `return pure("
      , text value, ")`." ]
  where
    container = case mismatch s of
      Just (Just (expected, _)) -> case topWords expected of
        ("Maybe" : _) -> Just ("a `Maybe`", "Just(", ")")
        ("Either" : _) -> Just ("an `Either`", "Right(", ")")
        _ -> Nothing
      _ -> Nothing
    plainForAction = case mismatch s of
      Just (Just (expected, actual)) -> wraps actual expected
      _ -> False
    -- No instance for ‘Num (IO Int)’ arising from the literal ‘0’
    numberForAction = says "arising from the literal" s
      && case T.breakOn "No instance for " (message s) of
           (_, rest) | Just c <- instanceText (T.drop 16 rest), [_, t] <- topWords c -> length (topWords (unparens t)) > 1
           _ -> False
    -- ‘Num (IO Int)’, and (Num (IO Int)) as GHC 9.4 writes it
    instanceText t = case T.uncons t of
      Just ('(', _) -> Just (unparens (T.pack (matching (0 :: Int) (T.unpack t))))
      Just _ -> listToMaybe (quoted (T.takeWhile (/= '\n') t))
      Nothing -> Nothing
    matching _ [] = []
    matching n (c : cs)
      | c == '(' = c : matching (n + 1) cs
      | c == ')' = if n == 1 then [c] else c : matching (n - 1) cs
      | otherwise = c : matching n cs
    unparens t = maybe t T.strip (T.stripPrefix "(" t >>= T.stripSuffix ")")

-- 'text', which is the quotation of the name text'.
singleQuotes :: Site -> Maybe Text
singleQuotes s = do
  if says "ot in scope" s && says "Template Haskell quotation" s then Just () else Nothing
  quote <- enclosing KENameQuote s
  name <- T.stripSuffix "'" (T.drop 1 (text quote))
  if "'" `T.isPrefixOf` text quote && not ("'" `T.isPrefixOf` T.drop 1 (text quote)) then Just () else Nothing
  pure (T.concat
    [ "a string is written with double quotes: `\"", name, "\"`. Single quotes are for one character, `'a'`, and `'name` is the Template Haskell name of a value." ])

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
    [ "`fn ", name, "<", T.intercalate ", " bound, ">` declares its type variables, "
    , "and the list has to name every one the types mention. Add `", var, "`: `<"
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

-- A typed hole from a `_` in an expression.
hole :: Site -> Maybe Text
hole s = do
  if says "Found hole" s then Just () else Nothing
  tok <- siteToken s
  if tokKind tok == TkUnderscore then Just () else Nothing
  Just "`_` in an expression is a typed hole: GHC reports the type that is missing there. It does not stand for a parameter; write a lambda such as `x => x + 1`."

-- A message that asks for a language extension.
extension :: Site -> Maybe Text
extension s = do
  ext <- listToMaybe (wanted (message s))
  if ext == "OverloadedStrings"
    then Just "string literals have the type `String`. To use them as `Text` as well, put `overloaded-strings = true` into curly.toml."
    else Just (T.concat
      [ "the language extensions of curly are fixed and `", ext, "` is not one of them: write what needs it in a Haskell module of the same package." ])
  where
    -- the extension names in the sentences GHC uses to suggest one
    wanted m
      | any (`T.isInfixOf` m) cues = [w | w <- map (T.dropAround (not . isAlphaNum)) (T.words m), w `elem` extensionNames]
      | otherwise = []
    cues = ["intended to use", "Use ", "use ", "Enable ", "enable ", "enabling ", " with ", "extension"]

-- | The extensions GHC suggests in its messages and curly does not have on.
extensionNames :: [Text]
extensionNames =
  [ "TypeFamilyDependencies", "FunctionalDependencies", "OverloadedStrings", "OverloadedLists", "OverloadedLabels"
  , "DeriveDataTypeable", "QuantifiedConstraints", "ImpredicativeTypes", "LiberalTypeSynonyms", "NamedWildCards"
  , "PartialTypeSignatures", "MagicHash", "UnboxedTuples", "UnboxedSums", "ImplicitParams", "LinearTypes", "Arrows"
  , "StaticPointers", "CPP", "CApiFFI", "UnliftedNewtypes", "UnliftedFFITypes", "NumDecimals", "NegativeLiterals"
  , "NoFieldSelectors", "OverloadedRecordUpdate", "RebindableSyntax", "ApplicativeDo", "MonadComprehensions"
  , "TransformListComp", "Strict", "StrictData", "TypeAbstractions", "RequiredTypeArguments", "TypeData"
  , "DefaultSignatures", "ViewPatterns", "MultiWayIf", "RecordWildCards", "PackageImports", "RecursiveDo"
  , "ParallelListComp", "QualifiedDo", "MultilineStrings", "OrPatterns" ]

-- A class that `deriving` cannot write an instance of by itself.
notStockDerivable :: Site -> Maybe Text
notStockDerivable s = do
  if says "is not a stock derivable class" s || says "is not a derivable class" s then Just () else Nothing
  let name = maybe "the class" (\c -> "`" <> c <> "`") (listToMaybe (quoted (message s)))
  pure (T.concat
    [ name, " cannot be derived this way. For a `newtype` write `deriving newtype C`, which reuses the instance of the type inside; "
    , "`deriving (C) via T` reuses the instance of `T`; `deriving anyclass C` takes the default methods of the class." ])

-- A refutable pattern on the left of a `let`.
failedPattern :: Site -> Maybe Text
failedPattern s = do
  if "incomplete-uni-patterns" `elem` ghcFlags (siteDiag s) then Just () else Nothing
  _ <- enclosing KDLet s
  Just "this `let` fails at run time for the values its pattern does not match: use `match`, or `if (let P = e) … else …`."

-- A function of one tuple where a function of two parameters is expected,
-- or the other way round.
tupleParameter :: Site -> Maybe Text
tupleParameter s = do
  Just (expected, actual) <- mismatch s
  lam <- enclosing KELambda s
  params <- listToMaybe [p | p <- childNodes lam, nodeKind p == KParamList]
  let n = length (childNodes params)
  if n >= 2 && any isTuple [expected, actual] then Just () else Nothing
  pure (T.concat
    [ "`", text params, " => …` is a function of ", T.pack (show n), " parameters. A function of one tuple is written `("
    , text params, ") => …`." ])
  where isTuple t = "(" `T.isPrefixOf` t && T.any (== ',') t

-- What a `for` goes through is not a collection.
forCollection :: Site -> Maybe Text
forCollection s = do
  Just (expected, actual) <- mismatch s
  generator <- enclosing KQBind s
  loop <- enclosing KEFor s
  source <- listToMaybe (reverse (childNodes generator))
  if startsAtSite s source && any (\c -> nodeKind c == KECond && generator `elem` childNodes c) (childNodes loop)
       && unknownHead expected && not (unknownHead actual) && not (says "Couldn't match kind" s)
    then Just () else Nothing
  pure (T.concat
    [ "`for` goes through the elements of a collection: a list, a `Maybe`, a `Set`, the values of a `Map` (anything `Foldable`). `"
    , text source, "` is a value of type `", actual, "`."
    , if actual `elem` ["Int", "Integer", "Word"] then " The numbers up to it are `[1 .. " <> text source <> "]`." else ""
    , if actual `elem` ["Text", "T.Text", "Data.Text.Text"] then " The characters of a `Text` are `unpack(" <> text source <> ")` from Data.Text." else "" ])

-- | A type GHC does not know the head of: @t0 Int@, @m0 ()@.
unknownHead :: Text -> Bool
unknownHead t = case topWords t of
  (h : _ : _) -> case T.unpack h of
    (c : cs) -> c `elem` ['a' .. 'z'] && not (null cs) && all (`elem` ['0' .. '9']) (dropWhile (`notElem` ['0' .. '9']) cs)
                  && any (`elem` ['0' .. '9']) cs
    [] -> False
  _ -> False

-- `f(1, 2)` for a function of one pair, and `f((1, 2))` for a function of
-- two parameters.
tupleArgument :: Site -> Maybe Text
tupleArgument s = do
  _ <- mismatch s
  call <- find (startsAtSite s) [n | n <- sitePath s, nodeKind n == KECall]
  [callee, args] <- Just (childNodes call)
  let given = childNodes args
      tuple = "(" <> T.intercalate ", " (map text given) <> ")"
  case given of
    [one] | nodeKind one == KETuple, says "applied to too few arguments" s ->
      Just (T.concat
        [ "`", text call, "` passes one argument, a tuple. The arguments of a function with several parameters are not in parentheses of their own: `"
        , text callee, text one, "`." ])
    (_ : _ : _)
      | says "is applied to" s, says "but its type" s
      , Just ty <- listToMaybe (quoted (snd (T.breakOn "but its type" (message s))))
      , parameters@(_ : _) <- init (arrowParts ty), any isTuple parameters ->
          Just (T.concat
            [ "`", text call, "` passes ", T.pack (show (length given)), " arguments. An argument that is a tuple has parentheses of its own"
            , case parameters of
                [_] -> ": `" <> text callee <> "(" <> tuple <> ")`."
                _ -> ", as in `f(a, (b, c))`." ])
    _ -> Nothing
  where
    isTuple w = "(" `T.isPrefixOf` w && ")" `T.isSuffixOf` w && T.any (== ',') w
    -- `Int -> (Int, Int) -> Int`: the parameters and the result
    arrowParts ty = map (T.strip . T.pack) (go (0 :: Int) "" (T.unpack ty))
      where
        go _ acc [] = [reverse acc]
        go n acc (c : cs)
          | c `elem` ("([" :: String) = go (n + 1) (c : acc) cs
          | c `elem` (")]" :: String) = go (n - 1) (c : acc) cs
          | n == 0, c == '-', ('>' : rest) <- cs = reverse acc : go n "" rest
          | otherwise = go n (c : acc) cs

-- The block of an `if` without `else` that is not an action without a
-- result.
ifWithoutElse :: Site -> Maybe Text
ifWithoutElse s
  | added = Just (advice "")
  | otherwise = do
      statement <- lastOfBareIf
      if valueForAction || numberForAction then Just (advice (" `" <> text statement <> "` is a value.")) else Nothing
  where
    advice what = T.concat
      [ "an `if` without `else` is a statement and has no value: its block has to be an action without a result (Haskell's `when`)."
      , what
      , " A value for both cases needs an `else`, `if (c) a else b`; `return e` leaves the function with a value; "
      , "the result of an action is dropped with `let _ <- action`." ]
    -- GHC is at the `else pure(())` that the translation added: behind
    -- the tokens of the line
    added = isNothing (siteToken s)
      && any (`says` s) ["In the first argument of ‘pure’, namely ‘()’", "In the expression: pure ()", "namely ‘()’\n"]
      && any (\n -> nodeKind n == KEIf && bare n) (sitePath s)
    bare n = not (any (tokIsKw "else") (childTokens n))
    -- the last statement of the block of such an `if`, at the site
    lastOfBareIf = listToMaybe
      [ st
      | (st, block, parent) <- zip3 (sitePath s) (drop 1 (sitePath s)) (drop 2 (sitePath s))
      , nodeKind block == KEBlock, nodeKind parent == KEIf, bare parent
      , startsAtSite s st, fmap tokIndex (lastToken st) == fmap tokIndex (lastToken' block) ]
    lastToken' block = listToMaybe (reverse [t | c <- childNodes block, Just t <- [lastToken c]])
    valueForAction = case mismatch s of
      Just (Just (expected, _)) -> unknownHead expected || wrapsUnit expected
      _ -> False
    wrapsUnit t = case topWords t of
      ws@(_ : _ : _) -> last ws == "()"
      _ -> False
    numberForAction = says "arising from the literal" s && says "No instance for" s

-- An update of a field whose name two record types in scope share: a
-- warning if the type of the record is known, an error if it is not.
ambiguousField :: Site -> Maybe Text
ambiguousField s = do
  if warned || rejected then Just () else Nothing
  update <- enclosing KERecordUpdate s
  -- the warning is at the field, the error at the record
  let fields = [text name | f <- childNodes update, nodeKind f == KFieldBind, name <- take 1 (childNodes f), nodeKind name == KName]
      field = case [f | Just t <- [siteToken s], f <- fields, f == tokText t] ++ [f | f <- fields, ("‘" <> f <> "’") `T.isInfixOf` message s] of
        (f : _) -> Just f
        [] | [f] <- fields -> Just f
        _ -> Nothing
  pure (T.concat
    [ "more than one record type in scope has ", maybe "a field of this name" (\f -> "a field `" <> f <> "`") field
    , ", and an update does not say which one it means. "
    , if warned
        then "GHC finds the record by its type here and warns that a future version will not. "
        else "A signature that gives the type of the record lets GHC find it, with a warning that a future version will not. "
    , "Give the fields names of their own; or define the types in different modules and import one of the modules with `as` only, "
    , "so that one field alone has the plain name; or build the record anew with its constructor." ])
  where
    warned = "ambiguous-fields" `elem` ghcFlags (siteDiag s) && any (`says` s) ["record update", "Record update"]
    rejected = ghcSeverity (siteDiag s) == GhcError && any (`says` s) ["Record update is ambiguous", "Ambiguous record update"]

-- The last statement of a block that is an action, which is a plain value.
blockValue :: Site -> Maybe Text
blockValue s = do
  Just (expected, actual) <- mismatch s
  if wraps actual expected && not (any unknown (T.words expected)) then Just () else Nothing
  statement <- listToMaybe
    [ st
    | (st, block, parent) <- zip3 (sitePath s) (drop 1 (sitePath s)) (drop 2 (sitePath s))
    , nodeKind block == KEBlock, startsAtSite s st
    , nodeKind parent `notElem` [KEFor, KEWhile]
    , not (nodeKind parent == KEIf && not (any (tokIsKw "else") (childTokens parent)))
    , length (childNodes block) > 1
    , fmap tokIndex (lastToken st) == fmap tokIndex (listToMaybe (reverse [t | c <- childNodes block, Just t <- [lastToken c]])) ]
  if nodeKind statement `elem` [KEReturn, KEIf, KEMatch, KEFor, KEWhile] then Nothing else Just ()
  pure (T.concat
    [ "this block has statements, so it is an action, and its last statement has to be one too: `pure("
    , text statement, ")` is the action that gives the value `", text statement, "`." ])
  where
    -- a type GHC has not found: a0, b1
    unknown w = case T.unpack (T.dropAround (`elem` ("()[]," :: String)) w) of
      (c : cs@(_ : _)) -> c `elem` ['a' .. 'z'] && all (`elem` ['0' .. '9']) cs
      _ -> False

-- An expression statement in a block of a function that is not an action.
pureBlock :: Site -> Maybe Text
pureBlock s = do
  Just (expected, actual) <- mismatch s
  -- the statement is some action `m0 b0` or `IO b1` whose result GHC does
  -- not know, because nothing asks for it
  if unknownResult actual && not (unknownHead expected) && not (unknownResult expected) then Just () else Nothing
  statement <- listToMaybe
    [ st
    | (st, block) <- zip (sitePath s) (drop 1 (sitePath s))
    , nodeKind block == KEBlock, startsAtSite s st
    , fmap tokIndex (lastToken st) /= fmap tokIndex (listToMaybe (reverse [t | c <- childNodes block, Just t <- [lastToken c]])) ]
  if nodeKind statement `elem` [KDLet, KDFn, KSBind, KSVar, KSAssign, KSLetElse, KEReturn, KEFor, KEWhile] then Nothing else Just ()
  pure (T.concat
    [ "a statement that is only an expression is an action that the block runs, which makes the block an action; the type `"
    , expected, "` expected here is not one. In a function that is not an action a block consists of definitions (`let`), "
    , "assignments to a `var`, `if` and `match` that leave with `return`, and a last expression, which is its value." ])

-- | An applied type whose last argument GHC does not know: @IO b1@.
unknownResult :: Text -> Bool
unknownResult t = case topWords t of
  ws@(_ : _ : _) -> case T.unpack (last ws) of
    (c : cs@(_ : _)) -> c `elem` ['a' .. 'z'] && all (`elem` ['0' .. '9']) cs
    _ -> False
  _ -> False

-- A message that quotes a signature the user did not write as such: it was
-- generated from the inline annotations of a `fn` or a `let`.
generatedSignature :: Site -> Maybe Text
generatedSignature s = do
  if says "In the type signature" s || says "In the type signature for" s then Just () else Nothing
  decl <- find (\n -> nodeKind n `elem` [KDFn, KDLet]) (sitePath s)
  tok <- siteToken s
  -- the position is in the head of the declaration, not in its body
  let bodyStart = listToMaybe
        [ tokIndex f | c <- childNodes decl, nodeKind c `elem` [KEqRhs, KEBlock]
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
