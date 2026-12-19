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

import Control.Applicative ((<|>))
import Data.Char (isAlphaNum, isSpace, isUpper)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Control (blockStatements, loopRunsActions, markOperand, markedLet, marksOf)
import Curly.Cst
import Curly.Ghc.Output
import Curly.Ghc.Rewrite (curlyType)
import Curly.Ghc.Site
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
  -- long types: `Couldn't match expected type: a` and `with actual type: b` on two lines
  | Just e <- after "expected type:", Just a <- after "with actual type:" = Just (Just (e, a))
  | (_, rest) <- T.breakOn "expected type" m, not (T.null rest), (e : a : _) <- quoted rest = Just (Just (e, a))
  | otherwise = Just Nothing
  where
    m = message s
    labelled l = listToMaybe [T.strip r | line <- T.lines m, Just r <- [T.stripPrefix l (T.strip line)]]
    after l = listToMaybe [T.strip (T.drop (T.length l) r) | line <- T.lines m, let r = snd (T.breakOn l line), not (T.null r)]

-- ---------------------------------------------------------------------------
-- The rules

rules :: [(Text, Site -> Maybe Text)]
rules =
  [ ("hint/let-bind", letBind)
  , ("hint/bind-mark-monad", markMonad)
  , ("hint/bind-mark-value", markValue)
  , ("hint/bind-mark-missing", markMissing)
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
  , ("hint/show-insertion", showInsertion)
  , ("hint/return-value", returnValue)
  , ("hint/single-quotes", singleQuotes)
  , ("hint/for-collection", forCollection)
  , ("hint/yield-name", yieldName)
  , ("hint/loop-list", loopList)
  , ("hint/loop-action", loopAction)
  , ("hint/try-monad", tryMonad)
  , ("hint/catch-exception", catchException)
  , ("hint/try-value", tryValue)
  , ("hint/tuple-argument", tupleArgument)
  , ("hint/trailing-return", trailingReturn)
  , ("hint/loop-end", loopEnd)
  , ("hint/if-without-else", ifWithoutElse)
  , ("hint/ambiguous-field", ambiguousField)
  , ("hint/block-value", blockValue)
  , ("hint/pure-block", pureBlock)
  , ("hint/tuple-pattern", tuplePattern)
  , ("hint/where-constraint", whereConstraint)
  , ("hint/import-constructors", importConstructors)
  , ("hint/unused-result", unusedResult)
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

-- The mark whose action GHC reports: `e?` with the site at the start of
-- `e`, in a message about the statement that runs the action.  The name
-- of the result stands at the same place, and a message about it (the
-- result has a type that does not fit where it is used) is not about the
-- action.  Gives the mark and the action.
markAtSite :: Site -> Maybe (Node, Node)
markAtSite s = listToMaybe
  [ (m, e)
  | m <- sitePath s, nodeKind m == KEBind, Just e <- [markOperand m], startsAtSite s e
  , runs || any (\d -> nodeKind d == KDLet && markedLet d == Just e) (sitePath s) ]
  where
    -- the first item of the context is the bind of the result
    runs = case [T.strip l | l <- T.lines (message s), "In " `T.isPrefixOf` T.dropWhile (\c -> isSpace c || c == '•') l] of
      (l : _) -> "In a stmt of a 'do' block: curly'b" `T.isInfixOf` l
      [] -> False

-- The types of a mismatch at a mark where an action of the block is
-- expected and the operand is something else.
markMismatch :: Site -> Maybe (Node, Node, Text, Text)
markMismatch s = do
  Just (expected, actual) <- mismatch s
  (m, e) <- markAtSite s
  let headOf = listToMaybe . topWords
  if length (topWords expected) >= 2 && headOf expected /= headOf actual then Just (m, e, expected, actual) else Nothing

-- A type of a message in curly notation.
curly :: Text -> Text
curly t = fromMaybe t (curlyType t)

optionTypes :: [Text]
optionTypes = ["Either", "Maybe"]

-- `parseInt(s)?` on an `Either` or a `Maybe` in a block of another kind.
markMonad :: Site -> Maybe Text
markMonad s = do
  (m, e, expected, actual) <- markMismatch s
  if take 1 (topWords actual) `elem` map pure optionTypes then Just () else Nothing
  let chained = any (\f -> nodeKind f == KEField && take 1 (childNodes f) == [m]) (sitePath s)
  pure (T.concat
    [ "`", text e, "` is a value of type `", curly actual, "`, and the block is an action of another kind (`", curly expected
    , "` is expected here). `?` takes the result of an action of the block's own kind; it does not look into "
    , if take 1 (topWords actual) == ["Maybe"] then "a `Maybe`" else "an `Either`"
    , " and leave the function. Take the value apart with `match`."
    , if chained then " `" <> text e <> "?.name` is no optional chaining either." else "" ])

-- `xs?` on a value that is no action.
markValue :: Site -> Maybe Text
markValue s = do
  (_, e, expected, actual) <- markMismatch s
  if take 1 (topWords actual) `elem` map pure optionTypes then Nothing else Just ()
  pure (T.concat
    [ "`", text e, "` has the type `", curly actual, "`, which is no action of this block (`", curly expected
    , "` is expected here): there is nothing to run, remove the `?`." ])

-- An action where its result is expected: a call that is an argument or an
-- operand.
markMissing :: Site -> Maybe Text
markMissing s = do
  Just (expected, actual) <- mismatch s
  if wraps expected actual then Just () else Nothing
  let around = zip (sitePath s) (map Just (drop 1 (sitePath s)) ++ [Nothing])
      chain = takeWhile (\(n, _) -> startsAtSite s n && nodeKind n `elem` [KEVar, KECall, KETypeApp, KEField]) around
  (call, parent) <- listToMaybe (reverse [c | c@(n, _) <- chain, nodeKind n == KECall])
  up <- parent
  -- the right side of a `let` is named, and a statement is run as it is
  if nodeKind up `elem` [KEBind, KEqRhs, KEBlock, KSBind, KEReturn, KArrowRhs, KELambda] then Nothing else Just ()
  if any ((`elem` [KEBlock, KDFn]) . nodeKind) (sitePath s) && not (any ((`elem` [KEListComp, KEQuote]) . nodeKind) (sitePath s))
    then Just () else Nothing
  pure (T.concat
    [ "`", text call, "` is an action, and its result is wanted here: `", text call
    , "?` runs it before this statement and gives its result. The other way is a name of its own, `let x <- ", text call, "`." ])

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
  -- an action in the string wants to be run, not shown
  if isJust (markMissing s) then Nothing else Just ()
  -- a string of another kind needs a conversion, not `show`
  case mismatch s of
    Just (Just (_, actual)) | actual `notElem` ["String", "[Char]", "Text", "T.Text", "Data.Text.Text"] -> Just ()
    Just Nothing -> Just ()
    _ -> Nothing
  whole <- enclosing KEInterp s
  part <- find (startsAtSite s) (childNodes whole) <|> computed whole
  -- `#{n}` is shown already
  if any (\(o, e) -> e == part && isShown o) (insertions whole) then Nothing else Just ()
  pure (T.concat
    [ "`${", text part, "}` is put into the string as it is and has to have the type of the string; there is no conversion. "
    , "For a number or another value that can be shown write `#{", text part, "}`." ])

  where
    -- GHC is at an operand below the inserted expression: in `${1 + n}` at
    -- `n`, in `${sum(xs)}` at `xs`.  The type of the string reaches the
    -- operand only through arithmetic, so the operand is a number that was
    -- to be shown.
    computed whole = do
      if any (`says` s) ["with ‘[Char]’", "with ‘Text’", "with `[Char]'", "with `Text'"] then Just () else Nothing
      part <- find (`elem` sitePath s) (childNodes whole)
      let between = takeWhile (/= part) (sitePath s) ++ [part]
      if all arithmetic (zip between (drop 1 between ++ [whole])) then Just part else Nothing
    arithmetic (n, parent) = case nodeKind n of
      KEOpSeq -> all (\t -> tokText t `elem` ["+", "-", "*"]) [t | t <- childTokens n, tokKind t == TkVarSym]
      KEParen -> True
      KENeg -> True
      KELit -> True
      KArgList -> True
      -- the function of a call is not an operand of it
      KEVar -> nodeKind parent /= KECall
      KECall -> case childNodes n of
        (callee : _) -> nodeKind callee == KEVar && text callee `elem` numberFunctions
        [] -> False
      _ -> False
    numberFunctions = ["sum", "product", "maximum", "minimum", "abs", "negate"]

-- The inserted expressions of a string, each with the text in front of it,
-- which ends with `${` or with `#{`.
insertions :: Node -> [(Token, Node)]
insertions whole = [(o, e) | (CTok o, CNode e) <- zip cs (drop 1 cs)]
  where cs = nodeChildren whole

isShown :: Token -> Bool
isShown o = "#{" `T.isSuffixOf` tokText o

-- The `show` of a `#{e}`, which stands at the `#`: a value that cannot be
-- shown, an action that was to be run first, or a value whose type nothing
-- gives.
showInsertion :: Site -> Maybe Text
showInsertion s = do
  o <- siteToken s
  let end = spanEnd (tokSpan o)
  if isShown o && ghcStart (siteDiag s) == (posLine end, posCol end - 2) then Just () else Nothing
  whole <- enclosing KEInterp s
  part <- listToMaybe [e | (t, e) <- insertions whole, tokIndex t == tokIndex o]
  case () of
    _ | says "No instance for" s, says "Show (IO " s, nodeKind part /= KEBind -> Just (T.concat
          [ "`#{", text part, "}` shows its value with `show`, and this one is an action, which has no text form: `#{", text part
          , "?}` runs it before this statement and shows its result." ])
      | says "No instance for" s, says "Show" s -> Just (T.concat
          [ "`#{", text part, "}` shows its value with `show`, and a value of this type has no text form: "
          , "derive `Show` for the type, or insert a string with `${…}`." ])
      | says "Ambiguous type variable" s -> Just
          "`#{…}` can show a value of any type, and nothing here says which one this is: write the type, `#{(e : T)}`."
      | otherwise -> Nothing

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
  -- GHC names the instance, `Num Age`: in curly notation, as the message is shown
  let name = maybe "the class" (\c -> "`" <> fromMaybe c (curlyType c) <> "`") (listToMaybe (quoted (message s)))
  pure (T.concat
    [ name, " cannot be derived this way. For a `newtype` write `deriving newtype C`, which reuses the instance of the type inside; "
    , "`deriving (C) via T` reuses the instance of `T`; `deriving anyclass C` takes the default methods of the class." ])

-- A refutable pattern on the left of a `let`.
failedPattern :: Site -> Maybe Text
failedPattern s = do
  if "incomplete-uni-patterns" `elem` ghcFlags (siteDiag s) then Just () else Nothing
  -- not the parameter of a lambda on the right of a `let`
  KDLet <- fmap nodeKind (find ((`elem` [KDLet, KELambda]) . nodeKind) (sitePath s))
  Just "this `let` fails at run time for the values its pattern does not match: use `match`, or `if (let P = e) … else …`."

-- A function of one tuple where a function of two parameters is expected,
-- or the other way round.  Three forms of the message:
--
-- * a mismatch between a tuple and a function, at the lambda;
-- * @The lambda expression ... has two value arguments, but its type
--   ‘(Int, String) -> Bool’ has only one@, where a parameter that the type
--   gives as a tuple is written as several;
-- * no message at the lambda at all.  @map((a, b) => e, pairs)@ is a list of
--   functions as far as GHC can tell, and the error comes where that list is
--   used: a missing instance for a function type (@Show ([Char] -> [Char])@
--   at a @print@), or a function type where another one is expected.  The
--   lambda is found from the place of the diagnostic: in the call there, in
--   the call around it, or in the definition of a name used there.  It
--   counts if it has several parameters and is passed to a function that is
--   known to call its argument with one value ('callsWithOne').
tupleParameter :: Site -> Maybe Text
tupleParameter s = tooMany <|> atLambda <|> elsewhere
  where
    atLambda = do
      Just (expected, actual) <- mismatch s
      lam <- find (startsAtSite s) [n | n <- sitePath s, nodeKind n == KELambda]
      params <- listToMaybe [p | p <- childNodes lam, nodeKind p == KParamList]
      let n = length (childNodes params)
      if n >= 2 && any isTuple [expected, actual] then Just () else Nothing
      pure (ofOneTuple (text params) n)
    isTuple t = "(" `T.isPrefixOf` t && T.any (== ',') t
    ofOneTuple params n = T.concat
      [ "`", params, " => …` is a function of ", T.pack (show n), " parameters. A function of one tuple is written `("
      , params, ") => …`." ]

    -- GHC counts the parameters itself
    tooMany = do
      if says "The lambda expression" s && (says "value argument" s || says "visible argument" s) then Just () else Nothing
      ty <- listToMaybe (quoted (snd (T.breakOn "but its type" (message s))))
      holder <- find (startsAtSite s) [n | n <- sitePath s, nodeKind n `elem` [KELambda, KBlockParams]]
      list <- listToMaybe [p | p <- childNodes holder, nodeKind p == KParamList]
      let params = map text (childNodes list)
          n = length params
          types = init (arrowParts ty)
          k = length types
          surplus = n - k
      if k >= 1 && surplus >= 1 then Just () else Nothing
      -- the parameter whose type is a tuple of as many parts as are written for it
      i <- listToMaybe [i | (i, t) <- zip [0 ..] types, tupleSize t == Just (surplus + 1) || k == 1 && isVariable t]
      let (before, rest) = splitAt i params
          (parts, after) = splitAt (surplus + 1) rest
          grouped = "(" <> T.intercalate ", " (before ++ ["(" <> T.intercalate ", " parts <> ")"] ++ after) <> ")"
      pure $ if k == 1
        then ofOneTuple (text list) n
        else T.concat
          [ "`", text list, " => …` is a function of ", T.pack (show n), " parameters. A parameter that takes a tuple apart has parentheses of its own: `"
          , grouped, " => …`." ]
    -- `(Int, String)`: 2
    tupleSize t = case T.stripPrefix "(" t >>= T.stripSuffix ")" of
      Just inner | parts@(_ : _ : _) <- commaParts inner, T.strip t == "(" <> inner <> ")", balanced inner -> Just (length parts)
      _ -> Nothing
    balanced = go (0 :: Int) . T.unpack
      where
        go n [] = n == 0
        go n (c : cs)
          | c `elem` ("([" :: String) = go (n + 1) cs
          | c `elem` (")]" :: String) = n > 0 && go (n - 1) cs
          | otherwise = go n cs
    commaParts = map T.pack . go (0 :: Int) "" . T.unpack
      where
        go _ acc [] = [reverse acc]
        go n acc (c : cs)
          | c `elem` ("([" :: String) = go (n + 1) (c : acc) cs
          | c `elem` (")]" :: String) = go (n - 1) (c : acc) cs
          | n == 0, c == ',' = reverse acc : go n "" cs
          | otherwise = go n (c : acc) cs
    isVariable t = case T.unpack t of
      (c : cs) -> c `elem` ['a' .. 'z'] && all (\x -> isAlphaNum x || x == '_' || x == '\'') cs
      [] -> False

    -- the error is where the result of the call is used
    elsewhere = do
      -- about a lambda GHC says what it has to say
      if says "The lambda expression" s then Nothing else Just ()
      let here = [n | n <- sitePath s, startsAtSite s n]
          around = take 1 [n | n <- sitePath s, nodeKind n == KECall, not (startsAtSite s n)]
          places = here ++ around
          names = [tokText t | n <- places, v <- universe n, nodeKind v == KEVar, [t] <- [childTokens v], tokKind t == TkVarId]
          definitions = [rhs | n <- sitePath s ++ concatMap childNodes (sitePath s) ++ generators, Just (name, rhs) <- [definition n], name `elem` names]
          generators = [q | f <- sitePath s, nodeKind f == KEFor, c <- childNodes f, nodeKind c == KECond, q <- childNodes c]
      (callee, list) <- listToMaybe $
        if functionInstance || functionForValue then concatMap suspects (places ++ definitions)
        -- an argument next to the lambda that is of tuples, where the
        -- lambda wants what its first parameter is
        else if tupleForOther then [found | call <- around, found <- take 1 (suspects call), [_, args] <- [childNodes call], any (`elem` here) (childNodes args)]
        else []
      let n = length (childNodes list)
      pure (T.concat
        [ "`", text list, " => …`, which is passed to `", callee, "`, is a function of ", T.pack (show n), " parameters, and `", callee
        , "` calls it with one value. If that value is a tuple, the function that takes it apart is written `(", text list, ") => …`." ])
    tupleForOther = case mismatch s of
      Just (Just (expected, actual)) -> hasTuple actual && not (hasTuple expected) && not ("->" `T.isInfixOf` (expected <> actual))
      _ -> False
    hasTuple t = or [isJust (tupleSize group) | group <- parenthesised t]
    -- the groups in parentheses of a type, outermost first
    parenthesised t = case T.breakOn "(" t of
      (_, rest) | T.null rest -> []
      (_, rest) ->
        let group = T.pack (closing (0 :: Int) (T.unpack rest))
        in group : parenthesised (T.drop 1 rest)
    closing _ [] = []
    closing n (c : cs)
      | c == '(' = c : closing (n + 1) cs
      | c == ')' = if n == 1 then [c] else c : closing (n - 1) cs
      | otherwise = c : closing n cs
    -- No instance for ‘Show ([Char] -> [Char])’ arising from a use of ‘print’
    functionInstance = says "No instance for" s && "->" `T.isInfixOf` T.takeWhile (/= '\n') (snd (T.breakOn "No instance for" (message s)))
    functionForValue = case mismatch s of
      Just (Just (expected, actual)) -> "->" `T.isInfixOf` actual && not ("->" `T.isInfixOf` expected)
      _ -> False
    -- `let x = e`, `let x <- e`, as a statement or in a `for`
    definition n
      | nodeKind n `elem` [KDLet, KSBind, KQBind], (p : _ : _) <- childNodes n, nodeKind p == KPVar =
          Just (text p, last (childNodes n))
      | otherwise = Nothing
    -- the calls below a node that pass a lambda of several parameters to
    -- a function that calls it with one value
    suspects n =
      [ (text callee, list)
      | c <- universe n
      , (callee, lambdas) <- case (nodeKind c, childNodes c) of
          (KECall, [callee, args]) -> [(callee, [a | a <- childNodes args, nodeKind a == KELambda])]
          (KETrailing, [call, block])
            | nodeKind call == KECall, (callee : _) <- childNodes call -> [(callee, [b | b <- childNodes block, nodeKind b == KBlockParams])]
          _ -> []
      , nodeKind callee == KEVar, T.takeWhileEnd (/= '.') (text callee) `elem` callsWithOne
      , l <- lambdas, list <- [p | p <- childNodes l, nodeKind p == KParamList], length (childNodes list) >= 2 ]
    universe n = n : concatMap universe (childNodes n)

-- | Functions of the libraries that call the function they are given with
-- one value.
callsWithOne :: [Text]
callsWithOne =
  [ "map", "fmap", "filter", "concatMap", "mapMaybe", "any", "all", "find", "partition", "takeWhile", "dropWhile"
  , "span", "break", "sortOn", "foldMap", "mapM", "mapM_", "forM", "forM_", "traverse", "traverse_", "for_" ]

-- | @Int -> (Int, Int) -> Int@: the parameters and the result.
arrowParts :: Text -> [Text]
arrowParts ty = map (T.strip . T.pack) (go (0 :: Int) "" (T.unpack ty))
  where
    go _ acc [] = [reverse acc]
    go n acc (c : cs)
      | c `elem` ("([" :: String) = go (n + 1) (c : acc) cs
      | c `elem` (")]" :: String) = go (n - 1) (c : acc) cs
      | n == 0, c == '-', ('>' : rest) <- cs = reverse acc : go n "" rest
      | otherwise = go n (c : acc) cs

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

-- `yield` where it is a name and not the statement: in a loop that is a
-- statement, in a function inside a loop, or without a loop.
yieldName :: Site -> Maybe Text
yieldName s = do
  tok <- siteToken s
  if (hasCode 88464 s || says "not in scope" s) && tokKind tok == TkVarId && tokText tok == "yield" then Just () else Nothing
  let around = zip (sitePath s) (map (Just . nodeKind) (drop 1 (sitePath s)) ++ [Nothing])
      isLoop = (`elem` [KEFor, KEWhile]) . nodeKind
      isFunction = (`elem` [KELambda, KETrailing, KDFn, KEMatchLambda]) . nodeKind
      collects = any ((== KECollect) . nodeKind) (sitePath s)
      name = "; `yield` is an ordinary name here, and nothing defines it."
  pure $ case [(n, parent) | (n, parent) <- around, isLoop n || isFunction n] of
    ((n, parent) : _)
      | isLoop n, parent /= Just KECollect ->
          "this loop is a statement, and a loop gives the list of what it yields only where its value is used: give the loop a name, `let ys = "
            <> T.takeWhile (/= ' ') (text n) <> " (…) { … }`" <> name
      | isFunction n, collects ->
          "`yield` belongs to the loop, and this is another function: use `for` and `if` in the place of `forM_` and `when`" <> name
    _ | collects -> "the statement is `yield e`, with the value behind it on the same line; anywhere else `yield` is an ordinary name, and nothing defines it here."
      | otherwise -> "`yield` is a statement of the body of a loop whose value is used, `let ys = for (let x <- xs) { yield f(x) }`" <> name

-- The collecting loop that starts at the site.
loopAtSite :: Site -> Maybe Node
loopAtSite s = find (\n -> nodeKind n == KECollect && startsAtSite s n) (sitePath s)

-- A loop that runs no action where an action is expected.
loopList :: Site -> Maybe Text
loopList s = do
  Just (expected, actual) <- mismatch s
  loop <- loopAtSite s
  if not (loopRunsActions loop) && wraps actual expected then Just () else Nothing
  pure (T.concat
    [ "the body of this loop runs no action, so the value of the loop is the list itself, `", actual
    , "`. The action that gives the list is `pure(", T.takeWhile (/= ' ') (text loop), " (…) { … })`." ])

-- A loop that runs actions where its list is expected.
loopAction :: Site -> Maybe Text
loopAction s = do
  Just (expected, actual) <- mismatch s
  loop <- loopAtSite s
  if loopRunsActions loop && (actual == "[" <> expected <> "]" || unknownHead actual && not (unknownHead expected))
    then Just () else Nothing
  pure (T.concat
    [ "a statement of the body of this loop is an expression or a `let … <-`: an action, which the loop runs. "
    , "So the loop is an action that gives its list, and no action is expected here. "
    , "In a loop whose value is the list itself the body consists of definitions (`let`), assignments, jumps and `yield`." ])

-- A loop that is a statement, as the last one of a block that has to give
-- a value.  GHC is at the `}` of the loop or at a `break` in it, where the
-- translation has the nothing that the loop gives.
loopEnd :: Site -> Maybe Text
loopEnd s = do
  _ <- mismatch s
  tok <- siteToken s
  loop <- loopEndAt (sitePath s) tok
  pure (T.concat
    [ "the block ends with this `", T.takeWhile (/= ' ') (text loop)
    , "`, and a loop that is a statement gives no value: it is run for what it does. Add the result of the block after the loop." ])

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
      , [parameter] <- init (arrowParts ty), isVariable parameter, nodeKind callee == KECon ->
          Just (T.concat
            [ "`", text call, "` passes ", T.pack (show (length given)), " arguments, and `", text callee
            , "` takes one. One value that is a tuple has parentheses of its own: `", text callee, "(", tuple, ")`." ])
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
    -- a type variable: a, a0
    isVariable w = case T.unpack w of
      (c : cs) -> c `elem` ['a' .. 'z'] && all isAlphaNum cs
      [] -> False

-- `Just(a, b)` as a pattern for a constructor with one field.
tuplePattern :: Site -> Maybe Text
tuplePattern s = do
  if says "should have 1 argument, but has been given" s then Just () else Nothing
  pat <- find (startsAtSite s) [n | n <- sitePath s, nodeKind n == KPConApp]
  [con, list] <- Just (childNodes pat)
  let parts = childNodes list
  if nodeKind list == KPatList && length parts >= 2 then Just () else Nothing
  pure (T.concat
    [ "`", text pat, "` is a pattern for ", T.pack (show (length parts)), " fields, and `", text con
    , "` has one. If that field is a tuple, its pattern has parentheses of its own: `", text con, "((", T.intercalate ", " (map text parts), "))`." ])

-- A class constraint that GHC wants in a signature: of a `fn` or a `let`
-- it is written in a `where` clause.
whereConstraint :: Site -> Maybe Text
whereConstraint s = do
  if says "to the context of" s && says "the type signature for" s then Just () else Nothing
  (_, rest) <- Just (T.breakOn "add " (message s))
  let wanted = T.strip (fst (T.breakOn " to the context of" (T.drop 4 rest)))
      inner = maybe wanted T.strip (T.stripPrefix "(" wanted >>= T.stripSuffix ")")
  if T.null inner || T.any (== '\n') inner then Nothing else Just ()
  constraints <- traverse curlyType (map T.strip (T.splitOn "," inner))
  decl <- find (\n -> nodeKind n `elem` [KDFn, KDLet]) (sitePath s)
  name <- listToMaybe [text c | c <- childNodes decl, nodeKind c `elem` [KName, KPVar]]
  -- the signature GHC names is the one of this declaration
  if (name <> " ::") `T.isInfixOf` message s || (name <> " :") `T.isInfixOf` message s then Just () else Nothing
  pure (T.concat
    [ "a class constraint is written in a `where` clause after the type of the result: `"
    , if nodeKind decl == KDFn then "fn " <> name <> "(…): T" else "let " <> name <> ": T"
    , " where ", T.intercalate ", " constraints, " = …`. With constraints there already, add it to their list." ])

-- A constructor of a type that the import list names without its
-- constructors.
importConstructors :: Site -> Maybe Text
importConstructors s = do
  if (says "ot in scope: data constructor" s || says "Illegal term-level use of the type constructor" s)
       && (says "to the import list" s) then Just () else Nothing
  name <- listToMaybe (quoted (message s))
  if ("add ‘" <> name <> "’ to the import list") `T.isInfixOf` message s || ("Add ‘" <> name <> "’ to the import list") `T.isInfixOf` message s
       || ("add `" <> name <> "' to the import list") `T.isInfixOf` message s || ("Add `" <> name <> "' to the import list") `T.isInfixOf` message s
    then Just () else Nothing
  pure (T.concat
    [ "in an import list `", name, "` is the type alone. Its constructors and fields come with `", name, "(..)`: `import M { "
    , name, "(..) }`; single ones are named in the parentheses." ])

-- The statement of a block of a `try` that begins at the site: one of its
-- block, of a clause or of the `finally` block.  Also whether it is the
-- last statement of that block, and the kind of what the block belongs to.
tryStatementAt :: Site -> Maybe (Node, Bool, NodeKind)
tryStatementAt s = listToMaybe
  [ (st, fmap tokIndex (lastToken st) == fmap tokIndex (listToMaybe (reverse [t | c <- childNodes block, Just t <- [lastToken c]])), nodeKind parent)
  | (st, block, parent) <- zip3 (sitePath s) (drop 1 (sitePath s)) (drop 2 (sitePath s))
  , nodeKind block == KEBlock, nodeKind parent `elem` [KETry, KCatch, KFinally], startsAtSite s st ]

-- A `try` in a block that is not an `IO` one: the mismatch is at the `try`,
-- which is an `IO` action, or at a statement of its blocks that is an
-- action of the other monad.
tryMonad :: Site -> Maybe Text
tryMonad s = do
  Just (expected, actual) <- mismatch s
  let io t = listToMaybe (topWords t) == Just "IO"
      -- `StateT Int IO` of `StateT Int IO ()`
      monad t = case topWords t of
        ws@(_ : _ : _) -> Just (T.unwords (init ws))
        _ -> Nothing
      advice = " Run the `IO` part as one action, `lift(try { … } catch (e: T) { … })`, or use the functions of the library that knows this monad, `catch(action) { (e: T) => … }`."
      atTry = do
        tok <- siteToken s
        node <- listToMaybe (sitePath s)
        if nodeKind node == KETry && tokText tok == "try" && io actual && not (io expected) then Just () else Nothing
        pure (T.concat
          [ "a `try` is an `IO` action, and "
          , case monad expected of
              Just m -> "an action of `" <> curly m <> "` is expected here."
              Nothing -> "a value of type `" <> curly expected <> "` is expected here."
          , advice ])
      inside = do
        _ <- tryStatementAt s
        if io expected && not (io actual) && isJust (monad actual) then Just () else Nothing
        pure (T.concat
          [ "`try … catch` works in `IO`: the statements of its blocks are `IO` actions, and this one is an action of another kind (`"
          , curly actual, "`).", advice ])
  atTry <|> inside

-- A `catch` clause for a type that is no exception.
catchException :: Site -> Maybe Text
catchException s = do
  tok <- siteToken s
  node <- listToMaybe (sitePath s)
  if nodeKind node == KCatch && tokText tok == "catch" && says "No instance for" s then Just () else Nothing
  -- ‘Exception Oops’, and `(Exception Oops)` before GHC 9.6
  ty <- listToMaybe
    [ T.strip (if bracketed then fromMaybe line (T.stripSuffix ")" line) else T.takeWhile (`notElem` ("’'" :: String)) line)
    | (before, found) <- [T.breakOn "Exception " (message s)], not (T.null found)
    , let line = T.strip (T.takeWhile (/= '\n') (T.drop 10 found))
    , let bracketed = not (T.any (`elem` ("‘`" :: String)) (T.takeWhileEnd (/= '\n') before)) ]
  pure ("`" <> curly ty <> "` is not a type of exceptions: `instance Exception<" <> curly ty <> ">` makes it one (it needs `Show`).")

-- The value of the block of a `try` and that of a clause are of different
-- types.
tryValue :: Site -> Maybe Text
tryValue s = do
  Just (expected, actual) <- mismatch s
  (_, final, part) <- tryStatementAt s
  let io t = listToMaybe (topWords t) == Just "IO"
  if final && io expected && io actual && part /= KFinally then Just () else Nothing
  pure "the block of a `try` and its `catch` clauses give the value of the `try`, so they end with actions of one type; a clause that has no value to give leaves, with `return`, `continue` or `throwIO(e)`."

-- An action whose result is not used, as a statement.
unusedResult :: Site -> Maybe Text
unusedResult s = do
  if "unused-do-bind" `elem` ghcFlags (siteDiag s) || says "A do-notation statement discarded a result" s then Just () else Nothing
  statement <- listToMaybe
    [ st | (st, block) <- zip (sitePath s) (drop 1 (sitePath s)), nodeKind block == KEBlock, startsAtSite s st ]
  let source = text statement
      shown = if T.length source <= 40 && not (T.any (== '\n') source) then source else "…"
  pure (T.concat
    [ "this statement is an action whose result is not used. To say that it is dropped on purpose write `let _ <- ", shown, "`." ])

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
    -- an `if` with a `return` in a trailing block has a hint of its own
    added = addedElse s && (any bare (sitePath s) || not (null (bareIfsEndingAt s))) && isNothing (trailingReturn s)
    bare = bareIf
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

-- | An @if@ without @else@.
bareIf :: Node -> Bool
bareIf n = nodeKind n == KEIf && not (any (tokIsKw "else") (childTokens n))

-- | GHC is at the @else pure(())@ that the translation gives an @if@
-- without @else@: behind the tokens of the line, where the source has
-- nothing.
addedElse :: Site -> Bool
addedElse s = isNothing (siteToken s)
  && any (`says` s) ["In the first argument of ‘pure’, namely ‘()’", "In the expression: pure ()", "namely ‘()’\n"]

-- | The @if@s without @else@ that end on the line of the diagnostic, each
-- with the nodes around it, innermost first.  The @else@ that the
-- translation gives such an @if@ is behind the last token of that line,
-- which can be a token behind the @if@: the @}@ of a block around it.
bareIfsEndingAt :: Site -> [(Node, [Node])]
bareIfsEndingAt s = case reverse (sitePath s) of
  (root : _) -> [(n, around) | (n, around) <- below [] root, bareIf n, endLine n == Just line]
  [] -> []
  where
    line = fst (ghcStart (siteDiag s))
    endLine n = fmap (\t -> let Span _ e = tokSpan t in posLine e) (lastToken n)
    below around n = (n, around) : concatMap (below (n : around)) (childNodes n)

-- A `return` in an `if` without `else` inside a trailing block or the block
-- of a lambda: it ends that block and not the function around it.  GHC
-- reports the `else` the `if` was given, whose `pure(())` is not of the type
-- of the value after `return`, or the statements behind the `if`, which are
-- the other branch.
trailingReturn :: Site -> Maybe Text
trailingReturn s = do
  (_, around) <- atElse <|> behind
  (boundary, outside) <- case break ((`elem` [KELambda, KETrailing, KDFn]) . nodeKind) around of
    (_, b : rest) | nodeKind b /= KDFn -> Just (b, rest)
    _ -> Nothing
  let function = listToMaybe [text name | f <- outside, nodeKind f == KDFn, name <- take 1 [c | c <- childNodes f, nodeKind c == KName]]
      goesOn = maybe "the function around it goes on" (\f -> "`" <> f <> "` goes on") function
      toLeave = maybe "To leave the function" (\f -> "To leave `" <> f <> "`") function
      block = case nodeKind boundary of
        KETrailing | (callee : _) <- childNodes boundary -> "the block passed to `" <> calleeName callee <> "`"
        _ -> "the lambda it is in"
  pure (T.concat
    [ "`return` ends the function it stands in, and a block after a call is a function of its own, as a lambda is: this `return` ends "
    , block, ", and ", goesOn, ". The `if` around it has no `else`, so it is `if (c) … else pure(())` there. "
    , toLeave
    , case loop boundary outside of
        Just (pat, collection) -> " from a loop write the loop with `for`, whose body belongs to the function: `for (let " <> pat <> " <- " <> collection <> ") { … }`."
        Nothing -> " use `if` and `for` as statements of the function itself: their blocks belong to it." ])
  where
    -- the `if` whose added `else` GHC is at: the last one that ends on the line
    atElse
      | addedElse s = listToMaybe (reverse [found | found@(n, _) <- bareIfsEndingAt s, leaves n])
      | otherwise = Nothing
    -- a statement behind such an `if` in its block, with another result
    behind = case mismatch s of
      Just (Just (expected, actual))
        | (e : es@(_ : _)) <- topWords expected, (a : as@(_ : _)) <- topWords actual
        , e == a, init es == init as, last es /= last as ->
            listToMaybe
              [ (i, dropWhile (/= block) (sitePath s))
              | (st, block) <- zip (sitePath s) (drop 1 (sitePath s))
              , nodeKind block == KEBlock, startsAtSite s st
              , i <- takeWhile (/= st) (childNodes block), leaves i ]
      _ -> Nothing

    leaves n = bareIf n && any ((== KEReturn) . nodeKind) (concatMap own (childNodes n))
    -- a node and what is below it in the same function
    own n
      | nodeKind n `elem` [KELambda, KETrailing, KDFn] = []
      | otherwise = n : concatMap own (childNodes n)
    calleeName callee = case childNodes callee of
      (f : _) | nodeKind callee == KECall -> text f
      _ -> text callee

    -- `forM_(xs) { x => … }`, `forM_(xs, x => …)` and `mapM_(x => …, xs)`
    loop boundary outside = case (nodeKind boundary, childNodes boundary, outside) of
      (KETrailing, [call, block], _)
        | [callee, args] <- childNodes call, nodeKind call == KECall, loopName callee `elem` ["forM_", "for_"]
        , [collection] <- childNodes args
        , [params] <- [c | c <- childNodes block, nodeKind c == KBlockParams], [pat] <- childNodes params
        , Just p <- parameter pat -> Just (p, text collection)
      (KELambda, pat : _, args : call : _)
        | nodeKind args == KArgList, nodeKind call == KECall, (callee : _) <- childNodes call
        , Just [collection] <- others (loopName callee) (childNodes args)
        , Just p <- parameter pat -> Just (p, text collection)
      _ -> Nothing
      where
        others name as
          | name `elem` ["forM_", "for_"], [c, l] <- as, l == boundary = Just [c]
          | name `elem` ["mapM_", "traverse_"], [l, c] <- as, l == boundary = Just [c]
          | otherwise = Nothing
        parameter pat
          | nodeKind pat == KParamList = case childNodes pat of
              [one] -> Just (text one)
              _ -> Nothing
          | isPatKind (nodeKind pat) = Just (text pat)
          | otherwise = Nothing
    loopName = T.takeWhileEnd (/= '.') . text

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
  if isJust (tryMonad s) then Nothing else Just ()
  if wraps actual expected && not (any unknown (T.words expected)) then Just () else Nothing
  statement <- listToMaybe
    [ st
    | (st, block, parent) <- zip3 (sitePath s) (drop 1 (sitePath s)) (drop 2 (sitePath s))
    , nodeKind block == KEBlock, startsAtSite s st
    , nodeKind parent `notElem` [KEFor, KEWhile]
    , not (nodeKind parent == KEIf && not (any (tokIsKw "else") (childTokens parent)))
    , length (childNodes block) > 1
    , fmap tokIndex (lastToken st) == fmap tokIndex (listToMaybe (reverse [t | c <- childNodes block, Just t <- [lastToken c]])) ]
  if nodeKind statement `elem` [KEReturn, KEIf, KEMatch, KEFor, KEWhile, KETry] then Nothing else Just ()
  pure (T.concat
    [ "this block has statements, so it is an action, and its last statement has to be one too: `pure("
    , text statement, ")` is the action that gives the value `", text statement, "`." ])
  where
    -- a type GHC has not found: a0, b1
    unknown w = case T.unpack (T.dropAround (`elem` ("()[]," :: String)) w) of
      (c : cs@(_ : _)) -> c `elem` ['a' .. 'z'] && all (`elem` ['0' .. '9']) cs
      _ -> False

-- An expression statement, or the result of an action, in a block of a
-- function that is not an action.
pureBlock :: Site -> Maybe Text
pureBlock s = pureMark s <|> pureStatement s

-- `h(x)? + 1` in a function that is not an action.
pureMark :: Site -> Maybe Text
pureMark s = do
  Just (expected, actual) <- mismatch s
  if unknownResult actual && not (unknownHead expected) && not (unknownResult expected) then Just () else Nothing
  scope <- find ((`elem` [KDFn, KELambda, KEBlock]) . nodeKind) (sitePath s)
  let statements = concat
        [ if nodeKind c == KEBlock then blockStatements c else childNodes c
        | c <- if nodeKind scope == KEBlock then [scope] else childNodes scope, nodeKind c `elem` [KEBlock, KEqRhs] ]
          ++ [c | nodeKind scope == KELambda, c <- drop 1 (childNodes scope), nodeKind c /= KEBlock]
  -- the mark of the line GHC is at, in whatever part of a statement it
  -- stands; without one, the first mark of the statements
  let line = fst (ghcStart (siteDiag s))
      own n
        | nodeKind n `elem` [KELambda, KDFn, KEMatchLambda] = []
        | otherwise = n : concatMap own (childNodes n)
      startLine n = fmap (\t -> let Span a _ = tokSpan t in posLine a) (firstToken n)
      here = [n | st <- statements, n <- own st, nodeKind n == KEBind, startLine n == Just line]
  m <- listToMaybe (here ++ concatMap marksOf statements)
  e <- markOperand m
  pure (T.concat
    [ "`", text e, "?` takes the result of an action, which makes the code around it an action; the type `"
    , curly expected, "` expected here is not one. A function that is not an action cannot run one: give it the type of an action, "
    , "or let the caller run `", text e, "` and pass the result." ])

pureStatement :: Site -> Maybe Text
pureStatement s = do
  Just (expected, actual) <- mismatch s
  -- the statement is some action `m0 b0` or `IO b1` whose result GHC does
  -- not know, because nothing asks for it
  if unknownResult actual && not (unknownHead expected) && not (unknownResult expected) then Just () else Nothing
  statement <- listToMaybe
    [ st
    | (st, block) <- zip (sitePath s) (drop 1 (sitePath s))
    , nodeKind block == KEBlock, startsAtSite s st
    , fmap tokIndex (lastToken st) /= fmap tokIndex (listToMaybe (reverse [t | c <- childNodes block, Just t <- [lastToken c]])) ]
  if nodeKind statement `elem` [KDLet, KDFn, KSBind, KSVar, KSAssign, KSLetElse, KSYield, KEReturn, KEFor, KEWhile, KETry] then Nothing else Just ()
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
