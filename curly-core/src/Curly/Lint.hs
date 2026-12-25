-- |
-- Module      : Curly.Lint
-- Description : The lint: mistakes that parse but mean something else
--
-- Syntactic heuristics over a parsed file.  They take no part in the
-- translation: a finding is a diagnostic next to those of the parser, and a
-- rule of level /error/ stops the build like a syntax error does.
--
-- Rules (docs/tooling.md has the table; the codes @L...@ are the general
-- rules, the codes @N...@ the ones about line breaks; the rule identifier of
-- a diagnostic is @lint/@ plus the name):
--
-- [@L1 cons-as-annotation@]      pattern signature @(p : t)@ with @t@ a lone type variable that is not bound explicitly
-- [@L2 let-call-unit@]           @let x = ident()@ as a statement of a block
-- [@L3 unit-call-pure@]          @pure()@
-- [@L4 shadowing-let@]           @let x = e@ where @e@ mentions an @x@ bound earlier in the same function
-- [@L5 pure-not-last@]           @pure(...)@ as a statement that is not the last of its block
-- [@L6 empty-parens@]            @e()()@, @Nothing()@, @3()@
-- [@L7 nullary-lambda@]          @() => e@
-- [@L10 js-operator@]            the operators @!==@, @===@, and a prefix @!@ where an expression is expected
-- [@L11 tuple-param-lambda@]     (info) @(a, b) => e@ as an argument next to a list of tuples
-- [@L12 pure-block-statement@]   (info) an expression statement in the middle of a block without a bind, in a function whose result type is not an application
-- [@L14 pun-in-trailing-block@]  @p { age }@
-- [@L16 constraint-in-return-type@] @fn f\<a>(x: a): Show\<a> => String@
-- [@L17 glued-operator@]         an unknown operator that starts with @=>@, @->@, @<-@ or @=@: @x=>-x@; or with a @?@ that touches an operand: @f()?+1@
-- [@L18 no-exports@]             a module with a header that exports nothing
-- [@L19 curried-call@]           (info) @g(a)(b)@
-- [@L20 piped-division@]         @n |> div(2)@: the piped value is the last argument
-- [@L21 comparison-as-type-arguments@] @f(a\<b, c>(d))@: two comparisons without white space
-- [@L22 return-nothing@]         @return []@, @return mempty@: the empty result, not "no result"
-- [@L23 return-last@]            @return e@ as the last statement of a function
-- [@L24 lowercase-type@]         @x: int@: a type variable with the name of a well-known type
-- [@L25 literal-guard@]          @0 | 1 -> e@: a guard that is a literal
-- [@L26 loop-without-yield@]     a loop whose list is used and whose body has no @yield@
-- [@L27 loop-as-comprehension@]  (info) a @for@ over a list whose body is one @yield@
-- [@L28 bind-mark-let@]         (info) @let x = e?@, which is @let x <- e@
-- [@L29 bind-mark-pattern@]     @let Just(x) = e?@: the pattern is not checked where the @let@ stands
-- [@L30 show-insert-string@]   @#{name}@ with a string, a character or a call of @show@
-- [@L31 clause-on-new-line@]  a call of @catch@ or @finally@ with a block, on the line after a call @try { … }@
-- [@L32 unreachable-catch@]    a @catch@ clause behind one that catches all it could
-- [@L33 catch-all@]            (info) @catch (e: SomeException)@ whose clause does not throw again
-- [@L34 yield-before-return@]  a @yield@ that only a @return@ follows: the list it adds to is dropped
-- [@N1 newline-open-paren@]      a statement that starts with @(@ on a new line after something callable
-- [@N2 newline-prefix-operator@] a statement that starts with a prefix @-@, @!@ or @~@ on a new line
--
-- The other line break mistakes are syntax errors of the parser
-- (@syntax\/brace-on-new-line@, @syntax\/missing-comma-or-operator@,
-- @syntax\/newline-before-context-keyword@).
--
-- A finding is dropped by a comment @\/\/ curly-ignore: name, name@:
-- at the end of a line it covers that line, on a line of its own the next
-- line that has a token.  A name is a rule name, a code (@L4@) or the full
-- identifier (@lint\/shadowing-let@).
module Curly.Lint
  ( -- * Rules
    LintRule (..)
  , lintRules
  , lintRuleId
  , findLintRule
    -- * Configuration
  , LintLevel (..)
  , LintMode (..)
  , LintConfig (..)
  , defaultLintConfig
  , lintLevel
  , lintOption
  , lintOptionsHelp
    -- * Running
  , lintModule
  , lintSource
  ) where

import Data.Array (Array, bounds, elems, (!))
import Data.Char (isSpace)
import Data.List (tails)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Control (Effects (..), blockStatements, effects, ends, isPlain, leavesAfter, markOperand, markedLet, marksOf, rightSide, tryClauses)
import Curly.Cst hiding (freeUses)
import Curly.Diagnostic
import Curly.Parser
import Curly.Position
import Curly.Token

-- ---------------------------------------------------------------------------
-- Rules

data LintRule = LintRule
  { lrCode     :: !Text       -- ^ @L1@ ..., @N1@ ... for the line break rules
  , lrName     :: !Text       -- ^ the rule name: @cons-as-annotation@
  , lrSeverity :: !Severity   -- ^ the default level
  , lrSummary  :: !Text       -- ^ one line, for @--help@
  } deriving (Eq, Show)

-- | The identifier diagnostics carry: @lint/cons-as-annotation@.
lintRuleId :: LintRule -> Text
lintRuleId r = "lint/" <> lrName r

lintRules :: [LintRule]
lintRules =
  [ LintRule "L1" "cons-as-annotation" SevError "(x : xs) in a pattern is a type annotation, not cons"
  , LintRule "L2" "let-call-unit" SevWarning "let x = action() names the action, it does not run it"
  , LintRule "L3" "unit-call-pure" SevError "pure() is the function itself"
  , LintRule "L4" "shadowing-let" SevError "let x = ... x ... refers to itself, not to the earlier x"
  , LintRule "L5" "pure-not-last" SevWarning "pure(...) in the middle of a block does not exit"
  , LintRule "L6" "empty-parens" SevWarning "empty parentheses that do nothing: e()(), Nothing(), 3()"
  , LintRule "L7" "nullary-lambda" SevWarning "() => e is e"
  , LintRule "L10" "js-operator" SevWarning "!==, === and prefix ! are not operators"
  , LintRule "L11" "tuple-param-lambda" SevInfo "(a, b) => e takes two arguments, not one pair"
  , LintRule "L12" "pure-block-statement" SevInfo "an expression statement in a block of a pure function"
  , LintRule "L14" "pun-in-trailing-block" SevWarning "p { age } passes age to p"
  , LintRule "L16" "constraint-in-return-type" SevWarning "a constraint arrow in an inline return type"
  , LintRule "L17" "glued-operator" SevWarning "x=>-x has the operator =>-, not a lambda: a space is missing"
  , LintRule "L18" "no-exports" SevWarning "a module without any export is of no use to other modules"
  , LintRule "L19" "curried-call" SevInfo "g(a)(b) is g(a, b)"
  , LintRule "L20" "piped-division" SevWarning "n |> div(2) is div(2, n): the piped value comes last"
  , LintRule "L21" "comparison-as-type-arguments" SevWarning "f(a<b, c>(d)) reads a<b, c> as type arguments"
  , LintRule "L22" "return-nothing" SevWarning "return [] gives the empty list as the result of the function"
  , LintRule "L23" "return-last" SevWarning "return at the end of a function does nothing: write the value"
  , LintRule "L24" "lowercase-type" SevWarning "x: int has a type variable, the type is Int"
  , LintRule "L25" "literal-guard" SevWarning "0 | 1 -> e has the guard 1; several patterns are 0, 1 -> e"
  , LintRule "L26" "loop-without-yield" SevWarning "a loop whose list is used yields nothing: the list is empty"
  , LintRule "L27" "loop-as-comprehension" SevInfo "a for over a list whose body is one yield is a list comprehension"
  , LintRule "L28" "bind-mark-let" SevInfo "let x = e? is let x <- e"
  , LintRule "L29" "bind-mark-pattern" SevWarning "let Just(x) = e? does not stop the block when the pattern fails"
  , LintRule "L30" "show-insert-string" SevWarning "#{name} shows a string with its quotes; a string is inserted with ${name}"
  , LintRule "L31" "clause-on-new-line" SevWarning "catch or finally at the start of a line is a call, not a clause of the try above"
  , LintRule "L32" "unreachable-catch" SevWarning "a catch clause behind one that catches every exception is never reached"
  , LintRule "L33" "catch-all" SevInfo "catch (e: SomeException) also catches what stops a thread from outside"
  , LintRule "L34" "yield-before-return" SevWarning "a yield that only a return follows adds to a list that is dropped"
  , LintRule "N1" "newline-open-paren" SevWarning "( at the start of a line starts a new statement"
  , LintRule "N2" "newline-prefix-operator" SevWarning "-x, !x, ~x at the start of a line start a new statement"
  ]

-- | Look a rule up by name, by code (any case) or by identifier.
findLintRule :: Text -> Maybe LintRule
findLintRule s = listToMaybe [r | r <- lintRules, key `elem` [lrName r, T.toLower (lrCode r), lintRuleId r]]
  where key = T.toLower (T.strip s)

-- ---------------------------------------------------------------------------
-- Configuration

data LintLevel = LevelOff | LevelInfo | LevelWarning | LevelError
  deriving (Eq, Ord, Show)

-- | What happens to the rules without a level of their own.
data LintMode
  = ModeOff       -- ^ not run
  | ModeWarn      -- ^ reported as warnings, also those that are errors by default
  | ModeDefault   -- ^ every rule at its default level
  | ModeError     -- ^ reported as errors
  deriving (Eq, Ord, Show)

data LintConfig = LintConfig
  { lcMode  :: !LintMode
  , lcRules :: !(M.Map Text LintLevel)   -- ^ per rule name; wins over the mode
  } deriving (Eq, Show)

defaultLintConfig :: LintConfig
defaultLintConfig = LintConfig ModeDefault M.empty

-- | The level a rule is reported at.
lintLevel :: LintConfig -> LintRule -> LintLevel
lintLevel cfg r = case M.lookup (lrName r) (lcRules cfg) of
  Just l -> l
  Nothing -> case lcMode cfg of
    ModeOff -> LevelOff
    ModeWarn -> LevelWarning
    ModeError -> LevelError
    ModeDefault -> case lrSeverity r of
      SevError -> LevelError
      SevWarning -> LevelWarning
      SevInfo -> LevelInfo

-- | Interpret one command line argument: 'Nothing' if it is not a lint
-- option, @Left@ with a message if it is one and is wrong.
--
-- > --lint=off|warn|default|error
-- > --no-lint=RULE[,RULE...]   --lint-info=RULE[,...]   --lint-warn=RULE[,...]   --lint-error=RULE[,...]
lintOption :: String -> LintConfig -> Maybe (Either String LintConfig)
lintOption arg cfg = case break (== '=') arg of
  ("--lint", '=' : v) -> Just $ case v of
    "off" -> Right cfg { lcMode = ModeOff }
    "warn" -> Right cfg { lcMode = ModeWarn }
    "default" -> Right cfg { lcMode = ModeDefault }
    "error" -> Right cfg { lcMode = ModeError }
    _ -> Left ("--lint=" ++ v ++ ": expected off, warn, default or error")
  ("--no-lint", '=' : v) -> Just (setAll LevelOff v)
  ("--lint-info", '=' : v) -> Just (setAll LevelInfo v)
  ("--lint-warn", '=' : v) -> Just (setAll LevelWarning v)
  ("--lint-error", '=' : v) -> Just (setAll LevelError v)
  _ -> Nothing
  where
    setAll level v = foldl (set level) (Right cfg) (filter (not . T.null) (map T.strip (T.splitOn "," (T.pack v))))
    set level acc name = do
      c <- acc
      case findLintRule name of
        Just r -> Right c { lcRules = M.insert (lrName r) level (lcRules c) }
        Nothing -> Left ("unknown lint rule " ++ T.unpack name ++ " (see curly check --help for the list)")

-- | The lint part of a @--help@ text.
lintOptionsHelp :: [String]
lintOptionsHelp =
  [ "      --lint=off|warn|default|error"
  , "                           lint rules without a level of their own: not run; all"
  , "                           warnings; at their own level (default); all errors"
  , "      --no-lint=RULE[,RULE...]"
  , "      --lint-info=RULE[,RULE...]"
  , "      --lint-warn=RULE[,RULE...]"
  , "      --lint-error=RULE[,RULE...]"
  , "                           turn rules off, or report them as remarks, warnings or errors;"
  , "                           an error fails the command.  RULE is a name or a code:"
  ] ++
  [ "                             " ++ pad 4 (T.unpack (lrCode r)) ++ pad 30 (T.unpack (lrName r))
      ++ (case lrSeverity r of { SevError -> "error  "; SevWarning -> "warning"; SevInfo -> "info   " }) ++ "  " ++ T.unpack (lrSummary r)
  | r <- lintRules ] ++
  [ "                           In a source file, `// curly-ignore: RULE, RULE` turns rules"
  , "                           off for its line, or for the next line if it stands alone."
  ]
  where pad n s = s ++ replicate (n - length s) ' '

-- ---------------------------------------------------------------------------
-- Running

-- | Parse and lint.  The result holds the findings only, not the diagnostics
-- of the parser.
lintSource :: LintConfig -> Text -> [Diagnostic]
lintSource cfg = lintModule cfg . parseModule

-- | The findings on a parsed file, in source order.  A file with syntax
-- errors is linted as far as it was parsed.
lintModule :: LintConfig -> ParseResult -> [Diagnostic]
lintModule cfg parsed
  | all ((== LevelOff) . lintLevel cfg) lintRules = []
  | otherwise = sortDiagnostics (mapMaybe report findings)
  where
    root = parseTree parsed
    ctx = Ctx
      { cxTokens = parseTokenArray parsed
      , cxExpected = S.fromList [ posOffset (spanStart (diagSpan d))
                                | d <- parseDiagnostics parsed, diagRule d == "syntax/expected-expression" ]
      , cxDuplicate = S.fromList [ posOffset (spanStart (diagSpan d))
                                 | d <- parseDiagnostics parsed, diagRule d == "syntax/duplicate-definition" ]
      , cxDefinedOps = S.fromList
          [ tokText t | n <- universe root, nodeKind n `elem` [KParenOp, KDFixity], t <- childTokens n
          , isSymbolKind (tokKind t) ]
      }
    findings = concatMap (localRules ctx) (universe root)
      ++ tokenRules ctx
      ++ consAsAnnotation S.empty root
      ++ noExports root
      ++ concatMap (shadowingLet ctx S.empty) (childNodes root)
    ignored = ignoreComments (elems (parseTokenArray parsed))
    errorLines = S.fromList [posLine (spanStart (diagSpan d)) | d <- parseDiagnostics parsed, isError d]
    report (Finding name sp msg) = do
      rule <- findLintRule name
      let line = posLine (spanStart sp)
      -- a rule that guesses says nothing about a line the parser could
      -- not read, and the parser has said the same about a clause of a
      -- `try` with a type
      if S.member (line, lrName rule) ignored || (lrSeverity rule == SevInfo || name == "clause-on-new-line") && S.member line errorLines
        then Nothing
        else case lintLevel cfg rule of
          LevelOff -> Nothing
          LevelInfo -> Just (mkInfo (lintRuleId rule) sp msg)
          LevelWarning -> Just (mkWarning (lintRuleId rule) sp msg)
          LevelError -> Just (mkError (lintRuleId rule) sp msg)

data Finding = Finding Text Span Text

data Ctx = Ctx
  { cxTokens     :: Array Int Token
  , cxExpected   :: S.Set Int    -- ^ offsets where the parser wanted an expression
  , cxDuplicate  :: S.Set Int    -- ^ offsets of the duplicate bindings the parser reported
  , cxDefinedOps :: S.Set Text   -- ^ operators the file defines, imports or exports by name, or gives a fixity
  }

-- | @(line, rule name)@ pairs switched off by @// curly-ignore:@ comments.
ignoreComments :: [Token] -> S.Set (Int, Text)
ignoreComments toks = S.fromList (concatMap perToken toks)
  where
    perToken t =
      [ (posLine (spanStart (tokSpan t)), name) | tr <- tokLeading t, name <- namesIn tr ]
      ++ [ (posLine (spanStart (triviaSpan tr)), name) | tr <- tokTrailing t, name <- namesIn tr ]
    namesIn tr
      | triviaKind tr == TrLineComment
      , Just rest <- T.stripPrefix "curly-ignore:" (T.stripStart (T.drop 2 (triviaText tr))) =
          [ lrName r | w <- T.split (\c -> c == ',' || isSpace c) rest, not (T.null w), Just r <- [findLintRule w] ]
      | otherwise = []

-- ---------------------------------------------------------------------------
-- Helpers on the tree

universe :: Node -> [Node]
universe n = n : concatMap universe (childNodes n)

spanOf :: Node -> Span
spanOf n = fromMaybe (pointSpan startPos) (nodeSpan n)

startCol :: Node -> Int
startCol = posCol . spanStart . spanOf

-- The text of a node without the trivia around it, on one line and
-- without its comments.
nodeText :: Node -> Text
nodeText = T.unwords . T.words . T.concat . map snd . nodePieces

-- The tokens of a node and the trivia between them; 'True' marks trivia.
nodePieces :: Node -> [(Bool, Text)]
nodePieces n = pieces (nodeTokens n)
  where
    pieces [] = []
    pieces [t] = [(False, tokText t)]
    pieces (t : ts) = (False, tokText t) : map space (tokTrailing t) ++ middle ts
    middle [] = []
    middle [t] = map space (tokLeading t) ++ [(False, tokText t)]
    middle (t : ts) = map space (tokLeading t) ++ (False, tokText t) : map space (tokTrailing t) ++ middle ts
    space tr = (True, if triviaKind tr `elem` [TrWhitespace, TrNewline] then triviaText tr else " ")

-- Does a node stand on several lines?  Joined to one line, the statements
-- of a block and the branches of a `match` would run together, since the
-- ends of the lines are what separates them.
spansLines :: Node -> Bool
spansLines n = or [T.any (== '\n') t | (True, t) <- nodePieces n]

-- The text of a node for a message, or @short@ where the node does not fit
-- on a line.
quoted :: Text -> Node -> Text
quoted short n = if spansLines n then short else nodeText n

exprChildren :: Node -> [Node]
exprChildren n = [c | c <- childNodes n, isExprKind (nodeKind c)]

firstOfKind :: NodeKind -> Node -> Maybe Node
firstOfKind k n = listToMaybe [c | c <- childNodes n, nodeKind c == k]

-- A call: callee, argument list, arguments.
callParts :: Node -> Maybe (Node, Node, [Node])
callParts n
  | nodeKind n == KECall
  , (f : _) <- [c | c <- childNodes n, nodeKind c /= KArgList]
  , Just al <- firstOfKind KArgList n = Just (f, al, childNodes al)
  | otherwise = Nothing

-- The token of an unqualified variable.
plainVar :: Node -> Maybe Token
plainVar n = case (nodeKind n, childTokens n) of
  (KEVar, [t]) | tokKind t == TkVarId -> Just t
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- Rules that look at one node

localRules :: Ctx -> Node -> [Finding]
localRules ctx n = case nodeKind n of
  KECall -> unitCallPure n ++ emptyParens n ++ tupleParamLambda n ++ curriedCall n
  KELambda -> nullaryLambda n ++ returnLast n
  KArgList -> comparisonAsTypeArgs n
  KEOpSeq -> jsOperators ctx n ++ gluedOperators ctx n ++ pipedDivision n
  KEOpRef -> jsOperators ctx n
  KETrailing -> punInTrailingBlock n ++ returnLast n
  KEReturn -> returnNothing n
  KDFn -> returnLast n ++ constraintInReturnType n ++ pureBlockStatement n ++ shownNames n ++ loopsOverDeclaredLists n
  KEInterp -> shownStrings n
  KEBlock -> letCallUnit n ++ pureNotLast n ++ newlineStatements n ++ markedLets n ++ clauseOnNewLine n ++ yieldBeforeReturn n
  KETry -> unreachableCatch n ++ catchAll n
  KModule -> newlineStatements n
  KTVar -> lowercaseType n
  KGuardAlt -> literalGuard n
  KDeclBody -> newlineStatements n
  KECollect -> loopWithoutYield n ++ loopAsComprehension (const False) n
  _ -> []

-- L31: @try { … }@ and, on the next line, @catch(h) { … }@ or
-- @finally { … }@: two calls of the functions of these names.  A clause of
-- a `try` begins on the line of its @}@.
clauseOnNewLine :: Node -> [Finding]
clauseOnNewLine block =
  [ Finding "clause-on-new-line" (tokSpan t)
      ("this is a call of the function `" <> tokText t <> "`, not a part of the `try` above it: a clause begins on the line of the `}`, `} "
        <> tokText t <> (if tokText t == "catch" then " (e: T) {`" else " {`"))
  | (before, s) <- zip statements (drop 1 statements)
  , callOfTry before
  , Just t <- [clauseWord s] ]
  where
    statements = blockStatements block
    -- the statement ends with the call `try { … }`
    callOfTry n = case reverse (nodeChildren n) of
      [CNode b, CNode f] | nodeKind n == KETrailing, nodeKind b == KEBlock -> fmap tokText (plainVar f) == Just "try"
      CNode c : _ -> callOfTry c
      _ -> False
    clauseWord n = case childNodes n of
      [f, b] | nodeKind n == KETrailing, nodeKind b == KEBlock ->
        listToMaybe ([t | Just t <- [plainVar f], tokText t == "finally"]
                     ++ [t | Just (g, _, _) <- [callParts f], Just t <- [plainVar g], tokText t == "catch"])
      _ -> Nothing

-- The pattern of a `catch` clause if it takes every exception of its type,
-- with the text of the type.
clauseType :: Node -> Maybe Text
clauseType c = case ([p | p <- childNodes c, isPatKind (nodeKind p)], firstOfKind KTypeAnn c) of
  ([p], Just ann) | nodeKind p `elem` [KPVar, KPWild] -> Just (T.concat (map nodeText [ty | ty <- childNodes ann, isTypeKind (nodeKind ty)]))
  _ -> Nothing

catchesAll :: Text -> Bool
catchesAll ty = T.takeWhileEnd (/= '.') ty == "SomeException"

-- L32: a clause behind `catch (e: SomeException)`, or behind a clause that
-- takes every exception of the same type; and a clause for a constructor
-- behind one that takes every value of that constructor.
unreachableCatch :: Node -> [Finding]
unreachableCatch t =
  [ Finding "unreachable-catch" (maybe (spanOf c) tokSpan (firstToken c))
      ("this clause is never reached: the one above it catches every " <> what)
  | (earlier, c) <- zip (drop 1 (scanl (flip (:)) [] clauses)) (drop 1 clauses)
  , what <- take 1 $
      [ if catchesAll ty then "exception" else "`" <> ty <> "`"
      | e <- reverse earlier, Just ty <- [clauseType e], catchesAll ty || Just ty == typeOf c ]
      ++ [ "exception that is a `" <> con <> "`"
         | Just con <- [constructorOf c], e <- reverse earlier, wholeConstructor e == Just con ] ]
  where
    clauses = map fst (tryClauses t)
    -- the type a clause is about, whatever its pattern
    typeOf c = fmap (\ann -> T.concat (map nodeText [ty | ty <- childNodes ann, isTypeKind (nodeKind ty)])) (firstOfKind KTypeAnn c)
    patternOf c = case [p | p <- childNodes c, isPatKind (nodeKind p)] of
      [p] -> Just (inside p)
      _ -> Nothing
    inside p = case childNodes p of
      [q] | nodeKind p `elem` [KPParen, KPBang] -> inside q
      _ -> p
    -- the constructor a clause is for
    constructorOf c = do
      p <- patternOf c
      if nodeKind p == KPCon then Just (nodeText p)
        else listToMaybe [nodeText k | nodeKind p `elem` [KPConApp, KPRecord], k <- take 1 (childNodes p), nodeKind k == KPCon]
    -- the same if the clause takes every value of the constructor: its
    -- fields are names
    wholeConstructor c = do
      p <- patternOf c
      con <- constructorOf c
      let fieldPats = concat [childNodes l | l <- childNodes p, nodeKind l == KPatList]
      if nodeKind p /= KPRecord && all anything fieldPats then Just con else Nothing
    anything p = case nodeKind p of
      KPVar -> True
      KPWild -> True
      k -> k `elem` [KPParen, KPBang, KPTuple] && all anything (childNodes p)

-- L33: `catch (e: SomeException)` whose clause goes on as if nothing had
-- happened: it neither throws nor leaves.
catchAll :: Node -> [Finding]
catchAll t =
  [ Finding "catch-all" (spanOf ann)
      "this catches every exception, also the ones that stop a thread from outside: name the type that is expected, or throw the others again with `throwIO(e)`"
  | (c, b) <- tryClauses t
  , Just ty <- [clauseType c], catchesAll ty
  , Just ann <- [firstOfKind KTypeAnn c >>= \a -> listToMaybe [ty | ty <- childNodes a, isTypeKind (nodeKind ty)]]
  , ends (blockStatements b) > 0
  , not (any throws (universe b)) ]
  where
    throws n = case (nodeKind n, childTokens n) of
      (KEVar, [v]) -> let name = T.takeWhileEnd (/= '.') (tokText v)
                      in "throw" `T.isPrefixOf` name || name `elem` ["ioError", "error", "exitWith", "exitFailure", "exitSuccess"]
      _ -> False

-- The statements of the body of a collecting loop.
collectedBody :: Node -> [Node]
collectedBody c = [s | l <- childNodes c, b <- drop 1 (childNodes l), nodeKind b == KEBlock, s <- blockStatements b]

-- L26: a loop that stands where its list is used, and nothing in its body
-- yields.
loopWithoutYield :: Node -> [Finding]
loopWithoutYield c =
  [ Finding "loop-without-yield" (tokSpan t)
      ("the value of this loop is the list of what its body yields, and no `yield` in the body belongs to it: the list is always empty. "
        <> "A value is added with `yield e`; a loop that is only run for what it does is a statement of its own, and not the right side of a `let` or an argument")
  | not (any ((== KError) . nodeKind) (universe c))
  , body@(_ : _) <- [collectedBody c]
  , not (efYields (effects body))
  , Just t <- [firstToken c] ]

-- L34: @yield e@ and then, on every path, @return@: the function is left,
-- and the list of the loop with it.
yieldBeforeReturn :: Node -> [Finding]
yieldBeforeReturn block =
  [ Finding "yield-before-return" (spanOf s)
      "the value of this `yield` is never used: every path from here leaves the function with `return`, and the list of the loop is dropped with it. Put the value into what is returned, or remove the `yield`"
  | not (any ((== KError) . nodeKind) (childNodes block))
  , (s, rest) <- zip statements (drop 1 (tails statements))
  , nodeKind s == KSYield
  , leavesAfter rest ]
  where statements = blockStatements block

-- L27: @for (quals) { yield e }@ is @[e | quals]@, if what the loop goes
-- through are lists.  A `for` takes every `Foldable` and a comprehension
-- takes lists only, so the rule speaks where the source says that it is a
-- list ('listSource') and is silent everywhere else: for a name without a
-- declared type, a call, a field.
loopAsComprehension :: (Text -> Bool) -> Node -> [Finding]
loopAsComprehension declared c =
  [ Finding "loop-as-comprehension" (tokSpan t)
      ("a `for` over a list whose body is one `yield` is a list comprehension, "
        <> (if fits then "`" <> comprehension <> "`" else "`[e | let x <- xs, …]`")
        <> ": a loop is for a body with statements, and builds its whole list before it gives it")
  | [l] <- [childNodes c], nodeKind l == KEFor
  , not (any ((== KError) . nodeKind) (universe c))
  , [y] <- [collectedBody c], nodeKind y == KSYield
  , [e] <- [childNodes y]
  , Just cond <- [firstOfKind KECond l]
    -- a comprehension runs no actions
  , not (any ((== KEBind) . nodeKind) (universe c))
  , all (listSource declared) (generatorSources cond)
  , let comprehension = "[" <> nodeText e <> " | " <> T.intercalate ", " (map nodeText (childNodes cond)) <> "]"
        fits = T.length comprehension <= 72 && not (spansLines e || spansLines cond)
  , Just t <- [firstToken c] ]

-- What the generators of a condition go through.
generatorSources :: Node -> [Node]
generatorSources cond = [e | q <- childNodes cond, nodeKind q == KQBind, e <- take 1 (reverse (exprChildren q))]

-- Is an expression a list by the way it is written?  A list in brackets, a
-- range, a comprehension, a string, `(e : [T])`, or a name for which
-- @declared@ holds.
listSource :: (Text -> Bool) -> Node -> Bool
listSource declared e0 = case nodeKind e of
  KEList -> True
  KERange -> True
  KEListComp -> True
  KELit -> any ((== TkString) . tokKind) (childTokens e)
  KETyped -> any listType (childNodes e)
  KEVar -> maybe False (declared . tokText) (plainVar e)
  _ -> False
  where e = bare e0

-- `[T]` and `String`.
listType :: Node -> Bool
listType ty = nodeKind ty == KTList || nodeKind ty == KTCon && map tokText (nodeTokens ty) == ["String"]

-- L27 for the loops of a function that go through a name the function
-- declares as a list: a parameter, a @let@ or a @var@ with its type.  A
-- name that the function declares a second time is left alone.
loopsOverDeclaredLists :: Node -> [Finding]
loopsOverDeclaredLists fn =
  [ f
  | c <- inside fn, nodeKind c == KECollect
  , null (loopAsComprehension (const False) c)
  , f <- loopAsComprehension declared c ]
  where
    inside n = n : concat [inside c | c <- childNodes n, nodeKind c /= KDFn]
    binders = [(T.concat (map tokText (childTokens v)), d) | d <- inside fn, v <- childNodes d, nodeKind v == KPVar]
    declared name = case [d | (n, d) <- binders, n == name] of
      [d] -> nodeKind d `elem` [KParam, KDLet, KSVar]
               && any (any listType . childNodes) [a | a <- childNodes d, nodeKind a == KTypeAnn]
      _ -> False

-- L2: a statement @let x = ident()@.
letCallUnit :: Node -> [Finding]
letCallUnit block =
  [ Finding "let-call-unit" (spanOf call)
      ("if `" <> tokText f <> "` is an action and you want its result, write `let " <> pat <> " <- " <> quoted (tokText f <> "(…)") call
        <> "`; `=` only gives the action itself another name")
  | d <- childNodes block, nodeKind d == KDLet
  , Just rhs <- [firstOfKind KEqRhs d]
  , (call : _) <- [exprChildren rhs]
  , Just (callee, _, []) <- [callParts call]
  , (KEVar, (f : _)) <- [(nodeKind callee, childTokens callee)]
  , let pat = maybe "x" nodeText (listToMaybe [p | p <- childNodes d, isPatKind (nodeKind p)])
  ]

-- L28, L29: @let p = e?@ as a statement, where the mark is all of the right
-- side.  With a variable it is the bind, written the long way round; with a
-- pattern that can fail it is a definition, which is lazy, and no bind.
markedLets :: Node -> [Finding]
markedLets block = concat
  [ case markedLet d of
      Just e ->
        [ Finding "bind-mark-let" (tokSpan q)
            ("`let " <> nodeText p <> " = " <> short e <> "?` is `let " <> nodeText p <> " <- " <> short e
              <> "`: `<-` names the whole result of an action, and `?` is for a result that is used inside a larger expression") ]
      Nothing ->
        [ Finding "bind-mark-pattern" (spanOf p)
            "this pattern is checked where its names are used, as in every `let p = …`, and not here: to stop the block when the result does not match write `let Just(x) <- e`, or give the `let` an `else`"
        | not (irrefutable p) ]
  | d <- childNodes block, nodeKind d == KDLet
  , Just m <- [rightSide d], Just _ <- [markOperand m]
  , q <- take 1 (reverse (childTokens m))
  , p <- take 1 [c | c <- childNodes d, isPatKind (nodeKind c)] ]
  where
    short e = let text = nodeText e in if T.length text <= 40 && not (spansLines e) then text else "e"
    irrefutable p = case nodeKind p of
      KPVar -> True
      KPWild -> True
      KPUnit -> True
      k -> k `elem` [KPTuple, KPParen, KPBang, KPSig] && all irrefutable [c | c <- childNodes p, isPatKind (nodeKind c)]

-- The expressions of the `#{…}` of a string.
shownParts :: Node -> [Node]
shownParts n = [e | (CTok t, CNode e) <- zip cs (drop 1 cs), "#{" `T.isSuffixOf` tokText t]
  where cs = nodeChildren n

-- An expression without the parentheses around it.
bare :: Node -> Node
bare e = case (nodeKind e, childNodes e) of
  (KEParen, [inner]) -> bare inner
  _ -> e

showsString, showsChar :: Text
showsString = "`#{…}` shows its value, and this one is a string already: it would appear with quotes. Insert a string with `${…}`"
showsChar = "`#{…}` shows its value, and this one is a character: it would appear with quotes. Insert it as a string, `${[c]}`"

-- L30: @#{"text"}@, @#{'c'}@, @#{show(e)}@.
shownStrings :: Node -> [Finding]
shownStrings n = concat
  [ case nodeKind e of
      KEInterp -> [Finding "show-insert-string" (spanOf e) showsString]
      KELit | any ((== TkString) . tokKind) (childTokens e) -> [Finding "show-insert-string" (spanOf e) showsString]
            | any ((== TkChar) . tokKind) (childTokens e) -> [Finding "show-insert-string" (spanOf e) showsChar]
      KECall | Just (f, _, [arg]) <- callParts e, Just t <- plainVar f, tokText t == "show" ->
        [ Finding "show-insert-string" (spanOf e)
            ("`#{…}` already calls `show`: write `#{" <> (if T.length (nodeText arg) <= 40 && not (spansLines arg) then nodeText arg else "e") <> "}`") ]
      _ -> []
  | e <- map bare (shownParts n) ]

-- L30: @#{name}@ where the function declares @name@ with the type of a
-- string or a character: a parameter, a @let@ or a @var@ with its type.  A
-- name that the function declares a second time is left alone.
shownNames :: Node -> [Finding]
shownNames fn =
  [ Finding "show-insert-string" (tokSpan t) (if ty == "Char" then showsChar else showsString)
  | s <- inside fn, nodeKind s == KEInterp
  , e <- map bare (shownParts s)
  , Just t <- [plainVar e]
  , [d] <- [[d | (name, d) <- binders, name == tokText t]]
  , nodeKind d `elem` [KParam, KDLet, KSVar]
  , Just ann <- [firstOfKind KTypeAnn d]
  , let ty = T.strip (T.drop 1 (nodeText ann))
  , ty `elem` ["String", "Text", "T.Text", "Char"] ]
  where
    -- the nodes of this function without those of the functions in it
    inside n = n : concat [inside c | c <- childNodes n, nodeKind c /= KDFn]
    -- every name a pattern gives, with the node the pattern stands in
    binders = [(T.concat (map tokText (childTokens v)), d) | d <- inside fn, v <- childNodes d, nodeKind v == KPVar]

-- L3: @pure()@.
unitCallPure :: Node -> [Finding]
unitCallPure n = case callParts n of
  Just (f, _, []) | Just t <- plainVar f, tokText t == "pure" ->
    [ Finding "unit-call-pure" (spanOf n)
        ("to return unit write `" <> tokText t <> "(())`; `" <> tokText t <> "()` is just the function `" <> tokText t <> "` itself") ]
  _ -> []

-- L5: @pure(...)@ before the end of a block.
pureNotLast :: Node -> [Finding]
pureNotLast block =
  [ Finding "pure-not-last" (spanOf s)
      ("`" <> tokText t <> "(...)` is not the last statement of the block: it is an ordinary function that does not leave, and the statements after it run as usual; to leave the function write `return " <> quoted (tokText t <> "(…)") s <> "`")
  | s <- drop 1 (reverse (childNodes block))
  , Just (f, _, _ : _) <- [callParts s]
  , Just t <- [plainVar f], tokText t == "pure"
  ]

-- L22: @return []@, @return mempty@.
returnNothing :: Node -> [Finding]
returnNothing n =
  [ Finding "return-nothing" (spanOf n)
      ("this ends the function with `" <> nodeText e <> "` as its whole result; in a function that gives a list of results, one empty result is `return [" <> nodeText e <> "]`; if the empty result is meant, write it as the value of an `if … else`")
  | e <- take 1 (childNodes n), nodeText e `elem` ["[]", "mempty"] ]

-- L23: @return e@ as the last statement of a function.
returnLast :: Node -> [Finding]
returnLast fn =
  [ Finding "return-last" (spanOf s)
      "the last statement of a block is its value already: remove `return`, whose operand is the result itself and not a value to be wrapped (that is `pure(…)`)"
  | b <- childNodes fn, nodeKind b == KEBlock, s <- take 1 (reverse (childNodes b)), nodeKind s == KEReturn
    -- the parser has an error of its own for these two
  , not (null (childNodes s))
  , not (nodeKind fn == KETrailing && fmap tokText (firstToken fn) `elem` map Just ["when", "unless"]) ]

-- L24: a type variable that has the name of a type of another language.
lowercaseType :: Node -> [Finding]
lowercaseType n =
  [ Finding "lowercase-type" (tokSpan t)
      ("`" <> tokText t <> "` is a type variable, which stands for any type: the type is `" <> ty <> "`")
  | [t] <- [childTokens n]
  , Just ty <- [lookup (tokText t) wellKnown] ]
  where
    wellKnown =
      [ ("int", "Int"), ("integer", "Integer"), ("string", "String"), ("str", "String"), ("bool", "Bool")
      , ("boolean", "Bool"), ("double", "Double"), ("float", "Float"), ("char", "Char"), ("text", "Text")
      , ("number", "Int` or `Double"), ("void", "()"), ("unit", "()") ]

-- L25: a guard that is a literal, which is what an alternative of several
-- patterns looks like in other languages.
literalGuard :: Node -> [Finding]
literalGuard g =
  [ Finding "literal-guard" (spanOf c)
      ("`| " <> nodeText c <> "` is a guard, a condition on the pattern in front of it, and `" <> nodeText c
        <> "` is no condition: several patterns for one branch are separated by commas, `0, 1 -> e`")
  | (c : _ : _) <- [childNodes g], nodeKind c == KELit ]

-- L6: @e()()@, and @()@ after a constructor or a literal.
emptyParens :: Node -> [Finding]
emptyParens n = case callParts n of
  Just (f, al, [])
    | nodeKind f `elem` [KECon, KELit] ->
        [ Finding "empty-parens" (spanOf al)
            ("empty parentheses do nothing: `" <> nodeText f <> "()` is just `" <> nodeText f <> "`") ]
    | Just (_, _, []) <- callParts f ->
        [ Finding "empty-parens" (spanOf al) "empty parentheses do nothing: `e()()` is just `e()`, which is `e`" ]
  _ -> []

-- L7: @() => e@.
nullaryLambda :: Node -> [Finding]
nullaryLambda n = case childNodes n of
  (ps : _) | nodeKind ps == KParamList, null (childNodes ps) ->
    [ Finding "nullary-lambda" (spanOf ps) "a nullary lambda is just `e` itself; delaying execution needs no wrapper" ]
  _ -> []

-- L11: a lambda with a parenthesised list of two or more parameters, passed
-- next to an argument that is a list of tuples (a literal one, or the result
-- of a function that is known to return one).
tupleParamLambda :: Node -> [Finding]
tupleParamLambda n = case callParts n of
  Just (_, _, args) ->
    [ Finding "tuple-param-lambda" (spanOf ps)
        ("`" <> quoted "(a, b)" ps <> " => …` takes " <> count (length params) <> " arguments; to take apart one tuple write `(" <> quoted "(a, b)" ps <> ") => …`")
    | lam <- args, nodeKind lam == KELambda
    , (ps : _) <- [childNodes lam], nodeKind ps == KParamList
    , let params = [p | p <- childNodes ps, nodeKind p == KParam]
    , length params >= 2
    , any (tupleList (length params)) [a | a <- args, nodeKind a /= KELambda]
    ]
  Nothing -> []
  where
    count k = case k of { 2 -> "two"; 3 -> "three"; _ -> T.pack (show k) }
    tupleList k a = case nodeKind a of
      KEList -> case exprChildren a of
        [] -> False
        es -> all (\e -> nodeKind e == KETuple && length (exprChildren e) == k) es
      KECall | Just (f, _, _) <- callParts a, KEVar <- nodeKind f, [t] <- childTokens f ->
        T.takeWhileEnd (/= '.') (tokText t) `elem` pairLists k
      _ -> False
    pairLists k
      | k == 2 = ["zip", "toList", "assocs", "toAscList", "toDescList", "indexed"]
      | k == 3 = ["zip3"]
      | otherwise = []

-- L12: the body block of a function with inline annotations has no bind,
-- has an expression statement before its last statement, and the result
-- type is not an application (`IO<()>`, `m<a>`).  Such a block is a
-- `let … in`, where the statement cannot stand.
pureBlockStatement :: Node -> [Finding]
pureBlockStatement fn =
  [ Finding "pure-block-statement" (spanOf stmt)
      ("this block has no `let p <- e`, and the result type `" <> nodeText ty <> "` does not look like the type of an action: a block in a pure function is a `let … in`, where an expression statement that is not the last one cannot stand (it needs a monad)")
  | Just ann <- [firstOfKind KTypeAnn fn]
  , (ty : _) <- [[c | c <- childNodes ann, isTypeKind (nodeKind c)]]
  , not (applied ty)
  , Just body <- [bodyBlock]
  , not (any ((`elem` [KSBind]) . nodeKind) (childNodes body))
    -- a syntax error cuts a statement in two
  , not (any ((== KError) . nodeKind) (childNodes body))
  , (stmt : _) <- [[s | s <- drop 1 (reverse (childNodes body)), isExprKind (nodeKind s), isPlain s, nodeKind s `notElem` [KError, KEFor, KEWhile]]]
  ]
  ++
  [ Finding "pure-block-statement" (spanOf stmt)
      ("the result type `" <> nodeText ty <> "` does not look like the type of an action, and in a function that is not an action the body of a loop consists of definitions, assignments, `if`, jumps and `yield`: this expression has nothing it could do")
  | Just ann <- [firstOfKind KTypeAnn fn]
  , (ty : _) <- [[c | c <- childNodes ann, isTypeKind (nodeKind c)]]
  , not (applied ty)
  , Just body <- [bodyBlock]
  , not (any ((== KSBind) . nodeKind) (childNodes body))
  , not (any ((== KError) . nodeKind) (universe body))
  , stmt <- take 1 (loopStatements body) ]
  where
    bodyBlock = case [c | c <- childNodes fn, nodeKind c `elem` [KEBlock, KEqRhs]] of
      (b : _) | nodeKind b == KEBlock -> Just b
              | [e] <- exprChildren b, nodeKind e == KEBlock -> Just e
      _ -> Nothing
    -- the expression statements of the loops of a block, those of the loops in them included
    loopStatements b =
      [ s | l <- childNodes b, nodeKind l `elem` [KEFor, KEWhile], lb <- drop 1 (childNodes l), nodeKind lb == KEBlock
          , s <- [x | x <- childNodes lb, isExprKind (nodeKind x), isPlain x
                    , nodeKind x `notElem` [KError, KEFor, KEWhile, KEIf, KEMatch]] ++ loopStatements lb ]
    -- the result of the type, behind `forall`, a context, arrows and parentheses
    applied ty = case nodeKind ty of
      KTApp -> True
      KTVar -> True
      KTSplice -> True
      KTQuasiQuote -> True
      KError -> True
      k | k `elem` [KTForall, KTQual, KTFun, KTParen]
        , (r : _) <- reverse [c | c <- childNodes ty, isTypeKind (nodeKind c)] -> applied r
      _ -> False

-- L18: a module with a header that exports nothing.  Instances are visible
-- without an export, so a module that has one is left alone.
noExports :: Node -> [Finding]
noExports root =
  [ Finding "no-exports" (spanOf name)
      ("nothing in `" <> nodeText name <> "` is exported, so no other module can use it: write `export` in front of the declarations that are public, or `export module` to export all of them")
  | hdr <- kids, nodeKind hdr == KModuleHeader
  , not (any (tokIsWord "export") (childTokens hdr))
  , name <- take 1 (childNodes hdr), nodeText name /= "Main"
  , any (isDeclKind . nodeKind) [k | k <- kids, nodeKind k /= KImport]
  , not (any (\k -> nodeKind k `elem` [KExportList, KDInstance, KDDeriving, KDTypeInstance, KDDataInstance, KDSplice]) kids)
  , not (or [e | k <- kids, let (_, e, _) = modifiers k])
  ]
  where
    kids = childNodes root
    tokIsWord w t = tokText t == w

-- L19: @g(a)(b)@.
curriedCall :: Node -> [Finding]
curriedCall n = case callParts n of
  Just (f, al, _ : _) | Just (g, _, _ : _) <- callParts f ->
    [ Finding "curried-call" (spanOf al)
        ("`" <> quoted "g" g <> "(…)(…)` is the same call as `" <> quoted "g" g <> "(…, …)`; write the arguments in one list") ]
  _ -> []

-- L20: @n & div(2)@, where the piped value becomes the last argument.
pipedDivision :: Node -> [Finding]
pipedDivision sq =
  [ Finding "piped-division" (spanOf call)
      ("the piped value is the last argument: this is `" <> nodeText f <> "(" <> arg <> ", x)`, not `" <> nodeText f <> "(x, "
        <> arg <> ")`; write `|> (x => " <> nodeText f <> "(x, " <> arg <> "))`")
  | (CTok op, CNode call) <- zip (nodeChildren sq) (drop 1 (nodeChildren sq))
  , tokText op `elem` ["|>", "&", "<&>"]
  , Just (f, _, [a]) <- [callParts call]
  , Just t <- [plainVar f], tokText t `elem` ["div", "mod", "quot", "rem", "divMod", "quotRem", "shiftL", "shiftR"]
  , let arg = quoted "n" a
  ]

-- L21: @f(a\<b, c>(d))@.  Type arguments of a variable that are nothing but
-- lower-case names, directly inside an argument list.
comparisonAsTypeArgs :: Node -> [Finding]
comparisonAsTypeArgs al =
  [ Finding "comparison-as-type-arguments" (spanOf targs)
      ("`" <> nodeText f <> nodeText targs <> "` is `" <> nodeText f <> "` with type arguments; two comparisons are written with whitespace, `" <> nodeText f <> " < …`")
  | a <- childNodes al
  , Just (app, _, _) <- [callParts a], nodeKind app == KETypeApp
  , [f, targs] <- [childNodes app], Just _ <- [plainVar f]
  , let args = childNodes targs, length args >= 2, all ((== KTVar) . nodeKind) args
  ]

-- L10: the JavaScript spellings of comparison.
jsOperators :: Ctx -> Node -> [Finding]
jsOperators ctx n =
  [ Finding "js-operator" (tokSpan t) msg
  | t <- childTokens n, tokKind t == TkVarSym
  , not (S.member (tokText t) (cxDefinedOps ctx))
  , Just msg <- [lookup (tokText t) table]
  ]
  where
    table =
      [ ("!==", "`!==` is not an operator of curly: write not-equal as `!=`")
      , ("===", "`===` is not an operator of curly: write equality as `==`")
      ]

-- L14: @p { age }@.
punInTrailingBlock :: Node -> [Finding]
punInTrailingBlock n = case exprChildren n of
  [f, b] | lowerAtom f, nodeKind b == KEBlock, [s] <- childNodes b, Just field <- plainVar s
         , not (any (tokIs TkSemi) (childTokens b)) ->
    [ Finding "pun-in-trailing-block" (spanOf b)
        ("this passes `" <> tokText field <> "` to `" <> nodeText f <> "`; a record update is written `{ ..." <> nodeText f
          <> ", " <> tokText field <> " }`") ]
  _ -> []
  where
    lowerAtom f = case nodeKind f of
      KEVar -> True
      KEField | (inner : _) <- exprChildren f -> lowerAtom inner
      _ -> False

-- L16: @=>@ at the top of an inline return type.
constraintInReturnType :: Node -> [Finding]
constraintInReturnType fn =
  [ Finding "constraint-in-return-type" (maybe (spanOf q) tokSpan (listToMaybe [t | t <- childTokens q, tokIsSym "=>" t]))
      "constraints go in a `where` clause: `fn f<a>(x: a): String where Show<a>`"
  | Just ann <- [firstOfKind KTypeAnn fn]
  , (ty : _) <- [[c | c <- childNodes ann, isTypeKind (nodeKind c)]]
  , Just q <- [qual ty]
  ]
  where
    qual ty = case nodeKind ty of
      KTQual -> Just ty
      KTForall | (body : _) <- reverse [c | c <- childNodes ty, isTypeKind (nodeKind c)] -> qual body
      _ -> Nothing

-- L17: an arrow or an equals sign that ran together with the symbol after
-- it.  Symbol characters are lexed by maximal munch, so `x=>-x` has the
-- operator `=>-` and no lambda.  An operator is known, and left alone, if
-- the file names it in a definition, a signature, a fixity declaration or an
-- import or export list, or if it is one of a few that libraries define.
gluedOperators :: Ctx -> Node -> [Finding]
gluedOperators ctx n =
  [ Finding "glued-operator" (tokSpan t)
      ("`" <> op <> "` is read as a single operator, not as `" <> r <> "` followed by `" <> T.drop (T.length r) op
       <> "`: is a space missing after `" <> r <> "`?")
  | t <- childTokens n, tokKind t == TkVarSym
  , let op = tokText t
  , not (S.member op (cxDefinedOps ctx)), op `notElem` wellKnown
  , (r : _) <- [[r | r <- ["=>", "->", "<-", "="] ++ ["?" | marks t], r `T.isPrefixOf` op, r /= op]]
  ]
  where
    -- `f()?+1`: the `?` touches an operand, where alone it would take the
    -- result of the action
    marks t = not (tokWsBefore t)
    wellKnown = ["==", "=<<", "===", "==>", "=~", "=:=", "=.", "==.", "=>>", "=>=", "<-<", "<->"]

-- ---------------------------------------------------------------------------
-- Newline rules

-- N1, N2: in a sequence of statements, one that starts on a new line with
-- @(@ or with a prefix operator, after an automatic semicolon.  After an
-- expression statement or a bind that is always suspicious; after a
-- declaration, a `var` or an assignment only if the line is indented deeper
-- than that statement (the value of a pure block is often a tuple or a
-- negation).
newlineStatements :: Node -> [Finding]
newlineStatements container = go Nothing False (nodeChildren container)
  where
    go _ _ [] = []
    go prev _ (CTok t : rest) = go prev (tokKind t == TkSemi && tokAuto t) rest
    go prev afterAuto (CNode n : rest) =
      [f | afterAuto, Just p <- [prev], Just t <- [firstToken n], f <- check p n t] ++ go (Just n) False rest
    check p n t
      | tokKind t == TkOpenParen, suspicious p t =
          [ Finding "newline-open-paren" (tokSpan t)
              "a `(` at the start of a line begins a new statement, not a call of the previous line: the `(` of a call must be on the same line as the function; if a new statement is really intended, end the previous line with `;`" ]
      | tokKind t == TkVarSym, tokOcc t == OccPrefix, tokText t == "-", suspicious p t =
          [ Finding "newline-prefix-operator" (tokSpan t)
              "a `-` at the start of a line that touches its operand begins a new statement (a negation), not a subtraction from the previous line: leave a space after the minus (`- b`), or put it at the end of the previous line; if a new statement is really intended, end the previous line with `;`" ]
      | tokKind t == TkVarSym, tokOcc t == OccPrefix, tokText t == "!", nodeKind n == KError =
          [ Finding "newline-prefix-operator" (tokSpan t)
              ("a `" <> tokText t <> "` at the start of a line that touches its operand begins a new statement, not a binary operator continuing the previous line: leave a space after the operator (`"
                <> tokText t <> " b`), or put it at the end of the previous line") ]
      | otherwise = []
    suspicious p t
      | isExprKind (nodeKind p) && nodeKind p `notElem` [KError, KEFor, KEWhile, KETry] = True
      | nodeKind p `elem` [KSBind, KSLetElse, KSYield] = True
      | isDeclStmtKind (nodeKind p) || nodeKind p `elem` [KSVar, KSAssign] = posCol (spanStart (tokSpan t)) > startCol p
      | otherwise = False

tokenAt :: Ctx -> Int -> Maybe Token
tokenAt ctx i
  | i >= lo && i <= hi = Just (cxTokens ctx ! i)
  | otherwise = Nothing
  where (lo, hi) = bounds (cxTokens ctx)

-- The prefix @!@ of L10, which no node of the tree stands for.
tokenRules :: Ctx -> [Finding]
tokenRules ctx = concatMap one (elems (cxTokens ctx))
  where
    prev t = tokenAt ctx (tokIndex t - 1)
    isAuto = maybe False (\s -> tokKind s == TkSemi && tokAuto s)
    one t
      | tokKind t == TkVarSym, tokText t == "!", tokOcc t == OccPrefix
      , S.member (posOffset (spanStart (tokSpan t))) (cxExpected ctx), not (isAuto (prev t)) =
          [ Finding "js-operator" (tokSpan t) "`!x` is not logical negation: write `not(x)`" ]
      | otherwise = []

-- ---------------------------------------------------------------------------
-- L1: cons written as a pattern signature

-- The set holds the type variables bound explicitly by the enclosing
-- declarations: the type parameters of a @fn@ and the variables of a class
-- or instance head.
consAsAnnotation :: S.Set Text -> Node -> [Finding]
consAsAnnotation env n = here ++ concat [consAsAnnotation (envFor c) c | c <- childNodes n]
  where
    here = case (nodeKind n, childNodes n) of
      (KPSig, [_, ty])
        | nodeKind ty == KTVar, [v] <- childTokens ty, tokKind v == TkVarId, not (S.member (tokText v) env) ->
            [ Finding "cons-as-annotation" (maybe (spanOf n) tokSpan (listToMaybe [t | t <- childTokens n, tokIsSym ":" t]))
                "a non-empty list is matched with `[x, ...xs]`; `(x : xs)` means \"`x` has type `xs`\" and matches anything" ]
      _ -> []
    envFor c = case nodeKind c of
      KDFn -> env `S.union` S.fromList
        [tokText t | g <- childNodes c, nodeKind g == KGenerics, t <- nodeTokens g, tokKind t == TkVarId]
      k | k `elem` [KDClass, KDInstance] -> env `S.union` S.fromList
            [ tokText t | h <- childNodes c, isTypeKind (nodeKind h) || nodeKind h == KWhereConstraints
            , v <- universe h, nodeKind v == KTVar, t <- childTokens v ]
      _ -> env

-- ---------------------------------------------------------------------------
-- L4: a let that mentions the variable it shadows

-- The set holds the variables bound so far in the enclosing function:
-- parameters, lambda and match patterns, binds and earlier @let@s.  Top level
-- names are not in it (a top level definition is not something a @let@ can
-- look like it reassigns).
shadowingLet :: Ctx -> S.Set Text -> Node -> [Finding]
shadowingLet ctx = go
  where
    go sc n = case nodeKind n of
      KDFn -> descend (sc `S.union` boundBy [c | c <- childNodes n, nodeKind c == KParamList]) n
      KDLet -> checkLet sc n ++ descend (sc `S.union` letBinders n) n
      KELambda -> descend (sc `S.union` boundBy (take 1 (childNodes n))) n
      KAlt -> descend (sc `S.union` boundBy (take 1 (childNodes n)) `S.union` qualBinders n) n
      KCatch -> descend (sc `S.union` boundBy (take 1 (childNodes n))) n
      k | k `elem` [KEIf, KEFor, KEWhile] -> descend (sc `S.union` qualBinders n) n
      KEListComp -> descend (sc `S.union` qualBinders n) n
      KEBlock -> block (sc `S.union` boundBy (concatMap childNodes (blockParams n))) (childNodes n)
      _ -> descend sc n
    descend sc n = concatMap (go sc) (childNodes n)
    block _ [] = []
    block sc (s : rest) = go sc s ++ block (sc `S.union` stmtBinders s) rest
    stmtBinders s = case nodeKind s of
      k | k `elem` [KSBind, KSVar, KSLetElse] -> boundBy (take 1 [p | p <- childNodes s, isPatKind (nodeKind p)])
      KDLet -> letBinders s
      KDFn -> S.fromList [tokText t | k <- take 1 (childNodes s), nodeKind k == KName, t <- childTokens k, tokKind t == TkVarId]
      _ -> S.empty
    letBinders d = S.fromList (map tokText (letBinderTokens d))
    checkLet sc d =
      [ Finding "shadowing-let" (tokSpan use)
          ("`let` is a recursive definition, not reassignment; the `" <> tokText use <> "` here refers to the new `" <> tokText use
            <> "` itself and loops forever at run time; choose another name")
      | let binders = [b | b <- letBinderTokens d, S.member (tokText b) sc
                         , not (S.member (posOffset (spanStart (tokSpan b))) (cxDuplicate ctx))]
      , not (null binders)
      , let wanted = S.fromList (map tokText binders)
      , rhs <- childNodes d, nodeKind rhs == KEqRhs
        -- the action of a `?` runs before the definition and sees the earlier name
      , let before = S.fromList (map tokIndex (concatMap nodeTokens (marksOf rhs)))
      , use <- freeUses wanted rhs, not (S.member (tokIndex use) before)
      ]

-- The parameters in front of the statements of a trailing block.
blockParams :: Node -> [Node]
blockParams n = [c | c <- childNodes n, nodeKind c == KBlockParams]

letBinderTokens :: Node -> [Token]
letBinderTokens d = concatMap patBinders (take 1 [p | p <- childNodes d, isPatKind (nodeKind p), nodeKind p /= KError])

-- The variables bound by parameter lists, pattern lists and patterns.
boundBy :: [Node] -> S.Set Text
boundBy = S.fromList . map tokText . concatMap binders
  where
    binders n
      | nodeKind n == KError = []
      | isPatKind (nodeKind n) = patBinders n
      | nodeKind n `elem` [KParamList, KPatList, KParam] =
          concatMap binders [c | c <- childNodes n, nodeKind c == KParam || isPatKind (nodeKind c)]
      | otherwise = []

-- The variables bound by the qualifiers of the guards (or of the
-- comprehension) directly below a node.
qualBinders :: Node -> S.Set Text
qualBinders n = boundBy
  [ p | g <- childNodes n, nodeKind g `elem` [KGuardAlt, KECond, KQuals]
      , q <- childNodes g, nodeKind q `elem` [KQBind, KQLet]
      , p <- take 1 [c | c <- childNodes q, isPatKind (nodeKind c)] ]

-- The occurrences of the wanted variables that are free in a node.  Where a
-- construct rebinds a name the name is dropped for the whole construct: the
-- rule must not fire on a use that refers to something else.
freeUses :: S.Set Text -> Node -> [Token]
freeUses wanted n
  | S.null wanted = []
  | otherwise = case nodeKind n of
      KEVar -> [t | t <- childTokens n, tokKind t == TkVarId, S.member (tokText t) wanted]
      -- a pun: `C { x }`, `{ ...r, x }`
      KFieldBind | null (exprChildren n) ->
        [t | k <- childNodes n, nodeKind k == KName, t <- childTokens k, tokKind t == TkVarId, S.member (tokText t) wanted]
      KELambda -> inside (boundBy (take 1 (childNodes n)))
      KAlt -> inside (boundBy (take 1 (childNodes n)) `S.union` qualBinders n)
      KCatch -> inside (boundBy (take 1 (childNodes n)))
      KEListComp -> inside (qualBinders n)
      k | k `elem` [KEIf, KEFor, KEWhile] -> inside (qualBinders n)
      KDFn -> inside (boundBy [c | c <- childNodes n, nodeKind c == KParamList] `S.union` declared n)
      KDLet -> inside (declared n `S.union` qualBinders n)
      KEBlock -> inside (S.unions (boundBy (concatMap childNodes (blockParams n)) : map declared (childNodes n)))
      KDeclBody -> inside (S.unions (map declared (childNodes n)))
      k | isPatKind k, k /= KError -> []
        | isTypeKind k, k /= KError -> []
        | otherwise -> inside S.empty
  where
    inside bound = concatMap (freeUses (wanted `S.difference` bound)) (childNodes n)
    declared s = case nodeKind s of
      k | k `elem` [KSBind, KSVar, KSLetElse] -> boundBy (take 1 [p | p <- childNodes s, isPatKind (nodeKind p)])
      KDLet -> S.fromList (map tokText (letBinderTokens s))
      KDFn -> S.fromList [tokText t | k <- take 1 (childNodes s), nodeKind k == KName, t <- childTokens k]
      _ -> S.empty
