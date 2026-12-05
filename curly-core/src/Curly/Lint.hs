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
-- [@L3 unit-call-pure@]          @pure()@, @return()@
-- [@L4 shadowing-let@]           @let x = e@ where @e@ mentions an @x@ bound earlier in the same function
-- [@L5 return-not-last@]         @return(...)@ \/ @pure(...)@ as a statement that is not the last of its block
-- [@L6 empty-parens@]            @e()()@, @Nothing()@, @3()@
-- [@L7 nullary-lambda@]          @() => e@
-- [@L8 hole-in-operator-arg@]    @_@ as an operand inside an argument: @map(_ + 1, xs)@
-- [@L9 tuple-trailing-comma@]    a trailing comma in a tuple over several lines: a tuple section
-- [@L10 js-operator@]            the operators @!=@, @!==@, @===@, and a prefix @!@ where an expression is expected
-- [@L11 tuple-param-lambda@]     (info) @(a, b) => e@ as an argument next to a list of tuples
-- [@L12 pure-block-statement@]   (info) an expression statement in the middle of a block without a bind, in a function whose result type is not an application
-- [@L13 negation-precedence@]    @-x ^ 2@, @-x \`div\` y@
-- [@L14 pun-in-trailing-block@]  @p { age }@
-- [@L15 trailing-lambda-scope@]  a trailing block that starts with a lambda and has more statements
-- [@L16 constraint-in-return-type@] @fn f\<a>(x: a): Show\<a> => String@
-- [@L17 glued-operator@]         an unknown operator that starts with @=>@, @->@, @<-@ or @=@: @x=>-x@
-- [@L18 export-doc-heading@]     @\/\/\/ * Heading@ or @\/\/\/ $chunk@: Haddock headings and named chunks have no notation
-- [@L19 export-qualified-module@] @module F@ in the export list, where @F@ names only qualified imports: it exports nothing
-- [@N1 newline-open-paren@]      a statement that starts with @(@ on a new line after something callable
-- [@N2 newline-prefix-operator@] a statement that starts with a prefix @-@, @!@ or @~@ on a new line
-- [@N6 newline-pragma@]          a line break after a pragma that modifies what follows (@UNPACK@, @SCC@, ...)
-- [@N8 newline-backtick@]        an escaped name at the start of a line, read as an infix operator
--
-- The other line break mistakes are syntax errors of the parser
-- (@syntax\/brace-on-new-line@, @syntax\/missing-comma-or-operator@,
-- @syntax\/standalone-deriving@, @syntax\/newline-before-context-keyword@).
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
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Diagnostic
import Curly.Parser
import Curly.Position
import qualified Curly.Syntax as Sx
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
  , LintRule "L3" "unit-call-pure" SevError "pure() / return() is the function itself"
  , LintRule "L4" "shadowing-let" SevError "let x = ... x ... refers to itself, not to the earlier x"
  , LintRule "L5" "return-not-last" SevWarning "return(...) in the middle of a block does not exit"
  , LintRule "L6" "empty-parens" SevWarning "empty parentheses that do nothing: e()(), Nothing(), 3()"
  , LintRule "L7" "nullary-lambda" SevWarning "() => e is e"
  , LintRule "L8" "hole-in-operator-arg" SevWarning "_ inside an argument is a typed hole, not a placeholder"
  , LintRule "L9" "tuple-trailing-comma" SevWarning "(a, b,) over several lines is a tuple section, not a tuple"
  , LintRule "L10" "js-operator" SevWarning "!=, !==, === and prefix ! are not Haskell operators"
  , LintRule "L11" "tuple-param-lambda" SevInfo "(a, b) => e takes two arguments, not one pair"
  , LintRule "L12" "pure-block-statement" SevInfo "an expression statement in a block of a pure function"
  , LintRule "L13" "negation-precedence" SevWarning "-x ^ 2 is (-x) ^ 2 in curly"
  , LintRule "L14" "pun-in-trailing-block" SevWarning "p { age } passes age to p"
  , LintRule "L15" "trailing-lambda-scope" SevWarning "a lambda in a trailing block ends at the first statement"
  , LintRule "L16" "constraint-in-return-type" SevWarning "a constraint arrow in an inline return type"
  , LintRule "L17" "glued-operator" SevWarning "x=>-x has the operator =>-, not a lambda: a space is missing"
  , LintRule "L18" "export-doc-heading" SevWarning "/// * Heading, /// $chunk: no notation for Haddock headings and chunks"
  , LintRule "L19" "export-qualified-module" SevWarning "module F in the export list exports nothing when F is a qualified import"
  , LintRule "N1" "newline-open-paren" SevWarning "( at the start of a line starts a new statement"
  , LintRule "N2" "newline-prefix-operator" SevWarning "-x, !x, ~x at the start of a line start a new statement"
  , LintRule "N6" "newline-pragma" SevWarning "a line break after UNPACK, SCC, OVERLAPPING, ... ends the statement"
  , LintRule "N8" "newline-backtick" SevWarning "an escaped name at the start of a line is an infix operator"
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
  [ "                             " ++ pad 4 (T.unpack (lrCode r)) ++ pad 27 (T.unpack (lrName r))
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
                                 | d <- parseDiagnostics parsed, diagRule d == "syntax/duplicate-let" ]
      , cxDefinedOps = S.fromList
          [ tokText t | n <- universe root, nodeKind n `elem` [KParenOp, KDFixity], t <- childTokens n
          , isSymbolKind (tokKind t) ]
      }
    findings = concatMap (localRules ctx) (universe root)
      ++ tokenRules ctx
      ++ consAsAnnotation S.empty root
      ++ exportQualifiedModule root
      ++ concatMap (shadowingLet ctx S.empty) (childNodes root)
    ignored = ignoreComments (elems (parseTokenArray parsed))
    report (Finding name sp msg) = do
      rule <- findLintRule name
      let line = posLine (spanStart sp)
      if S.member (line, lrName rule) ignored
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

-- The text of a node without the trivia around it, on one line.
nodeText :: Node -> Text
nodeText n = T.unwords (T.words (T.concat (pieces (nodeTokens n))))
  where
    pieces [] = []
    pieces [t] = [tokText t]
    pieces (t : ts) = (tokText t <> trail t) : middle ts
    middle [] = []
    middle [t] = [lead t <> tokText t]
    middle (t : ts) = tokenSource t : middle ts
    lead t = T.concat (map triviaText (tokLeading t))
    trail t = T.concat (map triviaText (tokTrailing t))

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
  KECall -> unitCallPure n ++ emptyParens n ++ tupleParamLambda n
  KETuple -> tupleTrailingComma n
  KModuleHeader -> exportDocHeading n
  KELambda -> nullaryLambda n
  KArgList -> holeInOperatorArg n
  KEOpSeq -> negationPrecedence n ++ jsOperators ctx n ++ gluedOperators ctx n ++ newlineBacktick ctx n
  KELeftSection -> jsOperators ctx n ++ gluedOperators ctx n
  KERightSection -> jsOperators ctx n ++ gluedOperators ctx n
  KEOpRef -> jsOperators ctx n
  KETrailing -> punInTrailingBlock n ++ trailingLambdaScope n
  KDFn -> constraintInReturnType n ++ pureBlockStatement n
  KEBlock -> letCallUnit n ++ returnNotLast n ++ newlineStatements n
  KModule -> newlineStatements n
  KDeclBody -> newlineStatements n
  _ -> []

-- L2: a statement @let x = ident()@.
letCallUnit :: Node -> [Finding]
letCallUnit block =
  [ Finding "let-call-unit" (spanOf call)
      ("if `" <> tokText f <> "` is an action and you want its result, write `let " <> pat <> " <- " <> nodeText call
        <> "`; `=` only gives the action itself another name")
  | d <- childNodes block, nodeKind d == KDLet
  , Just rhs <- [firstOfKind KEqRhs d]
  , (call : _) <- [exprChildren rhs]
  , Just (callee, _, []) <- [callParts call]
  , (KEVar, (f : _)) <- [(nodeKind callee, childTokens callee)]
  , let pat = maybe "x" nodeText (listToMaybe [p | p <- childNodes d, isPatKind (nodeKind p)])
  ]

-- L3: @pure()@, @return()@.
unitCallPure :: Node -> [Finding]
unitCallPure n = case callParts n of
  Just (f, _, []) | Just t <- plainVar f, tokText t `elem` ["pure", "return"] ->
    [ Finding "unit-call-pure" (spanOf n)
        ("to return unit write `" <> tokText t <> "(())`; `" <> tokText t <> "()` is just the function `" <> tokText t <> "` itself") ]
  _ -> []

-- L5: @return(...)@ / @pure(...)@ before the end of a block.
returnNotLast :: Node -> [Finding]
returnNotLast block =
  [ Finding "return-not-last" (spanOf s)
      ("`" <> tokText t <> "(...)` is not the last statement of the block: it does not exit early (`" <> tokText t
        <> "` is an ordinary function, and the statements after it run as usual)")
  | s <- drop 1 (reverse (childNodes block))
  , Just (f, _, _ : _) <- [callParts s]
  , Just t <- [plainVar f], tokText t `elem` ["pure", "return"]
  ]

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

-- L8: @_@ as an operand of an infix sequence that is an argument.
holeInOperatorArg :: Node -> [Finding]
holeInOperatorArg al =
  [ Finding "hole-in-operator-arg" (spanOf w) ("a placeholder can only be a whole argument; " <> advice sq)
  | a <- childNodes al
  , let sq = unparen a
  , nodeKind sq `elem` [KEOpSeq, KELeftSection]
  , w <- childNodes sq, nodeKind w == KEWild
  ]
  where
    unparen a = case (nodeKind a, exprChildren a) of
      (KEParen, [inner]) -> unparen inner
      _ -> a
    advice sq = case nodeChildren sq of
      [CNode w, CTok op, CNode r] | nodeKind w == KEWild, nodeKind sq == KEOpSeq ->
        let rest = tokText op <> " " <> nodeText r
        in "here write `(" <> rest <> ")` or `x => x " <> rest <> "`"
      _ -> "here write a section (e.g. `(+ 1)`) or a lambda (e.g. `x => x + 1`)"

-- L9: a tuple over several lines whose last component is left out.  With
-- a trailing comma dropped everywhere else, `(a,⏎ b,⏎)` looks like a tuple
-- and is a section.
tupleTrailingComma :: Node -> [Finding]
tupleTrailingComma n = case reverse (nodeChildren n) of
  (CTok close : CTok comma : _)
    | tokKind close == TkCloseParen, tokKind comma == TkComma
    , (open : _) <- childTokens n
    , posLine (spanStart (tokSpan open)) < posLine (spanStart (tokSpan close))
    , not (leadingGap (nodeChildren n)), not (innerGap (nodeChildren n)) ->
        [ Finding "tuple-trailing-comma" (tokSpan comma)
            "the comma before the `)` makes this a tuple section (a function that waits for the last component), not a tuple with a trailing comma: remove the comma" ]
  _ -> []
  where
    -- other components are left out as well: a section written on purpose
    leadingGap cs = case cs of
      (CTok _ : CTok c : _) -> tokKind c == TkComma
      _ -> False
    innerGap cs = or [tokKind a == TkComma && tokKind b == TkComma | (CTok a, CTok b) <- zip cs (drop 1 cs)]

-- L11: a lambda with a parenthesised list of two or more parameters, passed
-- next to an argument that is a list of tuples (a literal one, or the result
-- of a function that is known to return one).
tupleParamLambda :: Node -> [Finding]
tupleParamLambda n = case callParts n of
  Just (_, _, args) ->
    [ Finding "tuple-param-lambda" (spanOf ps)
        ("`" <> nodeText ps <> " => …` takes " <> count (length params) <> " arguments; to take apart one tuple write `(" <> nodeText ps <> ") => …`")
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
  , not (any ((`elem` [KSBind, KSRec, KDImplicit, KDCpp]) . nodeKind) (childNodes body))
    -- a syntax error cuts a statement in two
  , not (any ((== KError) . nodeKind) (childNodes body))
  , (stmt : _) <- [[s | s <- drop 1 (reverse (childNodes body)), isExprKind (nodeKind s), nodeKind s /= KError]]
  ]
  where
    bodyBlock = case [c | c <- childNodes fn, nodeKind c `elem` [KEBlock, KEqRhs]] of
      (b : _) | nodeKind b == KEBlock -> Just b
              | [e] <- exprChildren b, nodeKind e == KEBlock -> Just e
      _ -> Nothing
    -- the result of the type, behind `forall`, a context, arrows and parentheses
    applied ty = case nodeKind ty of
      KTApp -> True
      KTVar -> True
      KTRaw -> True
      KTSplice -> True
      KTQuasiQuote -> True
      KError -> True
      k | k `elem` [KTForall, KTQual, KTFun, KTParen]
        , (r : _) <- reverse [c | c <- childNodes ty, isTypeKind (nodeKind c)] -> applied r
      _ -> False

-- L19: `module F` in the export list re-exports what is in scope both as
-- `x` and as `F.x`.  When every import that goes by the name `F` is
-- qualified (which `import M as F` is), that is nothing.
exportQualifiedModule :: Node -> [Finding]
exportQualifiedModule root =
  [ Finding "export-qualified-module" (tokSpan (Sx.nameToken name))
      ("`module " <> f <> "` exports nothing: `" <> f <> "` is a qualified import (`import M as " <> f
        <> "` is one). Export the names themselves, or import the module without an alias to re-export it")
  | Just hdr <- [Sx.modHeader m], Just es <- [Sx.mhExports hdr]
  , Sx.EntityModule _ (Just name) <- es
  , let f = Sx.nameText name
        sameName = [i | i <- Sx.moduleImports m, fmap Sx.nameText (importName i) == Just f]
  , not (null sameName), all Sx.impQualified sameName
  ]
  where
    m = Sx.moduleView root
    importName i = maybe (Sx.impModule i) Just (Sx.impAs i)

-- L18: a documentation comment in the export list that starts like a
-- section heading (`*`) or names a chunk (`$name`), and a named chunk
-- anywhere.  curly writes both as ordinary `-- |` comments.
exportDocHeading :: Node -> [Finding]
exportDocHeading hdr =
  [ Finding "export-doc-heading" (triviaSpan tr)
      ("Haddock section headings (`-- * …`) and named chunks (`-- $name`) have no curly notation: this comment becomes an ordinary documentation comment, `-- |" <> T.take 20 (T.drop 3 (triviaText tr))
        <> "`; write a plain `//` comment here, or write the module in Haskell if its documentation needs sections")
  | el <- childNodes hdr, nodeKind el == KEntityList
  , t <- nodeTokens el
  , tr <- tokLeading t ++ tokTrailing t, triviaKind tr == TrDocLine
  , let body = T.stripStart (T.drop 3 (triviaText tr))
  , "*" `T.isPrefixOf` body || "$" `T.isPrefixOf` body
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
      [ ("!=", "`!=` is not a Haskell operator: write not-equal as `/=`")
      , ("!==", "`!==` is not a Haskell operator: write not-equal as `/=`")
      , ("===", "`===` is not a Haskell operator: write equality as `==`")
      ]

-- L13: a negation followed by an operator that binds tighter in Haskell 2010.
negationPrecedence :: Node -> [Finding]
negationPrecedence sq = go (nodeChildren sq)
  where
    go (CNode a : rest@(CTok op : more))
      | nodeKind a == KENeg, tokKind op == TkBacktick || tokText op `elem` ["^", "^^", "**"] =
          let operand = maybe "x" nodeText (listToMaybe (exprChildren a))
              right = case more of
                (CNode r : _) | T.length (nodeText r) <= 20 -> nodeText r
                _ -> "…"
              o = " " <> tokText op <> " "
          in Finding "negation-precedence" (spanOf a)
               ("curly's negation binds tighter than any infix operator, so this is `(-" <> operand <> ")" <> o <> right
                 <> "`, unlike Haskell 2010's `-(" <> operand <> o <> right <> ")`; add parentheses to make it explicit")
             : go rest
    go (_ : rest) = go rest
    go [] = []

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

-- L15: a trailing block whose first statement is a lambda, with more statements.
trailingLambdaScope :: Node -> [Finding]
trailingLambdaScope n = case exprChildren n of
  [_, b] | nodeKind b == KEBlock, (l : _ : _) <- childNodes b, nodeKind l == KELambda ->
    let arrow = listToMaybe [t | t <- childTokens l, tokIsSym "=>" t]
        start = spanStart (spanOf l)
        sp = maybe (spanOf l) (\t -> Span start (spanEnd (tokSpan t))) arrow
    in [ Finding "trailing-lambda-scope" sp
           "the lambda body extends only to the first statement, and the statements after it are not inside it; write `forM_(xs, x => { … })`" ]
  _ -> []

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
  , (r : _) <- [[r | r <- ["=>", "->", "<-", "="], r `T.isPrefixOf` op, r /= op]]
  ]
  where
    wellKnown = ["==", "=<<", "===", "==>", "=~", "=:=", "=.", "==.", "=>>", "=>=", "<-<", "<->"]

-- ---------------------------------------------------------------------------
-- Newline rules

-- N1, N2: in a sequence of statements, one that starts on a new line with
-- @(@ or with a prefix operator, after an automatic semicolon.  After an
-- expression statement or a bind that is always suspicious; after a
-- declaration only if the line is indented deeper than the declaration (the
-- value of a pure block is often a tuple or a negation).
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
      | tokKind t == TkVarSym, tokOcc t == OccPrefix, tokText t `elem` ["!", "~"], nodeKind n == KError =
          [ Finding "newline-prefix-operator" (tokSpan t)
              ("a `" <> tokText t <> "` at the start of a line that touches its operand begins a new statement, not a binary operator continuing the previous line: leave a space after the operator (`"
                <> tokText t <> " b`), or put it at the end of the previous line") ]
      | otherwise = []
    suspicious p t
      | isExprKind (nodeKind p) && nodeKind p /= KError = True
      | nodeKind p == KSBind = True
      | isDeclStmtKind (nodeKind p) = posCol (spanStart (tokSpan t)) > startCol p
      | otherwise = False

-- N8: an escaped name at the start of a line continues the line before.
newlineBacktick :: Ctx -> Node -> [Finding]
newlineBacktick ctx sq =
  [ Finding "newline-backtick" (tokSpan t)
      ("at the start of a line, " <> tokText t <> " is read as an infix operator that continues the previous line; write a statement starting with an escaped name as `(" <> tokText t
        <> ")(…)`, or end the previous line with `;`")
  | t <- childTokens sq, tokKind t == TkBacktick, tokFirstOnLine t
  , backtickBody t `elem` hardKeywords || calledTight t
  ]
  where
    calledTight t = case tokenAt ctx (tokIndex t + 1) of
      Just next -> tokKind next == TkOpenParen && not (tokWsBefore next)
      Nothing -> False

tokenAt :: Ctx -> Int -> Maybe Token
tokenAt ctx i
  | i >= lo && i <= hi = Just (cxTokens ctx ! i)
  | otherwise = Nothing
  where (lo, hi) = bounds (cxTokens ctx)

-- Rules that look at the token stream: N6 and the prefix @!@ of L10.
tokenRules :: Ctx -> [Finding]
tokenRules ctx = concatMap one (elems (cxTokens ctx))
  where
    next t = tokenAt ctx (tokIndex t + 1)
    prev t = tokenAt ctx (tokIndex t - 1)
    isAuto = maybe False (\s -> tokKind s == TkSemi && tokAuto s)
    one t
      | tokKind t == TkPragma, pragmaName t `elem` modifierPragmas, isAuto (next t) =
          [ Finding "newline-pragma" (tokSpan t)
              ("`" <> pragmaName t <> "` pragma applies to what follows it and must be on the same line as that (a line break after the pragma ends the statement here)") ]
      | tokKind t == TkVarSym, tokText t == "!", tokOcc t == OccPrefix
      , S.member (posOffset (spanStart (tokSpan t))) (cxExpected ctx), not (isAuto (prev t)) =
          [ Finding "js-operator" (tokSpan t) "`!x` is not logical negation: write `not(x)`" ]
      | otherwise = []

modifierPragmas :: [Text]
modifierPragmas =
  ["UNPACK", "NOUNPACK", "SCC", "CORE", "GENERATED", "OVERLAPPING", "OVERLAPPABLE", "OVERLAPS", "INCOHERENT", "SOURCE"]

-- ---------------------------------------------------------------------------
-- L1: cons written as a pattern signature

-- The set holds the type variables bound explicitly by the enclosing
-- declarations: the binder list of an inline-annotated @fn@, the @forall@ of
-- the separate signature of the enclosing binding, the variables of a class
-- or instance head.
consAsAnnotation :: S.Set Text -> Node -> [Finding]
consAsAnnotation env n = here ++ concat [consAsAnnotation (envFor c) c | c <- childNodes n]
  where
    here = case (nodeKind n, childNodes n) of
      (KPSig, [_, ty])
        | nodeKind ty == KTVar, [v] <- childTokens ty, tokKind v == TkVarId, not (S.member (tokText v) env) ->
            [ Finding "cons-as-annotation" (maybe (spanOf n) tokSpan (listToMaybe [t | t <- childTokens n, tokIsSym ":" t]))
                "write list cons as `::`: `(x :: xs)`; `(x : xs)` means \"`x` has type `xs`\" and matches anything" ]
      _ -> []
    -- the forall-bound variables of the signatures among the children, by name
    sigVars = M.fromListWith S.union
      [ (tokText nm, forallVars ty)
      | s <- childNodes n, nodeKind s == KDSig
      , ty <- take 1 [c | c <- childNodes s, isTypeKind (nodeKind c)]
      , k <- childNodes s, nodeKind k `elem` [KName, KParenOp], nm <- childTokens k ]
    fromSigs ts = S.unions [M.findWithDefault S.empty (bare t) sigVars | t <- ts]
    bare t = if tokKind t == TkBacktick then backtickBody t else tokText t
    envFor c = case nodeKind c of
      KDFn -> S.unions
        [ env
        , S.fromList [tokText t | g <- childNodes c, nodeKind g == KGenerics, t <- nodeTokens g, tokKind t == TkVarId]
        , fromSigs (concat [childTokens k | k <- take 1 (childNodes c), nodeKind k `elem` [KName, KParenOp]]) ]
      KDLet -> env `S.union` fromSigs (concatMap patBinders (take 1 [p | p <- childNodes c, isPatKind (nodeKind p)]))
      k | k `elem` [KDClass, KDInstance] -> env `S.union` S.fromList
            [ tokText t | h <- childNodes c, isTypeKind (nodeKind h) || nodeKind h == KContext
            , v <- universe h, nodeKind v == KTVar, t <- childTokens v ]
      _ -> env
    forallVars ty
      | nodeKind ty == KTForall =
          let parts = childNodes ty
              binders = take (length parts - 1) parts
          in S.fromList [tokText t | b <- binders, v <- universe b, nodeKind v == KTVar, t <- childTokens v]
      | otherwise = S.empty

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
      KClause -> descend (sc `S.union` boundBy [c | c <- childNodes n, nodeKind c == KPatList] `S.union` qualBinders n) n
      KEListComp -> descend (sc `S.union` qualBinders n) n
      KEBlock -> block sc (childNodes n)
      _ -> descend sc n
    descend sc n = concatMap (go sc) (childNodes n)
    block _ [] = []
    block sc (s : rest) = go sc s ++ block (sc `S.union` stmtBinders s) rest
    stmtBinders s = case nodeKind s of
      KSBind -> boundBy (take 1 [p | p <- childNodes s, isPatKind (nodeKind p)])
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
      , rhs <- childNodes d, nodeKind rhs `elem` [KEqRhs, KGuardRhs]
      , use <- freeUses wanted rhs
      ]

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
  [ p | g <- childNodes n, nodeKind g `elem` [KGuardAlt, KGuardRhs, KQuals]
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
      KClause -> inside (boundBy [c | c <- childNodes n, nodeKind c == KPatList] `S.union` qualBinders n)
      KEListComp -> inside (qualBinders n)
      KEMultiIf -> inside (qualBinders n)
      KDFn -> inside (boundBy [c | c <- childNodes n, nodeKind c == KParamList] `S.union` declared n)
      KDLet -> inside (declared n `S.union` qualBinders n)
      KEBlock -> inside (S.unions (map declared (childNodes n)))
      KDeclBody -> inside (S.unions (map declared (childNodes n)))
      k | isPatKind k, k /= KError, k /= KPView -> []
        | isTypeKind k, k /= KError -> []
        | otherwise -> inside S.empty
  where
    inside bound = concatMap (freeUses (wanted `S.difference` bound)) (childNodes n)
    declared s = case nodeKind s of
      KSBind -> boundBy (take 1 [p | p <- childNodes s, isPatKind (nodeKind p)])
      KDLet -> S.fromList (map tokText (letBinderTokens s))
      KDFn -> S.fromList [tokText t | k <- take 1 (childNodes s), nodeKind k == KName, t <- childTokens k]
      _ -> S.empty
