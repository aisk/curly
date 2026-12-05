-- |
-- Module      : Curly.Parser
-- Description : Recursive descent parser producing the lossless tree
--
-- The grammar of curly on the token stream of "Curly.Lexer"
-- (semicolons inserted, brackets matched, @(@ marked).  There is no
-- backtracking; lookahead is at most four tokens.
--
-- Scope: module header, imports and
-- exports; @let@, @fn@, signatures, @where@, fixity declarations;
-- the expression, pattern and type grammars (without Template
-- Haskell, quasi-quotes, implicit parameters and labels); @data@ (plain,
-- record, shorthand, strict fields, deriving), @newtype@, @type@ synonyms,
-- GADT-style declarations, kind signatures, type and data families and
-- their instances, role annotations; @class@ (functional dependencies,
-- associated types, default signatures) and @instance@, standalone deriving;
-- pattern synonyms; @foreign@ and @default@ declarations; declaration
-- pragmas, with the content of @SPECIALIZE@, @RULES@, @ANN@ and @COMPLETE@,
-- and raw blocks; and the constructs of the extensions that change the
-- lexing (Template Haskell, quasi-quotes, implicit parameters, labels,
-- unboxed tuples and sums, linear arrows, preprocessor directives), each
-- only when its extension is on: without it the construct is reported with
-- @syntax/extension-off@.
--
-- Syntax errors never stop the parser: it reports, skips to the
-- next statement boundary or closing bracket, and continues, so one run
-- reports several errors and the tree always covers the whole input.
--
-- The post-parse checks (placeholder with trailing block, constructor
-- as spread source, shape of declaration heads, constructor-named @fn@,
-- all-or-nothing inline annotations, the body of a declaration with a kind
-- signature, the single constructor of a @newtype@) and the duplicate @let@ check
-- are done here as well.  Mistakes the parser can name (a habit from Haskell
-- or JavaScript that is not curly) get a message of their own under a
-- @syntax/...@ rule identifier.
module Curly.Parser
  ( ParseResult (..)
  , parseModule
  , parseModuleWith
  , parseTokens
  , patBinders
  ) where

import Control.Monad (unless, void, when)
import Data.Array (Array, elems)
import Data.Char (isAlpha, isUpper, toUpper)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Diagnostic
import Curly.Lexer
import Curly.Parser.Monad
import Curly.Position
import Curly.Pragma (extensionSwitches)
import Curly.Token

data ParseResult = ParseResult
  { parseTree        :: Node             -- ^ root, kind 'KModule'; lossless
  , parseTokenArray  :: Array Int Token
  , parseDiagnostics :: [Diagnostic]     -- ^ lexer and parser diagnostics in source order
  , parseExtensions  :: S.Set Text       -- ^ the extensions on in the file: given from outside and by its header
  }

-- | Lex and parse a source file.
parseModule :: Text -> ParseResult
parseModule = parseModuleWith []

-- | Lex and parse a source file with extensions given from outside (the
-- @-X@ options of the command line), written as in a @LANGUAGE@ pragma.
parseModuleWith :: [Text] -> Text -> ParseResult
parseModuleWith exts = parseTokens . lexSourceWith exts

-- | Parse an already lexed file.
parseTokens :: LexResult -> ParseResult
parseTokens lx =
  let toks = lexTokens lx
      ((), children, diags) = runP (lexExtensions lx) toks pModule
      eof = [CTok t | t <- elems toks, tokKind t == TkEOF]
      root = Node KModule (children ++ eof)
  in ParseResult
       { parseTree = root
       , parseTokenArray = toks
       , parseDiagnostics = sortDiagnostics (lexDiagnostics lx ++ diags ++ duplicateLets root)
       , parseExtensions = lexExtensions lx
       }

-- ---------------------------------------------------------------------------
-- Token predicates

isK :: TokenKind -> Token -> Bool
isK = tokIs

isSym :: Text -> Token -> Bool
isSym = tokIsSym

isKw :: Text -> Token -> Bool
isKw = tokIsKw

-- A contextual keyword: an identifier with this spelling.
isCtxKw :: Text -> Token -> Bool
isCtxKw s t = tokKind t == TkVarId && tokText t == s

isPrefixSym, isTightSym :: Text -> Token -> Bool
isPrefixSym s t = isSym s t && tokOcc t == OccPrefix
isTightSym s t = isSym s t && tokOcc t == OccTight

isVName, isQVName, isCon, isLiteral :: Token -> Bool
isVName t = tokKind t `elem` [TkVarId, TkBacktick]
isQVName t = tokKind t `elem` [TkVarId, TkQVarId, TkBacktick]
isCon t = tokKind t `elem` [TkConId, TkQConId]
isLiteral t = isLiteralKind (tokKind t)

-- An operator in an expression.  Prefix occurrences of the
-- sensitive symbols are not binary operators.
isOpTok :: Token -> Bool
isOpTok t = case tokKind t of
  TkVarSym -> not (tokOcc t == OccPrefix && tokText t `elem` ["-", "!", "~", "."])
  TkConSym -> True
  TkQVarSym -> True
  TkQConSym -> True
  TkBacktick -> True
  _ -> False

-- A constructor operator.
isConOp :: Token -> Bool
isConOp t = tokKind t `elem` [TkConSym, TkQConSym, TkBacktick]

-- An operator in a type, without the tick forms.
isTySym :: Token -> Bool
isTySym t = tokKind t `elem` [TkVarSym, TkConSym, TkQVarSym, TkQConSym]

-- Tokens that can only be the start of an operand (used to detect juxtaposition).
startsOperand :: Token -> Bool
startsOperand t = case tokKind t of
  TkVarId -> True; TkConId -> True; TkQVarId -> True; TkQConId -> True; TkUnderscore -> True
  TkInteger -> True; TkFloat -> True; TkChar -> True; TkString -> True
  TkOpenBracket -> True; TkRawHs -> True; TkTick -> True; TkQDo -> True
  TkLabel -> True; TkImplicitParam -> True; TkQuasiQuote -> True; TkSplice -> True
  TkThOpen -> True; TkOpenUnboxed -> True
  TkKeyword -> tokText t `elem` ["if", "match", "fn", "mdo"]
  _ -> False

describe :: Token -> Text
describe t = case tokKind t of
  TkEOF -> "end of file"
  TkSemi | tokAuto t -> "line break (the statement ends here)"
  TkKeyword -> "keyword `" <> tokText t <> "`"
  _ -> "`" <> T.take 40 (tokText t) <> "`"

filePragmas, exprPragmas :: [Text]
filePragmas = ["LANGUAGE", "OPTIONS_GHC", "OPTIONS_HADDOCK", "OPTIONS"]
exprPragmas = ["SCC", "CORE", "GENERATED"]

-- ---------------------------------------------------------------------------
-- Generic error helpers

-- | Report the current token as unexpected, with a targeted message where the
-- situation is recognisable.
unexpected :: Text -> P ()
unexpected what = do
  t <- cur
  l <- getLast
  let glued = [r | tokKind t `elem` [TkVarSym, TkConSym], r <- ["=>", "->", "<-", "="], r `T.isPrefixOf` tokText t]
  case () of
    _ | isKw "else" t -> syntaxError "syntax/else-without-if"
          "this `else` has no matching `if`: `when(c) { … }` takes no `else`; for two branches write `if (c) { … } else { … }`"
      | l == LExpr, isSym "->" t -> syntaxError "syntax/thin-arrow-lambda"
          "a lambda uses `=>`: `x => e`; `->` is only for `match` alternatives and function types"
      | l == LExpr, isSym ":" t -> syntaxError "syntax/annotation-needs-parens"
          "a type annotation on an expression needs parentheses: `(e : T)`"
      | l == LExpr, isSym "=>" t -> syntaxError "syntax/lambda-params"
          "the left side of `=>` must be lambda parameters: `x => e` or `(x, y) => e`"
      | (r : _) <- glued -> syntaxError "syntax/glued-operator"
          ("`" <> tokText t <> "` is read as a single operator; is a space missing after `" <> r <> "`?")
      | otherwise -> syntaxError "syntax/unexpected-token"
          ("unexpected " <> describe t <> "; expected " <> what)

expectSym :: Text -> P Bool
expectSym s = do
  t <- cur
  if isSym s t then bump >> pure True else unexpected ("`" <> s <> "`") >> pure False

leftoverIn :: Text -> P ()
leftoverIn closer = unexpected ("`,` or `" <> closer <> "`")

-- ---------------------------------------------------------------------------
-- Module level

data TopState = TopState
  { tsSeenDecl :: !Bool            -- a non-import, non-raw declaration has been seen
  , tsPrev     :: !(Maybe NodeKind)
  }

pModule :: P ()
pModule = do
  headerPragmas
  t <- cur
  when (isKw "module" t) pModuleHeader
  let start = if isKw "module" t then Just KModuleHeader else Nothing
  void (pSeqWith (unexpected "`;` or a line break") pTopItem (TopState False start))
  -- a stray closer or anything else the sequence could not place
  rest <- atLimit
  unless rest skipToSync

-- The file header: pragmas, and under CPP the directive lines among them.
-- In front of a module header every directive belongs to the file header.
-- Without one, the header ends after its last pragma and the directives
-- that close the conditionals still open there; a directive further down
-- stands between the declarations of the module body.
headerPragmas :: P ()
headerPragmas = do
  toks <- lookahead
  let isFilePragma x = isK TkPragma x && pragmaName x `elem` filePragmas
      -- in front of a module header every pragma is one of the file, whatever its name
      anyRun = takeWhile (\x -> isK TkSemi x || isK TkCppDirective x || isK TkPragma x) toks
      beforeModule = any (isKw "module") (take 1 (drop (length anyRun) toks))
      run | beforeModule = anyRun
          | otherwise = takeWhile (\x -> isK TkSemi x || isK TkCppDirective x || isFilePragma x) toks
      uptoPragma = length run - length (takeWhile (not . isFilePragma) (reverse run))
      depthThere = sum (map cppDepth (take uptoPragma run)) :: Int
      closing d xs = case xs of
        (x : more) | d > 0 -> 1 + closing (d + cppDepth x) more
        _ -> 0 :: Int
      count | beforeModule = length run
            | uptoPragma == 0 = 0
            | otherwise = uptoPragma + closing depthThere (drop uptoPragma run)
  mapM_ (const one) [1 .. count]
  where
    one = do
      t <- cur
      case tokKind t of
        TkSemi -> bump
        TkPragma -> checkHeaderExtensions t >> bumpAs KFilePragma
        _ -> bumpAs KFilePragma
    cppDepth x
      | not (isK TkCppDirective x) = 0
      | cppWord x `elem` ["if", "ifdef", "ifndef"] = 1
      | cppWord x == "endif" = -1
      | otherwise = 0
    cppWord = T.takeWhile isAlpha . T.dropWhile (\c -> c == ' ' || c == '\t') . T.drop 1 . tokText

-- Switching LexicalNegation off is always an error; every other extension
-- of a header pragma is GHC's business (the lexer has read the ones that
-- change curly's lexing).
checkHeaderExtensions :: Token -> P ()
checkHeaderExtensions t = mapM_ check (extensionSwitches (tokText t))
  where
    check (e, on)
      | e == "LexicalNegation", not on = softError "syntax/no-lexical-negation" (tokSpan t)
          "curly's negation semantics are defined by `LexicalNegation`, which is unconditionally on in every file; `NoLexicalNegation` is not allowed"
      | otherwise = pure ()

thQuotesOn :: P Bool
thQuotesOn = (||) <$> extOn "TemplateHaskell" <*> extOn "TemplateHaskellQuotes"

-- The message for a construct whose extension is off.
extensionOff :: Text -> Text -> P ()
extensionOff what ext = syntaxError "syntax/extension-off"
  (what <> " needs the `" <> ext <> "` extension: switch it on with `{-# LANGUAGE " <> ext <> " #-}` in the file header or with `-X " <> ext <> "`")

pModuleHeader :: P ()
pModuleHeader = node KModuleHeader $ do
  bump
  pModId
  t <- cur
  when (isK TkPragma t) bump
  t' <- cur
  when (isK TkOpenParen t') pEntityList
  w <- cur
  when (isKw "where" w) $ do
    softError "syntax/module-where" (tokSpan w)
      "the module header has no `where`: the rest of the file is the module body"
    node KError bump

pModId :: P ()
pModId = do
  t <- cur
  t1 <- peek 1
  if isCon t then bumpAs KName
  else if isK TkSemi t && tokAuto t && isCon t1
    then do
      -- a context keyword does not continue the previous line; the name on the next line is still read as the module name
      softError "syntax/newline-before-context-keyword" (tokSpan t)
        "no line break allowed here: the module name must be on the same line as the preceding keyword"
      bump
      bumpAs KName
    else unexpected "a module name"

pEntityList :: P ()
pEntityList = node KEntityList $ group (leftoverIn ")") (commaList (isK TkCloseParen) pEntity)

-- @list(x) ::= [x {',' x} [',']]@ up to a closer.
commaList :: (Token -> Bool) -> P () -> P ()
commaList isEnd item = loop
  where
    loop = do
      t <- cur
      end <- atLimit
      unless (end || isEnd t) $ do
        item
        t' <- cur
        -- without a comma the list ends here; the group reports what is left
        when (isK TkComma t') (bump >> loop)

pEntity :: P ()
pEntity = do
  t <- cur
  if isKw "module" t then node KEntityModule (bump >> pModId)
  else node KEntity $ do
    when (isKw "type" t || isKw "data" t || isKw "pattern" t) bump
    ok <- pEntityName
    t' <- cur
    when (ok && isK TkOpenParen t') $ node KSubList $ group (leftoverIn ")") $
      commaList (isK TkCloseParen) $ do
        d <- cur
        if isSym ".." d then bump else void pEntityName

-- A name in an import or export list: identifier, constructor, backtick escape or @( op )@.
pEntityName :: P Bool
pEntityName = do
  t <- cur
  case tokKind t of
    k | k `elem` [TkVarId, TkQVarId, TkConId, TkQConId, TkBacktick] -> bumpAs KName >> pure True
    TkOpenParen -> pParenOp >> pure True
    _ -> unexpected "a name" >> pure False

-- @( op )@ as a name.
pParenOp :: P ()
pParenOp = node KParenOp $ group (unexpected "`)`") $ do
  t <- cur
  if isOpTok t || isK TkVarSym t || isSym "~" t then bump else unexpected "an operator"

pImport :: P ()
pImport = node KImport $ do
  bump
  opt (isK TkPragma)
  opt (isCtxKw "safe")
  qual <- isCtxKw "qualified" <$> cur
  opt (isCtxKw "qualified")
  opt (isK TkString)
  pModId
  q <- cur
  when (isCtxKw "qualified" q) $ syntaxError "syntax/import-qualified-post"
    "`qualified` comes before the module name: `import M as N`, `import qualified M` or `import qualified M as N (…)` (the `import M qualified` order of `ImportQualifiedPost` is not available)"
  t <- cur
  when (isCtxKw "as" t) (bump >> pModId)
  -- `import M as N` is a qualified import.  With a list it would read as one
  -- to some and as Haskell's unqualified import to others, so it is refused.
  h <- cur
  let restricted = isCtxKw "hiding" h || isK TkOpenParen h && not (tokFirstOnLine h)
  when (isCtxKw "as" t && not qual && restricted) $ softError "syntax/import-alias-list" (tokSpan h)
    "`import M as N` is a qualified import and takes no list: write `import qualified M as N (…)` for a qualified import with a list (Haskell's unqualified `import M as N (…)` is written as a raw block)"
  opt (isCtxKw "hiding")
  t' <- cur
  when (isK TkOpenParen t' && not (tokFirstOnLine t')) pEntityList
  where opt p = cur >>= \t -> when (p t) bump

pTopItem :: TopState -> P TopState
pTopItem st = do
  t <- cur
  t1 <- peek 1
  t3 <- peek 3
  let afterImport = tsPrev st == Just KImport
      decl k = pure st { tsSeenDecl = True, tsPrev = Just k }
      -- `(<+>) : T` and `(<+>), (<->) : T`: the signature of an operator, not a list of entities
      operatorSig = isSym ":" t3 || isK TkComma t3
  case tokKind t of
    TkKeyword
      | isKw "import" t -> do
          when (tsSeenDecl st) $ softError "syntax/import-after-declaration" (tokSpan t)
            "`import` must come before all declarations (raw blocks excepted)"
          pImport
          pure st { tsPrev = Just KImport }
      | isKw "module" t -> do
          syntaxError "syntax/misplaced-module-header" "the module header `module M (…)` may only appear at the start of the file (after the file-header pragmas)"
          pure st
      | isKw "data" t -> pData >> decl KDData
      | isKw "newtype" t -> pNewtype >> decl KDNewtype
      | isKw "type" t -> pTypeDecl >> decl KDTypeAlias
      | isKw "class" t -> pClass >> decl KDClass
      | isKw "instance" t -> pInstance >> decl KDInstance
      | isKw "pattern" t -> pPattern >> decl KDPatSyn
      | isKw "foreign" t -> pForeign >> decl KDForeign
      | isKw "default" t -> pDefault >> decl KDDefault
      | isKw "deriving" t -> do
          syntaxError "syntax/standalone-deriving" "standalone deriving is written `instance deriving …` (a line starting with `deriving` continues the previous declaration)"
          pure st
    TkRawHs -> bumpAs KDRaw >> pure st { tsPrev = Just KDRaw }
    TkSplice -> node KDSplice (pSplice KESplice) >> decl KDSplice
    TkQuasiQuote -> node KDSplice (bumpAs KEQuasiQuote) >> decl KDSplice
    TkOpenParen | afterImport, tokFirstOnLine t, not operatorSig -> do
      syntaxError "syntax/newline-before-context-keyword"
        "the `(` of an import list cannot start a new line: put it on the same line as `import M`"
      pure st
    TkOpenParen | tsPrev st == Just KModuleHeader, tokFirstOnLine t, not operatorSig -> do
      syntaxError "syntax/newline-before-context-keyword"
        "the `(` of an export list cannot start a new line: put it on the same line as `module M`"
      pure st
    TkVarId | tokFirstOnLine t, afterImport, tokText t `elem` ["as", "hiding"], isCon t1 || isK TkOpenParen t1 -> do
      syntaxError "syntax/newline-before-context-keyword"
        ("`" <> tokText t <> "` cannot be preceded by a line break: put it on the same line as `import M`")
      pure st
    TkVarId | tokText t == "via", tsPrev st `elem` [Just KDData, Just KDNewtype] -> do
      syntaxError "syntax/newline-before-context-keyword" "no line break allowed before `via`: put it on the same line as `deriving (…)`"
      pure st
    TkOpenBrace | tokFirstOnLine t -> do
      syntaxError "syntax/brace-on-new-line"
        "`{` cannot start a new line: the `{` of a function, class or instance body must be on the same line as what precedes it"
      pure st
    _ -> do
      handled <- pCommonDecl
      if handled then decl KDSig else do
        topLevelGarbage
        pure st

-- Something at declaration level that is not a declaration.
topLevelGarbage :: P ()
topLevelGarbage = do
  t <- cur
  ahead <- lookahead
  let untilSemi = takeWhile (not . isK TkSemi) ahead
      hasEq = any (isSym "=") untilSemi
  th <- extOn "TemplateHaskell"
  case () of
    _ | isPrefixSym "$" t || isPrefixSym "$$" t -> extensionOff "a splice (`$name`, `$(…)`)" "TemplateHaskell"
      | th, isQVName t, not hasEq -> syntaxError "syntax/bare-splice"
          "a declaration splice at the top level is written with its `$`: `$(makeLenses(''T))`; a bare expression is not a declaration in curly"
      | isQVName t, hasEq, (op : _) <- drop 1 untilSemi, isDefinedOp op -> infixDefinition op
      | isQVName t && hasEq -> syntaxError "syntax/missing-let"
          "a definition must be introduced by a keyword: write a value as `let x = …` and a function as `fn f(x) = …`"
      | isKw "let" t || isKw "fn" t -> pure ()
      | otherwise -> syntaxError "syntax/expected-declaration"
          ("expected a declaration (`let`, `fn`, a signature, `data`, `class`, `instance`, …), found " <> describe t)

-- ---------------------------------------------------------------------------
-- Declarations shared by all declaration contexts

-- | @sig | letdecl | fndecl | fixity | pragma | rawhs@.  Returns False (and
-- consumes nothing) if the current token starts none of them.
pCommonDecl :: P Bool
pCommonDecl = do
  t <- cur
  t1 <- peek 1
  t3 <- peek 3
  case tokKind t of
    TkKeyword
      | isKw "let" t -> pLet False >> pure True
      | isKw "fn" t -> pFn >> pure True
      | tokText t `elem` ["infix", "infixl", "infixr"] -> pFixity >> pure True
    TkPragma -> bumpAs KDPragma >> pure True
    TkPragmaOpen -> pContentPragma >> pure True
    TkRawHs -> bumpAs KDRaw >> pure True
    _ | isVName t, isSym ":" t1 || isK TkComma t1 -> pSig >> pure True
      | isK TkOpenParen t, isSym ":" t3 || isK TkComma t3 -> pSig >> pure True
      | otherwise -> pure False

pSig :: P ()
pSig = node KDSig $ do
  names
  ok <- expectSym ":"
  when ok pType
  where
    names = do
      pBinderName
      t <- cur
      when (isK TkComma t) (bump >> names)

-- @name ::= vname | '(' op ')'@
pBinderName :: P ()
pBinderName = do
  t <- cur
  if isVName t then bumpAs KName
  else if isK TkOpenParen t then pParenOp
  else unexpected "a name"

pFixity :: P ()
pFixity = node KDFixity $ do
  bump
  t <- cur
  when (isK TkInteger t) bump
  ops
  where
    ops = do
      t <- cur
      if isSymbolKind (tokKind t) && not (isSym "=" t) || isK TkBacktick t
        then do
          bump
          t' <- cur
          when (isK TkComma t') (bump >> ops)
        else unexpected "an operator"

-- ---------------------------------------------------------------------------
-- Pragmas with content

-- | A declaration pragma whose content is written in curly notation; the
-- cursor is on its opening token.
--
-- > {-# SPECIALIZE [INLINE | NOINLINE] [phase] name : type {, type} #-}
-- > {-# SPECIALIZE instance type #-}
-- > {-# RULES seq(rule) #-}
-- > {-# ANN (name | type Con | module) expr #-}
-- > {-# COMPLETE con {, con} [: Con] #-}
pContentPragma :: P ()
pContentPragma = node KDPragma $ do
  open <- cur
  group (unexpected "`#-}`") $ case pragmaName open of
    "RULES" -> void (pSeqWith (unexpected "`;`, a line break or `#-}`") (\() -> pRule) ())
    "ANN" -> pAnn
    "COMPLETE" -> pComplete
    _ -> pSpecialize

-- `::` where the annotation colon of a pragma belongs: Haskell notation.
pragmaColon :: P Bool
pragmaColon = do
  t <- cur
  if isK TkConSym t && tokText t == "::"
    then do
      syntaxError "syntax/pragma-double-colon"
        "the content of this pragma is written in curly notation: the type follows a single `:`, as in `{-# SPECIALIZE f : Map<Int, a> -> a #-}`"
      pure False
    else expectSym ":"

-- An activation phase: @[2]@ or @[~2]@.
pPhase :: P ()
pPhase = do
  t <- cur
  when (isK TkOpenBracket t) $ group (unexpected "`]`") $ do
    a <- cur
    when (isSym "~" a) bump
    n <- cur
    if isK TkInteger n then bump else unexpected "a phase number"

pSpecialize :: P ()
pSpecialize = do
  t <- cur
  t1 <- peek 1
  when (tokKind t `elem` [TkConId, TkVarId] && T.map toUpper (tokText t) `elem` ["INLINE", "NOINLINE"]
        && not (isSym ":" t1 || isK TkComma t1)) bump
  pPhase
  i <- cur
  if isKw "instance" i then bump >> pType else do
    pBinderName
    ok <- pragmaColon
    when ok types
  where
    types = do
      pType
      c <- cur
      when (isK TkComma c) (bump >> types)

pAnn :: P ()
pAnn = do
  t <- cur
  t1 <- peek 1
  case () of
    _ | isKw "module" t -> bump >> pExpr
      | isKw "type" t -> do
          bump
          if isK TkConId t1 then bumpAs KName >> pExpr else unexpected "a type name"
      | isVName t || isK TkConId t -> bumpAs KName >> pExpr
      | isK TkOpenParen t -> pParenOp >> pExpr
      | otherwise -> unexpected "the name the annotation belongs to, `type Name` or `module`"

pComplete :: P ()
pComplete = do
  names
  t <- cur
  end <- atLimit
  unless end $ do
    ok <- if isK TkConSym t || isSym ":" t then pragmaColon else pure False
    c <- cur
    when ok (if isCon c then bumpAs KTCon else unexpected "a type constructor")
  where
    names = do
      t <- cur
      case () of
        _ | isCon t -> bumpAs KName
          | isK TkOpenParen t -> pParenOp
          | otherwise -> unexpected "a constructor or pattern synonym name"
      p <- inPanic
      c <- cur
      when (isK TkComma c && not p) (bump >> names)

-- @rule ::= STRING [phase] {'forall' {binder} '.'} expr '=' expr@
pRule :: P ()
pRule = node KRule $ do
  t <- cur
  if not (isK TkString t) then unexpected "the name of a rule (a string literal)" else do
    bump
    lineBreak
    pPhase
    lineBreak
    foralls
    pExpr
    ok <- expectSym "="
    when ok pExpr
  where
    -- the name and the phase may stand on a line of their own
    lineBreak = do
      t <- cur
      when (isK TkSemi t && tokAuto t) bump
    foralls = do
      t <- cur
      when (isKw "forall" t) $ do
        bump
        binders
        ok <- expectSym "."
        when ok foralls
    binders = do
      t <- cur
      case tokKind t of
        k | k `elem` [TkVarId, TkBacktick] -> bumpAs KName >> binders
        TkOpenParen -> do
          node KRuleBinder $ group (unexpected "`)`") $ do
            v <- cur
            if isVName v then bumpAs KName else unexpected "a variable"
            ok <- pragmaColon
            when ok pType
          binders
        _ -> pure ()

-- | @let pat [: type] ...@.  In a block (@inBlock@) the continuation may be
-- @<-@ (a bind statement); returns True in that case.
pLet :: Bool -> P Bool
pLet inBlock = do
  m <- mark
  bump
  t <- cur
  if isK TkImplicitParam t
    then do
      if inBlock
        then do
          bump
          ok <- expectSym "="
          when ok pExpr
          wrapFrom m KDImplicit
        else do
          syntaxError "syntax/implicit-param-binding"
            "an implicit parameter is bound in a block, for the statements that follow it: `{ let ?x = e; body }`"
          wrapFrom m KDLet
      pure False
  else if isPrefixSym "?" t || isSym "?" t
    then do
      extensionOff "an implicit-parameter binding (`let ?x = e`)" "ImplicitParams"
      wrapFrom m KDLet
      pure False
  else if isPrefixSym "%" t
    then do
      syntaxError "syntax/linear-let"
        "a multiplicity on a `let` binding (`let %1 x = e` under `LinearTypes`) has no curly notation: write the enclosing expression in a raw block `[hs| … |]`"
      wrapFrom m KDLet
      pure False
    else do
      pPat
      pOptTypeAnn
      t' <- cur
      case () of
        _ | isSym "<-" t' ->
              if inBlock
                then bump >> pExpr >> wrapFrom m KSBind >> pure True
                else do
                  syntaxError "syntax/bind-outside-block" "`let p <- e` may only appear in a block `{ … }`; a definition here uses `=`"
                  wrapFrom m KDLet
                  pure False
          | isSym "=" t' || isSym "|" t' -> pRhs >> wrapFrom m KDLet >> pure False
          | otherwise -> do
              unexpected (if inBlock then "`=` or `<-`" else "`=`")
              wrapFrom m KDLet
              pure False

pOptTypeAnn :: P ()
pOptTypeAnn = do
  t <- cur
  when (isSym ":" t) $ node KTypeAnn (bump >> pType)

-- @rhs ::= '=' expr [wherec] | guardrhs {guardrhs} [wherec]@
pRhs :: P ()
pRhs = do
  t <- cur
  if isSym "=" t then node KEqRhs (bump >> pExpr) else guards
  pOptWhere
  where
    guards = do
      t <- cur
      when (isSym "|" t) $ do
        node KGuardRhs (bump >> pQuals >> expectSym "=" >>= \ok -> when ok pExpr)
        guards

pOptWhere :: P ()
pOptWhere = do
  t <- cur
  when (isKw "where" t) $ node KWhereClause $ do
    bump
    t' <- cur
    if isK TkOpenBrace t' then pDeclBody pWhereDecl
    else unexpected "`{` (a declaration group is written `where { … }`)"

pDeclBody :: P () -> P ()
pDeclBody item = node KDeclBody $ group (unexpected "`;`, a line break or `}`") $
  pSeqWith (unexpected "`;` or a line break") (\() -> item) ()

pWhereDecl :: P ()
pWhereDecl = do
  handled <- pCommonDecl
  unless handled $ do
    t <- cur
    ahead <- lookahead
    if isQVName t && any (isSym "=") (takeWhile (not . isK TkSemi) ahead)
      then case drop 1 ahead of
        (op : _) | isDefinedOp op -> infixDefinition op
        _ -> syntaxError "syntax/missing-let" "a definition must be introduced by a keyword: write a value as `let x = …` and a function as `fn f(x) = …`"
      else syntaxError "syntax/expected-declaration"
             ("expected a declaration (`let`, `fn`, a signature, fixity, pragma), found " <> describe t)

-- @fndecl ::= 'fn' fname [generics] '(' list(param) ')' [':' type ['where' ctxlist]] fnrhs@
pFn :: P ()
pFn = pFnNamed False

-- | With @builder@, the function is the builder of a pattern synonym: its
-- name is a constructor name.
pFnNamed :: Bool -> P ()
pFnNamed builder = do
  node KDFn $ do
    bump
    t <- cur
    case () of
      _ | isVName t -> bumpAs KName
        | isK TkConId t -> do
            unless builder $ softError "syntax/fn-constructor-name" (tokSpan t)
              "the name after `fn` must start with a lower-case letter; upper-case names can only be defined in `pattern … where { }`"
            bumpAs KName
        | isK TkOpenParen t -> pParenOp
        | otherwise -> unexpected "a function name"
    g <- cur
    when (isK TkTightLt g) pGenerics
    p <- cur
    if isK TkOpenParen p && not (tokFirstOnLine p)
      then pParamList
      else if isDefinedOp p then infixDefinition p
      else unexpected "a parameter list `(`"
    r <- cur
    r1 <- peek 1
    if isSym ":" r
      then do
        node KTypeAnn (bump >> pType)
        w <- cur
        when (isKw "where" w) $ node KWhereConstraints $ do
          bump
          constraints
      else when (isKw "where" r && not (isK TkOpenBrace r1)) $
        syntaxError "syntax/where-constraints-without-return-type"
          "a `where` constraint clause can only follow the return type; for a function without inline annotations, put the constraints in a separate signature"
    body
    pOptWhere
  checkFnAnnotations
  where
    constraints = do
      pBType
      t <- cur
      when (isK TkComma t) (bump >> constraints)
    body = do
      t <- cur
      t1 <- peek 1
      case () of
        _ | isSym "=" t -> node KEqRhs (bump >> pExpr)
          | isSym "|" t -> guards
          | isK TkOpenBrace t, not (tokFirstOnLine t) ->
              if isK TkSpread t1
                then do
                  syntaxError "syntax/body-spread"
                    "the `{` of a function body is always a block; a record update as the body needs `=`: `fn f(s) = { ...s, n = 1 }`"
                  pRecordUpdate
                else pBlock BlockBody
          | isK TkSemi t, tokAuto t, isK TkOpenBrace t1 -> do
              softError "syntax/brace-on-new-line" (tokSpan t1)
                "the `{` of a function body cannot start a new line: put it on the same line as the function head"
              bump
              pBlock BlockBody
          | otherwise -> unexpected "a function body (`=`, `{` or a guard `|`)"
    guards = do
      t <- cur
      when (isSym "|" t) $ do
        node KGuardRhs (bump >> pQuals >> expectSym "=" >>= \ok -> when ok pExpr)
        guards

-- An operator between the operands of a definition head: Haskell's infix
-- definition form.
isDefinedOp :: Token -> Bool
isDefinedOp t = tokKind t `elem` [TkVarSym, TkConSym, TkBacktick] && tokOcc t /= OccPrefix

-- Is the name between the backticks a constructor name (as opposed to a
-- function name)?
backtickIsCon :: Token -> Bool
backtickIsCon t = case T.uncons (T.takeWhileEnd (/= '.') (backtickBody t)) of
  Just (c, _) -> isUpper c
  Nothing -> False

infixDefinition :: Token -> P ()
infixDefinition op = syntaxErrorAt "syntax/infix-definition" (tokSpan op)
  ("a function or an operator is defined in prefix form: " <> example <> "; the infix form of a definition (" <> infixForm <> ") is not available")
  where
    name = if tokKind op == TkBacktick then backtickBody op else tokText op
    example | tokKind op == TkBacktick = "`fn " <> name <> "(a, b) = …`"
            | otherwise = "`fn (" <> name <> ")(a, b) = …`"
    infixForm | tokKind op == TkBacktick = "``a `" <> name <> "` b = …``"
              | otherwise = "`a " <> name <> " b = …`"

pGenerics :: P ()
pGenerics = node KGenerics $ angleGroup $ loop
  where
    loop = do
      pTvBind
      t <- cur
      when (isK TkComma t) (bump >> loop)

pTvBind :: P ()
pTvBind = node KTvBind $ do
  t <- cur
  if isVName t
    then do
      checkTyVarName t
      bumpAs KName
      t' <- cur
      when (isSym ":" t') (bump >> pType)
    else unexpected "a type variable"

checkTyVarName :: Token -> P ()
checkTyVarName t = when (tokText t `elem` ["family", "role"]) $
  softError "syntax/reserved-type-variable" (tokSpan t)
    ("`" <> tokText t <> "` cannot be used as a type variable name (GHC rejects it in every mode); choose another name")

-- A @< ... >@ group whose opener is the current TIGHT_LT.
angleGroup :: P () -> P ()
angleGroup body = do
  open <- cur
  when (tokMismatched open || tokMatch open < 0) $
    syntaxErrorAt "syntax/unclosed-type-args" (tokSpan open) "the type argument list is missing its closing `>`"
  group (unexpected "`,` or `>`") body

pParamList :: P ()
pParamList = node KParamList $ group (leftoverIn ")") $
  commaList (isK TkCloseParen) (node KParam (pPat >> pOptTypeAnn))

-- Post-parse check: inline annotations are all or nothing.
checkFnAnnotations :: P ()
checkFnAnnotations = do
  c <- lastChild
  n0 <- inPanic
  case c of
    Just (CNode fn) | nodeKind fn == KDFn, not n0 ->
      let kids = childNodes fn
          params = concat [childNodes pl | pl <- kids, nodeKind pl == KParamList]
          annotated p = any ((== KTypeAnn) . nodeKind) (childNodes p)
          hasRet = any ((== KTypeAnn) . nodeKind) kids
          generics = [g | g <- kids, nodeKind g == KGenerics]
          missing = [p | p <- params, nodeKind p == KParam, not (annotated p)]
          anyAnn = hasRet || any annotated params || not (null generics)
          complete = any ((`elem` [KEqRhs, KGuardRhs, KEBlock, KERecordUpdate]) . nodeKind) kids
          nameSpan = case mapMaybe nodeSpan (take 1 kids) of
            (sp : _) -> Just sp
            [] -> nodeSpan fn
      in when (complete && anyAnn && (not hasRet || not (null missing))) $
           case (missing, nameSpan) of
             (p : _, _) | Just sp <- nodeSpan p -> softError "syntax/partial-annotation" sp
               ("inline annotations are all or nothing: this parameter has no type annotation"
                <> (if hasRet then "" else ", and the return type is not annotated either")
                <> "; to annotate only some, use a separate signature")
             (_, Just sp) -> softError "syntax/partial-annotation" sp
               "inline annotations are all or nothing: the return type annotation is missing (`fn f(x: A): R`); to annotate only some, use a separate signature"
             _ -> pure ()
    _ -> pure ()

-- ---------------------------------------------------------------------------
-- Type declarations

pData :: P ()
pData = do
  t1 <- peek 1
  case () of
    _ | isCtxKw "family" t1 -> pDataFamily
      | isKw "instance" t1 -> pDataInstance
      | otherwise -> do
          node KDData $ do
            bump
            headPragma
            pBType
            t <- cur
            t' <- peek 1
            case () of
              _ | isSym "=>" t -> datatypeContext
                | isSym "=" t -> bump >> pConstrs
                | isKw "where" t -> pGadtWhere
                | isSym ":" t -> pKindThenBody
                | isK TkOpenBrace t, not (tokFirstOnLine t) -> pShorthand False t'
                | otherwise -> pure ()
            pDerivings
          checkDataDecl

pNewtype :: P ()
pNewtype = do
  t1 <- peek 1
  if isKw "instance" t1 then pDataInstance else do
    node KDNewtype $ do
      bump
      headPragma
      pBType
      t <- cur
      t' <- peek 1
      case () of
        _ | isSym "=>" t -> datatypeContext
          | isSym "=" t -> bump >> pConstr
          | isKw "where" t -> pGadtWhere
          | isSym ":" t -> pKindThenBody
          | isK TkOpenBrace t, not (tokFirstOnLine t) -> pShorthand True t'
          | otherwise -> unexpected "`=`, `{` or `where`"
      pDerivings
    checkDataDecl
    checkNewtypeGadt

-- Two forms of Haskell's declaration head that have no curly notation.
datatypeContext :: P ()
datatypeContext = syntaxError "syntax/datatype-context"
  "a datatype context (`data Eq a => T a`, the deprecated `DatatypeContexts`) is not supported: put the constraint on the functions that need it, or on a constructor (`data T<a> = Eq<a> => MkT(a)`)"

headPragma :: P ()
headPragma = do
  t <- cur
  when (isK TkPragma t) $ syntaxError "syntax/declaration-head-pragma"
    ("a pragma between the keyword and the name of a type (`" <> pragmaName t <> "`) has no curly notation: write the declaration in a raw block `[hs| … |]`")

-- @':' kind ['where' '{' seq(gadtcon) '}']@: a declaration with a kind
-- signature has GADT-style constructors or none.
pKindThenBody :: P ()
pKindThenBody = do
  pOptTypeAnn
  t <- cur
  case () of
    _ | isKw "where" t -> pGadtWhere
      | isSym "=" t || (isK TkOpenBrace t && not (tokFirstOnLine t)) -> syntaxError "syntax/kind-signature-body"
          "a declaration with a kind signature takes its constructors in GADT form, `data T : K where { Con : … }`, or has none; `=` and the record shorthand cannot follow a kind"
      | otherwise -> pure ()

-- @'where' '{' seq(gadtcon) '}'@; the cursor is on the @where@.
pGadtWhere :: P ()
pGadtWhere = do
  bump
  t <- cur
  if isK TkOpenBrace t
    then node KGadtBody $ group (unexpected "`;`, a line break or `}`") $
           void (pSeqWith (unexpected "`;` or a line break") (\() -> pGadtCon) ())
    else unexpected "`{` (GADT-style constructors are written `where { Con : … }`)"

-- @gadtcon ::= gname {',' gname} ':' ['forall' {tvb} '.'] [btype '=>'] gbody@
pGadtCon :: P ()
pGadtCon = node KGadtCon $ do
  t0 <- cur
  if isK TkVarId t0 || isKw "fn" t0 || isKw "let" t0
    then syntaxError "syntax/expected-gadt-constructor"
           "expected a constructor signature `Con : Type`: the body of `data … where { }` contains nothing else"
    else do
      names
      ok <- expectSym ":"
      when ok $ do
        t <- cur
        when (isKw "forall" t) $ do
          bump
          pForallBinders
          void (expectSym ".")
        body True
  where
    names = do
      t <- cur
      t1 <- peek 1
      case () of
        _ | isK TkConId t -> bumpAs KName
          | isK TkOpenParen t, isK TkConSym t1 -> pParenOp
          | otherwise -> unexpected "a constructor name"
      p <- inPanic
      c <- cur
      when (isK TkComma c && not p) (bump >> names)
    body ctxAllowed = do
      t <- cur
      case () of
        _ | isK TkOpenBrace t -> do
              node KFieldDeclList $ group (leftoverIn "}") $ commaList (isK TkCloseBrace) pFieldDecl
              ok <- expectSym "->"
              when ok pBType
          | startsStrict t -> strict >> arrows
          | otherwise -> do
              m <- mark
              pBType
              a <- cur
              if isSym "=>" a
                then if ctxAllowed then bump >> wrapFrom m KContext >> body False
                     else unexpected "`->` or the end of the constructor signature"
                else arrows
    arrows = do
      m <- cur
      linear <- extOn "LinearTypes"
      -- a linear field: `a %1 -> T`
      when (linear && isPrefixSym "%" m) $ node KTMult (bump >> pAType)
      a <- cur
      when (isSym "->" a) $ do
        bump
        t <- cur
        if startsStrict t then strict else pBType
        arrows
    startsStrict t = isK TkPragma t || isPrefixSym "!" t || isPrefixSym "~" t
    strict = node KStrictField $ do
      t <- cur
      when (isK TkPragma t) bump
      t' <- cur
      when (isPrefixSym "!" t' || isPrefixSym "~" t') bump
      pBType

-- Post-parse check: a @newtype@ in GADT form has exactly one constructor.
checkNewtypeGadt :: P ()
checkNewtypeGadt = do
  c <- lastChild
  p <- inPanic
  case c of
    Just (CNode d) | not p, Just body <- firstOf KGadtBody d ->
      let cons = [k | k <- childNodes body, nodeKind k == KGadtCon]
          names = concat [[x | x <- childNodes k, nodeKind x `elem` [KName, KParenOp]] | k <- cons]
      in when (length names /= 1) $ case nodeSpan body of
           Just sp -> softError "syntax/newtype-constructors" (pointSpan (spanStart sp))
             "a `newtype` has exactly one constructor"
           Nothing -> pure ()
    _ -> pure ()
  where firstOf k d = case [x | x <- childNodes d, nodeKind x == k] of (x : _) -> Just x; [] -> Nothing

-- @'data' ['family'] tapp [':' kind]@: a data family, or an associated data
-- family in a class body (where @family@ is optional).
pDataFamily :: P ()
pDataFamily = do
  node KDDataFamily $ do
    bump
    f <- cur
    when (isCtxKw "family" f) bump
    pBType
    pOptTypeAnn
  checkDataDecl

-- @('data' | 'newtype') ['instance'] btype [':' kind] ('=' constrs | 'where' '{' seq(gadtcon) '}') {deriving}@
pDataInstance :: P ()
pDataInstance = do
  kw <- cur
  node KDDataInstance $ do
    bump
    i <- cur
    when (isKw "instance" i) bump
    pBType
    t <- cur
    case () of
      _ | isSym "=" t -> bump >> (if isKw "newtype" kw then pConstr else pConstrs)
        | isKw "where" t -> pGadtWhere
        | isSym ":" t -> pKindThenBody
        | isK TkOpenBrace t, not (tokFirstOnLine t) -> syntaxError "syntax/instance-shorthand"
            "data and newtype instances have no record shorthand: write the constructor, `data instance T<Int> = Con { field: Type }`"
        | isKw "newtype" kw -> unexpected "`=` or `where`"
        | otherwise -> pure ()
    pDerivings
  when (isKw "newtype" kw) checkNewtypeGadt

-- The single-constructor record shorthand @data T { fields }@.
pShorthand :: Bool -> Token -> P ()
pShorthand isNewtype next = do
  open <- cur
  node KFieldDeclList $ group (leftoverIn "}") $ do
    t <- cur
    t1 <- peek 1
    case () of
      _ | isK TkCloseBrace t -> softError "syntax/empty-data-shorthand" (tokSpan open)
            "the record shorthand needs at least one field; write an empty type with no constructors as `data T` and a nullary constructor as `data T = T`"
        | isK TkConId t, isSym ":" t1 || isK TkComma t1 -> syntaxError "syntax/gadt-old-syntax"
            "`data T { … }` is the record shorthand for a single constructor of the same name, and field names start with a lower-case letter; a GADT is written `data T where { Con : … }`"
        | otherwise -> commaList (isK TkCloseBrace) pFieldDecl
  when (isNewtype && not (isK TkCloseBrace next)) $ do
    c <- lastChild
    case c of
      Just (CNode fl) ->
        let fields = [f | f <- childNodes fl, nodeKind f == KFieldDecl]
            names = concat [[n | n <- childNodes f, nodeKind n == KName] | f <- fields]
        in when (length names /= 1 && not (null names)) $
             softError "syntax/newtype-shorthand-fields" (tokSpan open)
               "the `newtype` record shorthand takes exactly one field with one name"
      _ -> pure ()

pConstrs :: P ()
pConstrs = do
  pConstr
  t <- cur
  when (isSym "|" t) (bump >> pConstrs)

-- One constructor of a data declaration.
pConstr :: P ()
pConstr = node KConstr $ do
  t <- cur
  when (isKw "forall" t) $ do
    bump
    pForallBinders
    void (expectSym ".")
  body True
  where
    startsField t = isK TkPragma t || isPrefixSym "!" t || isPrefixSym "~" t
    body ctxAllowed = do
      t <- cur
      if startsField t then pField True >> conop >> pField True else do
        m <- mark
        pTApp
        t' <- cur
        case () of
          _ | isSym "=>" t' ->
                if ctxAllowed then bump >> wrapFrom m KContext >> body False
                else unexpected "a constructor"
            | isConOp t' -> bump >> pField True
            | otherwise -> do
                c <- lastChild
                case c of
                  Just (CNode n) | nodeKind n == KTCon, [CTok ct] <- nodeChildren n, isK TkConId ct -> do
                    relabelLast KName
                    fields
                  Just (CNode n) | Just sp <- nodeSpan n, nodeKind n /= KError ->
                    softError "syntax/expected-constructor" sp
                      "expected a constructor declaration: `Con`, `Con(field, …)`, `Con { field: Type }` or the infix form `a :+: b`"
                  _ -> pure ()
    conop = do
      t <- cur
      if isConOp t then bump else unexpected "a constructor operator"
    fields = do
      t <- cur
      case tokKind t of
        TkOpenParen -> node KConFields $ group (leftoverIn ")") $ commaList (isK TkCloseParen) (pField False)
        TkOpenBrace -> node KFieldDeclList $ group (leftoverIn "}") $ commaList (isK TkCloseBrace) pFieldDecl
        _ | isCon t || isK TkVarId t && not (tokFirstOnLine t) && not (isCtxKw "via" t) ->
              syntaxError "syntax/constructor-juxtaposition"
                "constructor fields go in parentheses, separated by commas: `Node(Tree<a>, a)`, not juxtaposition"
          | otherwise -> pure ()

-- @field ::= [pragma] [! | ~] type@; with @small@, the type is a @tapp@.
pField :: Bool -> P ()
pField small = do
  t <- cur
  t1 <- peek 1
  let strictMark x = isPrefixSym "!" x || isPrefixSym "~" x
      ty = if small then pTApp else pType
  if isK TkPragma t || strictMark t
    then node KStrictField $ do
      when (isK TkPragma t) bump
      when (strictMark t || (isK TkPragma t && strictMark t1)) bump
      ty
    else ty

-- @fielddecl ::= vname {',' vname} ':' field@
pFieldDecl :: P ()
pFieldDecl = node KFieldDecl $ do
  names
  ok <- expectSym ":"
  when ok (pField False)
  where
    names = do
      t <- cur
      if isVName t
        then do
          bumpAs KName
          t' <- cur
          when (isK TkComma t') (bump >> names)
        else unexpected "a field name"

pDerivings :: P ()
pDerivings = do
  t <- cur
  when (isKw "deriving" t) $ do
    node KDeriving $ do
      bump
      s <- cur
      when (isCtxKw "stock" s || isCtxKw "anyclass" s || isKw "newtype" s) bump
      c <- cur
      case () of
        _ | isCon c -> bumpAs KTCon
          | isK TkOpenParen c -> group (leftoverIn ")") (commaList (isK TkCloseParen) pType)
          | isKw "instance" c -> syntaxError "syntax/standalone-deriving"
              "standalone deriving is written `instance deriving …` (a line starting with `deriving` continues the previous declaration)"
          | otherwise -> unexpected "a class name or `(`"
      v <- cur
      when (isCtxKw "via" v) (bump >> pTApp)
    pDerivings

-- Post-parse checks: the shape of declaration heads and the restrictions of
-- the record shorthand.
checkDataDecl :: P ()
checkDataDecl = do
  c <- lastChild
  case c of
    Just (CNode d) -> do
      let kids = childNodes d
          shorthand = any ((== KFieldDeclList) . nodeKind) kids
      case kids of
        (hd : _) | isTypeKind (nodeKind hd), nodeKind hd /= KError -> do
          checkHead hd
          when (shorthand && nodeKind hd == KTInfix) $ case nodeSpan hd of
            Just sp -> softError "syntax/shorthand-infix-head" sp
              "the head of the record shorthand must be in prefix form (`data T<a> { … }`); for an infix head write the full form `data a :+: b = Con { … }`"
            Nothing -> pure ()
        _ -> pure ()
    _ -> pure ()

-- A declaration head: @Con@, @Con<tyvar [: kind], ...>@ or @tyvar op tyvar@.
checkHead :: Node -> P ()
checkHead hd = case nodeKind hd of
  KTCon -> pure ()
  KTOpRef -> pure ()
  KTApp -> case childNodes hd of
    (f : args) | nodeKind f `elem` [KTCon, KTOpRef] -> mapM_ checkArgs args
    _ -> bad hd
  KTInfix -> mapM_ checkOperand (childNodes hd)
  _ -> bad hd
  where
    checkArgs a
      | nodeKind a == KTypeArgs = mapM_ checkArg (childNodes a)
      | otherwise = bad a
    checkArg a = case nodeKind a of
      KTVar -> pure ()
      KTypeArg | (v : _) <- childNodes a, nodeKind v == KTVar -> pure ()
      KError -> pure ()
      _ -> bad a
    checkOperand a = case nodeKind a of
      KTVar -> pure ()
      KTKindSig | (v : _) <- childNodes a, nodeKind v == KTVar -> pure ()
      KError -> pure ()
      _ -> bad a
    bad n = case nodeSpan n of
      Just sp -> softError "syntax/declaration-head" sp
        "a declaration head has the form `T<a, b: Kind>`: the arguments can only be type variables (optionally with a kind annotation)"
      Nothing -> pure ()

pTypeDecl :: P ()
pTypeDecl = do
  t1 <- peek 1
  case () of
    _ | isCtxKw "family" t1 -> pTypeFamily
      | isKw "instance" t1 -> pTypeInstance
      | isCtxKw "role" t1 -> pRole
      | isKw "data" t1 -> do
          bump
          syntaxError "syntax/type-data"
            "`type data` declarations (the `TypeData` extension) have no curly notation: write the declaration in a raw block, `[hs| type data T = A | B |]`"
      | otherwise -> do
          m <- mark
          bump
          pBType
          t <- cur
          case () of
            _ | isSym "=" t -> bump >> pType >> wrapFrom m KDTypeAlias >> checkDataDecl
              | isSym ":" t -> bump >> pType >> wrapFrom m KDKindSig >> checkKindSigHead
              | otherwise -> unexpected "`=` or `:`" >> wrapFrom m KDTypeAlias

-- Post-parse check: a standalone kind signature names one type.
checkKindSigHead :: P ()
checkKindSigHead = do
  c <- lastChild
  case c of
    Just (CNode d) -> case childNodes d of
      (hd : _) | nodeKind hd `notElem` [KTCon, KTOpRef, KError], Just sp <- nodeSpan hd ->
        softError "syntax/kind-signature-head" sp
          "a standalone kind signature names one type, without parameters: `type T : Type -> Type`"
      _ -> pure ()
    _ -> pure ()

-- @'type' ['family'] tyhead [':' kind | '=' tvb '|' fundep] ['where' '{' seq(tyeqn) '}']@
pTypeFamily :: P ()
pTypeFamily = do
  node KDTypeFamily $ do
    bump
    f <- cur
    when (isCtxKw "family" f) bump
    pBType
    pFamilyResult
    w <- cur
    when (isKw "where" w) $ do
      bump
      b <- cur
      if isK TkOpenBrace b then pDeclBody pTyEqn
      else unexpected "`{` (the equations of a closed type family are written `where { … }`)"
  checkDataDecl

-- @[':' kind | '=' tvb '|' fundep]@
pFamilyResult :: P ()
pFamilyResult = do
  t <- cur
  case () of
    _ | isSym ":" t -> pOptTypeAnn
      | isSym "=" t -> node KInjectivity $ do
          bump
          v <- cur
          case tokKind v of
            k | k `elem` [TkVarId, TkBacktick] -> checkTyVarName v >> bumpAs KTVar
            TkOpenParen -> node KTvBinder $ group (unexpected "`)`") $ do
              x <- cur
              if isVName x then checkTyVarName x >> bumpAs KTVar else unexpected "a type variable"
              ok <- expectSym ":"
              when ok pType
            _ -> unexpected "the result variable of an injectivity annotation: `= r | r -> a`"
          ok <- expectSym "|"
          when ok pFunDep
      | otherwise -> pure ()

-- @fundep ::= {tyvar} '->' {tyvar}@
pFunDep :: P ()
pFunDep = node KFunDep $ do
  vars
  ok <- expectSym "->"
  when ok vars
  where
    vars = do
      t <- cur
      when (isVName t) (checkTyVarName t >> bumpAs KTVar >> vars)

-- @tyeqn ::= ['forall' {tvb} '.'] btype '=' type@
pTyEqn :: P ()
pTyEqn = node KDTypeInstance pEquation

pEquation :: P ()
pEquation = do
  f <- cur
  when (isKw "forall" f) $ do
    bump
    pForallBinders
    void (expectSym ".")
  pBType
  ok <- expectSym "="
  when ok pType

-- @'type' ['instance'] tyeqn@
pTypeInstance :: P ()
pTypeInstance = node KDTypeInstance $ do
  bump
  i <- cur
  when (isKw "instance" i) bump
  pEquation

-- @'type' 'role' (conid | '(' tysym ')') {varid | '_'}@
pRole :: P ()
pRole = node KDRole $ do
  bump
  bump
  t <- cur
  case () of
    _ | isCon t -> bumpAs KTCon
      | isK TkOpenParen t -> node KTOpRef $ group (unexpected "`)`") $ do
          o <- cur
          if isTySym o then bump else unexpected "a type operator"
      | otherwise -> unexpected "a type constructor"
  roles
  where
    roles = do
      t <- cur
      case () of
        _ | isK TkUnderscore t -> bump >> roles
          | isK TkVarId t, tokText t `elem` ["nominal", "representational", "phantom"] -> bump >> roles
          | isK TkVarId t -> syntaxError "syntax/role-name"
              "a role is `nominal`, `representational`, `phantom` or `_`"
          | otherwise -> pure ()

pClass :: P ()
pClass = do
  node KDClass $ do
    bump
    m <- mark
    pBType
    t <- cur
    when (isSym "=>" t) (bump >> wrapFrom m KContext >> pBType)
    d <- cur
    when (isSym "|" d) $ node KFunDeps $ do
      bump
      fundeps
    t' <- cur
    when (isKw "where" t') $ bodyWhere "class" "class C<a> { … }"
    when (isK TkOpenBrace t' && not (tokFirstOnLine t')) $ pDeclBody pClassMember
  checkClassHead
  where
    fundeps = do
      pFunDep
      c <- cur
      when (isK TkComma c) (bump >> fundeps)
    checkClassHead = do
      c <- lastChild
      case c of
        Just (CNode d) -> case [k | k <- childNodes d, isTypeKind (nodeKind k), nodeKind k /= KError] of
          (hd : _) -> checkHead hd
          [] -> pure ()
        _ -> pure ()

-- @cdecl ::= decl | 'default' sig | 'type' ['family'] tapp [':' kind] | 'data' tapp [':' kind]
--          | 'type' ['instance'] btype '=' type@
pClassMember :: P ()
pClassMember = do
  d <- cur
  d1 <- peek 1
  d2 <- peek 2
  d4 <- peek 4
  case () of
    _ | isKw "default" d ->
          if (isVName d1 && (isSym ":" d2 || isK TkComma d2)) || (isK TkOpenParen d1 && (isSym ":" d4 || isK TkComma d4))
            then node KDDefaultSig (bump >> pSig)
            else syntaxError "syntax/default-signature"
                   "in a class body `default` introduces a default signature: `default name : Type`"
      | isKw "type" d, isCtxKw "family" d1 -> pTypeFamily
      | isKw "type" d, isKw "instance" d1 -> pTypeInstance
      | isKw "type" d -> pAssocType
      | isKw "data" d -> pDataFamily
      | otherwise -> pWhereDecl

-- @type head@ in a class body: an associated family (@type F\<a> [: kind]@,
-- @type F\<a> = r | r -> a@) or the default of one (@type F\<a> = T@).  The
-- two are told apart after the head: a default has `=` and is not followed
-- by the `|` of an injectivity annotation.
pAssocType :: P ()
pAssocType = do
  m <- mark
  bump
  pBType
  t <- cur
  t1 <- peek 1
  t2 <- peek 2
  toks <- lookahead
  let closer = case drop 1 toks of
        (o : _) | isK TkOpenParen o, tokMatch o > tokIndex o ->
          take 1 (dropWhile (\x -> tokIndex x <= tokMatch o) toks)
        _ -> []
      injective = (isVName t1 && isSym "|" t2) || any (isSym "|") closer
  if isSym "=" t && not injective
    then bump >> pType >> wrapFrom m KDTypeInstance
    else pFamilyResult >> wrapFrom m KDTypeFamily >> checkDataDecl

pInstance :: P ()
pInstance = do
  t1 <- peek 1
  if isKw "deriving" t1 then pStandaloneDeriving else
    node KDInstance $ do
      bump
      p <- cur
      when (isK TkPragma p) bump
      pInstHead
      t' <- cur
      when (isKw "where" t') $ bodyWhere "instance" "instance C<T> { … }"
      when (isK TkOpenBrace t' && not (tokFirstOnLine t')) $ pDeclBody $ do
        d <- cur
        case () of
          _ | isKw "type" d -> pTypeInstance
            | isKw "data" d || isKw "newtype" d -> pDataInstance
            | otherwise -> pWhereDecl

-- Haskell's `where` after a class or instance head.
bodyWhere :: Text -> Text -> P ()
bodyWhere what example = syntaxError "syntax/body-where"
  ("the body of " <> (if what == "instance" then "an " else "a ") <> what <> " is written in braces directly after the head, without `where`: `" <> example <> "`")

-- @itype ::= ['forall' {tvb} '.'] [btype '=>'] btype@
pInstHead :: P ()
pInstHead = do
  f <- cur
  when (isKw "forall" f) $ do
    bump
    pForallBinders
    void (expectSym ".")
  m <- mark
  pBType
  t <- cur
  when (isSym "=>" t) (bump >> wrapFrom m KContext >> pBType)

-- @'instance' 'deriving' [strategy | 'via' tapp] [pragma] itype@
pStandaloneDeriving :: P ()
pStandaloneDeriving = node KDDeriving $ do
  bump
  bump
  s <- cur
  s1 <- peek 1
  case () of
    _ | isKw "newtype" s -> bump
      -- `stock` and `anyclass` are strategies only in front of the instance head
      | isCtxKw "stock" s || isCtxKw "anyclass" s, not (isK TkTightLt s1 || isSym "=>" s1) -> bump
      | isCtxKw "via" s, not (isK TkTightLt s1 || isSym "=>" s1) -> bump >> pTApp
      | otherwise -> pure ()
  p <- cur
  when (isK TkPragma p) bump
  pInstHead
  b <- cur
  when (isK TkOpenBrace b && not (tokFirstOnLine b)) $ syntaxError "syntax/deriving-with-body"
    "a standalone deriving declaration has no body: the compiler writes the instance"

-- ---------------------------------------------------------------------------
-- Pattern synonyms, foreign and default declarations

-- @patsyn ::= 'pattern' conid {',' conid} ':' type
--           | 'pattern' pshead ('=' pat | '<-' pat ['where' '{' seq(fndecl) '}'])@
pPattern :: P ()
pPattern = do
  m <- mark
  bump
  ok <- name
  c <- cur
  case () of
    _ | not ok -> wrapFrom m KDPatSyn
      | isSym ":" c || isK TkComma c -> do
          moreNames
          colon <- expectSym ":"
          when colon pType
          wrapFrom m KDPatSynSig
      | otherwise -> do
          case tokKind c of
            TkOpenParen | not (tokFirstOnLine c) ->
              node KPatSynArgs $ group (leftoverIn ")") $ commaList (isK TkCloseParen) var
            TkOpenBrace | not (tokFirstOnLine c) ->
              node KPatSynArgs $ group (leftoverIn "}") $ commaList (isK TkCloseBrace) var
            _ | isVName c -> syntaxError "syntax/pattern-juxtaposition"
                  "the parameters of a pattern synonym go in parentheses, separated by commas: `pattern Pair(x, y) = (x, y)`"
              | otherwise -> pure ()
          d <- cur
          case () of
            _ | isSym "=" d -> do
                  bump
                  pPat
                  w <- cur
                  when (isKw "where" w) $ syntaxError "syntax/pattern-where"
                    "only a pattern synonym defined with `<-` takes a `where { fn … }` clause: `=` already makes it usable as an expression"
              | isSym "<-" d -> do
                  bump
                  pPat
                  w <- cur
                  when (isKw "where" w) $ do
                    bump
                    b <- cur
                    if isK TkOpenBrace b then pDeclBody builder
                    else unexpected "`{` (the builder of a pattern synonym is written `where { fn Name(…) = … }`)"
              | otherwise -> unexpected "`=` or `<-`"
          wrapFrom m KDPatSyn
  where
    name = do
      t <- cur
      t1 <- peek 1
      case () of
        _ | isK TkConId t -> bumpAs KName >> pure True
          | isK TkOpenParen t, isK TkConSym t1 -> pParenOp >> pure True
          | isVName t, isK TkConSym t1 || isK TkBacktick t1 -> do
              syntaxError "syntax/pattern-infix-head"
                ("the head of a pattern synonym is written in prefix form, the name first and the parameters in parentheses: `pattern "
                 <> (if isK TkBacktick t1 then backtickBody t1 else "(" <> tokText t1 <> ")") <> "(x, y) = …`")
              pure False
          | otherwise -> do
              unexpected "the name of a pattern synonym (an upper-case name, or a constructor operator in parentheses)"
              pure False
    moreNames = do
      c <- cur
      when (isK TkComma c) $ do
        bump
        ok <- name
        when ok moreNames
    var = do
      t <- cur
      if isVName t then bumpAs KName else unexpected "a variable"
    builder = do
      t <- cur
      t1 <- peek 1
      if isKw "fn" t && not (isK TkOpenBrace t1)
        then do
          pFnNamed True
          c <- lastChild
          case c of
            Just (CNode f)
              | any ((`elem` [KTypeAnn, KGenerics]) . nodeKind) (childNodes f), Just sp <- nodeSpan f ->
                  softError "syntax/pattern-builder-annotation" (pointSpan (spanStart sp))
                    "the builder of a pattern synonym takes no inline annotations: its type is that of the pattern synonym (`pattern Name : …`)"
            _ -> pure ()
        else syntaxError "syntax/pattern-where"
               "the `where` clause of a pattern synonym contains only the clauses of its builder: `fn Name(…) = …`"

-- @foreigndecl ::= 'foreign' ('import' | 'export') {varid | string} name ':' type@
pForeign :: P ()
pForeign = node KDForeign $ do
  bump
  t <- cur
  if isKw "import" t || isCtxKw "export" t
    then bump >> spec
    else unexpected "`import` or `export`"
  where
    -- calling convention, safety and entity are not interpreted; the last
    -- name before the colon is the Haskell name
    spec = do
      t <- cur
      t1 <- peek 1
      if isK TkString t || (isK TkVarId t && not (isSym ":" t1))
        then bump >> spec
        else do
          pBinderName
          ok <- expectSym ":"
          when ok pType

-- @'default' '(' list(type) ')'@
pDefault :: P ()
pDefault = node KDDefault $ do
  bump
  t <- cur
  if isK TkOpenParen t
    then group (leftoverIn ")") (commaList (isK TkCloseParen) pType)
    else if isCon t
      then syntaxError "syntax/named-default"
        "a default declaration for a named class (`default Num (Int)`, the `NamedDefaults` extension) has no curly notation: write it in a raw block `[hs| … |]`"
    else unexpected "`(` (a default declaration lists types: `default (Integer, Double)`)"

-- ---------------------------------------------------------------------------
-- Blocks and statements

data BlockCtx = BlockPlain | BlockTrailing | BlockBody
  deriving Eq

data StmtTag = StExpr | StSig | StOther
  deriving Eq

-- @block ::= '{' {';'} {stmt semis} expr [semis] '}'@; the cursor is on the @{@.
pBlock :: BlockCtx -> P ()
pBlock ctx = node KEBlock $ do
  open <- cur
  n0 <- diagnosticCount
  (count, lastTag) <- group (unexpected "`;`, a line break or `}`") $
    pSeqWith (unexpected "`;` or a line break") (stmtItem ctx) (0 :: Int, StOther)
  n1 <- diagnosticCount
  closer <- prevToken
  let sp = maybe (tokSpan open) tokSpan closer
  when (n1 == n0 && lastTag /= StExpr && tokMatch open >= 0) $
    if count == 1 && lastTag == StSig
      then softError "syntax/object-literal" (tokSpan open)
             "curly has no anonymous object literals: record construction needs the constructor name, and fields use `=`: `Person { name = \"a\" }`"
      else softError "syntax/block-must-end-with-expression" sp
             (if count == 0 then "a block cannot be empty: the last statement of a block must be an expression, which is the block's value (to do nothing, write `pure(())`)"
              else "the last statement of a block must be an expression, which is the block's value")

stmtItem :: BlockCtx -> (Int, StmtTag) -> P (Int, StmtTag)
stmtItem ctx (i, prevTag) = do
  t <- cur
  before <- prevToken
  when (isK TkOpenBrace t && tokFirstOnLine t && prevTag == StExpr && maybe False tokAuto before) $
    syntaxError "syntax/brace-on-new-line"
      "a `{` at the start of a line does not become the trailing block of the call on the previous line: move the `{` up to the previous line; if a standalone block is really intended, put an explicit `;` between the two"
  tag <- pStmt ctx
  when (i == 0 && tag == StSig) $ do
    c <- cur
    when (isK TkComma c) $ syntaxError "syntax/object-literal"
      "curly has no anonymous object literals: record construction needs the constructor name, and fields use `=`: `Person { name = \"a\" }`"
  pure (i + 1, tag)

pStmt :: BlockCtx -> P StmtTag
pStmt ctx = do
  t <- cur
  t1 <- peek 1
  t3 <- peek 3
  case tokKind t of
    TkKeyword
      | isKw "let" t -> pLet True >> pure StOther
      | isKw "fn" t, not (isK TkOpenBrace t1) -> pFn >> pure StOther
      | isKw "rec" t -> do
          node KSRec $ do
            bump
            b <- cur
            if isK TkOpenBrace b
              then group (unexpected "`;`, a line break or `}`") $
                     void (pSeqWith (unexpected "`;` or a line break") (\() -> void (pStmt BlockPlain)) ())
              else unexpected "`{`"
          pure StOther
      | tokText t `elem` ["infix", "infixl", "infixr"] -> pFixity >> pure StOther
      | tokText t `elem` ["data", "newtype", "type", "class", "instance", "import", "module", "pattern", "foreign", "default"] -> do
          syntaxError "syntax/declaration-in-block"
            ("`" <> tokText t <> "` declarations may only appear at the top level, not in a block")
          pure StOther
    TkPragma | pragmaName t `notElem` exprPragmas -> bumpAs KDPragma >> pure StOther
    TkPragmaOpen -> pContentPragma >> pure StOther
    -- a statement that is exactly one raw block is a declaration; as the
    -- last statement of the block it is the block's value
    TkRawHs | isK TkSemi t1 -> do
      ahead <- lookahead
      if any (isK TkCloseBrace) (take 1 (dropWhile (isK TkSemi) (drop 1 ahead)))
        then exprStmt
        else bumpAs KDRaw >> pure StOther
    _ | isVName t, isSym ":" t1 || isK TkComma t1 -> pSig >> pure StSig
      | isK TkOpenParen t, isSym ":" t3 || isK TkComma t3 -> pSig >> pure StSig
      | otherwise -> exprStmt
  where
    exprStmt = do
      pExpr
      t <- cur
      when (isSym "=" t) $ do
        ahead <- lookahead
        let spreadLater = any (\x -> isK TkVarSym x && "..." `T.isPrefixOf` tokText x) ahead
        case () of
          _ | spreadLater -> syntaxError "syntax/spread-not-first"
                "the spread of a record update must be the first item and there can be only one: `{ ...p, a = 1 }`"
            | ctx == BlockTrailing -> syntaxError "syntax/record-update-haskell-style"
                "this `{` is a trailing block, not a record update; a record update is written `{ ...p, age = 2 }`"
            | otherwise -> syntaxError "syntax/missing-let"
                "a definition in a block must start with `let`: `let x = …`; a record update is written `{ ...p, x = … }`"
      pure StExpr

-- ---------------------------------------------------------------------------
-- Expressions

-- @expr ::= {closed op} (closed | open)@, a flat sequence.
pExpr :: P ()
pExpr = do
  m <- mark
  (n, _) <- exprSeq False
  when (n > 0) (wrapFrom m KEOpSeq)
  setLast LExpr

-- Returns the number of operators read and whether the sequence stopped after
-- an operator in front of @)@ (a left section; only with @section@).
exprSeq :: Bool -> P (Int, Bool)
exprSeq section = go 0
  where
    go :: Int -> P (Int, Bool)
    go n = do
      open <- pOperand
      if open then pure (n, False) else do
        t <- cur
        if isOpTok t
          then do
            linear <- extOn "LinearTypes"
            when (linear && isPrefixSym "%" t) $ softError "syntax/operator-spacing" (tokSpan t)
              "with LinearTypes on, GHC reads a `%` that touches the operand after it as a multiplicity annotation: write the operator with whitespace on both sides (`a % b`) or on neither"
            bump
            t' <- cur
            if section && isK TkCloseParen t' then pure (n + 1, True) else go (n + 1)
          else checkAfterExpr >> pure (n, False)

-- Targeted errors for tokens that can never follow a complete operand.
checkAfterExpr :: P ()
checkAfterExpr = do
  t <- cur
  br <- inBrackets
  let lineStartInBrackets = br && tokFirstOnLine t
  case () of
    _ | isK TkSplice t -> syntaxError "syntax/prefix-after-operand"
          ("with TemplateHaskell on, a `" <> tokText t <> "` that touches what follows it is a splice, and a splice cannot follow an operand directly: write the operator with whitespace on both sides (`f $ x`), or pass the splice as an argument (`f($x)`)")
      | isK TkLabel t -> syntaxError "syntax/prefix-after-operand"
          "with OverloadedLabels on, a `#` that touches the name after it is a label, and a label cannot follow an operand directly: write the operator with whitespace on both sides (`a # b`), or pass the label as an argument (`a(#name)`)"
      | isK TkImplicitParam t -> syntaxError "syntax/prefix-after-operand"
          "with ImplicitParams on, a `?` that touches the name after it is an implicit parameter, which cannot follow an operand directly: write the operator with whitespace on both sides (`a ? b`), or pass the parameter as an argument (`a(?name)`)"
      | isPrefixSym "-" t -> syntaxError "syntax/prefix-minus-after-operand"
          "a negation directly follows an operand: write subtraction as `a - b` (whitespace on both sides); to pass a negative argument write `f(-b)`"
      | isPrefixSym "!" t || isPrefixSym "~" t || isPrefixSym "." t -> syntaxError "syntax/operator-spacing"
          ("`" <> tokText t <> "` has whitespace on one side and none on the other: put whitespace on both sides of the operator, or on neither")
      | isSym "@" t -> syntaxError "syntax/type-application-spacing"
          "a type application is written without white space around the `@`: `f@Int(x)`, `show@(Maybe<Int>)(x)`"
      | isSym "<-" t -> syntaxError "syntax/stray-bind-arrow"
          "`<-` is only for `let p <- e`; to compare with a negative number write `a < -1`"
      | (isK TkOpenParen t || isK TkOpenBrace t) && lineStartInBrackets ->
          syntaxError "syntax/missing-comma-or-operator"
            "a comma or operator is missing here: an opening bracket at the start of a line is not a call or trailing block of the previous line"
      | startsOperand t && lineStartInBrackets -> syntaxError "syntax/missing-comma-or-operator"
          "a comma or operator is missing here: two operands cannot be separated by a line break alone"
      | startsOperand t -> do
          c <- lastChild
          case c of
            Just (CNode (Node KEVar [CTok f])) | tokText f `elem` ["return", "pure"] ->
              syntaxError "syntax/juxtaposition"
                ("a call is written `" <> tokText f <> "(x)`; `" <> tokText f <> "` is an ordinary function and does not exit early")
            _ -> syntaxError "syntax/juxtaposition" "juxtaposition is not function application: a call is written `f(x)`, with several arguments `f(a, b)`"
      | otherwise -> pure ()

-- | One operand of an infix sequence.  Returns True for an /open/ operand
-- (lambda, @if@), which extends as far as possible and ends the sequence.
pOperand :: P Bool
pOperand = do
  t <- cur
  t1 <- peek 1
  case () of
    _ | (isVName t || isK TkUnderscore t), isSym "=>" t1 -> do
          node KELambda $ do
            if isK TkUnderscore t then bumpAs KPWild else bumpAs KPVar
            bump
            pExpr
          pure True
      | isK TkOpenParen t, tokLam t -> do
          node KELambda $ do
            pParamList
            void (expectSym "=>")
            pExpr
          pure True
      | isKw "if" t, not (isK TkOpenBrace t1) -> pIf >> pure True
      | isPrefixSym "-" t -> node KENeg (bump >> pPostfix) >> pure False
      | isSym "-" t -> do
          if tokOcc t == OccTight
            then syntaxError "syntax/tight-minus-operand" "leave a space before the negation: `if (c) -1 else 1` (a `-` that touches the previous token is binary minus)"
            else syntaxError "syntax/loose-minus-operand" "negation must touch its operand: `-x` (a `-` followed by whitespace is binary minus, and its left operand is missing here)"
          node KENeg (bump >> pPostfix)
          pure False
      | isK TkPragma t, pragmaName t `elem` exprPragmas -> node KEPragma (bump >> pOperand)
      | otherwise -> pPostfix >> pure False

-- @ifexpr ::= 'if' '(' expr ')' expr 'else' expr@
pIf :: P ()
pIf = node KEIf $ do
  bump
  t <- cur
  if not (isK TkOpenParen t)
    then syntaxError "syntax/condition-needs-parens" "the condition of `if` needs parentheses: `if (c) a else b`"
    else do
      group (unexpected "`)`") pExpr
      pExpr
      e <- cur
      if isKw "else" e then bump >> pExpr
      else syntaxError "syntax/if-without-else"
             "`if` is an expression and must have an `else`; to run something only when the condition holds, write `when(c) { … }`"

-- @postfix@: a primary followed by suffixes and at most one trailing block.
pPostfix :: P ()
pPostfix = do
  m <- mark
  t <- cur
  pPrimary
  suffixes m (isCon t) Nothing

-- @bare@: the chain so far is exactly one constructor name.  @placeholder@:
-- the suffix just read is a call with a placeholder argument.
suffixes :: Mark -> Bool -> Maybe Span -> P ()
suffixes m bare placeholder = do
  t <- cur
  t1 <- peek 1
  case tokKind t of
    TkOpenParen | not (tokFirstOnLine t) -> do
      ph <- pArgList
      wrapFrom m KECall
      suffixes m False ph
    TkOpenBrace | not (tokFirstOnLine t) ->
      if bare
        then do
          pRecordFields
          wrapFrom m KERecordCon
          closed "syntax/suffix-after-record" "a record construction cannot be directly followed by a call, field access or trailing block; parenthesise it first"
        else do
          c <- lastChild
          case c of
            Just (CNode (Node KEVar [CTok q])) | isK TkQVarId q, ".mdo" `T.isSuffixOf` tokText q ->
              softError "syntax/qualified-mdo" (tokSpan q)
                ("a qualified `mdo` block (`" <> tokText q <> " { … }`) has no curly notation: write it in a raw block `[hs| … |]`; `mdo { … }` and the qualified `M.do { … }` are available")
            Just (CNode (Node KEOpRef [_, CTok o, _])) | tokKind o `elem` [TkConSym, TkQConSym] ->
              softError "syntax/operator-constructor-record" (tokSpan o)
                ("record syntax with an operator constructor (`(" <> tokText o <> ") { … }`) has no curly notation: apply the constructor to its fields in order, or write the expression in a raw block `[hs| … |]`")
            _ -> pure ()
          case placeholder of
            Just sp -> softError "syntax/placeholder-trailing-block" sp
              "a call containing the placeholder `_` cannot be followed by a trailing block: pass the block as an ordinary argument `f(_, x, { … })`, or parenthesise the call `(f(_, x))({ … })`"
            Nothing -> pure ()
          if isK TkSpread t1
            then do
              syntaxError "syntax/trailing-spread"
                "a `{` in trailing position is always a block; pass a record update as an argument inside the argument list: `f(k, { ...s, n = 1 })`"
              pRecordUpdate
            else pBlock BlockTrailing
          wrapFrom m KETrailing
          closed "syntax/trailing-block-not-last" "there can be only one trailing block, and it must be the last item of the call chain; to continue, parenthesise the whole thing first: `(f(a) { … }).x`"
    TkVarSym
      | isTightSym "." t || (isPrefixSym "." t && tokFirstOnLine t) ->
          if isVName t1
            then bump >> bumpAs KName >> wrapFrom m KEField >> suffixes m False Nothing
            else syntaxError "syntax/expected-field-name"
                   "a tight `.` is field access and must be followed by a field name; function composition needs whitespace on both sides: `f . g`"
    TkReservedOp | isTightSym "@" t -> do
      bump
      pAType
      wrapFrom m KETypeApp
      suffixes m False Nothing
    TkTightLt -> do
      syntaxError "syntax/angle-in-expression"
        "angle brackets are only for types; write a comparison as `a < b` (whitespace on both sides) and a type application as `f@Int(x)` (parenthesise a complex type: `f@(Maybe<Int>)(x)`)"
      when (tokMatch t > tokIndex t) (skipGroupAsError >> suffixes m False Nothing)
    _ | isKw "mdo" t || isK TkQDo t -> do
          syntaxError "syntax/trailing-mdo" "a trailing block cannot be `mdo`/`M.do`; pass it as an ordinary argument: `forever(mdo { … })`"
          pPrimary
          wrapFrom m KETrailing
      | otherwise -> pure ()
  where
    closed rule msg = do
      t <- cur
      when ((isK TkOpenParen t || isK TkOpenBrace t) && not (tokFirstOnLine t)
            || isTightSym "." t || isTightSym "@" t) $ syntaxError rule msg

-- @'(' list(arg) ')'@; returns the span of a placeholder argument, if any.
pArgList :: P (Maybe Span)
pArgList = node KArgList $ group (leftoverIn ")") (go Nothing)
  where
    go ph = do
      t <- cur
      end <- atLimit
      if end || isK TkCloseParen t then pure ph else do
        pExpr
        c <- lastChild
        let ph' = case c of
              Just (CNode n) | nodeKind n == KEWild -> nodeSpan n
              _ -> ph
        t' <- cur
        if isK TkComma t' then bump >> go ph' else pure ph'

-- @'{' recfields '}'@ after a bare constructor.
pRecordFields :: P ()
pRecordFields = group (unexpected "`,` or `}`") $ do
  t <- cur
  if isK TkSpread t
    then syntaxError "syntax/spread-with-constructor" "a record update takes no constructor name: `{ ...p, age = 2 }`"
    else fields
  where
    fields = do
      t <- cur
      t1 <- peek 1
      case () of
        _ | isK TkCloseBrace t -> pure ()
          | isSym ".." t -> bump
          | isQVName t, isSym "=" t1 || isK TkComma t1 || isK TkCloseBrace t1 -> do
              node KFieldBind $ do
                bumpAs KName
                when (isSym "=" t1) (bump >> pExpr)
              c <- cur
              when (isK TkComma c) (bump >> fields)
          | isQVName t, isSym ":" t1 -> syntaxError "syntax/record-colon"
              "record construction and update use `=`: `Stats { steps = 0 }`; `:` is only for declaring a field's type"
          | otherwise -> syntaxError "syntax/block-after-constructor"
              "a `{` after a constructor is record construction (`Con { field = e }`); to pass a block to a constructor write `Just({ … })`"

-- @'{' '...' expr ',' fbind {',' fbind} [','] '}'@; the cursor is on the @{@.
pRecordUpdate :: P ()
pRecordUpdate = do
  node KERecordUpdate $ do
    open <- cur
    group (unexpected "`,` or `}`") $ do
      bump                                   -- the spread token
      t <- cur
      if isK TkCloseBrace t || isK TkComma t
        then syntaxErrorAt "syntax/empty-record-update" (tokSpan open)
               "`...` must be followed by the value being updated and at least one field: `{ ...p, age = 2 }` (`...` is not an ellipsis placeholder)"
        else do
          pExpr
          c <- cur
          if not (isK TkComma c)
            then when (isK TkCloseBrace c) $ syntaxErrorAt "syntax/empty-record-update" (tokSpan open)
                   "a record update needs at least one field: `{ ...p, age = 2 }`"
            else do
              bump
              c' <- cur
              if isK TkCloseBrace c'
                then syntaxErrorAt "syntax/empty-record-update" (tokSpan open)
                       "a record update needs at least one field: `{ ...p, age = 2 }`"
                else fields
  checkSpreadSource
  where
    fields = do
      t <- cur
      t1 <- peek 1
      case () of
        _ | isK TkCloseBrace t -> pure ()
          | isK TkVarSym t, "..." `T.isPrefixOf` tokText t -> syntaxError "syntax/spread-not-first"
              "the spread of a record update must be the first item and there can be only one: `{ ...p, a = 1 }`"
          | isSym ".." t -> syntaxError "syntax/update-wildcard" "`..` cannot be used in a record update"
          | isQVName t, isSym ":" t1 -> syntaxError "syntax/record-colon"
              "record construction and update use `=`: `{ ...p, steps = 0 }`; `:` is only for declaring a field's type"
          | isQVName t, isTightSym "." t1 -> syntaxErrorAt "syntax/nested-field-update" (tokSpan t1)
              "a nested field in a record update (`r { a.b = v }` under `OverloadedRecordUpdate`) has no curly notation: nest the updates, `{ ...r, a = { ...r.a, b = v } }`, or write the update in a raw block `[hs| … |]`"
          | isQVName t -> do
              node KFieldBind $ do
                bumpAs KName
                e <- cur
                when (isSym "=" e) (bump >> pExpr)
              c <- cur
              when (isK TkComma c) (bump >> fields)
          | otherwise -> unexpected "a field name"
    -- post-parse check: a constructor is not a spread source
    checkSpreadSource = do
      c <- lastChild
      case c of
        Just (CNode u) | (src : _) <- childNodes u, nodeKind src == KECon, Just sp <- nodeSpan src ->
          softError "syntax/spread-constructor-source" sp
            "the source of a spread cannot be a constructor; to start from a constructor write a record construction: `Config { port = 80, … }`"
        _ -> pure ()

pPrimary :: P ()
pPrimary = do
  t <- cur
  t1 <- peek 1
  case tokKind t of
    TkVarId -> bumpAs KEVar
    TkQVarId -> bumpAs KEVar
    TkConId -> bumpAs KECon
    TkQConId -> bumpAs KECon
    TkUnderscore -> bumpAs KEWild
    k | isLiteralKind k -> bumpAs KELit
    TkRawHs -> bumpAs KERaw
    TkLabel -> bumpAs KELabel
    TkImplicitParam -> bumpAs KEImplicitParam
    TkQuasiQuote -> bumpAs KEQuasiQuote
    TkSplice -> pSplice KESplice
    TkThOpen -> pQuote
    TkOpenUnboxed -> pUnboxed KEUnboxed pExpr
    TkOpenParen -> pParenExpr
    TkOpenBracket
      | quoteBracket t1 -> do
          extensionOff "a quotation bracket (`[| … |]`)" "TemplateHaskell"
          skipGroupAsError
      | otherwise -> do
          t2 <- peek 2
          th <- thQuotesOn
          let quasi = tokKind t1 `elem` [TkVarId, TkQVarId] && not (tokWsBefore t1) && isSym "|" t2 && not (tokWsBefore t2)
          if quasi
            then do
              if not th && tokText t1 `elem` ["e", "d", "t", "p"]
                then extensionOff ("a quotation bracket (`[" <> tokText t1 <> "| … |]`)") "TemplateHaskell"
                else extensionOff ("a quasi-quote (`[" <> tokText t1 <> "| … |]`)") "QuasiQuotes"
              skipGroupAsError
            else pListExpr
    TkOpenBrace
      | isK TkSpread t1 -> pRecordUpdate
      | otherwise -> pBlock BlockPlain
    TkQDo -> mdo
    TkKeyword
      | isKw "mdo" t -> mdo
      | isKw "match" t -> pMatch
      | isKw "if" t -> pMultiIf
      | isKw "fn" t, isK TkOpenBrace t1 -> node KEFnCases $ do
          bump
          group (unexpected "`;`, a line break or `}`") $ void $ pSeqWith (unexpected "`;` or a line break") (\() -> pClause) ()
    TkTick -> do
      th <- thQuotesOn
      let named = not (tokWsBefore t1) && (tokKind t1 `elem` [TkVarId, TkQVarId, TkConId, TkQConId, TkBacktick])
      case () of
        _ | not th -> extensionOff "a name quote (`'f`, `''T`)" "TemplateHaskellQuotes"
          | named -> node KENameQuote (bump >> bumpAs KName)
          | isK TkOpenParen t1, not (tokWsBefore t1) -> node KENameQuote (bump >> pParenOp)
          | otherwise -> syntaxError "syntax/name-quote"
              "a name quote is `'name` for a value or a constructor and `''Name` for a type, the tick touching the name"
    _ | isPrefixSym "$" t || isPrefixSym "$$" t -> extensionOff "a splice (`$name`, `$(…)`)" "TemplateHaskell"
      | isPrefixSym "?" t -> extensionOff "an implicit parameter (`?x`)" "ImplicitParams"
      | isPrefixSym "#" t -> do
          labels <- extOn "OverloadedLabels"
          if labels && isK TkString t1
            then syntaxError "syntax/quoted-label"
                   "a quoted label (`#\"text\"`) has no curly notation: write it in a raw block, `[hs| #\"text\" |]`"
            else extensionOff "a label (`#name`)" "OverloadedLabels"
      | Just msg <- haskellForm t t1 -> syntaxError "syntax/haskell-syntax" msg
      | otherwise -> syntaxError "syntax/expected-expression" ("expected an expression, found " <> describe t)
  where
    -- Haskell notation where an expression is expected
    haskellForm x x1
      | isSym "\\" x, isKw "case" x1 = Just "Haskell's `\\case` is written `match { pat -> e }` (and `\\cases` is `fn { (p, q) -> e }`)"
      | isSym "\\" x = Just "a lambda is written with `=>`: `x => e`, or `(x, y) => e` for several parameters; `\\` is not used"
      | isKw "case" x = Just "Haskell's `case e of` is written `match (e) { pat -> e }`"
      | isKw "do" x = Just "a `do` block is written as a block in braces, without the keyword: `{ a; b }` (a qualified `M.do { … }` keeps its keyword)"
      | isKw "let" x = Just "Haskell's `let … in e` is written as a block: `{ let x = …; e }`"
      | isKw "type" x = Just "a type passed as an argument (`f (type T)`, the `RequiredTypeArguments` extension) has no curly notation: write the call in a raw block `[hs| … |]`"
      | isKw "then" x = Just "`then` is not used: a conditional is `if (c) a else b`; the `then` qualifiers of `TransformListComp` have no curly notation and go in a raw block `[hs| … |]`"
      | otherwise = Nothing
    -- `[|` and `[||`: the bracket directly followed by a symbol starting with `|`
    quoteBracket x = not (tokWsBefore x) && (isSym "|" x || isK TkVarSym x && "||" `T.isPrefixOf` tokText x)
    mdo = node KEMDo $ do
      bump
      b <- cur
      b1 <- peek 1
      case () of
        _ | isK TkOpenBrace b, isK TkSpread b1 -> do
              syntaxError "syntax/body-spread" "the `{` after `mdo` is always a block and cannot be a record update"
              pRecordUpdate
          | isK TkOpenBrace b -> pBlock BlockBody
          | otherwise -> unexpected "`{`"

-- @splice ::= ('$' | '$$') (varid | '(' expr ')')@; the cursor is on the @$@.
pSplice :: NodeKind -> P ()
pSplice k = node k $ do
  dollar <- cur
  th <- extOn "TemplateHaskell"
  inside <- inQuotation
  unless (th || inside) $ softError "syntax/extension-off" (tokSpan dollar)
    "a splice outside a quotation bracket needs the `TemplateHaskell` extension (`TemplateHaskellQuotes` allows a splice only inside a quotation): switch it on with `{-# LANGUAGE TemplateHaskell #-}` in the file header or with `-X TemplateHaskell`"
  bump
  t <- cur
  case tokKind t of
    TkVarId -> bumpAs KEVar
    TkQVarId -> bumpAs KEVar
    TkOpenParen -> node KEParen (group (unexpected "`)`") pExpr)
    _ -> syntaxError "syntax/splice-form" "a splice is written `$name` or `$(expr)` (`$$name`, `$$(expr)` for a typed one)"

-- @thquote@: the content of a quotation bracket is curly notation.
pQuote :: P ()
pQuote = node KEQuote $ quoted $ do
  t <- cur
  let close = if "||" `T.isSuffixOf` tokText t then "`||]`" else "`|]`"
  case tokText t of
    "[d|" -> group (unexpected ("`;`, a line break or " <> close)) $
      void (pSeqWith (unexpected "`;` or a line break") pTopItem (TopState True Nothing))
    "[t|" -> group (unexpected close) pType
    "[p|" -> group (unexpected close) pPat
    _ -> group (unexpected close) pExpr

-- @(# x, y #)@, and one alternative of an unboxed sum: @(# x | #)@, @(# | x #)@
-- (in a type every alternative is written).
pUnboxed :: NodeKind -> P () -> P ()
pUnboxed k item = node k $ group (unexpected "`,`, `|` or `#)`") loop
  where
    separator t = isK TkComma t || isSym "|" t
    loop = do
      t <- cur
      end <- atLimit
      unless end $ if separator t then bump >> loop else do
        item
        t' <- cur
        end' <- atLimit
        when (not end' && separator t') (bump >> loop)

-- @'match' '(' expr ')' '{' seq(alt) '}'@ or @'match' '{' seq(alt) '}'@
pMatch :: P ()
pMatch = do
  m <- mark
  bump
  t <- cur
  case tokKind t of
    TkOpenParen -> do
      group (unexpected "`)`") pExpr
      b <- cur
      if isK TkOpenBrace b then alts else unexpected "`{`"
      wrapFrom m KEMatch
    TkOpenBrace -> alts >> wrapFrom m KEMatchLambda
    _ -> do
      syntaxError "syntax/condition-needs-parens" "the scrutinee of `match` needs parentheses: `match (e) { … }`"
      wrapFrom m KEMatch
  where
    alts = group (unexpected "`;`, a line break or `}`") $ void $ pSeqWith (unexpected "`;` or a line break") (\() -> pAlt) ()

-- @alt ::= pat altrhs [wherec]@
pAlt :: P ()
pAlt = node KAlt $ do
  pPat
  t <- cur
  if isSym "=>" t
    then syntaxError "syntax/fat-arrow-in-alt" "a `match` alternative uses `->`: `pat -> e`; `=>` is only for lambdas"
    else pAltRhs >> pOptWhere

-- @altrhs ::= '->' expr | guardalt {guardalt}@
pAltRhs :: P ()
pAltRhs = do
  t <- cur
  case () of
    _ | isSym "->" t -> node KArrowRhs (bump >> pExpr)
      | isSym "|" t -> guardAlts
      | otherwise -> unexpected "`->` or a guard `|`"

guardAlts :: P ()
guardAlts = do
  t <- cur
  when (isSym "|" t) $ do
    node KGuardAlt $ do
      bump
      pQuals
      a <- cur
      if isSym "=" a
        then syntaxError "syntax/equals-in-alt" "the guards of alternatives and of multiway if are followed by `->`, not `=`"
        else expectSym "->" >>= \ok -> when ok pExpr
    guardAlts

-- @clause ::= '(' list(pat) ')' altrhs [wherec]@
pClause :: P ()
pClause = node KClause $ do
  t <- cur
  if isK TkOpenParen t
    then do
      node KPatList $ group (leftoverIn ")") (commaList (isK TkCloseParen) pPat)
      pAltRhs
      pOptWhere
    else unexpected "a parameter pattern list `(`"

-- @'if' '{' guardalt {guardalt} '}'@; also the error case @if@ without @(@.
pMultiIf :: P ()
pMultiIf = node KEMultiIf $ do
  bump
  t <- cur
  if isK TkOpenBrace t
    then group (unexpected "a guard `|` or `}`") $ do
      skipSemis
      guardAltsSemi
    else syntaxError "syntax/condition-needs-parens" "the condition of `if` needs parentheses: `if (c) a else b`"
  where
    skipSemis = cur >>= \t -> when (isK TkSemi t) (bump >> skipSemis)
    -- lines of a multiway if are separated by automatic semicolons only when
    -- the previous alternative ends a statement; tolerate them
    guardAltsSemi = do
      t <- cur
      when (isSym "|" t) (guardAltOnce >> skipSemis >> guardAltsSemi)
    guardAltOnce = node KGuardAlt $ do
      bump
      pQuals
      expectSym "->" >>= \ok -> when ok pExpr

-- @quals ::= qual {',' qual}@
pQuals :: P ()
pQuals = do
  pQual
  t <- cur
  when (isK TkComma t) (bump >> pQuals)

-- @qual ::= 'let' pat [':' type] ('<-' | '=') expr | expr@
pQual :: P ()
pQual = do
  t <- cur
  ahead <- lookahead
  -- Haskell's `x <- xs`: point at the arrow and say what is missing
  case bareGenerator ahead of
    Just arrow | not (isKw "let" t) -> syntaxErrorAt "syntax/stray-bind-arrow" (tokSpan arrow)
      "a generator or pattern guard starts with `let`: `let x <- xs`"
    _ -> pure ()
  if not (isKw "let" t) then pExpr else do
    m <- mark
    bump
    pPat
    pOptTypeAnn
    a <- cur
    case () of
      _ | isSym "<-" a -> bump >> pExpr >> wrapFrom m KQBind
        | isSym "=" a -> bump >> pExpr >> wrapFrom m KQLet
        | otherwise -> unexpected "`<-` or `=`" >> wrapFrom m KQLet

-- The `<-` of a qualifier, if the tokens run into one before the qualifier
-- ends; bracket groups are skipped as a whole.
bareGenerator :: [Token] -> Maybe Token
bareGenerator ts = case ts of
  [] -> Nothing
  (t : rest)
    | isSym "<-" t -> Just t
    | isK TkComma t || isK TkSemi t || isSym "|" t || isSym "=" t || isSym "->" t -> Nothing
    | isOpener (tokKind t), tokMatch t > tokIndex t -> bareGenerator (dropWhile ((<= tokMatch t) . tokIndex) rest)
    | otherwise -> bareGenerator rest

-- A parenthesised form in operand position.
pParenExpr :: P ()
pParenExpr = do
  t1 <- peek 1
  t2 <- peek 2
  m <- mark
  kind <- group (leftoverIn ")") $ case () of
    _ | isK TkCloseParen t1 -> pure KEUnit
      | isK TkComma t1 -> tupleRest False
      | isPrefixSym "." t1 -> selector >> pure KEFieldSelector
      | isOpTok t1, isK TkCloseParen t2 -> bump >> pure KEOpRef
      | isOpTok t1, not (isK TkBacktick t1 && isSym "=>" t2) -> bump >> pExpr >> pure KERightSection
      | otherwise -> do
          m' <- mark
          (n, endedWithOp) <- exprSeq True
          if endedWithOp then pure KELeftSection else do
            when (n > 0) (wrapFrom m' KEOpSeq)
            setLast LExpr
            t <- cur
            case () of
              _ | isK TkComma t -> tupleRest True
                | isSym ":" t -> bump >> pType >> pure KETyped
                | otherwise -> pure KEParen
  wrapFrom m kind
  where
    -- the cursor is on a comma; @some@: a component has been read
    tupleRest some = do
      t <- cur
      if not (isK TkComma t) then pure (if some then KETuple else KETupleCon) else do
        bump
        t' <- cur
        if isK TkComma t' || isK TkCloseParen t' then tupleRest some else pExpr >> tupleRest True
    selector = do
      bump
      t <- cur
      if isVName t then bumpAs KName >> more else unexpected "a field name"
    more = do
      t <- cur
      when (isTightSym "." t) $ do
        bump
        t' <- cur
        if isVName t' then bumpAs KName >> more else unexpected "a field name"

-- @'[' ']' | '[' expr listrest ']'@
pListExpr :: P ()
pListExpr = do
  m <- mark
  kind <- group (unexpected "`,`, `..`, `|` or `]`") $ do
    t <- cur
    if isK TkCloseBracket t then pure KEList else do
      pExpr
      afterFirst
  wrapFrom m kind
  where
    afterFirst = do
      t <- cur
      case () of
        _ | isSym ".." t -> range
          | isSym "|" t -> comprehension >> pure KEListComp
          | isK TkComma t -> do
              bump
              t' <- cur
              if isK TkCloseBracket t' then pure KEList else do
                pExpr
                d <- cur
                if isSym ".." d then range else elems'
          | otherwise -> pure KEList
    range = do
      bump
      t <- cur
      unless (isK TkCloseBracket t) pExpr
      pure KERange
    elems' = do
      t <- cur
      if not (isK TkComma t) then pure KEList else do
        bump
        t' <- cur
        if isK TkCloseBracket t' then pure KEList else pExpr >> elems'
    comprehension = do
      t <- cur
      when (isSym "|" t) $ do
        node KQuals (bump >> pQuals)
        comprehension

-- ---------------------------------------------------------------------------
-- Patterns

-- @pat ::= cpat {conop cpat}@
pPat :: P ()
pPat = do
  m <- mark
  pCPat
  n <- loop (0 :: Int)
  when (n > 0) (wrapFrom m KPInfix)
  t <- cur
  t1 <- peek 1
  case () of
    _ | isK TkTightLt t -> syntaxError "syntax/angle-in-expression"
          "angle brackets are only for types; a type application in a pattern is written `Con@Type(x)`"
      | tokKind t `elem` [TkVarId, TkConId, TkQConId, TkUnderscore] || isLiteral t ->
          syntaxError "syntax/pattern-juxtaposition" "the arguments of a constructor pattern go in parentheses: `Just(x)`, `Node(l, v, r)`"
      | isK TkVarSym t, tokText t == "+", isK TkInteger t1 -> syntaxError "syntax/n-plus-k-pattern"
          "n+k patterns are not supported (GHC has them only as the deprecated `NPlusKPatterns`): match a variable and use a guard, `n | n >= 1`"
      | isK TkBacktick t, not (backtickIsCon t) -> infixDefinition t
      | isK TkVarSym t || isK TkQVarSym t, tokOcc t /= OccPrefix
      , not (any (`T.isPrefixOf` tokText t) ["=", "<-", "->"]) -> syntaxError "syntax/operator-in-pattern"
          ("`" <> tokText t <> "` is not a constructor operator, so it cannot stand between two patterns (constructor operators start with `:`); an operator is defined in prefix form, `fn (" <> tokText t <> ")(a, b) = …`, not as `a " <> tokText t <> " b = …`")
      | otherwise -> pure ()
  setLast LPat
  where
    loop n = do
      t <- cur
      if isConOp t && (not (isK TkBacktick t) || backtickIsCon t) then bump >> pCPat >> loop (n + 1) else pure n

pCPat :: P ()
pCPat = do
  t <- cur
  t1 <- peek 1
  case () of
    _ | isPrefixSym "-" t, isK TkInteger t1 || isK TkFloat t1 -> node KPNeg (bump >> bumpAs KPLit)
      | isCon t -> do
          m <- mark
          bumpAs KPCon
          p0 <- position
          typeApps
          p1 <- position
          a <- cur
          case tokKind a of
            TkOpenParen -> do
              node KPatList $ group (leftoverIn ")") (commaList (isK TkCloseParen) pPat)
              wrapFrom m KPConApp
            TkOpenBrace -> do
              group (unexpected "`,` or `}`") fieldPats
              wrapFrom m KPRecord
            _ ->
              -- a constructor pattern with type applications needs its argument list
              when (p1 > p0) $ do
                syntaxErrorAt "syntax/pattern-type-application" (tokSpan t)
                  "a constructor pattern with a type application must have an argument list: `Con@Type(x)`"
                wrapFrom m KPConApp
      | otherwise -> pAPat
  where
    typeApps = do
      t <- cur
      when (isTightSym "@" t) (bump >> pAType >> typeApps)
    fieldPats = do
      t <- cur
      t1 <- peek 1
      case () of
        _ | isK TkCloseBrace t -> pure ()
          | isSym ".." t -> bump
          | isQVName t, isSym ":" t1 -> syntaxError "syntax/record-colon"
              "fields of a record pattern use `=`: `Person { name = n }`; `:` is only for declaring a field's type"
          | isQVName t -> do
              node KFieldPat $ do
                bumpAs KName
                e <- cur
                when (isSym "=" e) (bump >> pPat)
              c <- cur
              when (isK TkComma c) (bump >> fieldPats)
          | otherwise -> unexpected "a field name"

pAPat :: P ()
pAPat = do
  t <- cur
  t1 <- peek 1
  t2 <- peek 2
  case tokKind t of
    k | k `elem` [TkVarId, TkBacktick] -> do
      m <- mark
      bumpAs KPVar
      a <- cur
      when (isTightSym "@" a) (bump >> pCPat >> wrapFrom m KPAs)
    TkUnderscore -> bumpAs KPWild
    k | isLiteralKind k -> bumpAs KPLit
    TkRawHs -> bumpAs KPRaw
    TkQuasiQuote -> bumpAs KPQuasiQuote
    TkSplice -> pSplice KPSplice
    TkOpenUnboxed -> pUnboxed KPUnboxed pPat
    TkOpenBracket -> node KPList $ group (leftoverIn "]") (commaList (isK TkCloseBracket) pPat)
    TkOpenParen
      | isK TkCloseParen t1 -> node KPUnit (group (pure ()) (pure ()))
      | tokView t -> node KPView $ group (unexpected "`)`") $ do
          pExpr
          ok <- expectSym "->"
          when ok pPat
      | tokKind t1 `elem` [TkVarSym, TkQVarSym], isK TkCloseParen t2 -> do
          syntaxErrorAt "syntax/operator-binding" (tokSpan t1)
            ("an operator is not a pattern: define it with `fn`, as in `fn (" <> tokText t1 <> ")(a, b) = …` or `fn (" <> tokText t1 <> ")() = e`, and give a parameter an ordinary name, which can be used as an operator in backticks")
          skipGroupAsError
      | tokKind t1 `elem` [TkConSym, TkQConSym] -> do
          syntaxErrorAt "syntax/operator-constructor-prefix" (tokSpan t1)
            ("in a pattern an operator constructor is written between its operands, `a " <> tokText t1 <> " b`; its prefix form and its record form (`(" <> tokText t1 <> ") { … }`) have no curly notation (write the pattern in a raw block `[hs| … |]`)")
          skipGroupAsError
      | otherwise -> do
          m <- mark
          kind <- group (leftoverIn ")") $ do
            pPat
            c <- cur
            case () of
              _ | isK TkComma c -> tupleRest >> pure KPTuple
                | isSym ":" c -> bump >> pType >> pure KPSig
                | isK TkSemi c -> do
                    syntaxError "syntax/or-pattern"
                      "an or-pattern (`(p1; p2)`, the `OrPatterns` extension) has no curly notation: write one alternative for each pattern, or the pattern in a raw block `[hs| … |]`"
                    pure KPParen
                | otherwise -> pure KPParen
          wrapFrom m kind
    _ | isPrefixSym "!" t -> node KPBang (bump >> pAPat)
      | isPrefixSym "~" t -> node KPLazy (bump >> pAPat)
      | isPrefixSym "@" t -> node KPTypeAbs (bump >> pAType)
      | isCon t -> pCPat
      | otherwise -> syntaxError "syntax/expected-pattern" ("expected a pattern, found " <> describe t)
  where
    tupleRest = do
      c <- cur
      when (isK TkComma c) (bump >> pPat >> tupleRest)

-- ---------------------------------------------------------------------------
-- Types

-- @type ::= 'forall' {tvb} ('.' | '->') type | btype ['=>' type | arrow type]@
pType :: P ()
pType = do
  t <- cur
  if isKw "forall" t
    then node KTForall $ do
      bump
      pForallBinders
      d <- cur
      case () of
        _ | isSym "." d || isSym "->" d -> bump >> pType
          | isK TkSemi d, tokAuto d -> syntaxError "syntax/newline-before-context-keyword"
              "no line break allowed in the binder list of `forall`: put the variables and the `.` on one line (when the next line starts with an identifier, the line break ends the statement)"
          | otherwise -> unexpected "`.`"
    else do
      m <- mark
      pBType
      a <- cur
      linear <- extOn "LinearTypes"
      case () of
        _ | isSym "=>" a -> bump >> pType >> wrapFrom m KTQual
          | isSym "->" a -> bump >> pType >> wrapFrom m KTFun
          -- a linear arrow: `a %1 -> b`, `a %m -> b`
          | linear, isPrefixSym "%" a -> do
              node KTMult (bump >> pAType)
              ok <- expectSym "->"
              when ok pType
              wrapFrom m KTFun
          | otherwise -> pure ()
  setLast LType

-- @{tvb}@ with @tvb ::= tyvar | '(' tyvar ':' kind ')' | '{' tyvar '}'@
pForallBinders :: P ()
pForallBinders = do
  t <- cur
  case tokKind t of
    k | k `elem` [TkVarId, TkBacktick] -> checkTyVarName t >> bumpAs KTVar >> pForallBinders
    TkOpenParen -> do
      node KTvBinder $ group (unexpected "`)`") $ do
        v <- cur
        if isVName v then checkTyVarName v >> bumpAs KTVar else unexpected "a type variable"
        ok <- expectSym ":"
        when ok pType
      pForallBinders
    TkOpenBrace -> do
      node KTvBinder $ group (unexpected "`}`") $ do
        v <- cur
        if isVName v then checkTyVarName v >> bumpAs KTVar else unexpected "a type variable"
      pForallBinders
    _ -> pure ()

-- @btype ::= tapp {tyop tapp}@
pBType :: P ()
pBType = do
  m <- mark
  pTApp
  n <- loop (0 :: Int)
  when (n > 0) (wrapFrom m KTInfix)
  t <- cur
  case () of
    _ | isPrefixSym "~" t || isPrefixSym "!" t -> syntaxError "syntax/operator-spacing"
          ("`" <> tokText t <> "` has whitespace on one side and none on the other: put whitespace on both sides of the operator, or on neither")
      | isCon t || (isK TkVarId t && not (isCtxKw "via" t)) || isLiteral t
          || ((isK TkOpenParen t || isK TkOpenBracket t) && not (tokFirstOnLine t)) ->
          syntaxError "syntax/type-juxtaposition" "type application is written `Map<k, v>` (arguments in angle brackets, separated by commas), not juxtaposition"
      | otherwise -> pure ()
  where
    loop n = do
      t <- cur
      t1 <- peek 1
      linear <- extOn "LinearTypes"
      case () of
        _ | isK TkTick t, isK TkConSym t1 -> bump >> bump >> pTApp >> loop (n + 1)
          | linear, isPrefixSym "%" t -> pure n
          | isTySym t || isK TkBacktick t, not (tokOcc t == OccPrefix && tokText t `elem` ["~", "!"]) -> do
              noStar <- extOn "NoStarIsType"
              when (tokText t `elem` ["<*>", "*>", "<*"] || tokText t == "*" && not noStar) $ syntaxError "syntax/star-kind"
                "write the kind `*` as `Type` (`*` next to an angle bracket fuses into the operators `<*>`, `*>`); the type operator `*` of `GHC.TypeLits` needs `NoStarIsType` in the file header"
              bump
              pTApp
              loop (n + 1)
          | otherwise -> pure n

-- @tapp ::= atype {TIGHT_LT targ {',' targ} CLOSE_ANGLE | TIGHT_AT atype}@
pTApp :: P ()
pTApp = do
  m <- mark
  pAType
  loop m
  where
    loop m = do
      t <- cur
      case () of
        _ | isK TkTightLt t -> do
              node KTypeArgs (angleGroup args)
              wrapFrom m KTApp
              loop m
          | isTightSym "@" t -> bump >> pAType >> wrapFrom m KTKindApp >> loop m
          | otherwise -> pure ()
    args = do
      m <- mark
      pType
      t <- cur
      when (isSym ":" t) (bump >> pType >> wrapFrom m KTypeArg)
      c <- cur
      when (isK TkComma c) (bump >> args)

pAType :: P ()
pAType = do
  t <- cur
  t1 <- peek 1
  t2 <- peek 2
  case tokKind t of
    TkConId -> bumpAs KTCon
    TkQConId -> bumpAs KTCon
    k | k `elem` [TkVarId, TkBacktick] -> checkTyVarName t >> bumpAs KTVar
    TkUnderscore -> bumpAs KTWild
    k | isLiteralKind k -> bumpAs KTLit
    TkRawHs -> bumpAs KTRaw
    TkQuasiQuote -> bumpAs KTQuasiQuote
    TkSplice -> pSplice KTSplice
    TkOpenUnboxed -> pUnboxed KTUnboxed pType
    TkTick
      | tokText t == "''" -> syntaxError "syntax/expected-type"
          "`''T` is a Template Haskell name quote, which is an expression and cannot stand where a type is expected"
      | isCon t1 -> node KTPromoted (bump >> bumpAs KTCon)
      | isK TkOpenBracket t1 || isK TkOpenParen t1 -> node KTPromoted (bump >> pAType)
      | otherwise -> syntaxError "syntax/expected-type" "`'` must be followed by a constructor name, `[` or `(` (the DataKinds promotion tick)"
    TkOpenBracket -> node KTList $ group (leftoverIn "]") (commaList (isK TkCloseBracket) pType)
    TkOpenParen -> do
      m <- mark
      kind <- group (leftoverIn ")") $ case () of
        _ | isK TkCloseParen t1 -> pure KTUnit
          | isK TkComma t1 -> commas >> pure KTTupleCon
          | (isTySym t1 || isSym "->" t1), isK TkCloseParen t2 -> bump >> pure KTOpRef
          | isK TkTick t1, isK TkConSym t2 -> bump >> bump >> pure KTOpRef
          | isK TkImplicitParam t1 -> do
              implicit
              c <- cur
              if isK TkComma c then tupleRest >> pure KTTuple else pure KTParen
          | isPrefixSym "?" t1 -> do
              extensionOff "an implicit-parameter constraint (`(?x : T)`)" "ImplicitParams"
              pure KTParen
          | otherwise -> do
              pType
              c <- cur
              case () of
                _ | isK TkComma c -> tupleRest >> pure KTTuple
                  | isSym ":" c -> bump >> pType >> pure KTKindSig
                  | otherwise -> pure KTParen
      wrapFrom m kind
    _ | isSym "*" t -> syntaxError "syntax/star-kind"
          "write the kind `*` as `Type` (`*` next to an angle bracket fuses into the operators `<*>`, `*>`); the type operator `*` of `GHC.TypeLits` needs `NoStarIsType` in the file header"
      | tokText t == "\8704" -> syntaxError "syntax/expected-type"
          "expected a type, found `\8704`: the `UnicodeSyntax` spellings of reserved words are not available, write `forall`"
      | otherwise -> syntaxError "syntax/expected-type" ("expected a type, found " <> describe t)
  where
    commas = cur >>= \c -> when (isK TkComma c) (bump >> commas)
    -- an implicit-parameter constraint: `?x : type`, alone or among other constraints
    implicit = node KTImplicit $ do
      bump
      ok <- expectSym ":"
      when ok pType
    element = do
      x <- cur
      if isK TkImplicitParam x then implicit else pType
    tupleRest = do
      c <- cur
      when (isK TkComma c) (bump >> element >> tupleRest)

-- ---------------------------------------------------------------------------
-- Duplicate definitions in one let group

-- | Report variables bound twice by @let@ declarations of the same group:
-- adjacent declaration statements of a block, a @where@ body, or the top
-- level.
duplicateLets :: Node -> [Diagnostic]
duplicateLets = go
  where
    go n = here n ++ concatMap go (childNodes n)
    here n = case nodeKind n of
      KEBlock -> concatMap dupes (runs (childNodes n))
      KDeclBody -> conditional n
      KModule -> conditional n
      KEQuote -> conditional n
      _ -> []
    -- the branches of a preprocessor conditional may define the same name
    conditional n
      | any ((== KDCpp) . nodeKind) (childNodes n) = []
      | otherwise = dupes (childNodes n)
    -- an implicit-parameter binding is a group of its own
    grouped k = isDeclStmtKind k && k /= KDImplicit
    runs ns = case dropWhile (not . grouped . nodeKind) ns of
      [] -> []
      xs -> let (r, rest) = span (grouped . nodeKind) xs in r : runs rest
    dupes ds =
      let binders = sortOn tokIndex (concat [letBinders d | d <- ds, nodeKind d == KDLet])
          step (seen, out) t = case M.lookup (tokText t) seen of
            Just _ -> (seen, mk t : out)
            Nothing -> (M.insert (tokText t) t seen, out)
      in reverse (snd (foldl step (M.empty, []) binders))
    mk t = mkError "syntax/duplicate-let" (tokSpan t)
      ("`" <> tokText t <> "` is defined twice in the same `let` group: adjacent `let`s form one group of mutually recursive definitions and cannot define a name twice; to shadow, choose another name")
    letBinders d = case [p | p <- childNodes d, isPatKind (nodeKind p), nodeKind p /= KError] of
      (p : _) -> patBinders p
      [] -> []

-- | The variables a pattern node binds (the tokens of their binding
-- occurrences), in source order.
patBinders :: Node -> [Token]
patBinders p = case nodeKind p of
  KPVar -> [t | t <- childTokens p, tokKind t == TkVarId]
  KPView -> concatMap patBinders (take 1 (reverse (filter (isPat . nodeKind) (childNodes p))))
  KPSig -> concatMap patBinders (take 1 (childNodes p))
  KPConApp -> concatMap patBinders (concat [childNodes l | l <- childNodes p, nodeKind l == KPatList])
  KPRecord -> concatMap field [f | f <- childNodes p, nodeKind f == KFieldPat]
  KPTypeAbs -> []
  KError -> []
  _ -> concatMap patBinders (filter (isPat . nodeKind) (childNodes p))
  where
    isPat k = isPatKind k && k /= KError
    field f = case filter (isPat . nodeKind) (childNodes f) of
      [] -> [t | nm <- childNodes f, nodeKind nm == KName, t <- childTokens nm, tokKind t == TkVarId]
      ps -> concatMap patBinders ps
