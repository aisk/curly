-- |
-- Module      : Curly.Parser
-- Description : The curly parser
--
-- A hand-written recursive descent parser with bounded lookahead, no
-- backtracking and no symbol table.  The result is a lossless
-- syntax tree ("Curly.Cst").  Infrastructure (cursor, tree
-- building, error recovery) is in "Curly.Parser.Monad".
--
-- The parser never fails: diagnostics are accumulated, after an error it
-- resynchronises at a statement boundary (a @;@ on the same bracket level) or
-- at the closer of the enclosing bracket group, and the skipped tokens stay
-- in the tree.
--
-- Infix expressions are kept as flat sequences ('KEOpSeq', 'KPInfix',
-- 'KTInfix'): operator fixities of other modules are unknown.
--
-- All diagnostics of this module have rule identifiers @syntax/...@.  The
-- syntax that Haskell or an earlier version of curly has and curly has not
-- is recognised where it is likely to be typed, and the message says what
-- to write instead.
module Curly.Parser
  ( ParseResult (..)
  , parseModule
  , parseTokens
  , backtickIsCon
  ) where

import Control.Monad (forM_, unless, void, when)
import Data.Array (Array, elems)
import Data.Char (isUpper)
import Data.List (isPrefixOf, sort, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Control (controlChecks, dropsResult, formChecks)
import Curly.Cst
import Curly.Diagnostic
import Curly.Lexer
import Curly.Parser.Monad
import Curly.Position
import Curly.Token

data ParseResult = ParseResult
  { parseTree        :: Node             -- ^ root, kind 'KModule'; lossless
  , parseTokenArray  :: Array Int Token
  , parseDiagnostics :: [Diagnostic]     -- ^ lexer and parser diagnostics in source order
  }

-- | Lex and parse a source file.
parseModule :: Text -> ParseResult
parseModule = parseTokens . lexSource

-- | Parse an already lexed file.
parseTokens :: LexResult -> ParseResult
parseTokens lx =
  let toks = lexTokens lx
      ((), children, diags) = runP toks pModule
      eof = [CTok t | t <- elems toks, tokKind t == TkEOF]
      root = Node KModule (children ++ eof)
  in ParseResult
       { parseTree = root
       , parseTokenArray = toks
       , parseDiagnostics = sortDiagnostics
           (withoutCascades (lexDiagnostics lx ++ diags) (duplicates root ++ exportChecks root ++ formChecks root) (controlChecks root))
       }

-- One mistake, one diagnostic: what the lexer says about the `::` of a
-- Haskell signature is said by the parser about the signature, and the
-- checks of loops and jumps say nothing about a line the parser could not
-- read.
withoutCascades :: [Diagnostic] -> [Diagnostic] -> [Diagnostic] -> [Diagnostic]
withoutCascades first checks control =
  [d | d <- first, not (diagRule d == "lex/double-colon" && line d `elem` signatures)]
    ++ checks
    ++ [d | d <- control, line d `notElem` unread]
  where
    line = posLine . spanStart . diagSpan
    signatures = [line d | d <- first, diagRule d == "syntax/signature"]
    unread = [line d | d <- first, isError d]

-- ---------------------------------------------------------------------------
-- Token predicates

isK :: TokenKind -> Token -> Bool
isK = tokIs

isSym :: Text -> Token -> Bool
isSym = tokIsSym

isKw :: Text -> Token -> Bool
isKw = tokIsKw

-- Haskell's @::@, which the lexer has reported.
isDoubleColon :: Token -> Bool
isDoubleColon t = tokKind t == TkConSym && tokText t == "::"

-- A contextual keyword: an identifier with this spelling.
isCtxKw :: Text -> Token -> Bool
isCtxKw s t = tokKind t == TkVarId && tokText t == s

isPrefixSym, isTightSym :: Text -> Token -> Bool
isPrefixSym s t = isSym s t && tokOcc t == OccPrefix
isTightSym s t = isSym s t && tokOcc t == OccTight

-- A backtick token that escapes an identifier, as opposed to an operator.
isEscapedName :: Token -> Bool
isEscapedName t = isK TkBacktick t && not (escapedOperator t)

escapedOperator :: Token -> Bool
escapedOperator t = isK TkBacktick t && maybe False (isSymChar . snd) (T.unsnoc (backtickBody t))

isVName, isQVName, isCon, isLiteral :: Token -> Bool
isVName t = isK TkVarId t || isEscapedName t && not (backtickIsCon t)
isQVName t = isVName t || isK TkQVarId t
isCon t = tokKind t `elem` [TkConId, TkQConId]
isLiteral t = isLiteralKind (tokKind t)

-- An operator in an expression.  Prefix occurrences of the
-- sensitive symbols are not binary operators.
isOpTok :: Token -> Bool
isOpTok t = case tokKind t of
  TkVarSym -> not (tokOcc t == OccPrefix && tokText t `elem` ["-", "!", "."])
  TkConSym -> True
  TkQVarSym -> True
  TkQConSym -> True
  TkBacktick -> escapedOperator t
  _ -> False

-- A constructor operator.
isConOp :: Token -> Bool
isConOp t = tokKind t `elem` [TkConSym, TkQConSym] || escapedOperator t && T.take 1 (backtickBody t) == ":"

-- An operator in a type.
isTySym :: Token -> Bool
isTySym t = tokKind t `elem` [TkVarSym, TkConSym, TkQVarSym, TkQConSym] || escapedOperator t

-- Tokens that can only be the start of an operand (used to detect juxtaposition).
startsOperand :: Token -> Bool
startsOperand t = case tokKind t of
  TkVarId -> True; TkConId -> True; TkQVarId -> True; TkQConId -> True; TkUnderscore -> True
  TkInteger -> True; TkFloat -> True; TkChar -> True; TkString -> True; TkStrOpen -> True
  TkOpenBracket -> True; TkTick -> True; TkQuasiQuote -> True; TkSplice -> True
  TkThOpen -> True
  TkKeyword -> tokText t `elem` ["if", "match", "fn", "return", "while"]
  _ -> False

-- Is the name between the backticks a constructor name?
backtickIsCon :: Token -> Bool
backtickIsCon t = case T.uncons (T.takeWhileEnd (/= '.') (backtickBody t)) of
  Just (c, _) -> isUpper c
  Nothing -> False

describe :: Token -> Text
describe t = case tokKind t of
  TkEOF -> "end of file"
  TkSemi | tokAuto t -> "line break (the statement ends here)"
  TkKeyword -> "keyword `" <> tokText t <> "`"
  _ -> "`" <> T.take 40 (tokText t) <> "`"

-- ---------------------------------------------------------------------------
-- Generic error helpers

-- | Report the current token as unexpected, with a targeted message where the
-- situation is recognisable.
unexpected :: Text -> P ()
unexpected what = do
  t <- cur
  t1 <- peek 1
  l <- getLast
  let glued = [r | tokKind t `elem` [TkVarSym, TkConSym], r <- ["=>", "->", "<-", "="], r `T.isPrefixOf` tokText t]
  case () of
    _ | isKw "else" t -> syntaxError "syntax/else-without-if"
          "this `else` has no matching `if`: `when(c) { … }` takes no `else`; for two branches write `if (c) { … } else { … }`"
      | isKw "where" t, isK TkOpenBrace t1 -> syntaxError "syntax/where-block"
          "there is no `where { … }` block: put local definitions into the body, `{ let x = …; e }`; `where` is only followed by constraints"
      | l == LExpr, isSym "->" t -> syntaxError "syntax/thin-arrow-lambda"
          "a lambda uses `=>`: `x => e`; `->` is only for `match` alternatives and function types"
      | isKw "where" t, l == LExpr -> syntaxError "syntax/where-block"
          "`where` does not start local definitions: put them into the body, `{ let x = …; e }`; `where` is only followed by constraints, in front of the body"
      | l == LExpr, isSym ":" t -> syntaxError "syntax/annotation-needs-parens"
          "a type annotation on an expression needs parentheses: `(e : T)`"
      | isK TkComma t, what == "`;` or a line break" -> syntaxError "syntax/unexpected-token"
          "unexpected `,`: statements, declarations and the branches of a `match` are separated by line breaks or `;`"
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

-- A comma-separated list in brackets, as a node.
pListNode :: NodeKind -> TokenKind -> P () -> P ()
pListNode k close item = node k $ group (leftoverIn closer) (commaList (isK close) item)
  where closer = case close of TkCloseParen -> ")"; TkCloseBracket -> "]"; _ -> "}"

parenList, braceList :: NodeKind -> P () -> P ()
parenList k = pListNode k TkCloseParen
braceList k = pListNode k TkCloseBrace

-- Statements in braces.
pBraced :: P () -> P ()
pBraced item = group (unexpected "`;`, a line break or `}`") $
  pSeqWith (unexpected "`;` or a line break") (\() -> item) ()

-- Is the token a @{@ (or another opener) that continues the line?
opensHere :: TokenKind -> Token -> Bool
opensHere k t = isK k t && not (tokFirstOnLine t)

-- ---------------------------------------------------------------------------
-- Module level

data TopState = TopState
  { tsSeenDecl :: !Bool            -- a declaration other than an import or an export list has been seen
  , tsPrev     :: !(Maybe NodeKind)
  }

pModule :: P ()
pModule = do
  headerPragmas
  t <- cur
  t1 <- peek 1
  let hasHeader = isKw "module" t || isCtxKw "export" t && isKw "module" t1
  when hasHeader (pModuleHeader (isKw "module" t))
  void (pSeqWith (unexpected "`;` or a line break" >> itemColumn >>= skipDeeperLines) topItem
          (TopState False (if hasHeader then Just KModuleHeader else Nothing)))
  -- a stray closer or anything else the sequence could not place
  rest <- atLimit
  unless rest skipToSync

-- A declaration; after one with a syntax error, the lines that follow and
-- are indented further than its first line belong to it.
topItem :: TopState -> P TopState
topItem st = do
  first <- cur
  before <- diagnosticCount
  st' <- pTopItem st
  after <- diagnosticCount
  panic <- inPanic
  when (panic || after > before) (skipDeeperLines (posCol (spanStart (tokSpan first))))
  pure st'

-- The file header: @OPTIONS_GHC@ pragmas.
headerPragmas :: P ()
headerPragmas = do
  t <- cur
  case tokKind t of
    TkSemi -> bump >> headerPragmas
    TkPragma -> do
      case pragmaName t of
        "OPTIONS_GHC"
          | any ("-X" `T.isPrefixOf`) (T.words (tokText t)) -> softError "syntax/language-pragma" (tokSpan t) fixedDialect
          | otherwise -> pure ()
        "LANGUAGE" -> softError "syntax/language-pragma" (tokSpan t) fixedDialect
        _ -> softError "syntax/pragma" (tokSpan t) (pragmaAdvice t)
      bumpAs KFilePragma
      headerPragmas
    _ -> pure ()
  where
    fixedDialect = "curly has one fixed set of language extensions, and a file does not choose its own: remove this; `OverloadedStrings` is the one switch, and it is set for the project in curly.toml (`overloaded-strings = true`)"

pragmaAdvice :: Token -> Text
pragmaAdvice t = case pragmaName t of
  "INLINE" -> "write `@inline` in front of the definition"
  "NOINLINE" -> "write `@noinline` in front of the definition"
  "INLINABLE" -> "write `@inlinable` in front of the definition"
  "INLINEABLE" -> "write `@inlinable` in front of the definition"
  "SPECIALIZE" -> "write `@specialize(T)` in front of the definition"
  "SPECIALISE" -> "write `@specialize(T)` in front of the definition"
  "DEPRECATED" -> "write `@deprecated(\"…\")` in front of the declaration"
  "MINIMAL" -> "write `@minimal(f | g)` in front of the class"
  "OVERLAPPING" -> "write `@overlapping` in front of the instance"
  "OVERLAPPABLE" -> "write `@overlappable` in front of the instance"
  "OVERLAPS" -> "write `@overlaps` in front of the instance"
  "UNPACK" -> "write `@unpack` in front of the field's type"
  "LANGUAGE" -> "the set of language extensions is fixed; remove this pragma"
  name -> "the pragma `" <> name <> "` is not available in curly; what needs it goes into a Haskell module of the same package"

pModuleHeader :: Bool -> P ()
pModuleHeader plain = node KModuleHeader $ do
  unless plain bump
  bump
  pModId
  t <- cur
  when (isK TkOpenParen t) $ do
    softError "syntax/export-list" (tokSpan t)
      "a module header has no export list: write `export` in front of each declaration that is public (`export fn f…`), or `export { a, b }` for other names"
    skipGroupAsError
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
      softError "syntax/newline-before-context-keyword" (tokSpan t)
        "no line break allowed here: the module name must be on the same line as the preceding keyword"
      bump
      bumpAs KName
    else unexpected "a module name"

-- @entity ::= name ['(' ('..' | names) ')'] | 'type' name | 'pattern' name@
pEntity :: P ()
pEntity = node KEntity $ do
  t <- cur
  if isKw "module" t
    then syntaxError "syntax/export-module" "to export everything a module provides write `export import M`"
    else do
      t1 <- peek 1
      if isKw "type" t then bump
        else when (isCtxKw "pattern" t && not (isK TkComma t1 || isK TkCloseBrace t1 || isK TkSemi t1)) bumpKeyword
      ok <- pEntityName
      t' <- cur
      when (ok && isK TkOpenParen t') $ parenList KSubList $ do
        d <- cur
        if isSym ".." d then bump else void pEntityName

-- A name in an import or export list: identifier, constructor, backtick escape or @( op )@.
pEntityName :: P Bool
pEntityName = do
  t <- cur
  case tokKind t of
    TkBacktick | escapedOperator t -> syntaxError "syntax/operator-name"
      ("an operator in a list is written in parentheses: `(" <> backtickBody t <> ")`") >> pure False
    k | k `elem` [TkVarId, TkQVarId, TkConId, TkQConId, TkBacktick] -> bumpAs KName >> pure True
    TkOpenParen -> pParenOp >> pure True
    _ -> unexpected "a name" >> pure False

-- @( op )@ as a name.
pParenOp :: P ()
pParenOp = node KParenOp $ group (unexpected "`)`") $ do
  t <- cur
  if isOpTok t || isK TkVarSym t then bump else unexpected "an operator"

-- @['export'] 'import' modid ['as' modid] [['hiding'] '{' entities '}']@
pImport :: Mark -> Mods -> P ()
pImport m mods = do
  bump
  t0 <- cur
  t1 <- peek 1
  case () of
    _ | isCtxKw "qualified" t0 -> syntaxError "syntax/import-qualified"
          "`qualified` is not used: `import M as N` is a qualified import (`import M as M` keeps the full name)"
      | isCtxKw "safe" t0, isCon t1 -> syntaxError "syntax/import-form" "`safe` imports (Safe Haskell) are not available: remove `safe`"
      | isK TkString t0 -> syntaxError "syntax/import-form"
          "an import cannot name its package: choose the package in the .cabal file"
      | otherwise -> pure ()
  pModId
  q <- cur
  when (isCtxKw "qualified" q) $ syntaxError "syntax/import-qualified"
    "`qualified` is not used: `import M as N` is a qualified import"
  a <- cur
  when (isCtxKw "as" a) (bump >> pModId)
  when (isCtxKw "as" a && isJust (mExport mods)) $ softError "syntax/export-import-alias" (tokSpan a)
    "`export import` cannot rename the module: a qualified import brings no names that could be exported"
  h <- cur
  when (isCtxKw "hiding" h) bump
  when (isCtxKw "hiding" h && isCtxKw "as" a) $ softError "syntax/import-alias-hiding" (tokSpan h)
    "`as` and `hiding` do not go together: `import M as N` brings only qualified names, of which none need to be hidden"
  b <- cur
  case () of
    _ | opensHere TkOpenBrace b -> braceList KEntityList pEntity
      | opensHere TkOpenParen b -> syntaxError "syntax/import-list" "the list of an import is written in braces: `import M { a, B(..) }`"
      | isCtxKw "hiding" h -> unexpected "`{`"
      | otherwise -> pure ()
  wrapFrom m KImport

pTopItem :: TopState -> P TopState
pTopItem st = do
  m <- mark
  start <- cur
  mods <- pModifiers
  t <- cur
  t1 <- peek 1
  let afterImport = tsPrev st == Just KImport
      decl k = pure st { tsSeenDecl = True, tsPrev = Just k }
  case tokKind t of
    TkKeyword
      | isKw "import" t -> do
          when (tsSeenDecl st) $ softError "syntax/import-after-declaration" (tokSpan t)
            "`import` must come before all declarations"
          checkMods "an import" [] True False mods
          pImport m mods
          pure st { tsPrev = Just KImport }
      | isKw "module" t -> do
          syntaxError "syntax/misplaced-module-header" "the module header `module M` may only appear at the start of the file (after an `OPTIONS_GHC` pragma)"
          pure st
      | isKw "data" t, isKw "instance" t1 -> pDataInstance m mods >> decl KDDataInstance
      | isKw "newtype" t, isKw "instance" t1 -> pDataInstance m mods >> decl KDDataInstance
      | isKw "data" t -> pData m mods >> decl KDData
      | isKw "newtype" t -> pData m mods >> decl KDNewtype
      | isKw "type" t -> pTypeDecl m mods >> decl KDTypeAlias
      | isKw "class" t -> pClass m mods >> decl KDClass
      | isKw "instance" t -> pInstance m mods >> decl KDInstance
      | isKw "foreign" t -> syntaxError "syntax/foreign"
          "a foreign function is declared in a Haskell module of the same package and imported from there" >> pure st
      | isKw "default" t -> syntaxError "syntax/default" "`default` declarations are not available" >> pure st
      | isKw "deriving" t -> do
          syntaxError "syntax/standalone-deriving" "a separate instance is written `instance deriving C<T>`; the `deriving` of a type goes in its head, before the `{`: `data T deriving Show { … }`"
          pure st
    TkOpenBrace | isJust (mExport mods) -> do
      checkMods "an export list" [] True False mods
      braceList KEntityList pEntity
      wrapFrom m KExportList
      pure st { tsPrev = Just KExportList }
    TkSplice -> noMods mods >> pSplice KESplice >> wrapFrom m KDSplice >> decl KDSplice
    TkQuasiQuote -> noMods mods >> bumpAs KEQuasiQuote >> wrapFrom m KDSplice >> decl KDSplice
    TkVarId | isCtxKw "pattern" t, tokKind t1 == TkConId -> syntaxError "syntax/pattern-synonym"
      "pattern synonyms are defined in a Haskell module of the same package; curly can import them (`import M { pattern X }`) and use them" >> pure st
    TkVarId | tokFirstOnLine t, afterImport, tokText t `elem` ["as", "hiding"], isCon t1 || isK TkOpenBrace t1 -> do
      syntaxError "syntax/newline-before-context-keyword"
        ("`" <> tokText t <> "` cannot be preceded by a line break: put it on the same line as `import M`")
      pure st
    TkOpenBrace | tokFirstOnLine t -> do
      behindTry <- afterTry
      if isSym "-" t1 && not (tokWsBefore t1)
        then syntaxErrorAt "syntax/haskell-syntax" (spanUnion (tokSpan t) (tokSpan t1)) haskellComment
        else syntaxError "syntax/brace-on-new-line"
               (if behindTry then tryBraceOnNewLine
                else "`{` cannot start a new line: the `{` of a list or a body must be on the same line as what precedes it")
      pure st
    _ -> do
      handled <- pCommonDecl AtTop m mods
      if handled then decl KDFn else do
        if tokIndex t == tokIndex start then topLevelGarbage else unexpected "a declaration"
        pure st
  where noMods mods = checkMods "a splice" [] False False mods

-- | What declares a type, a class, an instance or a function in other
-- languages, with what curly has for it.
foreignDeclarations :: [(Text, Text)]
foreignDeclarations =
  [ ("struct", record), ("record", record)
  , ("enum", "a type with several forms is declared with `data`: `data Color { Red, Green }`")
  , ("union", "a type with several forms is declared with `data`: `data Shape { Circle(Double), Square(Double) }`")
  , ("interface", cls), ("trait", cls), ("protocol", cls)
  , ("impl", "the functions of a class for a type are given in an instance: `instance Shape<Circle> { … }`")
  , ("def", function), ("function", function), ("func", function), ("fun", function)
  ]
  where
    record = "a type with named fields is declared with `data`: `data Point { x: Int, y: Int }`"
    cls = "functions that several types provide are declared in a class: `class Shape<a> { fn area(shape: a): Double }`"
    function = "a function is declared with `fn`: `fn f(x: Int): Int = …`"

haskellComment :: Text
haskellComment = "a comment is written `/* … */`, or with `//` up to the end of the line; `{- … -}` is not used"

hashComment :: Text
hashComment = "a comment starts with `//`: `// text`; `#` is an operator"

-- Something at declaration level that is not a declaration.
topLevelGarbage :: P ()
topLevelGarbage = do
  t <- cur
  t1 <- peek 1
  t3 <- peek 3
  ahead <- lookahead
  let untilSemi = takeWhile (not . isK TkSemi) ahead
      hasEq = any (isSym "=") untilSemi
  case () of
    _ | isVName t, isSym ":" t1 || isK TkComma t1 || isDoubleColon t1 -> signature
      | isK TkOpenParen t, isSym ":" t3 || isK TkComma t3 || isDoubleColon t3 -> signature
      | isK TkPragma t -> syntaxError "syntax/pragma" (pragmaAdvice t)
      | isQVName t, hasEq, (op : _) <- drop 1 untilSemi, isDefinedOp op -> infixDefinition op
      | isQVName t && hasEq -> syntaxError "syntax/missing-let"
          "a definition must be introduced by a keyword: write a value as `let x = …` and a function as `fn f(x) = …`"
      | isQVName t, isK TkOpenParen t1 -> syntaxError "syntax/bare-splice"
          "an expression is not a declaration; a declaration splice is written `$(makeLenses(''T))`"
      | isKw "let" t || isKw "fn" t -> pure ()
      | isSym "#" t, tokFirstOnLine t -> syntaxError "syntax/hash-comment" hashComment
      | isVName t, Just instead <- lookup (tokText t) foreignDeclarations, isName t1 || isK TkOpenBrace t1 ->
          syntaxError "syntax/expected-declaration" ("there is no `" <> tokText t <> "`: " <> instead)
      | otherwise -> syntaxError "syntax/expected-declaration"
          ("expected a declaration (`let`, `fn`, `data`, `class`, `instance`, …), found " <> describe t)
  where
    isName x = tokKind x `elem` [TkVarId, TkConId]
    signature = syntaxError "syntax/signature"
      "there are no separate type signatures: write the types in the definition, `fn f(x: A): B = …` or `let x: A = …`"

-- ---------------------------------------------------------------------------
-- Modifiers: attributes, export, opaque

data Mods = Mods
  { mAttrs  :: [(Text, Span)]
  , mExport :: Maybe Span
  , mOpaque :: Maybe Span
  }

-- @{attribute [';']} ['export'] ['opaque']@, as one 'KModifiers' node if there are any.
pModifiers :: P Mods
pModifiers = do
  t <- cur
  t1 <- peek 1
  if not (isPrefixSym "@" t || isCtxKw "export" t || isCtxKw "opaque" t && isKw "data" t1 || isCtxKw "opaque" t && isKw "newtype" t1)
    then pure (Mods [] Nothing Nothing)
    else node KModifiers $ do
      as <- attributes
      e <- cur
      when (isCtxKw "export" e) bump
      o <- cur
      when (isCtxKw "opaque" o) bump
      let sp x w = if isCtxKw w x then Just (tokSpan x) else Nothing
      a <- cur
      when (isPrefixSym "@" a) $ syntaxError "syntax/attribute-order" "attributes come first: `@inline export fn f(…) = …`"
      pure (Mods as (sp e "export") (sp o "opaque"))
  where
    attributes = do
      t <- cur
      if not (isPrefixSym "@" t) then pure [] else do
        a <- pAttribute
        s <- cur
        when (isK TkSemi s && tokAuto s) bump
        (a :) <$> attributes

-- @'\@' name ['(' … ')']@; the cursor is on the @\@@.
pAttribute :: P (Text, Span)
pAttribute = node KAttribute $ do
  at <- cur
  bump
  t <- cur
  let name = tokText t
      sp = Span (spanStart (tokSpan at)) (spanEnd (tokSpan t))
  if not (isK TkVarId t || isKw "foreign" t) then unexpected "the name of an attribute" else do
    bumpAs KName
    case lookup name attributeArgs of
      Nothing -> softError "syntax/unknown-attribute" sp
        ("there is no attribute `@" <> name <> "`; the attributes are " <> T.intercalate ", " ["`@" <> a <> "`" | (a, _) <- attributeArgs])
      Just Nothing -> pure ()
      Just (Just item) -> do
        p <- cur
        if opensHere TkOpenParen p then group (leftoverIn ")") (commaList (isK TkCloseParen) item)
        else unexpected ("`(`: the attribute `@" <> name <> "` takes an argument")
  pure (name, sp)

-- The attributes and what their arguments are.
attributeArgs :: [(Text, Maybe (P ()))]
attributeArgs =
  [ ("inline", Nothing), ("noinline", Nothing), ("inlinable", Nothing)
  , ("specialize", Just pType)
  , ("deprecated", Just text)
  , ("foreign", Just text)
  , ("overlapping", Nothing), ("overlappable", Nothing), ("overlaps", Nothing)
  , ("minimal", Just formula)
  , ("role", Just role)
  , ("unpack", Nothing)
  ]
  where
    text = do
      t <- cur
      if isK TkString t then bump else unexpected "a string"
    formula = do
      atom
      t <- cur
      when (isSym "|" t) (bump >> formula)
    atom = do
      t <- cur
      t1 <- peek 1
      if isK TkOpenParen t && not (isOpTok t1)
        then group (leftoverIn ")") (commaList (isK TkCloseParen) formula)
        else void pEntityName
    role = do
      t <- cur
      if isK TkUnderscore t || isK TkVarId t && tokText t `elem` ["nominal", "representational", "phantom"] then bump
      else syntaxError "syntax/role-name" "a role is `nominal`, `representational`, `phantom` or `_`"

-- Report the modifiers a declaration cannot have.
checkMods :: Text -> [Text] -> Bool -> Bool -> Mods -> P ()
checkMods what attrs canExport canOpaque mods = do
  mapM_ attr [a | a <- mAttrs mods, fst a `notElem` attrs, isJust (lookup (fst a) attributeArgs)]
  case mExport mods of
    Just sp | not canExport -> softError "syntax/misplaced-export" sp ("`export` cannot stand in front of " <> what <> exportWhy)
    _ -> pure ()
  case mOpaque mods of
    Just sp | not canOpaque -> softError "syntax/misplaced-export" sp "`opaque` is only for `export opaque data` and `export opaque newtype`: it exports the type without its constructors"
            | Nothing <- mExport mods -> softError "syntax/misplaced-export" sp "`opaque` needs `export`: `export opaque data T { … }`"
    _ -> pure ()
  where
    attr (a, sp) = softError "syntax/misplaced-attribute" sp ("`@" <> a <> "` cannot stand in front of " <> what)
    exportWhy
      | "an instance" `T.isPrefixOf` what = ": instances are always visible where the module is imported"
      | "a data instance" `T.isPrefixOf` what = ": list its constructors in `export { T(A, B) }`"
      | "a local" `T.isPrefixOf` what || "a member" `T.isPrefixOf` what = ": only declarations at the top level are exported"
      | otherwise = ""

-- ---------------------------------------------------------------------------
-- Declarations shared by all declaration contexts

data Where = AtTop | AtForeign | InClass | InInstance | InBlock
  deriving Eq

-- | @letdecl | fndecl | fixity@.  Returns False (and
-- consumes nothing) if the current token starts none of them.  The mark is
-- that of the modifiers.
pCommonDecl :: Where -> Mark -> Mods -> P Bool
pCommonDecl place m mods = do
  t <- cur
  case () of
    _ | isKw "let" t -> do
          checkMods (item "definition") (["foreign" | place == AtTop] ++ valueAttrs) (place == AtTop) False mods
          void (pLet (foreignPlace mods) m)
          pure True
      | isKw "fn" t -> do
          checkMods (item "function") (["foreign" | place == AtTop] ++ valueAttrs) (place == AtTop) False mods
          pFn (foreignPlace mods) m
          pure True
      | tokKind t == TkKeyword, tokText t `elem` ["infix", "infixl", "infixr"] -> do
          checkMods "a fixity declaration" [] False False mods
          pFixity m
          pure True
      | otherwise -> pure False
  where
    foreignPlace ms = if place == AtTop && any ((== "foreign") . fst) (mAttrs ms) then AtForeign else place
    valueAttrs | place == InClass = ["inline", "noinline", "inlinable"]
               | place `elem` [InInstance, InBlock] = ["inline", "noinline", "inlinable", "specialize"]
               | otherwise = ["inline", "noinline", "inlinable", "specialize", "deprecated"]
    item w = case place of
      AtTop -> "a " <> w
      InBlock -> "a local " <> w
      _ -> "a member of a class or an instance"

-- The name of a function: @vname | '(' op ')'@.  An instance gives the
-- members of its class their names, whatever they are.
pBinderName :: Where -> P ()
pBinderName place = do
  t <- cur
  t1 <- peek 1
  case () of
    _ | isVName t -> bumpAs KName
      | isK TkOpenParen t -> do
          when (place /= InInstance) (reservedOperator t1)
          pParenOp
      | isCon t -> do
          softError "syntax/fn-constructor-name" (tokSpan t) "the name of a function starts with a lower-case letter"
          bumpAs KName
      | otherwise -> unexpected "a function name"

pFixity :: Mark -> P ()
pFixity m = do
  bump
  t <- cur
  when (isK TkInteger t) bump
  ops
  wrapFrom m KDFixity
  where
    ops = do
      t <- cur
      if isSymbolKind (tokKind t) && not (isSym "=" t) || isK TkBacktick t
        then do
          reservedOperator t
          bump
          t' <- cur
          when (isK TkComma t') (bump >> ops)
        else unexpected "an operator"

-- | @let pat [: type [where ctx]] ...@, where the pattern can also be an
-- operator in parentheses.  In a block the continuation may be
-- @<-@ (a bind statement); returns True in that case.
pLet :: Where -> Mark -> P Bool
pLet place m = do
  bump
  walrus <- walrusAhead <$> lookahead
  o <- cur
  o1 <- peek 1
  o2 <- peek 2
  let operator = isK TkOpenParen o && isK TkVarSym o1 && isK TkCloseParen o2 && reservedOperatorMessage o1 == Nothing
  if operator then node KPVar (bump >> bump >> bump) else pPat
  pat <- lastNode
  case pat of
    Just p | nodeKind p == KPBang, place /= InBlock, Just sp <- nodeSpan p -> softError "syntax/top-level-bang" sp
      "`let !x` evaluates a value when a block gets to it, and this definition is not in a block: remove the `!`"
    _ -> pure ()
  t <- cur
  when (isSym ":" t) $ node KTypeAnn (bump >> pType)
  checkAnnotation
  w <- cur
  w1 <- peek 1
  let constrained = isKw "where" w && isSym ":" t && not (isK TkOpenBrace w1)
  when constrained $ do
    pWhereConstraints
    unless (maybe False isVarPat pat) $ softError "syntax/let-constraint" (tokSpan w)
      "only a definition with one name can have constraints: `let x: T where C<a> = …`"
  t' <- cur
  case () of
    _ | place == AtForeign, not (isSym "=" t') -> do
          unless (isSym ":" t) $ syntaxError "syntax/expected-type" "a definition with `@foreign` needs its type: `let csin: Double -> Double`"
          done
      | place == AtForeign -> syntaxError "syntax/foreign-body"
          "a function with `@foreign` is defined elsewhere and has no body here" >> done
      | isSym "<-" t', place == InBlock -> do
          bump
          pExprAt PlaceRhs
          e <- cur
          when (isKw "else" e) $ syntaxError "syntax/bind-else"
            "`else` follows only `let P = e`: take the result of the action with `?`, `let P = act? else { … }`"
          wrapFrom m KSBind
          pure True
      | isSym "<-" t' -> do
          syntaxError "syntax/bind-outside-block" "a definition here uses `=`, and the result of an action is taken only in a block: `let main = do { let x = act?; … }`"
          done
      | isSym "=" t' -> do
          whole <- isStatementMark . drop 1 <$> lookahead
          node KEqRhs $ bump >> if whole && place == InBlock then markedStatement else pExprAt (if place == InBlock then PlaceRhs else PlaceExpr)
          e <- cur
          r <- lastNode
          case r of
            _ | isKw "else" e && place == InBlock -> letElse
            Just (Node KEqRhs [_, CNode b]) | place == InBlock, nodeKind b == KEBind -> do
              when operator $ softError "syntax/operator-binding" (tokSpan o1) "the result of an action cannot be given the name of an operator: take it under another name, and define the operator with it"
              when constrained $ softError "syntax/let-constraint" (tokSpan w) "the result of an action has no constraints of its own: they belong to the function around it"
              wrapFrom m KSBind >> pure True
            _ -> done
      | isSym "|" t' -> syntaxError "syntax/definition-guard"
          "a definition has no guards: write `let x = if (c) a else b`" >> done
      | Just w <- walrus -> do
          syntaxErrorAt "syntax/walrus" (tokSpan w) (walrusMessage "a definition" "let x = 3")
          done
      | place == InClass -> done
      | otherwise -> unexpected "`=`" >> done
  where
    done = wrapFrom m KDLet >> pure False
    -- `let x = (if (c) return pure(0) else f(x))?`: the statement in the
    -- parentheses is one of the block around it
    markedStatement = do
      p <- mark
      group (unexpected "`)`") (pExprAt PlaceRhs)
      wrapFrom p KEParen
      bump
      wrapFrom p KEBind
      setLast LExpr
    letElse = do
      bump
      b <- cur
      if opensHere TkOpenBrace b then pBlock BlockPlain
      else unexpected "`{`: the `else` of a `let` is a block"
      wrapFrom m KSLetElse
      pure True
    checkAnnotation = do
      c <- lastNode
      case c of
        Just (Node KTypeAnn (_ : CNode ty : _)) | nodeKind ty == KTQual, place /= InClass, Just sp <- nodeSpan ty ->
          softError "syntax/let-constraint" sp
            "constraints stand behind the type: `let x: T where C<a> = …`"
        _ -> pure ()

-- Is all of what a `let` is given an `if`, a `match`, a loop or a `try` in
-- parentheses with a `?` behind them?
isStatementMark :: [Token] -> Bool
isStatementMark ts = case ts of
  (o : t : rest) | isK TkOpenParen o, tokMatch o > tokIndex o, any (`isKw` t) ["if", "match", "while"] || any (`isCtxKw` t) ["for", "try"] ->
    case dropWhile ((<= tokMatch o) . tokIndex) rest of
      (q : next) | isK TkBindMark q -> case next of
        (n : _) -> tokKind n `elem` [TkSemi, TkCloseBrace, TkEOF]
        [] -> True
      _ -> False
  _ -> False

-- The `:=` of `let x := 3`, if a definition has one where its `=` belongs:
-- outside of every bracket, with no `=` and no `<-` in the statement.  As a
-- constructor of a pattern, `let a := b = e`, it is left alone.
walrusAhead :: [Token] -> Maybe Token
walrusAhead = go Nothing
  where
    go found ts = case ts of
      [] -> found
      (t : rest)
        | isSym "=" t || isSym "<-" t -> Nothing
        | isK TkSemi t || isCloser (tokKind t) -> found
        | isOpener (tokKind t), tokMatch t > tokIndex t -> go found (dropWhile ((<= tokMatch t) . tokIndex) rest)
        | isWalrus t, Nothing <- found -> go (Just t) rest
        | otherwise -> go found rest

isWalrus :: Token -> Bool
isWalrus t = tokKind t == TkConSym && tokText t == ":="

walrusMessage :: Text -> Text -> Text
walrusMessage what example =
  what <> " is written with `=`: `" <> example <> "`; `:=` is an operator like any other, the name of a constructor a library can define"

-- @fndecl ::= 'fn' fname [generics] '(' list(param) ')' [':' type] ['where' ctxlist] [fnbody]@
pFn :: Where -> Mark -> P ()
pFn place m = do
  bump
  t <- cur
  if isK TkOpenBrace t
    then syntaxError "syntax/fn-cases"
      "`fn { … }` is not available: write a lambda with a `match`, `(x, y) => match (x, y) { … }`"
    else do
      pBinderName place
      g <- cur
      when (isK TkTightLt g) pGenerics
      p <- cur
      p1 <- peek 1
      if opensHere TkOpenParen p then pParamList
      else if isDefinedOp p then infixDefinition p
      else unexpected "a parameter list `(`"
      r <- cur
      when (isSym ":" r) $ node KTypeAnn (bump >> pType)
      w <- cur
      w1 <- peek 1
      when (isKw "where" w && not (isK TkOpenBrace w1)) pWhereConstraints
      withYield intoFunction (body (isK TkCloseParen p1))
  wrapFrom m KDFn
  checkFnAnnotations place
  where
    body nullary = do
      t <- cur
      t1 <- peek 1
      t2 <- peek 2
      case () of
        _ | place == AtForeign, isSym "=" t || opensHere TkOpenBrace t -> syntaxError "syntax/foreign-body"
              "a function with `@foreign` is defined elsewhere and has no body here"
          | isSym "=" t, isK TkOpenBrace t1, not (isK TkSpread t2) -> do
              softError "syntax/equals-block" (tokSpan t)
                "a function whose body is a block has no `=`: `fn f(x) { … }`"
              node KEqRhs (bump >> pExprAt PlaceRhs)
          | isSym "=" t -> node KEqRhs (bump >> unless nullary (plainBody "a function" "fn f(x) { … }") >> pExprAt PlaceRhs)
          | isSym "|" t -> syntaxError "syntax/definition-guard"
              "a function has no guards: write `if (c) a else if (d) b else e`, or a `match` with guards"
          | opensHere TkOpenBrace t ->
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
          | place `elem` [InClass, AtForeign] -> pure ()
          | isSym "->" t -> syntaxError "syntax/result-arrow"
              "the result type of a function follows a colon: `fn f(x: Int): Int = …`; `->` is for function types and `match` alternatives"
          | otherwise -> unexpected "a function body (`=` or `{`)"

-- @'where' ctxlist@; the cursor is on the @where@.
pWhereConstraints :: P ()
pWhereConstraints = node KWhereConstraints (bump >> constraints)
  where
    constraints = do
      pBType
      t <- cur
      t1 <- peek 1
      -- a comma behind the last constraint means nothing
      when (isK TkComma t) $ bump >> unless (endsBareList t1) constraints

-- What follows a list that has no brackets, the constraints after `where`
-- and the classes after `deriving`: a body, the end of the declaration or
-- another `deriving`.
endsBareList :: Token -> Bool
endsBareList t = isSym "=" t || isKw "deriving" t || tokKind t `elem` [TkOpenBrace, TkCloseBrace, TkSemi, TkEOF]

-- An operator between the operands of a definition head: Haskell's infix
-- definition form.
isDefinedOp :: Token -> Bool
isDefinedOp t = tokKind t `elem` [TkVarSym, TkConSym, TkBacktick] && tokOcc t /= OccPrefix

infixDefinition :: Token -> P ()
infixDefinition op = syntaxErrorAt "syntax/infix-definition" (tokSpan op)
  ("a function or an operator is defined in prefix form: " <> example <> "; the infix form of a definition is not available")
  where
    name = if tokKind op == TkBacktick then backtickBody op else tokText op
    example | tokKind op == TkBacktick = "`fn " <> name <> "(a, b) = …`"
            | otherwise = "`fn (" <> name <> ")(a, b) = …`"

pGenerics :: P ()
pGenerics = node KGenerics $ angleGroup loop
  where
    loop = do
      pTvBind
      t <- cur
      when (isK TkComma t) (bump >> moreInAngles loop)

pTvBind :: P ()
pTvBind = node KTvBind $ do
  t <- cur
  if isVName t
    then do
      checkTyVarName t
      bumpAs KName
      t' <- cur
      when (isSym ":" t') (bump >> pType)
    else if isK TkConId t
      then syntaxError "syntax/type-variable-case"
        ("a type variable starts with a lower case letter: `fn f<a>(x: a): a`; `" <> tokText t <> "` is the name of a type")
      else unexpected "a type variable"

checkTyVarName :: Token -> P ()
checkTyVarName t = when (tokText t `elem` ["family", "role"]) $
  softError "syntax/reserved-type-variable" (tokSpan t)
    ("`" <> tokText t <> "` cannot be used as a type variable name (GHC rejects it in every mode); choose another name")

-- The next item of a list in @< ... >@, unless the comma that was just read
-- is one behind the last item.
moreInAngles :: P () -> P ()
moreInAngles item = do
  end <- atLimit
  t <- cur
  unless (end || isK TkCloseAngle t) item

-- A @< ... >@ group whose opener is the current TIGHT_LT.
angleGroup :: P () -> P ()
angleGroup body = do
  open <- cur
  when (tokMismatched open || tokMatch open < 0) $
    syntaxErrorAt "syntax/unclosed-type-args" (tokSpan open) "the type argument list is missing its closing `>`"
  group (unexpected "`,` or `>`") body

pParamList :: P ()
pParamList = parenList KParamList (node KParam (pPat >> pOptTypeAnn))

pOptTypeAnn :: P ()
pOptTypeAnn = do
  t <- cur
  when (isSym ":" t) $ node KTypeAnn (bump >> pType)

-- Post-parse check: a function with a return type, type parameters or
-- constraints has the types of all its parameters.  Without them, only some
-- parameters may have one.
checkFnAnnotations :: Where -> P ()
checkFnAnnotations place = do
  c <- lastNode
  panic <- inPanic
  case c of
    Just fn | nodeKind fn == KDFn, not panic ->
      let kids = childNodes fn
          params = concat [childNodes pl | pl <- kids, nodeKind pl == KParamList]
          annotated p = any ((== KTypeAnn) . nodeKind) (childNodes p)
          hasRet = any ((== KTypeAnn) . nodeKind) kids
          others = [k | k <- kids, nodeKind k `elem` [KGenerics, KWhereConstraints]]
          missing = [p | p <- params, nodeKind p == KParam, not (annotated p)]
          nameSpan = listToMaybe [sp | k <- kids, nodeKind k `elem` [KName, KParenOp], Just sp <- [nodeSpan k]]
          bodyless = place `elem` [InClass, AtForeign] && not (any ((`elem` [KEqRhs, KEBlock, KERecordUpdate]) . nodeKind) kids)
      in case (missing, nameSpan) of
           (p : _, _) | hasRet || not (null others) || bodyless, Just sp <- nodeSpan p -> softError "syntax/partial-annotation" sp
             "this parameter needs a type: a function with a return type, type parameters or constraints has the types of all its parameters"
           (_, Just sp) | not hasRet, not (null others) || bodyless -> softError "syntax/partial-annotation" sp
             "the return type is missing (`fn f(x: A): R`): a function with type parameters or constraints, and a class method without a default, states it"
           _ -> pure ()
    _ -> pure ()

-- ---------------------------------------------------------------------------
-- Type declarations

-- @('data' | 'newtype') head ['(' fields ')'] {deriving} ['{' constructors | fields '}']@
pData :: Mark -> Mods -> P ()
pData m mods = do
  kw <- cur
  let isNewtype = isKw "newtype" kw
      kind = if isNewtype then KDNewtype else KDData
  checkMods "a type declaration" ["deprecated", "role"] True True mods
  bump
  f <- cur
  f1 <- peek 1
  if isCtxKw "family" f && isCon f1
    then syntaxError "syntax/data-family"
      "data families are defined in a Haskell module; use an associated `type` in a class, or a `type family`"
    else do
      pHead
      p <- cur
      let positional = opensHere TkOpenParen p
      when positional pConFields
      pDerivings
      b <- cur
      case () of
        _ | opensHere TkOpenBrace b, positional -> syntaxError "syntax/data-body"
              "a type has either positional fields, `data P(Int, Int)`, or a body in braces, not both"
          | opensHere TkOpenBrace b -> pDataBody isNewtype True
          | isSym "=" b -> syntaxError "syntax/data-equals"
              "the constructors of a type are written in braces, separated by commas: `data Shape { Circle(Double), Square(Double) }`"
          | isKw "where" b -> syntaxError "syntax/data-where"
              "constructors with their own result types are written in braces like the others: `data Expr<a> { IntE(Int): Expr<Int>, … }`"
          | isSym ":" b -> syntaxError "syntax/kind-signature"
              "a type has no kind signature: write the kinds on its parameters, `data T<f: Type -> Type> { … }`"
          | isSym "=>" b -> syntaxError "syntax/datatype-context"
              "a type declaration has no context: put the constraint on the functions that need it, or on a constructor (`data T<a> { MkT(a) where (Eq<a>) }`)"
          | isNewtype, not positional -> unexpected "`(` or `{`: a newtype has one constructor with one field, `newtype Age(Int)`"
          | otherwise -> pure ()
      afterBody
  wrapFrom m kind
  c <- lastNode
  panic <- inPanic
  case c of
    Just d | not panic -> checkDeclHead d >> when isNewtype (checkNewtype d)
    _ -> pure ()

-- A `deriving` behind the body, where Haskell has it.
afterBody :: P ()
afterBody = do
  d <- cur
  when (isKw "deriving" d) $ syntaxError "syntax/deriving-after-body"
    "`deriving` stands in the head of the type, before the `{`: `data T deriving Show, Eq { … }`"

-- The body in braces.  A lower-case name followed by `:` starts a field of
-- the single constructor of the same name; anything else is a constructor.
pDataBody :: Bool -> Bool -> P ()
pDataBody isNewtype shorthand = do
  open <- cur
  t1 <- peek 1
  toks <- lookahead
  let afterAttrs xs = case xs of
        (a : _ : ys) | isPrefixSym "@" a -> afterAttrs (dropWhile (\x -> isK TkSemi x && tokAuto x) ys)
        _ -> xs
      record = case afterAttrs (drop 1 toks) of
        (x : y : _) -> isVName x && (isSym ":" y || isK TkComma y)
        _ -> False
  case () of
    _ | isK TkCloseBrace t1 -> do
          softError "syntax/empty-braces" (tokSpan open)
            "a type without constructors has no braces: `data T`; a constructor without fields is written `data T { T }`"
          group (pure ()) (pure ())
      | record, not shorthand -> do
          syntaxError "syntax/instance-shorthand"
            "a data instance names its constructor: `data instance T<Int> { Con { field: Type } }`"
          skipGroupAsError
      | record -> braceList KFieldDeclList pFieldDecl
      | otherwise -> do
          braceList KConstrList pConstr
          checkResults isNewtype

-- Post-parse check: either every constructor has a result type or none has.
checkResults :: Bool -> P ()
checkResults isNewtype = do
  c <- lastNode
  panic <- inPanic
  case c of
    Just l | nodeKind l == KConstrList, not panic -> do
      let cons = [k | k <- childNodes l, nodeKind k == KConstr]
          hasResult k = any ((== KTypeAnn) . nodeKind) (childNodes k)
      when (any hasResult cons) $ do
        mapM_ (\sp -> softError "syntax/constructor-result" sp
                 "either every constructor states its result type or none does")
          (take 1 [sp | k <- cons, not (hasResult k), Just sp <- [nodeSpan k]])
        mapM_ (\sp -> softError "syntax/constructor-result" sp
                 "a constructor with a result type takes no list of type parameters: the type variables of its fields and of its result need no declaration")
          [sp | k <- cons, g <- childNodes k, nodeKind g == KGenerics, Just sp <- [nodeSpan g]]
      when (isNewtype && length cons /= 1) $ case nodeSpan l of
        Just sp -> softError "syntax/newtype-constructors" (pointSpan (spanStart sp)) "a `newtype` has exactly one constructor"
        Nothing -> pure ()
    _ -> pure ()

-- Post-parse check: a newtype in one of the short forms has one field.
checkNewtype :: Node -> P ()
checkNewtype d = mapM_ check (childNodes d)
  where
    check n
      | nodeKind n == KConFields, [_] <- childNodes n = pure ()
      | nodeKind n == KFieldDeclList, [_] <- childNodes n = pure ()
      | nodeKind n `elem` [KConFields, KFieldDeclList], Just sp <- nodeSpan n =
          softError "syntax/newtype-fields" sp "a `newtype` has exactly one field"
      | otherwise = pure ()

-- @('data' | 'newtype') 'instance' type {deriving} ['{' constructors '}']@; in
-- an instance body without the second keyword.
pDataInstance :: Mark -> Mods -> P ()
pDataInstance m mods = do
  kw <- cur
  checkMods "a data instance" [] False False mods
  bump
  i <- cur
  when (isKw "instance" i) bump
  pBTypeHead
  pDerivings
  b <- cur
  case () of
    _ | opensHere TkOpenBrace b -> pDataBody (isKw "newtype" kw) False
      | opensHere TkOpenParen b -> syntaxError "syntax/instance-shorthand"
          "a data instance names its constructor: `data instance T<Int> { Con(Field) }`"
      | isSym "=" b -> syntaxError "syntax/data-equals" "the constructors are written in braces: `data instance T<Int> { Con(Field) }`"
      | isKw "where" b -> syntaxError "syntax/data-where" "the constructors are written in braces: `data instance T<Int> { Con(Field) }`"
      | isKw "newtype" kw -> unexpected "`{`"
      | otherwise -> pure ()
  afterBody
  wrapFrom m KDDataInstance

pConFields :: P ()
pConFields = parenList KConFields pField

-- @constr ::= [field conop] (conid [generics] | '(' consym ')') [fields] [':' type] ['where' '(' ctx ')']@
pConstr :: P ()
pConstr = node KConstr $ do
  t <- cur
  t1 <- peek 1
  toks <- lookahead
  let own = outside (takeWhile (\x -> not (isK TkSemi x)) toks)
      infixOp = any isConOp (takeWhile (\x -> not (isK TkComma x || isSym ":" x || isKw "where" x)) own)
  case () of
    _ | infixOp -> do
          pOperandField
          o <- cur
          if isConOp o then bump else unexpected "a constructor operator"
          pOperandField
          pConContext
      | isK TkConId t -> bumpAs KName >> rest
      | isK TkOpenParen t, isConOp t1 -> pParenOp >> rest
      | isSym "|" t -> syntaxError "syntax/data-equals" "constructors are separated by commas: `data T { A, B(Int) }`"
      | otherwise -> unexpected "a constructor: `Con`, `Con(T, U)` or `Con { field: T }`"
  where
    -- the tokens outside nested brackets
    outside ts = case ts of
      (x : xs) | isOpener (tokKind x), tokMatch x > tokIndex x -> outside (dropWhile ((<= tokMatch x) . tokIndex) xs)
               | otherwise -> x : outside xs
      [] -> []
    rest = do
      g <- cur
      when (isK TkTightLt g) pGenerics
      t <- cur
      case tokKind t of
        TkOpenParen -> pConFields
        TkOpenBrace -> braceList KFieldDeclList pFieldDecl
        _ | isCon t || isK TkVarId t -> syntaxError "syntax/constructor-juxtaposition"
              "constructor fields go in parentheses, separated by commas: `Node(Tree<a>, a)`, not juxtaposition"
          | otherwise -> pure ()
      r <- cur
      when (isSym ":" r) $ node KTypeAnn (bump >> pType)
      pConContext
    pConContext = do
      w <- cur
      w1 <- peek 1
      when (isKw "where" w) $
        if isK TkOpenParen w1
          then node KWhereConstraints (bump >> group (leftoverIn ")") (commaList (isK TkCloseParen) pBType))
          else syntaxError "syntax/constructor-context"
                 "the constraints of a constructor are written in parentheses: `Some<a>(a) where (Show<a>)`"

-- @field ::= ['\@' 'unpack'] ['!'] type@
pField :: P ()
pField = pFieldWith pType

-- An operand of an infix constructor declaration.
pOperandField :: P ()
pOperandField = pFieldWith pTApp

pFieldWith :: P () -> P ()
pFieldWith ty = do
  t <- cur
  case () of
    _ | isPrefixSym "@" t || isPrefixSym "!" t -> node KField $ do
          when (isPrefixSym "@" t) $ do
            m <- mark
            (name, sp) <- pAttribute
            wrapFrom m KModifiers
            when (name /= "unpack") $ softError "syntax/misplaced-attribute" sp ("`@" <> name <> "` cannot stand in front of a field")
          b <- cur
          when (isPrefixSym "!" b) bump
          ty
      | isPrefixSym "~" t || isSym "~" t -> syntaxError "syntax/lazy-field" "fields are lazy unless they have a `!`: remove the `~`"
      | otherwise -> ty

-- @fielddecl ::= vname ':' field@
pFieldDecl :: P ()
pFieldDecl = node KFieldDecl $ do
  t <- cur
  t1 <- peek 1
  if isVName t then bumpAs KName else unexpected "a field name"
  if isK TkComma t1
    then syntaxError "syntax/field-names" "every field has its own type: `{ x: Double, y: Double }`"
    else do
      ok <- expectSym ":"
      when ok pField

-- @{'deriving' [strategy] (classes | '(' classes ')' 'via' type)}@
pDerivings :: P ()
pDerivings = do
  t <- cur
  when (isKw "deriving" t) $ do
    node KDeriving $ do
      bump
      s <- cur
      when (isCtxKw "stock" s) $ softError "syntax/deriving-stock" (tokSpan s)
        "`stock` is what `deriving` does without a strategy: remove it"
      when (isCtxKw "stock" s || isCtxKw "anyclass" s || isKw "newtype" s) bump
      c <- cur
      if isK TkOpenParen c
        then do
          group (leftoverIn ")") (commaList (isK TkCloseParen) pType)
          v <- cur
          if isCtxKw "via" v then bump >> pBTypeHead
          else syntaxErrorAt "syntax/deriving-parentheses" (tokSpan c)
                 "the classes of a `deriving` have no parentheses: `deriving Show, Eq`; only `deriving (A, B) via T` has them"
        else do
          classes
          v <- cur
          when (isCtxKw "via" v) $ syntaxError "syntax/deriving-via"
            "the classes derived `via` a type are written in parentheses: `deriving (Semigroup, Monoid) via Sum<Int>`"
    pDerivings
  where
    classes = do
      c <- cur
      if isCon c then pTApp else unexpected "a class name"
      k <- cur
      k1 <- peek 1
      when (isK TkComma k) $ bump >> unless (endsBareList k1) classes

-- Post-parse check: the shape of a declaration head.
checkDeclHead :: Node -> P ()
checkDeclHead d = mapM_ checkHead (take 1 [k | k <- childNodes d, isTypeKind (nodeKind k), nodeKind k /= KError])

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

pTypeDecl :: Mark -> Mods -> P ()
pTypeDecl m mods = do
  t1 <- peek 1
  t2 <- peek 2
  case () of
    _ | isCtxKw "family" t1, isCon t2 || isK TkOpenParen t2 || isVName t2 -> pTypeFamily
      | isKw "instance" t1 -> do
          checkMods "a type instance" [] False False mods
          bump
          bump
          pEquation
          wrapFrom m KDTypeInstance
      | isCtxKw "role" t1 -> bump >> syntaxError "syntax/role" "the roles of a type are an attribute of its declaration: `@role(nominal, _) data T<a, b> { … }`"
      | isKw "data" t1 -> bump >> syntaxError "syntax/type-data" "`type data` declarations are not available"
      | otherwise -> do
          checkMods "a type synonym" ["deprecated"] True False mods
          bump
          pHead
          t <- cur
          case () of
            _ | isSym "=" t -> bump >> pType
              | isSym ":" t -> syntaxError "syntax/kind-signature"
                  "there are no separate kind signatures: write the kinds on the parameters, `data T<f: Type -> Type> { … }`"
              | otherwise -> unexpected "`=`"
          wrapFrom m KDTypeAlias
          headOfLast
  where
    -- @'type' 'family' head [':' kind] '{' equations '}'@
    pTypeFamily = do
      checkMods "a type family" ["deprecated"] True False mods
      bump
      bump
      pHead
      pOptTypeAnn
      b <- cur
      case () of
        _ | opensHere TkOpenBrace b -> node KDeclBody (pBraced (node KDTypeInstance pEquation))
          | isKw "where" b -> syntaxError "syntax/body-where" "the equations of a type family are written in braces after its head: `type family F<a>: K { F<Int> = Bool }`"
          | otherwise -> unexpected "`{`: a type family lists its equations here; one that other modules extend is an associated `type` of a class"
      wrapFrom m KDTypeFamily
      headOfLast

headOfLast :: P ()
headOfLast = do
  c <- lastNode
  panic <- inPanic
  case c of
    Just d | not panic -> checkDeclHead d
    _ -> pure ()

-- @tyeqn ::= btype '=' type@
pEquation :: P ()
pEquation = do
  pBType
  ok <- expectSym "="
  when ok pType

-- @'class' head ['where' ctx] ['{' members '}']@
pClass :: Mark -> Mods -> P ()
pClass m mods = do
  checkMods "a class" ["deprecated", "minimal"] True False mods
  bump
  pHead
  d <- cur
  case () of
    _ | isSym "=>" d -> contextFirst "class Pretty<a> where Show<a> { … }"
      | isSym "|" d -> syntaxError "syntax/functional-dependency"
          "functional dependencies are not available in a class definition: use an associated type, `class Container<f> { type Elem<f>; … }`"
      | otherwise -> pure ()
  pBodyOf InClass pClassMember
  wrapFrom m KDClass
  headOfLast
  checkClassVars

-- Post-parse check: the type parameters of a method do not repeat those of
-- the class, which would be other variables with the same names.
checkClassVars :: P ()
checkClassVars = do
  c <- lastNode
  panic <- inPanic
  case c of
    Just d | not panic, (h : _) <- [k | k <- childNodes d, isTypeKind (nodeKind k)] -> do
      let classVars = [tokText t | t <- nodeTokens h, isVName t]
      sequence_
        [ softError "syntax/class-variable" (tokSpan t)
            ("`" <> tokText t <> "` is a type parameter of the class and is not declared again by a method: leave it out of the `<…>`")
        | b <- childNodes d, nodeKind b == KDeclBody, f <- childNodes b, nodeKind f == KDFn
        , g <- childNodes f, nodeKind g == KGenerics, v <- childNodes g, t <- take 1 (nodeTokens v)
        , tokText t `elem` classVars ]
    _ -> pure ()

contextFirst :: Text -> P ()
contextFirst example = syntaxError "syntax/context-first" ("constraints are written after the head, with `where`: `" <> example <> "`")

-- @['where' ctx] ['{' seq(member) '}']@
pBodyOf :: Where -> P () -> P ()
pBodyOf place member = do
  w <- cur
  w1 <- peek 1
  if isKw "where" w && isK TkOpenBrace w1
    then syntaxError "syntax/body-where" ("the body is written in braces directly after the head, without `where`: `" <> example <> "`")
    else do
      when (isKw "where" w) pWhereConstraints
      b <- cur
      b1 <- peek 1
      when (opensHere TkOpenBrace b) $ do
        when (isK TkCloseBrace b1) $ softError "syntax/empty-braces" (tokSpan b)
          "a class or an instance without members has no braces"
        node KDeclBody (pBraced member)
  where example = if place == InClass then "class C<a> { … }" else "instance C<T> { … }"

-- @cdecl ::= decl | 'type' tapp [':' kind] | 'type' btype '=' type@
pClassMember :: P ()
pClassMember = do
  m <- mark
  mods <- pModifiers
  t <- cur
  t1 <- peek 1
  case () of
    _ | isKw "type" t -> do
          checkMods "an associated type" [] False False mods
          bump
          when (isCtxKw "family" t1 || isKw "instance" t1) $ do
            softError "syntax/associated-type" (tokSpan t1) "an associated type is written without a second keyword: `type F<a>`"
            bump
          pBType
          e <- cur
          if isSym "=" e then bump >> pType >> wrapFrom m KDTypeInstance else do
            pOptTypeAnn
            wrapFrom m KDTypeFamily
            headOfLast
      | isKw "data" t -> syntaxError "syntax/data-family"
          "associated data families are not available: use an associated `type`"
      | isKw "default" t -> syntaxError "syntax/default-signature"
          "default signatures are not available; a class that needs one is defined in a Haskell module"
      | otherwise -> pMember InClass m mods

pMember :: Where -> Mark -> Mods -> P ()
pMember place m mods = do
  t0 <- cur
  handled <- pCommonDecl place m mods
  unless handled $ do
    t1 <- peek 1
    t3 <- peek 3
    case () of
      _ | isVName t0, isSym ":" t1 || isK TkComma t1 -> signature
        | isK TkOpenParen t0, isSym ":" t3 || isK TkComma t3 -> signature
        | isK TkPragma t0 -> syntaxError "syntax/pragma" (pragmaAdvice t0)
        | isQVName t0 -> syntaxError "syntax/missing-let" "a definition must be introduced by a keyword: write a value as `let x = …` and a function as `fn f(x) = …`"
        | otherwise -> syntaxError "syntax/expected-declaration" ("expected a member (`fn`, `let`, `type`), found " <> describe t0)
  where
    signature
      | place == InClass = syntaxError "syntax/signature"
          "a method is declared like a function, without a body: `fn show(x: a): String`; a member that is not a function is `let empty: a`"
      | otherwise = syntaxError "syntax/signature"
          "there are no separate type signatures: write the types in the definition, `fn f(x: A): B = …`"

-- @'instance' type ['where' ctx] ['{' members '}']@
pInstance :: Mark -> Mods -> P ()
pInstance m mods = do
  t1 <- peek 1
  checkMods "an instance" ["overlapping", "overlappable", "overlaps"] False False mods
  if isKw "deriving" t1 then pStandaloneDeriving m else do
    bump
    h <- cur
    if isKw "forall" h then syntaxError "syntax/instance-forall" "the type variables of an instance are not declared: remove the `forall`"
    else pBTypeHead
    d <- cur
    when (isSym "=>" d) $ contextFirst "instance Pretty<[a]> where Pretty<a> { … }"
    pBodyOf InInstance $ do
      m' <- mark
      mods' <- pModifiers
      t <- cur
      t2 <- peek 1
      case () of
        _ | isKw "type" t -> do
              checkMods "an associated type" [] False False mods'
              bump
              when (isKw "instance" t2) $ do
                softError "syntax/associated-type" (tokSpan t2) "an associated type is written without a second keyword: `type F<Int> = Bool`"
                bump
              pEquation
              wrapFrom m' KDTypeInstance
          | isKw "data" t || isKw "newtype" t -> pDataInstance m' mods'
          | otherwise -> pMember InInstance m' mods'
    wrapFrom m KDInstance

-- @'instance' 'deriving' [strategy] type ['via' type] ['where' ctx]@
pStandaloneDeriving :: Mark -> P ()
pStandaloneDeriving m = do
  bump
  bump
  s <- cur
  when (isCtxKw "stock" s) $ softError "syntax/deriving-stock" (tokSpan s)
    "`stock` is what `deriving` does without a strategy: remove it"
  when (isKw "newtype" s || isCtxKw "stock" s || isCtxKw "anyclass" s) bump
  v0 <- cur
  when (isCtxKw "via" v0) $ syntaxError "syntax/deriving-via" "`via` follows the instance: `instance deriving Monoid<Score> via Sum<Int>`"
  pBTypeHead
  d <- cur
  when (isSym "=>" d) $ contextFirst "instance deriving Eq<Box<a>> where Eq<a>"
  v <- cur
  when (isCtxKw "via" v) (bump >> pBTypeHead)
  w <- cur
  when (isKw "where" w) pWhereConstraints
  b <- cur
  when (opensHere TkOpenBrace b) $ syntaxError "syntax/deriving-with-body"
    "a derived instance has no body: the compiler writes the instance"
  wrapFrom m KDDeriving

-- ---------------------------------------------------------------------------
-- Blocks and statements

data BlockCtx = BlockPlain | BlockTrailing | BlockBody
  deriving Eq

data StmtTag = StExpr | StAssign | StField | StDrop | StOther
  deriving Eq

-- @block ::= '{' [params '=>'] {';'} {stmt semis} expr [semis] '}'@; the cursor is on the @{@.
pBlock :: BlockCtx -> P ()
pBlock = pBlockAfter (pure ())

-- A block with something in front of its `{`.
pBlockAfter :: P () -> BlockCtx -> P ()
pBlockAfter start ctx = node KEBlock $ do
  start
  open <- cur
  n0 <- diagnosticCount
  (count, lastTag) <- group (unexpected "`;`, a line break or `}`") $ do
    when (ctx == BlockTrailing) blockParams
    pSeqWith (unexpected "`;` or a line break") (stmtItem ctx) (0 :: Int, StOther)
  n1 <- diagnosticCount
  closer <- prevToken
  let sp = maybe (tokSpan open) tokSpan closer
  -- a block without statements is for the checks of "Curly.Control": it
  -- can be a branch that does nothing.  So is one that ends with
  -- `let _ = e?`, which can end a block whose value is not used
  when (n1 == n0 && count > 0 && lastTag `notElem` [StExpr, StAssign, StDrop] && tokMatch open >= 0) $
    softError "syntax/block-must-end-with-expression" sp
      "the last statement of a block must be an expression, which is the block's value"
  where
    -- the parameters of a trailing block: everything up to the `}` is the
    -- body of the function
    blockParams = do
      t <- cur
      t1 <- peek 1
      case () of
        _ | isVName t || isK TkUnderscore t, isSym "=>" t1 -> do
              node KBlockParams (pLambdaParam t >> bump)
              blockParams
          | isK TkOpenParen t, tokLam t -> do
              node KBlockParams (pParamList >> void (expectSym "=>"))
              blockParams
          | otherwise -> pure ()

pLambdaParam :: Token -> P ()
pLambdaParam t = if isK TkUnderscore t then bumpAs KPWild else bumpAs KPVar

stmtItem :: BlockCtx -> (Int, StmtTag) -> P (Int, StmtTag)
stmtItem ctx (i, prevTag) = do
  t <- cur
  before <- prevToken
  behindTry <- afterTry
  when (isK TkOpenBrace t && tokFirstOnLine t && maybe False tokAuto before) $
    if behindTry then syntaxError "syntax/brace-on-new-line" tryBraceOnNewLine
    else when (prevTag == StExpr) $ syntaxError "syntax/brace-on-new-line"
      "a `{` at the start of a line does not become the trailing block of the call on the previous line: move the `{` up to the previous line; if a standalone block is really intended, put an explicit `;` between the two"
  -- a clause of the `try` that ends the statement before
  previous <- lastNodeBefore
  t1 <- peek 1
  ahead0 <- lookahead
  let typed = isCtxKw "catch" t && not (null [() | x <- headOfClause ahead0, isSym ":" x])
      headOfClause ts = case ts of
        (c : o : rest) | isCtxKw "catch" c, isK TkOpenParen o, tokMatch o > tokIndex o
                       , inside <- takeWhile ((< tokMatch o) . tokIndex) rest
                       , (_ : b : _) <- dropWhile ((< tokMatch o) . tokIndex) rest, opensHere TkOpenBrace b -> outermost inside
        _ -> []
      outermost ts = case ts of
        (x : xs) | isOpener (tokKind x), tokMatch x > tokIndex x -> outermost (dropWhile ((<= tokMatch x) . tokIndex) xs)
                 | otherwise -> x : outermost xs
        [] -> []
  when (i > 0 && isClause t t1 && maybe False tokAuto before) $ case previous of
    Just p | endsWithTry False p || typed && endsWithTry True p -> clauseOnNewLine t
    _ -> pure ()
  tag <- pStmt ctx
  -- a lambda that looks like the parameters of a trailing block
  c <- lastNode
  s <- cur
  ahead <- lookahead
  let more = isK TkSemi s && any (not . isK TkSemi) (takeWhile (not . isK TkCloseBrace) ahead)
  case c of
    Just l | i == 0, ctx == BlockPlain, more, nodeKind l == KELambda, Just sp <- nodeSpan l ->
      softError "syntax/block-lambda" sp
        "this lambda is only the first statement of the block: `{ x => a; b }` is a function with several statements only directly after a call, `f(xs) { x => a; b }`; elsewhere write `x => { a; b }`"
    _ -> pure ()
  -- `let _ = e?`: an action that is run for what it does
  let dropped = maybe False dropsResult c
  pure (i + 1, if tag == StOther && dropped then StDrop else tag)

pStmt :: BlockCtx -> P StmtTag
pStmt ctx = do
  m <- mark
  mods <- pModifiers
  t <- cur
  t1 <- peek 1
  t3 <- peek 3
  ahead <- lookahead
  case () of
    _ | isCtxKw "var" t, not (tokFirstOnLine t1), isVName t1 || tokWsBefore t1 && isJust (bareBinding (drop 1 ahead)) -> do
          checkMods "a variable" [] False False mods
          bump
          walrus <- walrusAhead <$> lookahead
          pPat
          pOptTypeAnn
          a <- cur
          forM_ walrus $ \w -> syntaxErrorAt "syntax/walrus" (tokSpan w) (walrusMessage "a variable" ("var " <> tokText t1 <> " = 0"))
          when (isSym "<-" a) $ syntaxError "syntax/variable-bind"
            ("a variable is declared with a value: take the result of the action with `?`, `var " <> tokText t1 <> " = act?`")
          ok <- expectSym "="
          when ok pExpr
          wrapFrom m KSVar
          pure StOther
      | isKw "let" t || isKw "fn" t && not (isK TkOpenBrace t1)
          || tokKind t == TkKeyword && tokText t `elem` ["infix", "infixl", "infixr"] ->
          pCommonDecl InBlock m mods >> pure StOther
      | tokKind t == TkKeyword && tokText t `elem` ["data", "newtype", "type", "class", "instance", "import", "module", "foreign", "default"]
          || isCtxKw "pattern" t && tokKind t1 == TkConId && not (tokFirstOnLine t1) -> do
          syntaxError "syntax/declaration-in-block"
            ("`" <> tokText t <> "` declarations may only appear at the top level, not in a block")
          pure StOther
      | isK TkPragma t -> syntaxError "syntax/pragma" (pragmaAdvice t) >> pure StOther
      | isVName t, isSym ":" t1 -> do
          let untilSemi = takeWhile (not . isK TkSemi) ahead
          if any (isK TkComma) (take 1 untilSemi) || not (any (isSym "=") untilSemi) && ctx == BlockPlain
            then syntaxError "syntax/object-literal"
                   "curly has no anonymous object literals: record construction needs the constructor name, and fields use `=`: `Person { name = \"a\" }`"
            else signature
          pure StField
      | isVName t, isDoubleColon t1 -> signature >> pure StField
      | isK TkOpenParen t, isSym ":" t3, isOpTok t1 -> signature >> pure StField
      | not (null (mAttrs mods)) || isJust (mExport mods) -> unexpected "a definition" >> pure StOther
      | otherwise -> exprStmt m
  where
    signature = syntaxError "syntax/signature"
      "there are no separate type signatures: write the types in the definition, `fn f(x: A): B = …` or `let x: A = …`"
    exprStmt m = do
      yields <- pYield
      if yields then pure StAssign else do
        before <- prevToken
        pExprAt PlaceStmt
        ahead <- lookahead
        -- `p { age = 2 }`, `{ a = 1, ...p }`: meant as a record
        let end = separator ahead
            record = any (isK TkComma) end
              || ctx == BlockTrailing && any (isK TkOpenBrace) before && maybe True (isK TkCloseBrace) end
        assigned <- if record then pure False else pAssignment m
        if assigned then pure StAssign else leftover (any (isK TkComma) end) >> pure StExpr
    separator ts = case ts of
      (t : rest) | isOpener (tokKind t), tokMatch t > tokIndex t -> separator (dropWhile ((<= tokMatch t) . tokIndex) rest)
                 | isK TkComma t || isK TkSemi t || isK TkCloseBrace t -> Just t
                 | otherwise -> separator rest
      [] -> Nothing
    leftover fields = do
      t <- cur
      when (isSym "=" t) $ do
        ahead <- lookahead
        let spreadLater = any (\x -> isK TkVarSym x && "..." `T.isPrefixOf` tokText x || isK TkSpread x) ahead
        case () of
          _ | spreadLater -> syntaxError "syntax/spread-not-first"
                "the spread of a record update must be the first item and there can be only one: `{ ...p, a = 1 }`"
            | ctx == BlockTrailing -> syntaxError "syntax/record-update-haskell-style"
                "this `{` is a trailing block, not a record update; a record update is written `{ ...p, age = 2 }`"
            | fields, ctx == BlockPlain -> syntaxError "syntax/object-literal"
                "curly has no anonymous object literals: a record is made with the name of its constructor, `Person { name = \"a\", age = 1 }`, and a copy with other fields is `{ ...p, age = 2 }`; several values without a type are a tuple, `(a, b)`"
            | otherwise -> syntaxError "syntax/missing-let"
                "a definition in a block must start with `let`: `let x = …`; a record update is written `{ ...p, x = … }`"

-- ---------------------------------------------------------------------------
-- Expressions

-- @expr ::= {closed op} (closed | open)@, a flat sequence.
pExpr :: P ()
pExpr = pExprAt PlaceExpr

-- | Where an expression stands.  The branches of an @if@ or a @match@ are
-- statements if it is one itself, or the whole right side of a @let@ or the
-- whole body of a function; a loop is a statement in the first two places
-- and has a value, the list of what it yields, in the others.
data ExprPlace
  = PlaceStmt    -- ^ a statement of a block
  | PlaceBranch  -- ^ a branch of a statement
  | PlaceRhs     -- ^ the right side of a @let@ in a block, the body of a function after @=@
  | PlaceExpr    -- ^ anywhere else: its value is used
  deriving Eq

pExprAt :: ExprPlace -> P ()
pExprAt place = do
  m <- mark
  n <- exprSeq place
  when (n > 0) (wrapFrom m KEOpSeq >> checkPipe)
  setLast LExpr

-- Returns the number of operators read.
exprSeq :: ExprPlace -> P Int
exprSeq = go 0
  where
    go :: Int -> ExprPlace -> P Int
    go n place = do
      open <- pOperand place
      if open then afterOpen place >> pure n else do
        t <- cur
        if isOpTok t
          then do
            checkOperator t
            bump
            t' <- cur
            if isK TkCloseParen t'
              then sectionError t >> pure (n + 1)
              else go (n + 1) PlaceExpr
          else checkAfterExpr >> pure n
    -- a loop ends the expression it is in
    afterOpen place = do
      t <- cur
      c <- lastNode
      case c of
        Just l | isOpTok t, nodeKind l `elem` [KEFor, KEWhile] ->
                   syntaxError "syntax/misplaced-loop"
                     ((if place == PlaceRhs then "a loop is all of the right side it stands on" else "a loop that is a statement has no value")
                       <> ", and no operator can follow it: to use the list of what a loop yields, give it a name, `let ys = for (…) { … }`")
               | isOpTok t, nodeKind l == KECollect ->
                   syntaxError "syntax/misplaced-loop"
                     ("no operator can follow a loop: put the loop in parentheses, `(for (…) { … }) " <> tokText t <> " …`, or give its list a name with `let`")
        Just l | isK TkBindMark t, nodeKind l `elem` [KEFor, KEWhile, KECollect] ->
                   syntaxError "syntax/bind-mark-operand"
                     "a `?` cannot follow the block of a loop: put the loop in parentheses, `(for (…) { … })?`"
        Just l | nodeKind l == KETry -> do
          t1 <- peek 1
          case () of
            _ | isK TkBindMark t -> syntaxError "syntax/bind-mark-operand"
                  "a `?` cannot follow the block of a `try`: put the `try` in parentheses, `(try { … } catch (e: T) { … })?`"
              | isClause t t1 -> clauseOnNewLine t
              | isOpTok t || (isK TkOpenParen t || isTightSym "." t) && not (tokFirstOnLine t) -> syntaxError "syntax/try-operand"
                  "nothing follows the last block of a `try` in an expression: put the `try` in parentheses, `(try { … } catch (e: T) { … })`, or give its value a name with `let x = (try …)?`"
              | otherwise -> pure ()
        _ -> pure ()

-- | @x |> f(a)@ is @f(a, x)@ and binds weaker than every operator.
isPipe :: Token -> Bool
isPipe t = tokKind t == TkVarSym && tokText t == "|>"

-- Operators that are read together with their whole right side in practice:
-- next to a pipe the reader cannot tell which comes first.
checkPipe :: P ()
checkPipe = do
  c <- lastNode
  case c of
    Just n | nodeKind n == KEOpSeq, any isPipe (childTokens n)
           , (t : _) <- [t | t <- childTokens n, tokText t `elem` [">>=", ">>", "=<<", "&", "<&>", ">>>", "<<<", ">=>", "<=<"]] ->
      softError "syntax/pipe-mix" (tokSpan t)
        ("`" <> tokText t <> "` next to `|>` needs parentheses: `|>` binds weaker than every operator, so this would be `(a " <> tokText t <> " b) |> f`")
    _ -> pure ()

-- `?` and the compound assignments of other languages.  As infix operators
-- they are errors; a library that has an operator of such a name is reached
-- with the name in parentheses, `(+=)(a, b)`, or with the name of its
-- module, `a L.+= b`.
compoundAssignments :: [Text]
compoundAssignments = ["+=", "-=", "*=", "&&=", "||=", "??=", "++="]

compoundAssignment :: Token -> Text
compoundAssignment t =
  "there are no compound assignments: a variable declared with `var x = …` gets a new value with "
    <> (if op == "??" then "an assignment that is written out, `x = fromMaybe(e, x)`" else "`x = x " <> op <> " e`")
    <> "; an operator of a library that has this name is applied as a function, `(" <> tokText t <> ")(a, b)`"
  where op = T.dropEnd 1 (tokText t)

ternary :: Text
ternary = "there is no `c ? a : b`: a choice between two values is `if (c) a else b`; an operator of a library that has this name is applied as a function, `(?)(a, b)`; to take the result of an action, `?` touches it: `f(x)?`"

-- The definition of an operator that cannot be used between its operands.
reservedOperator :: Token -> P ()
reservedOperator t = case reservedOperatorMessage t of
  Just msg -> softError "syntax/reserved-operator" (tokSpan t) msg
  Nothing -> pure ()

-- What is wrong with the name, for a `fn`, a fixity declaration and a `let`
-- alike.
reservedOperatorMessage :: Token -> Maybe Text
reservedOperatorMessage t
  | isK TkVarSym t, tokText t == "?" || tokText t `elem` compoundAssignments = Just
      ("an operator cannot be named `" <> tokText t <> "`: "
        <> (if tokText t == "?" then "`c ? a : b` is not available" else "compound assignments are not available")
        <> ", and `a " <> tokText t <> " b` is an error wherever it is written; choose another name")
  | otherwise = Nothing

-- Operators that are not available, or not in this position.
checkOperator :: Token -> P ()
checkOperator t
  | isK TkVarSym t, tokText t == "?" = syntaxErrorAt "syntax/ternary" (tokSpan t) ternary
  | isK TkVarSym t, tokText t `elem` compoundAssignments =
      syntaxErrorAt "syntax/compound-assignment" (tokSpan t) (compoundAssignment t)
  | isK TkVarSym t, tokText t `elem` ["$", "$!"] = softError "syntax/dollar" (tokSpan t)
      ("`" <> tokText t <> "` is not used: write the call with parentheses, `f(g(x))`, or with a block, `f(x) { … }`"
       <> (if tokText t == "$!" then "; to evaluate an argument first, bind it with `let !y = …`" else ""))
  | isK TkVarSym t, tokText t `elem` ["^", "^^", "**"] = do
      c <- lastNode
      case c of
        Just n | nodeKind n == KENeg, Just sp <- nodeSpan n -> softError "syntax/negated-power" sp
          ("a negation in front of `" <> tokText t <> "` can be read in two ways: write `(-x) " <> tokText t <> " 2` or `-(x " <> tokText t <> " 2)`")
        _ -> pure ()
  | otherwise = pure ()

sectionError :: Token -> P ()
sectionError op = syntaxErrorAt "syntax/section" (tokSpan op)
  ("operator sections are not available: write a lambda, `x => x " <> tokText op <> " 1`; the operator itself is the function `(" <> tokText op <> ")`")

-- Targeted errors for tokens that can never follow a complete operand.
checkAfterExpr :: P ()
checkAfterExpr = do
  t <- cur
  t1 <- peek 1
  before <- prevToken
  br <- inBrackets
  previous <- lastNode
  let lineStartInBrackets = br && tokFirstOnLine t
  case () of
    _ | isPrefixSym "-" t -> syntaxError "syntax/prefix-minus-after-operand"
          "a negation directly follows an operand: write subtraction as `a - b` (whitespace on both sides); to pass a negative argument write `f(-b)`"
      | isPrefixSym "!" t || isPrefixSym "." t -> syntaxError "syntax/operator-spacing"
          ("`" <> tokText t <> "` has whitespace on one side and none on the other: put whitespace on both sides of the operator, or on neither")
      | isSym "@" t -> syntaxError "syntax/type-application"
          "a type argument is written in angle brackets: `read<Int>(s)`"
      | isSym "<-" t -> syntaxError "syntax/stray-bind-arrow"
          "curly has no `<-`: a loop goes through a collection with `in`, `for (let x in xs)`, and the result of an action is `let x = act?`; to compare with a negative number write `a < -1`"
      | isK TkTightLt t -> syntaxError "syntax/angle-in-expression"
          "a `<` that touches what precedes it opens type arguments: write a comparison with whitespace on both sides, `a < b`"
      | isEscapedName t, startsOperand t1 || isK TkOpenParen t1 -> syntaxError "syntax/backtick-infix"
          ("a function is not used between its arguments: write `" <> backtickBody t <> "(a, b)`; backticks only escape a name that is a keyword")
      | lineStartInBrackets, isClause t t1, maybe False (endsWithTry True) previous -> clauseOnNewLine t
      | isK TkOpenBrace t, lineStartInBrackets, maybe False (isCtxKw "try") before ->
          syntaxError "syntax/brace-on-new-line" tryBraceOnNewLine
      | (isK TkOpenParen t || isK TkOpenBrace t) && lineStartInBrackets ->
          syntaxError "syntax/missing-comma-or-operator"
            "a comma or operator is missing here: an opening bracket at the start of a line is not a call or trailing block of the previous line"
      | startsOperand t && lineStartInBrackets -> syntaxError "syntax/missing-comma-or-operator"
          "a comma or operator is missing here: two operands cannot be separated by a line break alone"
      | isK TkOpenBracket t, not (tokWsBefore t) -> syntaxError "syntax/juxtaposition"
          "there is no index notation: the element of a list at a position is `xs !! i`; a call is written `f(x)`"
      | isVName t, isSym "=" t1, Just p <- before, tokKind p == TkVarId, tokText p `elem` ["const", "val"], tokFirstOnLine p ->
          syntaxErrorAt "syntax/missing-let" (tokSpan p)
            ("there is no `" <> tokText p <> "`: a definition is written `let " <> tokText t <> " = …`, and a variable that is assigned to later `var " <> tokText t <> " = …`")
      -- `c? a : b`
      | startsOperand t || isEscapedName t, Just q <- before, isK TkBindMark q, not (tokFirstOnLine t) ->
          syntaxErrorAt "syntax/ternary" (tokSpan q) ternary
      | startsOperand t || isEscapedName t -> do
          -- `# two words`, on a line of its own or behind a statement
          line <- tokensBefore 2
          ctx <- getYield
          case line of
            -- `x => yield x`: the word is the keyword only where a statement starts
            w : _ | tokKind w == TkVarId, tokText w == "yield", not (tokFirstOnLine t), ctx /= YieldLoop ->
              yieldWithoutLoop ctx (tokSpan w)
            [w, h] | isSym "#" h, not (tokFirstOnLine t), not (tokFirstOnLine w) -> syntaxErrorAt "syntax/hash-comment" (tokSpan h) hashComment
            _ -> syntaxError "syntax/juxtaposition" "juxtaposition is not function application: a call is written `f(x)`, with several arguments `f(a, b)`"
      | otherwise -> pure ()

-- | One operand of an infix sequence.  Returns True for an /open/ operand
-- (lambda, @if@), which extends as far as possible and ends the sequence.
pOperand :: ExprPlace -> P Bool
pOperand place = do
  t <- cur
  t1 <- peek 1
  case () of
    _ | (isVName t || isK TkUnderscore t), isSym "=>" t1 -> do
          node KELambda (pLambdaParam t >> bump >> lambdaBody)
          pure True
      | isK TkOpenParen t, tokLam t -> do
          node KELambda $ do
            pParamList
            void (expectSym "=>")
            lambdaBody
          pure True
      | isKw "if" t -> pIf place >> pure True
      | isKw "return" t -> do
          -- without a value it is `return pure(Unit)`
          node KEReturn (bump >> unless (tokKind t1 `elem` [TkSemi, TkCloseBrace, TkEOF] || isKw "else" t1) pExpr)
          pure True
      | isKw "while" t -> pLoop place KEWhile InCondition >> pure True
      | isCtxKw "for" t, isK TkOpenParen t1 -> do
          t2 <- peek 2
          t3 <- peek 3
          case () of
            _ | isKw "let" t2 -> pLoop place KEFor InComprehension >> pure True
              | isVName t2 || isK TkUnderscore t2, goesThrough t3 -> do
                  syntaxErrorAt "syntax/missing-let" (tokSpan t2)
                    ("a loop is written `for (let " <> tokText t2 <> " in xs) { … }`")
                  pure True
              | otherwise -> pPostfixAt place >> pure False
      | isCtxKw "for" t, isVName t1 || isK TkUnderscore t1 || isKw "let" t1 -> do
          t2 <- peek 2
          t3 <- peek 3
          let (name, arrow) = if isKw "let" t1 then (t2, t3) else (t1, t2)
          if (isVName name || isK TkUnderscore name) && goesThrough arrow
            then do
              syntaxErrorAt "syntax/missing-let" (tokSpan t1)
                ("a loop is written `for (let " <> tokText name <> " in xs) { … }`, with parentheses")
              pure True
            else pPostfixAt place >> pure False
      | isCtxKw "try" t, isK TkOpenBrace t1, not (tokFirstOnLine t1), tokMatch t1 > tokIndex t1 -> do
          ahead <- lookahead
          case dropWhile ((<= tokMatch t1) . tokIndex) ahead of
            behind : next : _ | isClause behind next, not (tokFirstOnLine behind) -> pTry >> pure True
            _ -> pPostfixAt place >> pure False
      | isPrefixSym "-" t -> node KENeg (bump >> pPostfix) >> pure False
      | isSym "-" t -> do
          if tokOcc t == OccTight
            then syntaxError "syntax/tight-minus-operand" "leave a space before the negation: `if (c) -1 else 1` (a `-` that touches the previous token is binary minus)"
            else do
              before <- prevToken
              if maybe False (isK TkOpenBrace) before && not (tokWsBefore t)
                then syntaxErrorAt "syntax/haskell-syntax" (maybe (tokSpan t) (\b -> spanUnion (tokSpan b) (tokSpan t)) before) haskellComment
                else syntaxError "syntax/loose-minus-operand" "negation must touch its operand: `-x` (a `-` followed by whitespace is binary minus, and its left operand is missing here)"
          node KENeg (bump >> pPostfix)
          pure False
      | otherwise -> pPostfixAt place >> pure False

lambdaBody :: P ()
lambdaBody = plainBody "a lambda" "x => { … }" >> withYield intoFunction (pExprAt PlaceRhs)

-- Where the grammar has a block in braces, a `do` in front of it would say
-- nothing, or in a branch something else than it seems: a `return` in the
-- block of a `do` ends that block only.
plainBody :: Text -> Text -> P ()
plainBody what example = do
  t <- cur
  t1 <- peek 1
  when (isKw "do" t && opensHere TkOpenBrace t1) $ softError "syntax/do-block" (tokSpan t)
    ("the block of " <> what <> " has no `do`: `" <> example <> "`; `do { … }` is a block that is a value, `let step = do { … }`")

-- @'for' '(' quals ')' block@ and @'while' '(' quals ')' block@
--
-- A loop that is a statement, or a branch of one, is run for what it does.
-- Anywhere else it is a collecting loop ('KECollect' around it): its value
-- is the list of what the @yield@ statements of its body give.
pLoop :: ExprPlace -> NodeKind -> QualPlace -> P ()
pLoop at kind place = do
  m <- mark
  pLoopWith (if collects then const YieldLoop else intoStatementLoop (at == PlaceBranch)) kind place
  when collects (wrapFrom m KECollect)
  where collects = at `elem` [PlaceRhs, PlaceExpr]

pLoopWith :: (YieldCtx -> YieldCtx) -> NodeKind -> QualPlace -> P ()
pLoopWith yields kind place = node kind $ do
  kw <- cur
  bump
  t <- cur
  if not (isK TkOpenParen t)
    then syntaxError "syntax/condition-needs-parens" ("the condition of `" <> tokText kw <> "` needs parentheses: `" <> tokText kw <> " (c) { … }`")
    else do
      node KECond (group leftoverInHead (pQuals place))
      when (place == InCondition) checkCondition
      b <- cur
      if opensHere TkOpenBrace b then withYield yields (pBlock BlockPlain)
      else unexpected ("`{`: the body of a `" <> tokText kw <> "` is a block")
  where
    -- `for (let i = 0; i < n; i++)`
    leftoverInHead = do
      t <- cur
      if kind == KEFor && isK TkSemi t
        then syntaxError "syntax/for-generator"
               "there is no loop in three parts: a `for` goes through a collection, and a counting loop through a range, `for (let i in [0 .. n - 1]) { … }`"
        else leftoverIn ")"

-- The first two tokens of a clause of a @try@: @catch (@ or @finally {@.
isClause :: Token -> Token -> Bool
isClause t t1 = isCtxKw "catch" t && isK TkOpenParen t1 || isCtxKw "finally" t && isK TkOpenBrace t1

-- @try ::= 'try' block {'catch' '(' pat [':' type] ')' block} ['finally' block]@,
-- with at least one clause.  The cursor is on the @try@, and the caller has
-- seen that a clause follows the block on the line of its @}@: without one,
-- @try { … }@ is the call of a function with a trailing block.  The words
-- are names everywhere else.  A clause that begins a line is not read here:
-- there the word is a name again.
pTry :: P ()
pTry = node KETry $ do
  bump
  first <- peek 1
  second <- peek 2
  let parameters = (isVName first || isK TkUnderscore first) && isSym "=>" second || isK TkOpenParen first && tokLam first
  when parameters $ softError "syntax/try-block-parameters" (tokSpan first) "the block of a `try` takes no parameters"
  pBlock (if parameters then BlockTrailing else BlockPlain)
  clauses False
  where
    clauses final = do
      t <- cur
      t1 <- peek 1
      case () of
        _ | tokFirstOnLine t || not (isClause t t1) -> pure ()
          | isCtxKw "catch" t -> do
              when final $ softError "syntax/try-clause-order" (tokSpan t)
                "the `catch` clauses come before `finally`: `try { … } catch (e: T) { … } finally { … }`"
              node KCatch $ do
                bump
                group (leftoverIn ")") (pPat >> pOptTypeAnn)
                body "the body of a `catch` clause is a block"
              clauses final
          | otherwise -> do
              when final $ softError "syntax/try-clause-order" (tokSpan t) "a `try` has one `finally` block"
              node KFinally (bump >> body "what follows `finally` is a block")
              clauses True
    body what = do
      b <- cur
      if opensHere TkOpenBrace b then pBlock BlockPlain else unexpected ("`{`: " <> what)

-- Is the last word in front of the cursor a @try@ at the end of its line?
-- Then a @{@ that begins the next line was meant as its block.
afterTry :: P Bool
afterTry = do
  before <- tokensBefore 2
  pure (case filter (not . tokAuto) before of
    w : _ -> isCtxKw "try" w
    [] -> False)

tryBraceOnNewLine :: Text
tryBraceOnNewLine = "the block of a `try` begins on the line of the `try`: write `try {`; a `try` alone at the end of a line is a name"

-- A clause of a @try@ at the start of a line, where it is no part of the
-- @try@ in front of it.
clauseOnNewLine :: Token -> P ()
clauseOnNewLine t = syntaxError "syntax/clause-on-new-line"
  ("a `" <> tokText t <> "` belongs to the `try` only on the line of its `}`: write `} " <> tokText t
    <> (if tokText t == "catch" then " (e: T) {`" else " {`"))

-- Does the node end with a @try@ and its clauses, so that a clause could
-- follow?  With @call@, does it end with the call @try { … }@, which a
-- clause would have made a @try@?
endsWithTry :: Bool -> Node -> Bool
endsWithTry call n = case reverse (nodeChildren n) of
  _ | nodeKind n == KETry -> not call
  [CNode b, CNode f] | nodeKind n == KETrailing, nodeKind b == KEBlock, nodeKind f == KEVar -> call && map tokText (childTokens f) == ["try"]
  CNode c : _ -> endsWithTry call c
  _ -> False

-- A branch of an @if@ or of a @match@: an expression, or an assignment
-- where the whole construct is a statement.
pBranch :: ExprPlace -> P ()
pBranch place = do
  m <- mark
  yields <- if place == PlaceBranch then pYield else pure False
  unless yields $ do
    plainBody "a branch" "if (c) { … }"
    pExprAt place
    void (pAssignment m)

-- The place of the branches of an @if@ or a @match@ that stands there.
branchPlace :: ExprPlace -> ExprPlace
branchPlace place = if place == PlaceExpr then PlaceExpr else PlaceBranch

-- @yield ::= 'yield' expr@, where a statement starts.  The word is a name
-- everywhere else, and here too unless the body of a collecting loop is
-- being read and the value follows on the same line: `yield(x)` in a loop
-- that is a statement calls a function of that name.  Returns False if the
-- statement is something else.
pYield :: P Bool
pYield = do
  t <- cur
  t1 <- peek 1
  t2 <- peek 2
  ctx <- getYield
  let operand = startsOperand t1 || isEscapedName t1 || isPrefixSym "-" t1
      value = operand || isK TkOpenParen t1 || isK TkOpenBrace t1
  case ctx of
    _ | not (isCtxKw "yield" t) || tokFirstOnLine t1 -> pure False
    YieldLoop
      | isK TkOpenParen t1, isK TkCloseParen t2 -> do
          softError "syntax/yield-unit" (spanUnion (tokSpan t) (tokSpan t2))
            "`yield()` yields nothing: the unit value is `yield Unit`, the function is `` `yield` ``"
          node KSYield (bump >> pExpr)
          pure True
      | value -> node KSYield (bump >> pExpr) >> pure True
      | otherwise -> pure False
    _ | operand -> yieldWithoutLoop ctx (tokSpan t) >> pure False
      | otherwise -> pure False

-- @yield e@ where the word is not the keyword.
yieldWithoutLoop :: YieldCtx -> Span -> P ()
yieldWithoutLoop ctx sp =
  syntaxErrorAt (if ctx `elem` [YieldFunction, YieldBlock] then "syntax/yield-in-function" else "syntax/yield-outside-loop") sp $ case ctx of
    YieldFunction -> "`yield` belongs to the loop, and this is another function: use `for` and `if` in the place of `forM_` and `when`"
    YieldBlock -> "`yield` belongs to the loop, and this is a block of its own: write the `yield` as a statement of the loop, or of a branch of an `if` or a `match` there"
    YieldStatementLoop -> "`yield` adds a value to the list a loop gives, and this loop is a statement whose value is not used: give the loop a name, `let ys = for (…) { … }`" <> function
    YieldBranchLoop -> "`yield` adds a value to the list a loop gives, and this loop is a branch of a statement, which gives no list: put the loop in parentheses, `(for (…) { … })`, or give it a name with `let`" <> function
    _ -> "`yield` adds a value to the list a loop gives, and there is no loop around it: `let ys = for (let x in xs) { yield f(x) }`" <> function
  where function = "; a function called `yield` is called with `` `yield`(x) ``"

-- What a @yield@ belongs to inside a function, a block of its own and the
-- body of a loop that is a statement.
intoFunction, intoBlock :: YieldCtx -> YieldCtx
intoFunction y = case y of
  YieldNone -> YieldNone
  YieldStatementLoop -> YieldNone
  YieldBranchLoop -> YieldNone
  _ -> YieldFunction
intoBlock y = if y == YieldLoop then YieldBlock else y

intoStatementLoop :: Bool -> YieldCtx -> YieldCtx
intoStatementLoop branch y
  | y == YieldLoop = YieldLoop
  | branch = YieldBranchLoop
  | otherwise = YieldStatementLoop

-- @'=' expr@ after an expression that is just a name.
pAssignment :: Mark -> P Bool
pAssignment m = do
  t <- cur
  c <- lastNode
  case c of
    Just n | isSym "=" t, nodeKind n == KEVar, all (isK TkVarId) (childTokens n) -> do
      bump
      pExpr
      wrapFrom m KSAssign
      pure True
    _ -> pure False

-- @ifexpr ::= 'if' '(' quals ')' expr ['else' expr]@
pIf :: ExprPlace -> P ()
pIf place = node KEIf $ do
  bump
  t <- cur
  case tokKind t of
    TkOpenParen -> do
      node KECond (group (leftoverIn ")") (pQuals InCondition))
      checkCondition
      pBranch (branchPlace place)
      e <- cur
      when (isKw "else" e) (bump >> pBranch (branchPlace place))
    TkOpenBrace -> syntaxError "syntax/multiway-if"
      "`if { | c -> a }` is not available: write `if (c) a else if (d) b else e`"
    _ -> syntaxError "syntax/condition-needs-parens" "the condition of `if` needs parentheses: `if (c) a else b`"

-- Post-parse check: a condition that only names values is always true.
checkCondition :: P ()
checkCondition = do
  c <- lastNode
  panic <- inPanic
  case c of
    Just cond | not panic, qs@(_ : _) <- childNodes cond, all bindsVariable qs, Just sp <- nodeSpan cond ->
      softError "syntax/condition-always-true" sp
        "this condition only gives a name to a value and is always true: to test a value write `if (isValid(u)) …`"
    _ -> pure ()

bindsVariable :: Node -> Bool
bindsVariable q = nodeKind q == KQLet && maybe False (isVarPat . fst) (qualParts q)

-- The pattern of a qualifier and its right side.
qualParts :: Node -> Maybe (Node, Node)
qualParts q = case [k | k <- childNodes q, nodeKind k /= KTypeAnn] of
  (p : e : _) -> Just (p, e)
  _ -> Nothing

-- @postfix@: a primary followed by suffixes and at most one trailing block.
pPostfix :: P ()
pPostfix = pPostfixAt PlaceExpr

pPostfixAt :: ExprPlace -> P ()
pPostfixAt place = do
  m <- mark
  t <- cur
  pPrimary place
  suffixes m (isCon t)

-- @bare@: the chain so far is exactly one constructor name.
suffixes :: Mark -> Bool -> P ()
suffixes m bare = do
  t <- cur
  t1 <- peek 1
  case tokKind t of
    TkOpenParen | not (tokFirstOnLine t) -> do
      parenList KArgList pExpr
      wrapFrom m KECall
      suffixes m False
    TkOpenBrace | not (tokFirstOnLine t) ->
      if bare
        then do
          pRecordFields
          wrapFrom m KERecordCon
          closed "syntax/suffix-after-record" "a record construction cannot be directly followed by a call, field access or trailing block; parenthesise it first"
        else do
          if isK TkSpread t1
            then do
              syntaxError "syntax/trailing-spread"
                "a `{` in trailing position is always a block; pass a record update as an argument inside the argument list: `f(k, { ...s, n = 1 })`"
              pRecordUpdate
            else withYield intoFunction (pBlock BlockTrailing)
          wrapFrom m KETrailing
          closed "syntax/trailing-block-not-last" "there can be only one trailing block, and it must be the last item of the call chain; to continue, parenthesise the whole thing first: `(f(a) { … }).x`"
    TkVarSym
      | isTightSym "." t || (isPrefixSym "." t && tokFirstOnLine t) ->
          if isVName t1
            then bump >> bumpAs KName >> wrapFrom m KEField >> suffixes m False
            else syntaxError "syntax/expected-field-name"
                   "a tight `.` is field access and must be followed by a field name; function composition needs whitespace on both sides: `f . g`"
    TkReservedOp | isTightSym "@" t -> syntaxError "syntax/type-application"
      "a type argument is written in angle brackets: `read<Int>(s)`"
    -- `e?`: the result of the action `e`
    TkBindMark -> do
      bump
      wrapFrom m KEBind
      suffixes m False
    TkTightLt
      | tokMatch t > tokIndex t, not (tokMismatched t) -> do
          pTypeArgs
          wrapFrom m KETypeApp
          suffixes m False
      | otherwise -> syntaxError "syntax/angle-in-expression"
          "a `<` that touches what precedes it opens type arguments, and this one has no closing `>`: write a comparison with whitespace on both sides, `a < b`"
    _ -> pure ()
  where
    closed rule msg = do
      t <- cur
      when ((isK TkOpenParen t || isK TkOpenBrace t) && not (tokFirstOnLine t)
            || isTightSym "." t) $ syntaxError rule msg
      when (isK TkBindMark t) $ syntaxError "syntax/bind-mark-operand"
        (if rule == "syntax/suffix-after-record"
           then "a `?` cannot follow a record construction: parenthesise it first, `(Con { … })?`"
           else "a `?` cannot follow a trailing block: parenthesise the call first, `(f(a) { … })?`")

-- @'{' fields '}'@ after a bare constructor.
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
          | isSym ".." t -> syntaxError "syntax/record-wildcard" wildcardText
          | isQVName t, isSym "=" t1 || isK TkComma t1 || isK TkCloseBrace t1 -> do
              node KFieldBind $ do
                bumpAs KName
                when (isSym "=" t1) (bump >> pExpr)
              c <- cur
              when (isK TkComma c) (bump >> fields)
          | isQVName t, isSym ":" t1 -> syntaxError "syntax/record-colon"
              "record construction and update use `=`: `Stats { steps = 0 }`; `:` is only for declaring a field's type"
          | otherwise -> syntaxError "syntax/block-after-constructor"
              "a `{` after a constructor is record construction (`Con { field = e }`); to pass a block or a function to a constructor write `Just({ … })`, `Parser(s => …)`"

wildcardText :: Text
wildcardText = "record wildcards (`{ .. }`) are not available: name the fields, `Config { port, host }`, or use `cfg.port`"

-- @'{' '...' expr ',' fbind {',' fbind} [','] '}'@; the cursor is on the @{@.
pRecordUpdate :: P ()
pRecordUpdate = do
  node KERecordUpdate $ do
    open <- cur
    let needsField = syntaxErrorAt "syntax/empty-record-update" (tokSpan open)
          "a record update needs at least one field: `{ ...p, age = 2 }`"
    group (unexpected "`,` or `}`") $ do
      bump                                   -- the spread token
      t <- cur
      if isK TkCloseBrace t || isK TkComma t
        then syntaxErrorAt "syntax/empty-record-update" (tokSpan open)
               "`...` must be followed by the value being updated and at least one field: `{ ...p, age = 2 }` (`...` is not an ellipsis placeholder)"
        else do
          pExpr
          c <- cur
          c' <- peek 1
          case () of
            _ | isK TkCloseBrace c || isK TkComma c && isK TkCloseBrace c' -> needsField
              | isK TkComma c -> bump >> fields
              | otherwise -> pure ()
  checkSpreadSource
  checkPaths
  where
    fields = do
      t <- cur
      t1 <- peek 1
      case () of
        _ | isK TkCloseBrace t -> pure ()
          | isK TkSpread t -> syntaxError "syntax/spread-not-first"
              "the spread of a record update must be the first item and there can be only one: `{ ...p, a = 1 }`"
          | isSym ".." t -> syntaxError "syntax/record-wildcard" wildcardText
          | isQVName t, isSym ":" t1 -> syntaxError "syntax/record-colon"
              "record construction and update use `=`: `{ ...p, steps = 0 }`; `:` is only for declaring a field's type"
          | isQVName t -> do
              node KFieldBind $ do
                bumpAs KName
                path
                e <- cur
                if isSym "=" e then bump >> pExpr
                else when (isTightSym "." t1) $ unexpected "`=` and the new value of the field"
              c <- cur
              when (isK TkComma c) (bump >> fields)
          | otherwise -> unexpected "a field name"
    -- the fields of `addr.city = …` after the first
    path = do
      d <- cur
      f <- peek 1
      when (isTightSym "." d) $ do
        bump
        if isVName f then bumpAs KName >> path else unexpected "a field name"
    -- `addr` together with `addr.city`, or the same field twice
    checkPaths = do
      c <- lastNode
      let binds = [ (map nodeName ns, b) | Just u <- [c], b <- childNodes u, nodeKind b == KFieldBind
                  , let ns = [x | x <- childNodes b, nodeKind x == KName] ]
          nodeName = T.concat . map tokText . nodeTokens
      sequence_
        [ softError "syntax/overlapping-update" sp
            ("this update changes `" <> T.intercalate "." p <> "` twice: " <> (if p == q then "name every field once" else "either replace `" <> T.intercalate "." (shorter p q) <> "` or change fields inside of it"))
        | ((p, b), i) <- zip binds [0 :: Int ..], Just sp <- [nodeSpan b]
        , (q : _) <- [[q | (q, _) <- take i binds, p `isPrefixOf` q || q `isPrefixOf` p]] ]
    shorter p q = if length p < length q then p else q
    -- post-parse check: a constructor is not a spread source
    checkSpreadSource = do
      c <- lastNode
      case c of
        Just u | (src : _) <- childNodes u, nodeKind src == KECon, Just sp <- nodeSpan src ->
          softError "syntax/spread-constructor-source" sp
            "the source of a spread cannot be a constructor; to start from a constructor write a record construction: `Config { port = 80, … }`"
        _ -> pure ()

pPrimary :: ExprPlace -> P ()
pPrimary place = do
  t <- cur
  t1 <- peek 1
  case tokKind t of
    TkVarId -> bumpAs KEVar
    TkQVarId -> bumpAs KEVar
    TkConId -> bumpAs KECon
    TkQConId -> bumpAs KECon
    TkUnderscore -> bumpAs KEWild
    TkBacktick | not (escapedOperator t) -> bumpAs (if backtickIsCon t then KECon else KEVar)
    k | isLiteralKind k -> bumpAs KELit
    TkStrOpen -> node KEInterp interpolated
    TkQuasiQuote -> bumpAs KEQuasiQuote
    TkSplice -> pSplice KESplice
    TkThOpen -> pQuote
    TkOpenParen -> pParenExpr
    TkOpenBracket -> pListExpr
    TkOpenBrace
      | isK TkSpread t1 -> pRecordUpdate
      -- the block of a branch belongs to the statement; any other is a
      -- block of its own
      | otherwise -> withYield (if place == PlaceBranch then id else intoBlock) (pBlock BlockPlain)
    TkKeyword
      | isKw "match" t -> pMatch place
      | isKw "do" t, opensHere TkOpenBrace t1 -> do
          withYield intoBlock (pBlockAfter bump BlockPlain)
          q <- cur
          when (isK TkBindMark q) $ syntaxError "syntax/bind-mark-operand"
            "a `?` cannot follow the block of a `do`: parenthesise it first, `(do { … })?`"
      | isKw "fn" t -> do
          syntaxError "syntax/fn-expression"
            "`fn` names a function; a function without a name is a lambda: `(x, y) => e`"
    TkTick -> do
      let named = not (tokWsBefore t1) && (tokKind t1 `elem` [TkVarId, TkQVarId, TkConId, TkQConId, TkBacktick])
      t2 <- peek 2
      case () of
        _ | named, tokWsBefore t2, not (tokFirstOnLine t2), tokKind t2 `elem` [TkVarId, TkConId] ->
              syntaxError "syntax/single-quotes" "a string is written with double quotes, `\"…\"`: single quotes are for one character, `'a'`"
          | named -> node KENameQuote (bump >> bumpAs KName)
          | isK TkOpenParen t1, not (tokWsBefore t1) -> node KENameQuote (bump >> pParenOp)
          | otherwise -> syntaxError "syntax/name-quote"
              "a name quote is `'name` for a value or a constructor and `''Name` for a type, the tick touching the name"
    _ | Just msg <- haskellForm t t1 -> syntaxError "syntax/haskell-syntax" msg
      | isSym "$" t || isSym "$$" t -> syntaxError "syntax/splice-form" "a splice is written `$(expr)`"
      | isSym "@" t -> syntaxError "syntax/type-application" "a type argument is written in angle brackets: `read<Int>(s)`"
      | isPrefixSym "." t -> syntaxError "syntax/section" "a field selector is written as a lambda: `p => p.name`"
      | isSym "#" t, tokFirstOnLine t -> syntaxError "syntax/hash-comment" hashComment
      | isOpTok t -> syntaxError "syntax/section"
          ("expected an expression, found the operator `" <> tokText t <> "`; operator sections are not available: write `x => x " <> tokText t <> " 1`")
      | isPrefixSym "!" t -> syntaxError "syntax/expected-expression"
          "expected an expression, found `!`: `!x` is not logical negation, which is the function `not(x)`"
      | otherwise -> do
          before <- prevToken
          case before of
            -- `i--`: the lexer has said it.  `i++` in front of a `}`, a `;`
            -- or the end of its line, which the lexer lets end there
            Just p | isSym "--" p -> reported
                   | isSym "++" p, not (tokWsBefore p) -> syntaxError "syntax/expected-expression"
              ("expected an expression, found " <> describe t <> ": `++` joins two lists; to add one to a variable write `i = i + 1`")
            _ -> syntaxError "syntax/expected-expression" ("expected an expression, found " <> describe t)
  where
    interpolated = do
      open <- cur
      next <- peek 1
      if tokKind next `elem` [TkStrMid, TkStrClose]
        then bump >> syntaxErrorAt "syntax/empty-interpolation" (tokSpan next)
               (if "#{" `T.isSuffixOf` tokText open
                  then "`#{}` needs an expression: `#{count}`; for the characters `#{` in a string write `\\#{`"
                  else "`${}` needs an expression: `${name}`; for the characters `${` in a string write `\\${`")
        else groupOpen leftover pExpr
      end <- cur
      case tokKind end of
        TkStrMid | tokMatch open >= 0 -> interpolated
        TkStrClose -> bump
        _ -> pure ()
    -- `${x:5.2f}`, `#{n: Int}`
    leftover = do
      t <- cur
      l <- getLast
      if l == LExpr && isSym ":" t
        then syntaxError "syntax/interpolation-format"
               "an insertion takes no format: `#{e}` is `show(e)` and nothing else. Format the value with a function, `${showFFloat(Just(2), x, \"\")}` from Numeric or `${printf(\"%5.2f\", x)}` from Text.Printf; an expression with its type is written `${(e : T)}`"
        else unexpected "`}`"
    -- Haskell notation where an expression is expected
    haskellForm x x1
      | isSym "\\" x, isKw "case" x1 = Just "Haskell's `\\case` is written `match { pat -> e }`"
      | isSym "\\" x = Just "a lambda is written with `=>`: `x => e`, or `(x, y) => e` for several parameters; `\\` is not used"
      | isKw "case" x = Just "Haskell's `case e of` is written `match (e) { pat -> e }`"
      | isKw "do" x = Just "a `do` block has braces, which start on the line of the `do`: `do { a; b }`"
      | isKw "let" x = Just "Haskell's `let … in e` is written as a block: `{ let x = …; e }`"
      | isKw "then" x = Just "`then` is not used: a conditional is `if (c) a else b`"
      | otherwise = Nothing

-- @splice ::= '$' '(' expr ')'@; the cursor is on the @$@.
pSplice :: NodeKind -> P ()
pSplice k = node k $ do
  bump
  node KEParen (group (unexpected "`)`") pExpr)

-- @thquote@: the content of a quotation bracket is curly notation.
pQuote :: P ()
pQuote = node KEQuote $ do
  t <- cur
  case tokText t of
    "[|" -> group (unexpected "`|]`") pExpr
    "[t|" -> group (unexpected "`|]`") pType
    o -> do
      syntaxError "syntax/quotation"
        ("the quotation `" <> o <> " … " <> (if o == "[||" then "||]" else "|]") <> "` is not available: only `[| expression |]` and `[t| type |]` are; macros are defined in a Haskell module")
      skipGroupAsError

-- @'match' '(' expr {',' expr} ')' '{' seq(alt) '}'@ or @'match' '{' seq(alt) '}'@
pMatch :: ExprPlace -> P ()
pMatch place = do
  m <- mark
  bump
  t <- cur
  case tokKind t of
    TkOpenParen -> do
      t1 <- peek 1
      when (isK TkCloseParen t1) $ softError "syntax/empty-match" (tokSpan t) "`match` needs a value: `match (e) { … }`"
      group (leftoverIn ")") (commaList (isK TkCloseParen) pExpr)
      b <- cur
      whole <- standsAlone b
      if isK TkOpenBrace b then alts (if whole then branchPlace place else PlaceExpr) else unexpected "`{`"
      wrapFrom m KEMatch
    TkOpenBrace -> withYield intoFunction (alts PlaceExpr) >> wrapFrom m KEMatchLambda
    _ -> do
      syntaxError "syntax/condition-needs-parens" "the value of `match` needs parentheses: `match (e) { … }`"
      wrapFrom m KEMatch
  where
    alts = pBraced . pAlt
    -- Is the `match` whose alternatives open here all of its expression?
    -- With a call, a field or an operator behind its `}` it is an operand,
    -- and in front of the `else` of a `let` it is the value that is matched.
    standsAlone open = do
      ahead <- lookahead
      pure $ case dropWhile ((<= tokMatch open) . tokIndex) ahead of
        _ | tokMatch open < tokIndex open -> True
        (n : _) -> not (isOpTok n || isSym "." n || isK TkTightLt n
                        || (isK TkOpenParen n || isK TkOpenBrace n) && not (tokFirstOnLine n)
                        || place == PlaceRhs && isKw "else" n)
        [] -> True

-- @alt ::= pat {',' pat} altrhs@
pAlt :: ExprPlace -> P ()
pAlt place = do
  node KAlt $ do
    pPat
    morePats
    altRhs place
  c <- lastNode
  case c of
    Just n | (p : qs@(_ : _)) <- [x | x <- childNodes n, isPatKind (nodeKind x)] ->
      let vars = sort . map tokText . patBinders
      in sequence_
           [ softError "syntax/alternative-variables" sp
               "the patterns of one alternative have to bind the same variables, because the right side uses them whichever matches"
           | q <- qs, vars q /= vars p, Just sp <- [nodeSpan q] ]
    _ -> pure ()

-- @{',' pat}@
morePats :: P ()
morePats = do
  t <- cur
  when (isK TkComma t) (bump >> pPat >> morePats)

altRhs :: ExprPlace -> P ()
altRhs place = do
  t <- cur
  case () of
    _ | isSym "=>" t -> syntaxError "syntax/fat-arrow-in-alt" "a `match` alternative uses `->`: `pat -> e`; `=>` is only for lambdas"
      | isSym "->" t -> node KArrowRhs (bump >> pBranch place)
      | isSym "|" t -> guardAlts place
      | otherwise -> unexpected "`->` or a guard `|`"

guardAlts :: ExprPlace -> P ()
guardAlts place = do
  t <- cur
  when (isSym "|" t) $ do
    node KGuardAlt $ do
      bump
      from <- cur
      pQuals InGuard
      guarded <- lastNode
      a <- cur
      let noCondition = case guarded of
            Just q | isConstructed q -> True
                   | nodeKind q == KELit -> isSym "|" a
            _ -> False
      panic <- inPanic
      when (noCondition && not panic) $ softError "syntax/guard-is-pattern" (tokSpan from)
        "`|` starts a guard, a condition on the pattern in front of it, and this is a pattern: several patterns for one branch are separated by commas, `A, B -> e`"
      if noCondition && isSym "|" a then reported
        else if isSym "=" a
        then syntaxError "syntax/equals-in-alt" "the guards of alternatives are followed by `->`, not `=`"
        else expectSym "->" >>= \ok -> when ok (pBranch place)
    c <- lastNode
    t' <- cur
    case c of
      Just g | isSym "|" t', qs@(_ : _) <- init' (childNodes g), all bindsVariable qs, Just sp <- nodeSpan g ->
        softWarning "syntax/condition-always-true" sp
          "this guard only gives a name to a value and always succeeds, so the guards after it are never tried"
      _ -> pure ()
    guardAlts place
  where
    init' xs = take (length xs - 1) xs
    -- `Red`, `Just(x)`: never of the type `Bool`, unlike `True` and `False`
    isConstructed q = case nodeKind q of
      KECon -> all ((`notElem` ["True", "False"]) . T.takeWhileEnd (/= '.') . tokText) (childTokens q)
      KECall -> any ((== KECon) . nodeKind) (take 1 (childNodes q))
      _ -> False

data QualPlace = InCondition | InGuard | InComprehension
  deriving Eq

-- @quals ::= qual {',' qual}@
pQuals :: QualPlace -> P ()
pQuals place = do
  pQual place
  t <- cur
  t1 <- peek 1
  panic <- inPanic
  case () of
    _ | isK TkComma t, not panic, isCloser (tokKind t1) || place == InGuard && (isSym "->" t1 || isSym "=" t1) -> do
          softError "syntax/trailing-comma" (tokSpan t)
            ("no comma after the last " <> what <> ": a comma joins " <> what <> "s that all have to hold, and none follows this one; remove it")
          bump
      | isK TkComma t -> bump >> pQuals place
      | otherwise -> pure ()
  where
    what = case place of
      InGuard -> "guard"
      _ -> "condition"

-- @qual ::= 'let' pat [':' type] ('in' | '=') expr | expr@
pQual :: QualPlace -> P ()
pQual place = do
  t <- cur
  ahead <- lookahead
  case bareBinding ahead of
    Just arrow | not (isKw "let" t), not (place == InGuard && isSym "=" arrow && endsGuard arrow ahead) -> syntaxErrorAt "syntax/missing-let" (tokSpan arrow)
      (if place == InComprehension
         then "a generator and a definition in a list comprehension start with `let`: `let x in xs`" <> membership arrow
         else if goesThrough arrow && not (isSym "<-" arrow)
           then "`" <> tokText arrow <> "` goes through a collection, in a `for` or a list comprehension" <> membership arrow
           else "a pattern in a condition starts with `let` and uses `=`: `let Just(x) = e`; a comparison is written `==`")
    _ -> pure ()
  if not (isKw "let" t) then pExpr else do
    m <- mark
    bump
    pPat
    pOptTypeAnn
    a <- cur
    case () of
      _ | goesThrough a, place == InComprehension -> do
            unless (isKw "in" a) $ softError "syntax/for-generator" (tokSpan a)
              ("the collection follows `in`, not `" <> tokText a <> "`: `for (let x in xs) { … }`")
            bump >> pExpr >> wrapFrom m KQBind
        | goesThrough a -> do
            softError "syntax/condition-arrow" (tokSpan a)
              ("in a condition a pattern is matched with `=`, not `" <> tokText a <> "`: `let Just(x) = e`")
            bump >> pExpr >> wrapFrom m KQLet
        | isSym "=" a -> bump >> pExpr >> wrapFrom m KQLet >> checkSelf
        | otherwise -> unexpected (if place == InComprehension then "`in` or `=`" else "`=`") >> wrapFrom m KQLet

-- | The word in front of the collection of a generator, or what other
-- languages have in its place.
goesThrough :: Token -> Bool
goesThrough t = isKw "in" t || isKw "of" t || isSym "<-" t

-- After a missing `let`: `x in xs` can also be meant as a question.
membership :: Token -> Text
membership t
  | isKw "in" t = "; whether a list has an element is `elem(x, xs)`"
  | otherwise = ""

-- Post-parse check: the right side of a qualifier does not mention the
-- variables it defines (they would mean the new value with a variable on
-- the left and the old one with a pattern).
checkSelf :: P ()
checkSelf = do
  c <- lastNode
  case c >>= qualParts of
    Just (p, e) ->
      let names = map tokText (patBinders p)
          uses = [t | t <- freeUses e, tokText t `elem` names]
      in mapM_ (\t -> softError "syntax/self-reference" (tokSpan t)
                  ("`" <> tokText t <> "` is the variable being defined here; give the new value another name")) (take 1 uses)
    Nothing -> pure ()

-- The `in` or `=` of a qualifier, if the tokens run into one before the
-- qualifier ends; bracket groups are skipped as a whole.
bareBinding :: [Token] -> Maybe Token
bareBinding ts = case ts of
  [] -> Nothing
  (t : rest)
    | goesThrough t || isSym "=" t -> Just t
    | isK TkComma t || isK TkSemi t || isSym "|" t || isSym "->" t || isSym "=>" t -> Nothing
    | isOpener (tokKind t), tokMatch t > tokIndex t -> bareBinding (dropWhile ((<= tokMatch t) . tokIndex) rest)
    | otherwise -> bareBinding rest

-- Does this `=` of a guard stand where the `->` belongs (`| c = e`)?  Then no
-- `->` follows it in the same guard.
endsGuard :: Token -> [Token] -> Bool
endsGuard eq = go . dropWhile ((<= tokIndex eq) . tokIndex)
  where
    go ts = case ts of
      [] -> True
      (t : rest)
        | isSym "->" t -> False
        | isK TkSemi t || isSym "|" t || isK TkCloseBrace t -> True
        | isOpener (tokKind t), tokMatch t > tokIndex t -> go (dropWhile ((<= tokMatch t) . tokIndex) rest)
        | otherwise -> go rest

-- A parenthesised form in operand position.
pParenExpr :: P ()
pParenExpr = do
  t1 <- peek 1
  t2 <- peek 2
  m <- mark
  kind <- group (leftoverIn ")") $ case () of
    _ | isK TkCloseParen t1 -> pure KEUnit
      | isK TkComma t1 -> tupleCon
      | isOpTok t1, isK TkCloseParen t2 -> bump >> pure KEOpRef
      | isOpTok t1, not (isSym "-" t1) -> sectionError t1 >> pure KEParen
      | otherwise -> do
          pExpr
          t <- cur
          case () of
            _ | isK TkComma t -> tupleRest
              | isSym ":" t -> bump >> pType >> componentType >> pure KETyped
              | otherwise -> pure KEParen
  wrapFrom m kind
  where
    -- `(1 : Int, "a")`
    componentType = do
      c <- cur
      when (isK TkComma c) $ syntaxError "syntax/annotation-needs-parens"
        "a type in parentheses is the type of all of the expression in them, and this one is for a part of a tuple: give the part parentheses of its own, `((1 : Int), \"a\")`"
    tupleSection = syntaxError "syntax/tuple-section"
      "a tuple with a missing component is not available: write a lambda, `x => (x, 1)`"
    tupleCon = do
      t <- cur
      case () of
        _ | isK TkComma t -> bump >> tupleCon
          | isK TkCloseParen t -> pure KETupleCon
          | otherwise -> tupleSection >> pure KETuple
    tupleRest = do
      t <- cur
      if not (isK TkComma t) then pure KETuple else do
        bump
        t' <- cur
        if isK TkComma t' || isK TkCloseParen t' then tupleSection >> pure KETuple else pExpr >> tupleRest

-- @'[' ']' | '[' expr listrest ']'@
pListExpr :: P ()
pListExpr = do
  m <- mark
  kind <- group (unexpected "`,`, `..`, `|` or `]`") $ do
    t <- cur
    if isK TkCloseBracket t then pure KEList
    else if isK TkSpread t then do
      softError "syntax/spread-first" (tokSpan t)
        "a list starts with an element: `[x, ...xs]`; to join lists write `xs ++ ys`"
      spread >> pure KEList
    else pExpr >> afterFirst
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
              case () of
                _ | isK TkCloseBracket t' -> pure KEList
                  | isK TkSpread t' -> spread >> pure KEList
                  | otherwise -> do
                      pExpr
                      d <- cur
                      if isSym ".." d then range else elems'
          | otherwise -> pure KEList
    range = do
      bump
      t <- cur
      unless (isK TkCloseBracket t) pExpr
      pure KERange
    spread = do
      bump
      pExpr
      spreadLast
    elems' = do
      t <- cur
      if not (isK TkComma t) then pure KEList else do
        bump
        t' <- cur
        case () of
          _ | isK TkCloseBracket t' -> pure KEList
            | isK TkSpread t' -> spread >> pure KEList
            | otherwise -> pExpr >> elems'
    comprehension = do
      node KQuals (bump >> pQuals InComprehension)
      t <- cur
      when (isSym "|" t) $ syntaxError "syntax/parallel-comprehension"
        "a list comprehension has one `|`: to go through two lists together write `let (a, b) in zip(xs, ys)`"

-- The rest of a list is its last item.
spreadLast :: P ()
spreadLast = do
  t <- cur
  t1 <- peek 1
  when (isK TkComma t) $
    if isK TkCloseBracket t1 then bump
    else syntaxError "syntax/spread-not-last" "`...` gives the rest of a list and is its last item: `[x, y, ...rest]`"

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
    _ | isK TkTightLt t -> syntaxError "syntax/angle-in-pattern" "a pattern has no type arguments"
      | tokKind t `elem` [TkVarId, TkConId, TkQConId, TkUnderscore] || isLiteral t ->
          syntaxError "syntax/pattern-juxtaposition" "the arguments of a constructor pattern go in parentheses: `Just(x)`, `Node(l, v, r)`"
      | isK TkVarSym t, tokText t == "+", isK TkInteger t1 -> syntaxError "syntax/n-plus-k-pattern"
          "n+k patterns are not supported: match a variable and use a guard, `n | n >= 1`"
      | isK TkBacktick t -> infixDefinition t
      | isK TkVarSym t || isK TkQVarSym t, tokOcc t /= OccPrefix
      , not (any (`T.isPrefixOf` tokText t) ["=", "<-", "->"]) -> syntaxError "syntax/operator-in-pattern"
          ("`" <> tokText t <> "` is not a constructor operator, so it cannot stand between two patterns (constructor operators start with `:`); an operator is defined in prefix form, `fn (" <> tokText t <> ")(a, b) = …`, not as `a " <> tokText t <> " b = …`")
      | otherwise -> pure ()
  setLast LPat
  where
    loop n = do
      t <- cur
      if isConOp t then bump >> pCPat >> loop (n + 1) else pure n

pCPat :: P ()
pCPat = do
  t <- cur
  t1 <- peek 1
  case () of
    _ | isPrefixSym "-" t, isK TkInteger t1 || isK TkFloat t1 -> node KPNeg (bump >> bumpAs KPLit)
      | isCon t || isEscapedName t && backtickIsCon t -> do
          m <- mark
          bumpAs KPCon
          a <- cur
          case tokKind a of
            TkOpenParen -> do
              parenList KPatList pPat
              wrapFrom m KPConApp
            TkOpenBrace -> do
              group (unexpected "`,` or `}`") fieldPats
              wrapFrom m KPRecord
            _ -> pure ()
      | otherwise -> pAPat
  where
    fieldPats = do
      t <- cur
      t1 <- peek 1
      case () of
        _ | isK TkCloseBrace t -> pure ()
          | isSym ".." t -> syntaxError "syntax/record-wildcard" wildcardText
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
    _ | isVName t -> do
          m <- mark
          bumpAs KPVar
          a <- cur
          when (isTightSym "@" a) (bump >> pCPat >> wrapFrom m KPAs)
    TkUnderscore -> bumpAs KPWild
    k | isLiteralKind k -> bumpAs KPLit
    TkQuasiQuote -> bumpAs KPQuasiQuote
    TkOpenBracket -> node KPList $ group (leftoverIn "]") listItems
    TkOpenParen
      | isK TkCloseParen t1 -> node KPUnit (group (pure ()) (pure ()))
      -- a name that no operator can have: `fn (-=)` would be no better
      | isK TkVarSym t1, isK TkCloseParen t2, Just msg <- reservedOperatorMessage t1 -> do
          syntaxErrorAt "syntax/reserved-operator" (tokSpan t1)
            (msg <> "; an operator is not a pattern either: it is defined with `fn`, as in `fn (<+>)(a, b) = …`")
          skipGroupAsError
      | tokKind t1 `elem` [TkVarSym, TkQVarSym], isK TkCloseParen t2 -> do
          syntaxErrorAt "syntax/operator-binding" (tokSpan t1)
            ("an operator is not a pattern: define it with `fn`, as in `fn (" <> tokText t1 <> ")(a, b) = …`, and give a parameter an ordinary name")
          skipGroupAsError
      | tokKind t1 `elem` [TkConSym, TkQConSym] -> do
          syntaxErrorAt "syntax/operator-constructor-prefix" (tokSpan t1)
            ("in a pattern an operator constructor is written between its operands, `a " <> tokText t1 <> " b`")
          skipGroupAsError
      | otherwise -> do
          m <- mark
          kind <- group (leftoverIn ")") $ do
            pPat
            c <- cur
            case () of
              _ | isK TkComma c -> tupleRest >> pure KPTuple
                | isSym ":" c -> bump >> pType >> componentType >> pure KPSig
                | isSym "->" c -> do
                    syntaxError "syntax/view-pattern"
                      "view patterns are not available: compute the value first, or match it in a guard, `x | let Just(y) = f(x) -> …`"
                    pure KPParen
                | otherwise -> pure KPParen
          wrapFrom m kind
    _ | isPrefixSym "!" t -> node KPBang (bump >> pAPat)
      | isSym "~" t -> syntaxError "syntax/lazy-pattern"
          "lazy patterns are not available: a pattern in `let` is lazy, `let (a, b) = p`"
      | isSym "@" t -> syntaxError "syntax/type-pattern" "type arguments cannot be bound in a pattern"
      | isK TkTick t || isK TkSplice t -> syntaxError "syntax/expected-pattern" "a quotation or a splice cannot stand in a pattern"
      | isCon t -> pCPat
      | isK TkStrOpen t -> syntaxError "syntax/expected-pattern"
          ("expected a pattern, found " <> describe t <> ": a string with `${…}` or `#{…}` is not a pattern: match a name and compare, `s | s == \"a ${x}\" -> …`")
      | otherwise -> syntaxError "syntax/expected-pattern" ("expected a pattern, found " <> describe t)
  where
    tupleRest = do
      c <- cur
      when (isSym ":" c) (syntaxError "syntax/annotation-needs-parens" componentAnnotation)
      when (isK TkComma c) (bump >> pPat >> tupleRest)
    -- `(a: Int, b: Bool)`
    componentType = do
      c <- cur
      when (isK TkComma c) (syntaxError "syntax/annotation-needs-parens" componentAnnotation)
    componentAnnotation = "a type in parentheses is the type of all of the pattern in them, and this one is for a part of a tuple: write the type of the tuple behind it, `let (a, b): (Int, Bool) = …`, or give the part parentheses of its own, `((a: Int), b)`"
    listItems = do
      t <- cur
      end <- atLimit
      unless (end || isK TkCloseBracket t) $
        if isK TkSpread t then bump >> pPat >> spreadLast else do
          pPat
          c <- cur
          when (isK TkComma c) (bump >> listItems)

-- ---------------------------------------------------------------------------
-- Types

-- @type ::= 'forall' '\<' tvb {',' tvb} '>' type | btype ['=>' type | '->' type]@
pType :: P ()
pType = do
  t <- cur
  t1 <- peek 1
  if isKw "forall" t
    then node KTForall $ do
      bump
      if isK TkTightLt t1 then pGenerics >> pType
      else syntaxError "syntax/forall" "the variables of a `forall` are written in angle brackets: `forall<a, b> (a, b) -> a`"
    else do
      m <- mark
      pBType
      a <- cur
      case () of
        _ | isSym "=>" a -> bump >> pType >> wrapFrom m KTQual
          | isSym "->" a -> do
              left <- lastNode
              case left of
                Just u | nodeKind u == KTUnit, Just sp <- nodeSpan u -> softError "syntax/unit-function-type" sp
                  "there is no function without parameters: write the type of the result alone; a function of the unit value has the type `Unit -> T`"
                _ -> pure ()
              bump
              pType
              right <- lastNode
              case right of
                Just r | nodeKind r == KTFun -> softError "syntax/arrow-chain" (tokSpan a)
                  "a function with several parameters has the type `(A, B) -> C`; a function that returns a function is written `A -> (B -> C)`"
                _ -> pure ()
              wrapFrom m KTFun
          | otherwise -> pure ()
  setLast LType

-- @btype ::= tapp {tyop tapp}@
pBType :: P ()
pBType = do
  pBTypeHead
  t <- cur
  case () of
    _ | isPrefixSym "!" t -> syntaxError "syntax/operator-spacing"
          "`!` marks a strict field and stands in front of its type: `!Int`"
      | isCon t || (isK TkVarId t && not (isCtxKw "via" t)) || isLiteral t
          || ((isK TkOpenParen t || isK TkOpenBracket t) && not (tokFirstOnLine t)) -> juxtaposedTypes
      | otherwise -> pure ()

juxtaposedTypes :: P ()
juxtaposedTypes = syntaxError "syntax/type-juxtaposition"
  "type application is written `Map<k, v>` (arguments in angle brackets, separated by commas), not juxtaposition"

-- The same where an opening bracket may follow: a declaration head.
pBTypeHead :: P ()
pBTypeHead = do
  m <- mark
  pTApp
  n <- loop (0 :: Int)
  when (n > 0) (wrapFrom m KTInfix)
  where
    loop n = do
      t <- cur
      case () of
        _ | isTySym t, not (tokOcc t == OccPrefix && tokText t == "!") -> do
              when (tokText t `elem` ["<*>", "*>", "<*"]) starKind
              bump
              pTApp
              loop (n + 1)
          | otherwise -> pure n

-- The head of a declaration; its shape is checked afterwards.
pHead :: P ()
pHead = do
  pBTypeHead
  t <- cur
  when (isCon t || isVName t || isK TkOpenBracket t) juxtaposedTypes

starKind :: P ()
starKind = syntaxError "syntax/star-kind" "the kind `*` is written `Type` (imported from Data.Kind)"

-- @tapp ::= atype [TIGHT_LT targ {',' targ} CLOSE_ANGLE]@
pTApp :: P ()
pTApp = do
  m <- mark
  pAType
  t <- cur
  when (isK TkTightLt t) $ do
    pTypeArgs
    wrapFrom m KTApp
    t' <- cur
    when (isK TkTightLt t') $ syntaxError "syntax/split-type-args"
      "all type arguments go in one pair of brackets: `Map<String, Int>`"

-- @'\<' type [':' kind] {',' …} '>'@
pTypeArgs :: P ()
pTypeArgs = node KTypeArgs (angleGroup args)
  where
    args = do
      m <- mark
      pType
      t <- cur
      when (isSym ":" t) (bump >> pType >> wrapFrom m KTypeArg)
      c <- cur
      when (isK TkComma c) (bump >> moreInAngles args)

pAType :: P ()
pAType = do
  t <- cur
  t1 <- peek 1
  t2 <- peek 2
  case tokKind t of
    TkConId -> bumpAs KTCon
    TkQConId -> bumpAs KTCon
    TkVarId -> checkTyVarName t >> bumpAs KTVar
    TkBacktick | isEscapedName t -> bumpAs (if backtickIsCon t then KTCon else KTVar)
    TkUnderscore -> bumpAs KTWild
    k | isLiteralKind k -> bumpAs KTLit
    TkQuasiQuote -> bumpAs KTQuasiQuote
    TkSplice -> pSplice KTSplice
    TkTick
      | tokText t == "''" -> syntaxError "syntax/expected-type"
          "`''T` is a name quote, which is an expression and cannot stand where a type is expected"
      | isCon t1 -> syntaxError "syntax/promotion-tick"
          ("a constructor in a type has no tick: write `" <> tokText t1 <> "`; only lists and tuples have one, `'[a, b]`")
      | isK TkOpenBracket t1 -> node KTPromoted $ do
          bump
          node KTList (group (leftoverIn "]") listItems)
      | isK TkOpenParen t1 -> node KTPromoted (bump >> pAType)
      | otherwise -> syntaxError "syntax/expected-type" "`'` in a type must be followed by `[` or `(`"
    TkOpenBracket -> do
      node KTList $ group (leftoverIn "]") (commaList (isK TkCloseBracket) pType)
      c <- lastNode
      case c of
        Just l | (_ : _ : _) <- childNodes l, Just sp <- nodeSpan l -> softError "syntax/promoted-list" sp
          "a list of several types has a tick: `'[a, b]`"
        _ -> pure ()
    TkOpenParen -> do
      m <- mark
      kind <- group (leftoverIn ")") $ case () of
        _ | isK TkCloseParen t1 -> pure KTUnit
          | isK TkComma t1 -> commas >> pure KTTupleCon
          | (isTySym t1 || isSym "->" t1), isK TkCloseParen t2 -> bump >> pure KTOpRef
          | otherwise -> do
              pType
              c <- cur
              case () of
                _ | isK TkComma c -> tupleRest >> pure KTTuple
                  | isSym ":" c -> bump >> pType >> pure KTKindSig
                  | otherwise -> pure KTParen
      wrapFrom m kind
    _ | isSym "*" t -> starKind
      | otherwise -> syntaxError "syntax/expected-type" ("expected a type, found " <> describe t)
  where
    commas = cur >>= \c -> when (isK TkComma c) (bump >> commas)
    tupleRest = do
      c <- cur
      when (isK TkComma c) (bump >> pType >> tupleRest)
    listItems = do
      t <- cur
      end <- atLimit
      unless (end || isK TkCloseBracket t) $
        if isK TkSpread t then bump >> pType >> spreadLast else do
          pType
          c <- cur
          when (isK TkComma c) (bump >> listItems)

-- ---------------------------------------------------------------------------
-- Checks on the finished tree

-- | Report names defined twice in one group: adjacent declaration
-- statements of a block, the body of a class or an instance, or the top
-- level.
duplicates :: Node -> [Diagnostic]
duplicates = go
  where
    go n = here n ++ concatMap go (childNodes n)
    here n = case nodeKind n of
      KEBlock -> concatMap dupes (runs (childNodes n))
      KDeclBody -> dupes (childNodes n)
      KModule -> dupes (childNodes n)
      _ -> []
    runs ns = case dropWhile (not . isDeclStmtKind . nodeKind) ns of
      [] -> []
      xs -> let (r, rest) = span (isDeclStmtKind . nodeKind) xs in r : runs rest
    dupes ds =
      let binders = sortOn tokIndex (concatMap declBinders ds)
          step (seen, out) t = case M.lookup (tokText t) seen of
            Just () -> (seen, mk t : out)
            Nothing -> (M.insert (tokText t) () seen, out)
      in reverse (snd (foldl step (M.empty, []) binders))
    mk t = mkError "syntax/duplicate-definition" (tokSpan t)
      ("`" <> tokText t <> "` is defined twice: a function has one definition, whose cases are told apart by `match (x, y) { … }`, and adjacent `let`s form one group in which a name is defined once")

-- The names a @let@ or a @fn@ defines.
declBinders :: Node -> [Token]
declBinders d = case nodeKind d of
  KDLet -> concatMap patBinders (take 1 [p | p <- childNodes d, isPatKind (nodeKind p), nodeKind p /= KError])
  KDFn -> maybe [] (: []) (declName d)
  _ -> []

-- The rules about exports that concern more than one declaration.
exportChecks :: Node -> [Diagnostic]
exportChecks root = wholeModule ++ concatMap reexport imports ++ concatMap ownAlias imports
  where
    kids = childNodes root
    header = listToMaybe [k | k <- kids, nodeKind k == KModuleHeader]
    ownName = maybe "Main" (T.concat . map tokText . take 1 . concatMap childTokens . childNodes) header
    exportsAll = maybe False (any (isCtxKw "export") . childTokens) header
    exported k = case nodeKind k of
      KExportList -> True
      _ -> let (_, e, _) = modifiers k in e
    wholeModule = [ mkError "syntax/export-twice" sp "`export module` in the header already exports everything this module defines: remove this `export`, or the one in the header"
                  | exportsAll, k <- kids, exported k, Just sp <- [nodeSpan k >>= Just . pointSpan . spanStart] ]
    imports = [k | k <- kids, nodeKind k == KImport]
    nameAt i k = case drop i [n | n <- childNodes k, nodeKind n == KName] of
      (n : _) -> T.concat (map tokText (childTokens n))
      [] -> ""
    hasAlias k = any (isCtxKw "as") (childTokens k)
    hiding k = any (isCtxKw "hiding") (childTokens k)
    listed k = any ((== KEntityList) . nodeKind) (childNodes k)
    -- `export import M` is Haskell's `module M`, which exports every
    -- unqualified name that came in under the prefix `M`
    reexport k
      | exported k, not (listed k) || hiding k =
          [ mkError "syntax/export-import-conflict" sp
              ("`export import " <> m <> "` exports everything this file imports from `" <> m <> "`, and this import adds to that: list the names instead, `export import " <> m <> " { … }`")
          | let m = nameAt 0 k, o <- imports, nodeSpan o /= nodeSpan k
          , nameAt 0 o == m && not (hasAlias o) || hasAlias o && nameAt 1 o == m
          , Just sp <- [nodeSpan o] ]
      | otherwise = []
    ownAlias k = [ mkError "syntax/import-own-name" sp "an import cannot have the name of this module itself"
                 | hasAlias k, nameAt 1 k == ownName, Just sp <- [nodeSpan k] ]

