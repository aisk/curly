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
-- @class@ and @instance@; declaration pragmas and raw blocks.  Constructs
-- outside this scope (GADTs, kind signatures, type and data families,
-- standalone deriving, functional dependencies, associated types, default
-- signatures, pattern synonyms, FFI, @default@, role annotations, Template
-- Haskell, implicit parameters) are recognised and reported with an
-- @unsupported/...@ diagnostic; their tokens are kept in a 'KUnsupported'
-- node.
--
-- Syntax errors never stop the parser: it reports, skips to the
-- next statement boundary or closing bracket, and continues, so one run
-- reports several errors and the tree always covers the whole input.
--
-- The post-parse checks (placeholder with trailing block, constructor
-- as spread source, shape of declaration heads, constructor-named @fn@,
-- all-or-nothing inline annotations) and the duplicate @let@ check
-- are done here as well.  Mistakes the parser can name (a habit from Haskell
-- or JavaScript that is not curly) get a message of their own under a
-- @syntax/...@ rule identifier.
module Curly.Parser
  ( ParseResult (..)
  , parseModule
  , parseTokens
  , patBinders
  ) where

import Control.Monad (unless, void, when)
import Data.Array (Array, elems)
import Data.Char (isSpace)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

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
       , parseDiagnostics = sortDiagnostics (lexDiagnostics lx ++ diags ++ duplicateLets root)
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
  TkKeyword -> tokText t `elem` ["if", "match", "fn", "mdo"]
  _ -> False

describe :: Token -> Text
describe t = case tokKind t of
  TkEOF -> "文件结尾"
  TkSemi | tokAuto t -> "换行（语句在这里结束）"
  TkKeyword -> "关键字 `" <> tokText t <> "`"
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
          "这里的 `else` 没有对应的 `if`：`when(c) { … }` 没有 `else`；两个分支写 `if (c) { … } else { … }`"
      | l == LExpr, isSym "->" t -> syntaxError "syntax/thin-arrow-lambda"
          "lambda 用 `=>`：`x => e`；`->` 只用于 `match` 分支和函数类型"
      | l == LExpr, isSym ":" t -> syntaxError "syntax/annotation-needs-parens"
          "表达式上的类型标注必须带括号：`(e : T)`"
      | l == LExpr, isSym "=>" t -> syntaxError "syntax/lambda-params"
          "`=>` 的左边必须是 lambda 的参数：`x => e` 或 `(x, y) => e`"
      | (r : _) <- glued -> syntaxError "syntax/glued-operator"
          ("`" <> tokText t <> "` 被读成一个运算符；是否在 `" <> r <> "` 后面漏了空格？")
      | otherwise -> syntaxError "syntax/unexpected-token"
          ("意外的" <> describe t <> "；此处需要" <> what)

expectSym :: Text -> P Bool
expectSym s = do
  t <- cur
  if isSym s t then bump >> pure True else unexpected ("`" <> s <> "`") >> pure False

leftoverIn :: Text -> P ()
leftoverIn closer = unexpected ("`,` 或 `" <> closer <> "`")

-- | Report a construct that is recognised but not translated and skip the rest of the
-- declaration into a 'KUnsupported' node.
unsupported :: Text -> Text -> P ()
unsupported feature what = do
  t <- cur
  softError ("unsupported/" <> feature) (tokSpan t)
    (what <> "尚不支持（不在当前实现范围内）；可以先把整个声明写进 raw 块 `[hs| … |]`")
  p0 <- position
  skipToSync
  p1 <- position
  when (p1 > p0) (relabelLast KUnsupported)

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
  void (pSeqWith (unexpected "`;` 或换行") pTopItem (TopState False start))
  -- a stray closer or anything else the sequence could not place
  rest <- atLimit
  unless rest skipToSync

headerPragmas :: P ()
headerPragmas = do
  t <- cur
  case tokKind t of
    TkSemi -> bump >> headerPragmas
    TkPragma | pragmaName t `elem` filePragmas -> do
      when (pragmaName t == "LANGUAGE") (checkLanguagePragma t)
      bumpAs KFilePragma
      headerPragmas
    _ -> pure ()

-- Extensions that change curly's own lexing are not handled;
-- NoLexicalNegation is always an error.
checkLanguagePragma :: Token -> P ()
checkLanguagePragma t = mapM_ check exts
  where
    body = T.dropEnd 3 (T.drop 3 (tokText t))
    exts = map T.strip (T.splitOn "," (T.drop 8 (T.dropWhile isSpace body)))
    lexical = [ "QuasiQuotes", "TemplateHaskell", "TemplateHaskellQuotes", "MagicHash", "UnboxedTuples"
              , "UnboxedSums", "OverloadedLabels", "ImplicitParams", "LinearTypes", "MultilineStrings"
              , "Arrows", "StaticPointers", "CPP" ]
    check e
      | e == "NoLexicalNegation" = softError "syntax/no-lexical-negation" (tokSpan t)
          "curly 的取负语义由 `LexicalNegation` 定义，每个文件都无条件开启，不能写 `NoLexicalNegation`"
      | e `elem` lexical = softError "unsupported/lexical-extension" (tokSpan t)
          ("扩展 `" <> e <> "` 会改变 curly 的词法，当前实现尚不支持它的词法模式")
      | otherwise = pure ()

pModuleHeader :: P ()
pModuleHeader = node KModuleHeader $ do
  bump
  pModId
  t <- cur
  when (isK TkPragma t) bump
  t' <- cur
  when (isK TkOpenParen t') pEntityList

pModId :: P ()
pModId = do
  t <- cur
  t1 <- peek 1
  if isCon t then bumpAs KName
  else if isK TkSemi t && tokAuto t && isCon t1
    then do
      -- a context keyword does not continue the previous line; the name on the next line is still read as the module name
      softError "syntax/newline-before-context-keyword" (tokSpan t)
        "这里不能换行：模块名要与前面的关键字写在同一行"
      bump
      bumpAs KName
    else unexpected "模块名"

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
    when (ok && isK TkOpenParen t') $ node KSubList $ group (leftoverIn ")") $ do
      d <- cur
      if isSym ".." d then bump else commaList (isK TkCloseParen) (void pEntityName)

-- A name in an import or export list: identifier, constructor, backtick escape or @( op )@.
pEntityName :: P Bool
pEntityName = do
  t <- cur
  case tokKind t of
    k | k `elem` [TkVarId, TkQVarId, TkConId, TkQConId, TkBacktick] -> bumpAs KName >> pure True
    TkOpenParen -> pParenOp >> pure True
    _ -> unexpected "名字" >> pure False

-- @( op )@ as a name.
pParenOp :: P ()
pParenOp = node KParenOp $ group (unexpected "`)`") $ do
  t <- cur
  if isOpTok t || isK TkVarSym t || isSym "~" t then bump else unexpected "运算符"

pImport :: P ()
pImport = node KImport $ do
  bump
  opt (isK TkPragma)
  opt (isCtxKw "safe")
  opt (isCtxKw "qualified")
  opt (isK TkString)
  pModId
  t <- cur
  when (isCtxKw "as" t) (bump >> pModId)
  opt (isCtxKw "hiding")
  t' <- cur
  when (isK TkOpenParen t' && not (tokFirstOnLine t')) pEntityList
  where opt p = cur >>= \t -> when (p t) bump

pTopItem :: TopState -> P TopState
pTopItem st = do
  t <- cur
  t1 <- peek 1
  let afterImport = tsPrev st == Just KImport
      decl k = pure st { tsSeenDecl = True, tsPrev = Just k }
  case tokKind t of
    TkKeyword
      | isKw "import" t -> do
          when (tsSeenDecl st) $ softError "syntax/import-after-declaration" (tokSpan t)
            "`import` 必须写在所有声明之前（raw 块除外）"
          pImport
          pure st { tsPrev = Just KImport }
      | isKw "module" t -> do
          syntaxError "syntax/misplaced-module-header" "模块头 `module M (…)` 只能出现在文件开头（文件头 pragma 之后）"
          pure st
      | isKw "data" t -> pData >> decl KDData
      | isKw "newtype" t -> pNewtype >> decl KDNewtype
      | isKw "type" t -> pTypeDecl >> decl KDTypeAlias
      | isKw "class" t -> pClass >> decl KDClass
      | isKw "instance" t -> pInstance >> decl KDInstance
      | isKw "pattern" t -> unsupported "pattern-synonym" "pattern synonym" >> decl KUnsupported
      | isKw "foreign" t -> unsupported "foreign" "FFI 声明" >> decl KUnsupported
      | isKw "default" t -> unsupported "default-declaration" "`default` 声明" >> decl KUnsupported
      | isKw "deriving" t -> do
          syntaxError "syntax/standalone-deriving" "standalone deriving 写作 `instance deriving …`（以 `deriving` 开头的行会延续上一条声明）"
          pure st
    TkRawHs -> bumpAs KDRaw >> pure st { tsPrev = Just KDRaw }
    TkOpenParen | afterImport, tokFirstOnLine t -> do
      syntaxError "syntax/newline-before-context-keyword"
        "导入列表的 `(` 不能另起一行：把它与 `import M` 写在同一行"
      pure st
    TkOpenParen | tsPrev st == Just KModuleHeader, tokFirstOnLine t -> do
      syntaxError "syntax/newline-before-context-keyword"
        "导出列表的 `(` 不能另起一行：把它与 `module M` 写在同一行"
      pure st
    TkVarId | tokFirstOnLine t, afterImport, tokText t `elem` ["as", "hiding"], isCon t1 || isK TkOpenParen t1 -> do
      syntaxError "syntax/newline-before-context-keyword"
        ("`" <> tokText t <> "` 前不能换行：把它与 `import M` 写在同一行")
      pure st
    TkVarId | tokText t == "via", tsPrev st `elem` [Just KDData, Just KDNewtype] -> do
      syntaxError "syntax/newline-before-context-keyword" "`via` 前不能换行：把它与 `deriving (…)` 写在同一行"
      pure st
    TkOpenBrace | tokFirstOnLine t -> do
      syntaxError "syntax/brace-on-new-line"
        "`{` 不能另起一行：函数体、类体、实例体的 `{` 要与前面的内容写在同一行"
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
  case () of
    _ | isPrefixSym "$" t || isPrefixSym "$$" t ->
          syntaxError "unsupported/template-haskell" "Template Haskell 的 splice 尚不支持（不在当前实现范围内）"
      | isQVName t && hasEq -> syntaxError "syntax/missing-let"
          "定义要由关键字引导：值写 `let x = …`，函数写 `fn f(x) = …`"
      | isKw "let" t || isKw "fn" t -> pure ()
      | otherwise -> syntaxError "syntax/expected-declaration"
          ("这里需要一条声明（`let`、`fn`、签名、`data`、`class`、`instance` 等），却遇到" <> describe t)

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
  else unexpected "名字"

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
        else unexpected "运算符"

-- | @let pat [: type] ...@.  In a block (@inBlock@) the continuation may be
-- @<-@ (a bind statement); returns True in that case.
pLet :: Bool -> P Bool
pLet inBlock = do
  m <- mark
  bump
  t <- cur
  if isPrefixSym "?" t || isSym "?" t
    then do
      syntaxError "unsupported/implicit-params" "隐式参数绑定 `let ?x = e` 尚不支持（不在当前实现范围内）"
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
                  syntaxError "syntax/bind-outside-block" "`let p <- e` 只能出现在块 `{ … }` 里；这里的定义用 `=`"
                  wrapFrom m KDLet
                  pure False
          | isSym "=" t' || isSym "|" t' -> pRhs >> wrapFrom m KDLet >> pure False
          | otherwise -> do
              unexpected (if inBlock then "`=` 或 `<-`" else "`=`")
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
    else unexpected "`{`（声明组写作 `where { … }`）"

pDeclBody :: P () -> P ()
pDeclBody item = node KDeclBody $ group (unexpected "`;`、换行或 `}`") $
  pSeqWith (unexpected "`;` 或换行") (\() -> item) ()

pWhereDecl :: P ()
pWhereDecl = do
  handled <- pCommonDecl
  unless handled $ do
    t <- cur
    ahead <- lookahead
    if isQVName t && any (isSym "=") (takeWhile (not . isK TkSemi) ahead)
      then syntaxError "syntax/missing-let" "定义要由关键字引导：值写 `let x = …`，函数写 `fn f(x) = …`"
      else syntaxError "syntax/expected-declaration"
             ("这里需要一条声明（`let`、`fn`、签名、fixity、pragma），却遇到" <> describe t)

-- @fndecl ::= 'fn' fname [generics] '(' list(param) ')' [':' type ['where' ctxlist]] fnrhs@
pFn :: P ()
pFn = do
  node KDFn $ do
    bump
    t <- cur
    case () of
      _ | isVName t -> bumpAs KName
        | isK TkConId t -> do
            softError "syntax/fn-constructor-name" (tokSpan t)
              "`fn` 后面的名字必须小写开头；大写名字只能在 `pattern … where { }` 里定义"
            bumpAs KName
        | isK TkOpenParen t -> pParenOp
        | otherwise -> unexpected "函数名"
    g <- cur
    when (isK TkTightLt g) pGenerics
    p <- cur
    if isK TkOpenParen p && not (tokFirstOnLine p)
      then pParamList
      else unexpected "参数表 `(`"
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
          "`where` 约束子句只能跟在返回类型之后；没有内联标注的函数请用分离签名写约束"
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
                    "函数体的 `{` 永远是块；record 更新作函数体要加 `=`：`fn f(s) = { ...s, n = 1 }`"
                  pRecordUpdate
                else pBlock BlockBody
          | isK TkSemi t, tokAuto t, isK TkOpenBrace t1 -> do
              softError "syntax/brace-on-new-line" (tokSpan t1)
                "函数体的 `{` 不能另起一行：把它与函数头写在同一行"
              bump
              pBlock BlockBody
          | otherwise -> unexpected "函数体（`=`、`{` 或守卫 `|`）"
    guards = do
      t <- cur
      when (isSym "|" t) $ do
        node KGuardRhs (bump >> pQuals >> expectSym "=" >>= \ok -> when ok pExpr)
        guards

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
    else unexpected "类型变量"

checkTyVarName :: Token -> P ()
checkTyVarName t = when (tokText t `elem` ["family", "role"]) $
  softError "syntax/reserved-type-variable" (tokSpan t)
    ("`" <> tokText t <> "` 不能作类型变量名（GHC 在任何模式下都拒绝），请换一个名字")

-- A @< ... >@ group whose opener is the current TIGHT_LT.
angleGroup :: P () -> P ()
angleGroup body = do
  open <- cur
  when (tokMismatched open || tokMatch open < 0) $
    syntaxErrorAt "syntax/unclosed-type-args" (tokSpan open) "类型实参表缺少闭合的 `>`"
  group (unexpected "`,` 或 `>`") body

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
               ("内联标注要么全有要么全无：这个参数缺少类型标注"
                <> (if hasRet then "" else "，返回类型也没有标注")
                <> "；只想标一部分时改用分离签名")
             (_, Just sp) -> softError "syntax/partial-annotation" sp
               "内联标注要么全有要么全无：缺少返回类型标注（`fn f(x: A): R`）；只想标一部分时改用分离签名"
             _ -> pure ()
    _ -> pure ()

-- ---------------------------------------------------------------------------
-- Type declarations

pData :: P ()
pData = do
  t1 <- peek 1
  case () of
    _ | isCtxKw "family" t1 -> unsupported "data-family" "data family"
      | isKw "instance" t1 -> unsupported "data-instance" "data instance"
      | otherwise -> do
          node KDData $ do
            bump
            pBType
            t <- cur
            t' <- peek 1
            case () of
              _ | isSym "=" t -> bump >> pConstrs
                | isKw "where" t -> unsupported "gadt" "GADT 形式的 `data … where { }`"
                | isSym ":" t -> unsupported "kind-signature" "带 kind 签名的 `data` 声明"
                | isK TkOpenBrace t, not (tokFirstOnLine t) -> pShorthand False t'
                | otherwise -> pure ()
            pDerivings
          checkDataDecl

pNewtype :: P ()
pNewtype = do
  t1 <- peek 1
  if isKw "instance" t1 then unsupported "data-instance" "newtype instance" else do
    node KDNewtype $ do
      bump
      pBType
      t <- cur
      t' <- peek 1
      case () of
        _ | isSym "=" t -> bump >> pConstr
          | isKw "where" t -> unsupported "gadt" "GADT 形式的 `newtype … where { }`"
          | isK TkOpenBrace t, not (tokFirstOnLine t) -> pShorthand True t'
          | otherwise -> unexpected "`=` 或 `{`"
      pDerivings
    checkDataDecl

-- The single-constructor record shorthand @data T { fields }@.
pShorthand :: Bool -> Token -> P ()
pShorthand isNewtype next = do
  open <- cur
  node KFieldDeclList $ group (leftoverIn "}") $ do
    t <- cur
    t1 <- peek 1
    case () of
      _ | isK TkCloseBrace t -> softError "syntax/empty-data-shorthand" (tokSpan open)
            "record 简写至少要有一个字段；没有构造器的空类型写 `data T`，零元构造器写 `data T = T`"
        | isK TkConId t, isSym ":" t1 || isK TkComma t1 -> syntaxError "syntax/gadt-old-syntax"
            "`data T { … }` 是同名单构造器的 record 简写，字段名小写开头；GADT 写作 `data T where { Con : … }`"
        | otherwise -> commaList (isK TkCloseBrace) pFieldDecl
  when (isNewtype && not (isK TkCloseBrace next)) $ do
    c <- lastChild
    case c of
      Just (CNode fl) ->
        let fields = [f | f <- childNodes fl, nodeKind f == KFieldDecl]
            names = concat [[n | n <- childNodes f, nodeKind n == KName] | f <- fields]
        in when (length names /= 1 && not (null names)) $
             softError "syntax/newtype-shorthand-fields" (tokSpan open)
               "`newtype` 的 record 简写恰好一个字段、一个名字"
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
                else unexpected "构造器"
            | isConOp t' -> bump >> pField True
            | otherwise -> do
                c <- lastChild
                case c of
                  Just (CNode n) | nodeKind n == KTCon, [CTok ct] <- nodeChildren n, isK TkConId ct -> do
                    relabelLast KName
                    fields
                  Just (CNode n) | Just sp <- nodeSpan n, nodeKind n /= KError ->
                    softError "syntax/expected-constructor" sp
                      "这里需要一个构造器声明：`Con`、`Con(字段, …)`、`Con { 字段: 类型 }` 或中缀形式 `a :+: b`"
                  _ -> pure ()
    conop = do
      t <- cur
      if isConOp t then bump else unexpected "构造器运算符"
    fields = do
      t <- cur
      case tokKind t of
        TkOpenParen -> node KConFields $ group (leftoverIn ")") $ commaList (isK TkCloseParen) (pField False)
        TkOpenBrace -> node KFieldDeclList $ group (leftoverIn "}") $ commaList (isK TkCloseBrace) pFieldDecl
        _ | isCon t || isK TkVarId t && not (tokFirstOnLine t) && not (isCtxKw "via" t) ->
              syntaxError "syntax/constructor-juxtaposition"
                "构造器的字段写在圆括号里、用逗号分隔：`Node(Tree<a>, a)`，不是并置"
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
        else unexpected "字段名"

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
              "standalone deriving 写作 `instance deriving …`（以 `deriving` 开头的行会延续上一条声明）"
          | otherwise -> unexpected "类名或 `(`"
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
              "record 简写的头部必须是前缀形式（`data T<a> { … }`）；中缀头请写完整形式 `data a :+: b = Con { … }`"
            Nothing -> pure ()
        _ -> pure ()
    _ -> pure ()

-- A declaration head: @Con@, @Con<tyvar [: kind], ...>@ or @tyvar op tyvar@.
checkHead :: Node -> P ()
checkHead hd = case nodeKind hd of
  KTCon -> pure ()
  KTApp -> case childNodes hd of
    (f : args) | nodeKind f == KTCon -> mapM_ checkArgs args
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
        "声明头部的形式是 `T<a, b: Kind>`：实参只能是类型变量（可带 kind 标注）"
      Nothing -> pure ()

pTypeDecl :: P ()
pTypeDecl = do
  t1 <- peek 1
  case () of
    _ | isCtxKw "family" t1 -> unsupported "type-family" "type family"
      | isKw "instance" t1 -> unsupported "type-instance" "type instance"
      | isCtxKw "role" t1 -> unsupported "role-annotation" "role 标注"
      | otherwise -> do
          node KDTypeAlias $ do
            bump
            pBType
            t <- cur
            case () of
              _ | isSym "=" t -> bump >> pType
                | isSym ":" t -> unsupported "kind-signature" "独立的 kind 签名 `type T : K`"
                | otherwise -> unexpected "`=`"
          checkDataDecl

pClass :: P ()
pClass = do
  node KDClass $ do
    bump
    m <- mark
    pBType
    t <- cur
    when (isSym "=>" t) (bump >> wrapFrom m KContext >> pBType)
    t' <- cur
    if isSym "|" t' then unsupported "functional-dependencies" "functional dependency" else do
      when (isK TkOpenBrace t' && not (tokFirstOnLine t')) $ pDeclBody $ do
        d <- cur
        case () of
          _ | isKw "default" d -> unsupported "default-signatures" "默认签名 `default name : T`"
            | isKw "type" d || isKw "data" d -> unsupported "associated-types" "关联类型与关联数据族"
            | otherwise -> pWhereDecl
  checkClassHead
  where
    checkClassHead = do
      c <- lastChild
      case c of
        Just (CNode d) -> case [k | k <- childNodes d, isTypeKind (nodeKind k), nodeKind k /= KError] of
          (hd : _) -> checkHead hd
          [] -> pure ()
        _ -> pure ()

pInstance :: P ()
pInstance = do
  t1 <- peek 1
  if isKw "deriving" t1 then unsupported "standalone-deriving" "standalone deriving（`instance deriving …`）" else
    node KDInstance $ do
      bump
      p <- cur
      when (isK TkPragma p) bump
      f <- cur
      when (isKw "forall" f) $ do
        bump
        pForallBinders
        void (expectSym ".")
      m <- mark
      pBType
      t <- cur
      when (isSym "=>" t) (bump >> wrapFrom m KContext >> pBType)
      t' <- cur
      when (isK TkOpenBrace t' && not (tokFirstOnLine t')) $ pDeclBody $ do
        d <- cur
        if isKw "type" d || isKw "data" d || isKw "newtype" d
          then unsupported "associated-types" "关联类型与关联数据族的实例"
          else pWhereDecl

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
  (count, lastTag) <- group (unexpected "`;`、换行或 `}`") $
    pSeqWith (unexpected "`;` 或换行") (stmtItem ctx) (0 :: Int, StOther)
  n1 <- diagnosticCount
  closer <- prevToken
  let sp = maybe (tokSpan open) tokSpan closer
  when (n1 == n0 && lastTag /= StExpr && tokMatch open >= 0) $
    if count == 1 && lastTag == StSig
      then softError "syntax/object-literal" (tokSpan open)
             "curly 没有匿名对象字面量：record 构造要带构造器名，字段用 `=`：`Person { name = \"a\" }`"
      else softError "syntax/block-must-end-with-expression" sp
             (if count == 0 then "块不能为空：块的最后一条语句必须是表达式，它就是块的值（什么都不做写 `pure(())`）"
              else "块的最后一条语句必须是表达式，它就是块的值")

stmtItem :: BlockCtx -> (Int, StmtTag) -> P (Int, StmtTag)
stmtItem ctx (i, prevTag) = do
  t <- cur
  before <- prevToken
  when (isK TkOpenBrace t && tokFirstOnLine t && prevTag == StExpr && maybe False tokAuto before) $
    syntaxError "syntax/brace-on-new-line"
      "行首的 `{` 不会成为上一行调用的尾随块：把 `{` 移到上一行；确实想写独立的块时在两者之间写显式的 `;`"
  tag <- pStmt ctx
  when (i == 0 && tag == StSig) $ do
    c <- cur
    when (isK TkComma c) $ syntaxError "syntax/object-literal"
      "curly 没有匿名对象字面量：record 构造要带构造器名，字段用 `=`：`Person { name = \"a\" }`"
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
              then group (unexpected "`;`、换行或 `}`") $
                     void (pSeqWith (unexpected "`;` 或换行") (\() -> void (pStmt BlockPlain)) ())
              else unexpected "`{`"
          pure StOther
      | tokText t `elem` ["infix", "infixl", "infixr"] -> pFixity >> pure StOther
      | tokText t `elem` ["data", "newtype", "type", "class", "instance", "import", "module"] -> do
          syntaxError "syntax/declaration-in-block"
            ("`" <> tokText t <> "` 声明只能出现在顶层，不能出现在块里")
          pure StOther
    TkPragma | pragmaName t `notElem` exprPragmas -> bumpAs KDPragma >> pure StOther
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
                "record 更新的 spread 必须是第一项且只能有一个：`{ ...p, a = 1 }`"
            | ctx == BlockTrailing -> syntaxError "syntax/record-update-haskell-style"
                "这个 `{` 是尾随块，不是 record 更新；record 更新写作 `{ ...p, age = 2 }`"
            | otherwise -> syntaxError "syntax/missing-let"
                "块里的定义要以 `let` 开头：`let x = …`；record 更新写作 `{ ...p, x = … }`"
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
    _ | isPrefixSym "-" t -> syntaxError "syntax/prefix-minus-after-operand"
          "操作数后面紧跟着取负：减法写 `a - b`（两侧留空白）；传负数实参写 `f(-b)`"
      | isPrefixSym "!" t || isPrefixSym "~" t || isPrefixSym "." t -> syntaxError "syntax/operator-spacing"
          ("`" <> tokText t <> "` 一侧有空白、一侧紧贴：运算符两侧都留空白，或让符号紧贴两边")
      | isSym "<-" t -> syntaxError "syntax/stray-bind-arrow"
          "`<-` 只用于 `let p <- e`；与负数比较写 `a < -1`"
      | (isK TkOpenParen t || isK TkOpenBrace t) && lineStartInBrackets ->
          syntaxError "syntax/missing-comma-or-operator"
            "这里缺逗号或运算符：行首的开括号不是上一行的调用或尾随块"
      | startsOperand t && lineStartInBrackets -> syntaxError "syntax/missing-comma-or-operator"
          "这里缺逗号或运算符：两个操作数之间不能只有换行"
      | startsOperand t -> do
          c <- lastChild
          case c of
            Just (CNode (Node KEVar [CTok f])) | tokText f `elem` ["return", "pure"] ->
              syntaxError "syntax/juxtaposition"
                ("调用写作 `" <> tokText f <> "(x)`；`" <> tokText f <> "` 是普通函数，不会提前退出")
            _ -> syntaxError "syntax/juxtaposition" "并置不是函数应用：调用写作 `f(x)`，多个实参写 `f(a, b)`"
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
            then syntaxError "syntax/tight-minus-operand" "取负前留空格：`if (c) -1 else 1`（紧贴前一个 token 的 `-` 是二元减号）"
            else syntaxError "syntax/loose-minus-operand" "取负要紧贴操作数：`-x`（后面有空白的 `-` 是二元减号，这里缺左操作数）"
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
    then syntaxError "syntax/condition-needs-parens" "`if` 的条件必须带括号：`if (c) a else b`"
    else do
      group (unexpected "`)`") pExpr
      pExpr
      e <- cur
      if isKw "else" e then bump >> pExpr
      else syntaxError "syntax/if-without-else"
             "`if` 是表达式，必须有 `else`；只在条件成立时执行写 `when(c) { … }`"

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
          closed "syntax/suffix-after-record" "record 构造之后不能直接再接调用、字段访问或尾随块；先给它加圆括号"
        else do
          case placeholder of
            Just sp -> softError "syntax/placeholder-trailing-block" sp
              "含占位符 `_` 的调用后面不能接尾随块：把块写成普通实参 `f(_, x, { … })`，或给调用加括号 `(f(_, x))({ … })`"
            Nothing -> pure ()
          if isK TkSpread t1
            then do
              syntaxError "syntax/trailing-spread"
                "尾随位置的 `{` 永远是块；record 更新作实参写进实参表：`f(k, { ...s, n = 1 })`"
              pRecordUpdate
            else pBlock BlockTrailing
          wrapFrom m KETrailing
          closed "syntax/trailing-block-not-last" "尾随块只能有一个，且必须是调用链的最后一项；要继续先给整体加圆括号：`(f(a) { … }).x`"
    TkVarSym
      | isTightSym "." t || (isPrefixSym "." t && tokFirstOnLine t) ->
          if isVName t1
            then bump >> bumpAs KName >> wrapFrom m KEField >> suffixes m False Nothing
            else syntaxError "syntax/expected-field-name"
                   "紧贴的 `.` 是字段访问，后面必须是字段名；函数组合两侧要留空白：`f . g`"
    TkReservedOp | isTightSym "@" t -> do
      bump
      pAType
      wrapFrom m KETypeApp
      suffixes m False Nothing
    TkTightLt -> do
      syntaxError "syntax/angle-in-expression"
        "尖括号只用于类型；比较请写 `a < b`（两侧留空白）；类型应用请写 `f@Int(x)`（复杂类型加括号：`f@(Maybe<Int>)(x)`）"
      when (tokMatch t > tokIndex t) (skipGroupAsError >> suffixes m False Nothing)
    _ | isKw "mdo" t || isK TkQDo t -> do
          syntaxError "syntax/trailing-mdo" "尾随块不能是 `mdo`/`M.do`；写成普通实参：`forever(mdo { … })`"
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
pRecordFields = group (unexpected "`,` 或 `}`") $ do
  t <- cur
  if isK TkSpread t
    then syntaxError "syntax/spread-with-constructor" "record 更新不带构造器名：`{ ...p, age = 2 }`"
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
              "record 的构造和更新用 `=`：`Stats { steps = 0 }`；`:` 只用于声明字段的类型"
          | otherwise -> syntaxError "syntax/block-after-constructor"
              "构造器后的 `{` 是 record 构造（`Con { field = e }`）；把块传给构造器写 `Just({ … })`"

-- @'{' '...' expr ',' fbind {',' fbind} [','] '}'@; the cursor is on the @{@.
pRecordUpdate :: P ()
pRecordUpdate = do
  node KERecordUpdate $ do
    open <- cur
    group (unexpected "`,` 或 `}`") $ do
      bump                                   -- the spread token
      t <- cur
      if isK TkCloseBrace t || isK TkComma t
        then syntaxErrorAt "syntax/empty-record-update" (tokSpan open)
               "`...` 后面要有被更新的值和至少一个字段：`{ ...p, age = 2 }`（`...` 不是省略号占位）"
        else do
          pExpr
          c <- cur
          if not (isK TkComma c)
            then when (isK TkCloseBrace c) $ syntaxErrorAt "syntax/empty-record-update" (tokSpan open)
                   "record 更新至少要有一个字段：`{ ...p, age = 2 }`"
            else do
              bump
              c' <- cur
              if isK TkCloseBrace c'
                then syntaxErrorAt "syntax/empty-record-update" (tokSpan open)
                       "record 更新至少要有一个字段：`{ ...p, age = 2 }`"
                else fields
  checkSpreadSource
  where
    fields = do
      t <- cur
      t1 <- peek 1
      case () of
        _ | isK TkCloseBrace t -> pure ()
          | isK TkVarSym t, "..." `T.isPrefixOf` tokText t -> syntaxError "syntax/spread-not-first"
              "record 更新的 spread 必须是第一项且只能有一个：`{ ...p, a = 1 }`"
          | isSym ".." t -> syntaxError "syntax/update-wildcard" "record 更新里不能用 `..`"
          | isQVName t, isSym ":" t1 -> syntaxError "syntax/record-colon"
              "record 的构造和更新用 `=`：`{ ...p, steps = 0 }`；`:` 只用于声明字段的类型"
          | isQVName t -> do
              node KFieldBind $ do
                bumpAs KName
                e <- cur
                when (isSym "=" e) (bump >> pExpr)
              c <- cur
              when (isK TkComma c) (bump >> fields)
          | otherwise -> unexpected "字段名"
    -- post-parse check: a constructor is not a spread source
    checkSpreadSource = do
      c <- lastChild
      case c of
        Just (CNode u) | (src : _) <- childNodes u, nodeKind src == KECon, Just sp <- nodeSpan src ->
          softError "syntax/spread-constructor-source" sp
            "spread 的源不能是构造器；从构造器出发请写 record 构造：`Config { port = 80, … }`"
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
    TkOpenParen -> pParenExpr
    TkOpenBracket
      | quoteBracket t1 -> do
          syntaxError "unsupported/template-haskell"
            "Template Haskell 的引用括号与 quasi-quote（`[| … |]`、`[name| … |]`）尚不支持（不在当前实现范围内）"
          skipGroupAsError
      | otherwise -> do
          t2 <- peek 2
          if isK TkVarId t1 && not (tokWsBefore t1) && isSym "|" t2 && not (tokWsBefore t2)
            then do
              syntaxError "unsupported/template-haskell"
                "Template Haskell 的引用括号与 quasi-quote（`[| … |]`、`[name| … |]`）尚不支持（不在当前实现范围内）"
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
          group (unexpected "`;`、换行或 `}`") $ void $ pSeqWith (unexpected "`;` 或换行") (\() -> pClause) ()
    TkTick -> syntaxError "unsupported/template-haskell"
      "Template Haskell 的名字引用（`'f`、`''T`）尚不支持（不在当前实现范围内）"
    _ | isPrefixSym "$" t || isPrefixSym "$$" t -> syntaxError "unsupported/template-haskell"
          "Template Haskell 的 splice 尚不支持（不在当前实现范围内）"
      | isPrefixSym "?" t -> syntaxError "unsupported/implicit-params" "隐式参数 `?x` 尚不支持（不在当前实现范围内）"
      | otherwise -> syntaxError "syntax/expected-expression" ("这里需要一个表达式，却遇到" <> describe t)
  where
    -- `[|` and `[||`: the bracket directly followed by a symbol starting with `|`
    quoteBracket x = not (tokWsBefore x) && (isSym "|" x || isK TkVarSym x && "||" `T.isPrefixOf` tokText x)
    mdo = node KEMDo $ do
      bump
      b <- cur
      b1 <- peek 1
      case () of
        _ | isK TkOpenBrace b, isK TkSpread b1 -> do
              syntaxError "syntax/body-spread" "`mdo` 后面的 `{` 永远是块，不能是 record 更新"
              pRecordUpdate
          | isK TkOpenBrace b -> pBlock BlockBody
          | otherwise -> unexpected "`{`"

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
      syntaxError "syntax/condition-needs-parens" "`match` 的被检表达式必须带括号：`match (e) { … }`"
      wrapFrom m KEMatch
  where
    alts = group (unexpected "`;`、换行或 `}`") $ void $ pSeqWith (unexpected "`;` 或换行") (\() -> pAlt) ()

-- @alt ::= pat altrhs [wherec]@
pAlt :: P ()
pAlt = node KAlt $ do
  pPat
  t <- cur
  if isSym "=>" t
    then syntaxError "syntax/fat-arrow-in-alt" "`match` 的分支用 `->`：`pat -> e`；`=>` 只用于 lambda"
    else pAltRhs >> pOptWhere

-- @altrhs ::= '->' expr | guardalt {guardalt}@
pAltRhs :: P ()
pAltRhs = do
  t <- cur
  case () of
    _ | isSym "->" t -> node KArrowRhs (bump >> pExpr)
      | isSym "|" t -> guardAlts
      | otherwise -> unexpected "`->` 或守卫 `|`"

guardAlts :: P ()
guardAlts = do
  t <- cur
  when (isSym "|" t) $ do
    node KGuardAlt $ do
      bump
      pQuals
      a <- cur
      if isSym "=" a
        then syntaxError "syntax/equals-in-alt" "分支和 multiway if 的守卫后面用 `->`，不是 `=`"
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
    else unexpected "参数模式表 `(`"

-- @'if' '{' guardalt {guardalt} '}'@; also the error case @if@ without @(@.
pMultiIf :: P ()
pMultiIf = node KEMultiIf $ do
  bump
  t <- cur
  if isK TkOpenBrace t
    then group (unexpected "守卫 `|` 或 `}`") $ do
      skipSemis
      guardAltsSemi
    else syntaxError "syntax/condition-needs-parens" "`if` 的条件必须带括号：`if (c) a else b`"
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
  if not (isKw "let" t) then pExpr else do
    m <- mark
    bump
    pPat
    pOptTypeAnn
    a <- cur
    case () of
      _ | isSym "<-" a -> bump >> pExpr >> wrapFrom m KQBind
        | isSym "=" a -> bump >> pExpr >> wrapFrom m KQLet
        | otherwise -> unexpected "`<-` 或 `=`" >> wrapFrom m KQLet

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
      if isVName t then bumpAs KName >> more else unexpected "字段名"
    more = do
      t <- cur
      when (isTightSym "." t) $ do
        bump
        t' <- cur
        if isVName t' then bumpAs KName >> more else unexpected "字段名"

-- @'[' ']' | '[' expr listrest ']'@
pListExpr :: P ()
pListExpr = do
  m <- mark
  kind <- group (unexpected "`,`、`..`、`|` 或 `]`") $ do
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
  case () of
    _ | isK TkTightLt t -> syntaxError "syntax/angle-in-expression"
          "尖括号只用于类型；模式里的类型应用写 `Con@Type(x)`"
      | tokKind t `elem` [TkVarId, TkConId, TkQConId, TkUnderscore] || isLiteral t ->
          syntaxError "syntax/pattern-juxtaposition" "构造器模式的实参写在圆括号里：`Just(x)`、`Node(l, v, r)`"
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
              group (unexpected "`,` 或 `}`") fieldPats
              wrapFrom m KPRecord
            _ ->
              -- a constructor pattern with type applications needs its argument list
              when (p1 > p0) $ do
                syntaxErrorAt "syntax/pattern-type-application" (tokSpan t)
                  "带类型应用的构造器模式必须有实参表：`Con@Type(x)`"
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
              "record 模式的字段用 `=`：`Person { name = n }`；`:` 只用于声明字段的类型"
          | isQVName t -> do
              node KFieldPat $ do
                bumpAs KName
                e <- cur
                when (isSym "=" e) (bump >> pPat)
              c <- cur
              when (isK TkComma c) (bump >> fieldPats)
          | otherwise -> unexpected "字段名"

pAPat :: P ()
pAPat = do
  t <- cur
  t1 <- peek 1
  case tokKind t of
    k | k `elem` [TkVarId, TkBacktick] -> do
      m <- mark
      bumpAs KPVar
      a <- cur
      when (isTightSym "@" a) (bump >> pCPat >> wrapFrom m KPAs)
    TkUnderscore -> bumpAs KPWild
    k | isLiteralKind k -> bumpAs KPLit
    TkRawHs -> bumpAs KPRaw
    TkOpenBracket -> node KPList $ group (leftoverIn "]") (commaList (isK TkCloseBracket) pPat)
    TkOpenParen
      | isK TkCloseParen t1 -> node KPUnit (group (pure ()) (pure ()))
      | tokView t -> node KPView $ group (unexpected "`)`") $ do
          pExpr
          ok <- expectSym "->"
          when ok pPat
      | otherwise -> do
          m <- mark
          kind <- group (leftoverIn ")") $ do
            pPat
            c <- cur
            case () of
              _ | isK TkComma c -> tupleRest >> pure KPTuple
                | isSym ":" c -> bump >> pType >> pure KPSig
                | otherwise -> pure KPParen
          wrapFrom m kind
    _ | isPrefixSym "!" t -> node KPBang (bump >> pAPat)
      | isPrefixSym "~" t -> node KPLazy (bump >> pAPat)
      | isPrefixSym "@" t -> node KPTypeAbs (bump >> pAType)
      | isCon t -> pCPat
      | otherwise -> syntaxError "syntax/expected-pattern" ("这里需要一个模式，却遇到" <> describe t)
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
              "`forall` 的绑定表里不能换行：把变量和 `.` 写在同一行（下一行以标识符开头时，换行处会断句）"
          | otherwise -> unexpected "`.`"
    else do
      m <- mark
      pBType
      a <- cur
      case () of
        _ | isSym "=>" a -> bump >> pType >> wrapFrom m KTQual
          | isSym "->" a -> bump >> pType >> wrapFrom m KTFun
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
        if isVName v then checkTyVarName v >> bumpAs KTVar else unexpected "类型变量"
        ok <- expectSym ":"
        when ok pType
      pForallBinders
    TkOpenBrace -> do
      node KTvBinder $ group (unexpected "`}`") $ do
        v <- cur
        if isVName v then checkTyVarName v >> bumpAs KTVar else unexpected "类型变量"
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
          ("`" <> tokText t <> "` 一侧有空白、一侧紧贴：运算符两侧都留空白，或让符号紧贴两边")
      | isCon t || (isK TkVarId t && not (isCtxKw "via" t)) || isLiteral t
          || ((isK TkOpenParen t || isK TkOpenBracket t) && not (tokFirstOnLine t)) ->
          syntaxError "syntax/type-juxtaposition" "类型应用写作 `Map<k, v>`（实参在尖括号里、用逗号分隔），不是并置"
      | otherwise -> pure ()
  where
    loop n = do
      t <- cur
      t1 <- peek 1
      case () of
        _ | isK TkTick t, isK TkConSym t1 -> bump >> bump >> pTApp >> loop (n + 1)
          | isTySym t || isK TkBacktick t, not (tokOcc t == OccPrefix && tokText t `elem` ["~", "!"]) -> do
              when (tokText t `elem` ["<*>", "*>", "<*", "*"]) $ syntaxError "syntax/star-kind"
                "kind `*` 请写 `Type`（`*` 与相邻的尖括号会粘成运算符 `<*>`、`*>`）"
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
    TkTick
      | tokText t == "''" -> syntaxError "unsupported/template-haskell"
          "Template Haskell 的名字引用（`''T`）尚不支持（不在当前实现范围内）"
      | isCon t1 -> node KTPromoted (bump >> bumpAs KTCon)
      | isK TkOpenBracket t1 || isK TkOpenParen t1 -> node KTPromoted (bump >> pAType)
      | otherwise -> syntaxError "syntax/expected-type" "`'` 后面需要构造器名、`[` 或 `(`（DataKinds 的提升记号）"
    TkOpenBracket -> node KTList $ group (leftoverIn "]") (commaList (isK TkCloseBracket) pType)
    TkOpenParen -> do
      m <- mark
      kind <- group (leftoverIn ")") $ case () of
        _ | isK TkCloseParen t1 -> pure KTUnit
          | isK TkComma t1 -> commas >> pure KTTupleCon
          | (isTySym t1 || isSym "->" t1), isK TkCloseParen t2 -> bump >> pure KTOpRef
          | isK TkTick t1, isK TkConSym t2 -> bump >> bump >> pure KTOpRef
          | isPrefixSym "?" t1 -> do
              syntaxError "unsupported/implicit-params" "隐式参数约束 `(?x : T)` 尚不支持（不在当前实现范围内）"
              pure KTParen
          | otherwise -> do
              pType
              c <- cur
              case () of
                _ | isK TkComma c -> tupleRest >> pure KTTuple
                  | isSym ":" c -> bump >> pType >> pure KTKindSig
                  | otherwise -> pure KTParen
      wrapFrom m kind
    _ -> syntaxError "syntax/expected-type" ("这里需要一个类型，却遇到" <> describe t)
  where
    commas = cur >>= \c -> when (isK TkComma c) (bump >> commas)
    tupleRest = do
      c <- cur
      when (isK TkComma c) (bump >> pType >> tupleRest)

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
      KDeclBody -> dupes (childNodes n)
      KModule -> dupes (childNodes n)
      _ -> []
    runs ns = case dropWhile (not . isDeclStmtKind . nodeKind) ns of
      [] -> []
      xs -> let (r, rest) = span (isDeclStmtKind . nodeKind) xs in r : runs rest
    dupes ds =
      let binders = sortOn tokIndex (concat [letBinders d | d <- ds, nodeKind d == KDLet])
          step (seen, out) t = case M.lookup (tokText t) seen of
            Just _ -> (seen, mk t : out)
            Nothing -> (M.insert (tokText t) t seen, out)
      in reverse (snd (foldl step (M.empty, []) binders))
    mk t = mkError "syntax/duplicate-let" (tokSpan t)
      ("`" <> tokText t <> "` 在同一个 `let` 组里定义了两次：相邻的 `let` 是一组相互递归的定义，不能重复定义；遮蔽请换一个名字")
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
