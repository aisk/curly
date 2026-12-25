-- |
-- Module      : Curly.Lsp.Complete
-- Description : What the syntax tree knows about a completion request
--
-- Two things are read off the text around the cursor, and both work in a
-- text with syntax errors, because the parser recovers and the tree is
-- lossless:
--
-- * the /site/: the word in front of the cursor, the module qualifier or
--   the record in front of that, and what kind of name is wanted there (a
--   value, a type, a constructor in a pattern, a field, a module, a name of
--   an import list);
-- * the names curly can offer by itself: the local names in scope at the
--   cursor (parameters, @let@ and @var@ bindings, pattern variables, loop
--   variables, local functions), the declarations of the module, the names
--   its imports list, and the keywords.
--
-- The names of other modules and all types of things come from
-- haskell-language-server, if it runs: 'askFor' says what to ask it, and
-- 'merge' puts its answer and curly's own names into one list.
--
-- A cursor that is not behind a word gets a placeholder name there before
-- the text is parsed, so there is always a token to look at.
module Curly.Lsp.Complete
  ( Site (..)
  , Mode (..)
  , Own (..)
  , Rank (..)
  , siteAt
  , askFor
  , ownAnswer
  , merge
  ) where

import Data.Array (elems)
import Data.Char (isAlpha, isAlphaNum, isDigit, isLower, isUpper)
import Data.List (nubBy)
import Data.Function (on)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Json
import Curly.Lsp.Outline (Symbol (..), symbols)
import qualified Curly.Lsp.Outline as O
import Curly.Lsp.Probe (Context (..))
import Curly.Parser
import Curly.Position
import Curly.Token

-- | What kind of name stands at the cursor.
data Mode
  = Expression          -- ^ a value, or the start of a statement or a declaration
  | Pattern             -- ^ a constructor
  | Type
  | Field               -- ^ behind the dot of @record.field@, or the field of a record expression
  | ImportModule        -- ^ the module name of an import
  | ImportList !Text    -- ^ a name in the list of an import of this module
  | Export              -- ^ a name in the export list
  | Nowhere             -- ^ in a comment or a literal, or where a new name is being given
  deriving (Eq, Show)

data Rank = Local | Global | Keyword
  deriving (Eq, Ord, Show)

-- | A name curly offers by itself, with the @CompletionItemKind@ of LSP.
data Own = Own
  { ownLabel :: !Text
  , ownKind  :: !Int
  , ownRank  :: !Rank
  } deriving (Eq, Show)

data Site = Site
  { siteWord      :: !Text   -- ^ the part of the name in front of the cursor
  , siteQualifier :: !Text   -- ^ the module in front of it, as in @M.na@ or @Data.Map.na@, without the last dot
  , siteMode      :: !Mode
  , siteOwn       :: [Own]   -- ^ what is in scope there, the innermost binding first
  } deriving (Eq, Show)

kFunction, kVariable, kConstructor, kField, kStruct, kClass, kInterface, kModule, kMethod, kKeyword, kTypeParameter :: Int
kMethod = 2
kFunction = 3
kConstructor = 4
kField = 5
kVariable = 6
kClass = 7
kInterface = 8
kModule = 9
kKeyword = 14
kStruct = 22
kTypeParameter = 25

identChar :: Char -> Bool
identChar c = isAlphaNum c || c == '_' || c == '\''

-- | The site at a code point offset of a source text.
siteAt :: Text -> Int -> Site
siteAt text offset
  | not (T.null word) && isDigit (T.head word) = nowhere
  | inComment || inLiteral = nowhere
  | otherwise = case cursor of
      Nothing -> Site word qualifier (fromMaybe Expression byToken) []
      Just cur ->
        let trail = pathTo cur root
            mode0 = if receiver then Field else fromMaybe (byTree cur trail) byToken
            mode
              -- a variable of a pattern and the alias of an import are new names
              | mode0 == Pattern, Just (c, _) <- T.uncons word, isLower c || c == '_' = Nowhere
              | mode0 == ImportModule, maybe False (\p -> tokKind p == TkVarId && tokText p == "as") previous = Nowhere
              | otherwise = mode0
        in Site word qualifier mode (if T.null qualifier then own mode (if recovered then [whole, parsed] else [parsed]) cur trail clauseWords else [])
  where
    nowhere = Site word "" Nowhere []
    (front, back) = T.splitAt offset text
    word = T.takeWhileEnd identChar front
    rest = T.dropEnd (T.length word) front
    dotted = "." `T.isSuffixOf` rest
    chain = if dotted then T.takeWhileEnd (\c -> identChar c || c == '.') (T.dropEnd 1 rest) else ""
    modulePath = not (T.null chain) && all (\s -> maybe False (isUpper . fst) (T.uncons s)) (T.splitOn "." chain)
    qualifier = if modulePath then chain else ""
    -- `record.field`, `f(x).field`; `load(p)?.field`, where the `?` touches the action
    receiver = dotted && not modulePath && maybe False operandEnd (T.unsnoc (afterMark (T.dropEnd 1 rest)))
    operandEnd (_, c) = identChar c || c `elem` [')', ']', '}', '"']
    afterMark t = case T.unsnoc t of
      -- `m?.Name` is an operator and a constructor
      Just (before, '?') | maybe False operandEnd (T.unsnoc before), not (maybe False (isUpper . fst) (T.uncons word)) -> before
      _ -> t
    wordStart = offset - T.length word
    chainStart
      | modulePath = wordStart - T.length chain - 1
      | receiver = wordStart - 1
      | otherwise = wordStart

    -- with nothing to look at, a name is put at the cursor
    bare = T.null word && not (maybe False (identChar . fst) (T.uncons back))
    full = if bare then front <> placeholder <> back else text
    end = if bare then offset + T.length placeholder else offset
    whole = parseModule full
    -- Behind a bracket that an earlier declaration left open the parser has
    -- no tree for the rest of the file.  The declaration the cursor is in
    -- is then parsed alone, at the place it has in the file.
    recovered = maybe False (\cur -> take 1 (drop 1 (reverse (map nodeKind (pathTo cur (parseTree whole))))) == [KError]) (cursorOf whole)
                  && declarationStart > 0
    parsed
      | recovered = parseModule (T.map (\c -> if c == '\n' then c else ' ') (T.take declarationStart full) <> T.drop declarationStart full)
      | otherwise = whole
    -- the last line up to the cursor that starts a declaration: a letter in the first column
    declarationStart = last (0 : [start | (start, line) <- lineStarts, start <= offset, maybe False (isAlpha . fst) (T.uncons line)])
    lineStarts = scanl (\(start, line) next -> (start + T.length line + 1, next)) (0, firstLine) moreLines
    (firstLine, moreLines) = case T.splitOn "\n" full of
      (l : ls) -> (l, ls)
      [] -> ("", [])
    root = parseTree parsed
    allTokens = elems (parseTokenArray parsed)
    tokens = real parsed
    real p = [t | t <- elems (parseTokenArray p), tokKind t /= TkEOF, not (tokAuto t)]
    from = posOffset . spanStart . tokSpan
    to = posOffset . spanEnd . tokSpan

    -- the token of the word
    cursor = cursorOf parsed
    cursorOf p = listToMaybe ([t | t <- real p, from t < end, end <= to t] ++ [t | t <- real p, from t <= end, end < to t])
    -- the token in front of the word and its qualifier
    previous = listToMaybe (reverse [t | t <- tokens, to t <= chainStart])

    inComment = or
      [ if triviaKind tr == TrBlockComment then s < offset && offset < e else s < offset && offset <= e
      | t <- allTokens, tr <- tokLeading t ++ tokTrailing t
      , triviaKind tr `elem` [TrLineComment, TrDocLine, TrBlockComment, TrInvalid]
      , let s = posOffset (spanStart (triviaSpan tr)); e = posOffset (spanEnd (triviaSpan tr)) ]
    -- the text of a string, not the expressions between `${` and `}`
    inLiteral = or
      [ case tokKind t of
          TkString -> s < end && (end < e || (end == e && not closed))
          TkChar -> s < end && end < e
          TkStrOpen -> s < end && end <= e - 2
          TkStrMid -> s < end && end <= e - 2
          TkStrClose -> s < end && (end < e || (end == e && not closed))
          k | k `elem` [TkQuasiQuote, TkPragma, TkInteger, TkFloat] -> s < end && end < e
          _ -> False
      | t <- tokens, let s = from t; e = to t; closed = T.length (tokText t) > 1 && "\"" `T.isSuffixOf` tokText t ]

    -- `catch` and `finally` behind the `}` of the block of a `try` or of a
    -- `catch` clause, on its line: there a clause of the `try` can begin
    clauseWords = case previous of
      Just p | tokKind p == TkCloseBrace, tokMatch p > 0, not (T.any (== '\n') (T.drop (to p) (T.take wordStart full))) ->
        case reverse (takeWhile ((< tokMatch p) . tokIndex) tokens) of
          (t : _) | word' "try" t -> ["catch", "finally"]
          (close : more) | tokKind close == TkCloseParen
                         , (c : b : _) <- dropWhile ((>= tokMatch close) . tokIndex) (close : more)
                         , word' "catch" c, tokKind b == TkCloseBrace -> ["catch", "finally"]
          _ -> []
      _ -> []
    word' w t = tokKind t == TkVarId && tokText t == w

    byToken = case previous of
      Just p
        | tokIsKw "import" p -> Just ImportModule
        | tokKind p == TkReservedOp && tokText p == ":" -> Just Type
        | tokKind p == TkTightLt -> Just Type
        | tokKind p == TkKeyword && tokText p `elem` ["instance", "deriving", "where"] -> Just Type
      _ -> Nothing

-- A name no program has.
placeholder :: Text
placeholder = "curlyCursor'"

-- | The nodes around a token, the innermost first, the root last.
pathTo :: Token -> Node -> [Node]
pathTo t = go []
  where
    go acc n = case [c | c <- childNodes n, holds c] of
      (c : _) -> go (n : acc) c
      [] -> n : acc
    holds c = case (firstToken c, lastToken c) of
      (Just a, Just b) -> tokIndex a <= tokIndex t && tokIndex t <= tokIndex b
      _ -> False

-- The mode a token has by the nodes around it.
byTree :: Token -> [Node] -> Mode
byTree cur = go
  where
    go [] = Expression
    go (n : outer) = case nodeKind n of
      k | k `elem` [KEntityList, KEntity, KSubList] -> case [m | m <- outer, nodeKind m `elem` [KImport, KExportList]] of
            (m : _) | nodeKind m == KImport -> ImportList (T.concat [tokText t | name <- take 1 (below [KName] m), t <- childTokens name])
                    | otherwise -> Export
            [] -> Nowhere
        | k `elem` [KError, KName, KParenOp, KModifiers] -> go outer
        | k `elem` [KFieldBind, KFieldPat] -> Field
        -- names that are being given
        | k `elem` [KFieldDecl, KTvBind, KConstr, KModuleHeader, KAttribute, KGenerics] -> Nowhere
        | typeish k -> Type
        | exprish k -> Expression
        | pattish k -> Pattern
      KImport
        | tokKind cur `elem` [TkConId, TkQConId, TkQVarId] -> ImportModule
        | otherwise -> Nowhere
      KExportList -> Export
      KModule -> Expression
      _ -> go outer
    typeish k = (isTypeKind k && k /= KError) || k `elem`
      [ KTypeAnn, KTypeArgs, KTypeArg, KWhereConstraints, KDeriving, KConFields, KField, KConstrList, KFieldDeclList
      , KDData, KDNewtype, KDTypeAlias, KDTypeFamily, KDTypeInstance, KDDataInstance, KDDeriving, KDClass, KDInstance ]
    exprish k = (isExprKind k && k /= KError) || k `elem`
      [ KEqRhs, KArgList, KECond, KArrowRhs, KGuardAlt, KAlt, KSBind, KSVar, KSAssign, KSLetElse, KQBind, KQLet, KQuals
      , KDeclBody, KDFn, KDLet, KDFixity, KDSplice ]
    pattish k = (isPatKind k && k /= KError) || k `elem` [KParam, KParamList, KPatList, KBlockParams]

below :: [NodeKind] -> Node -> [Node]
below ks n = [c | c <- childNodes n, nodeKind c `elem` ks]

-- ---------------------------------------------------------------------------
-- Names

-- The names to offer for a mode at a token, best first, each once.
own :: Mode -> [ParseResult] -> Token -> [Node] -> [Text] -> [Own]
own mode parses cur trail clauseWords = nubBy ((==) `on` ownLabel) $ case mode of
  Expression -> locals cur trail ++ pick [Values, Constructors, Fields, Modules] ++ keywords ++ [Own k kKeyword Keyword | k <- clauseWords]
  Pattern -> pick [Constructors, Modules]
  Type -> pick [Types, Modules]
  Field -> pick [Fields]
  Export -> pick [Values, Types]
  _ -> []
  where
    pick classes = [o | parsed <- parses, (c, o) <- globals cur parsed, c `elem` classes]
    topLevel = all (\n -> nodeKind n `elem` [KModule, KError, KName, KDFn, KDLet]) trail && length trail <= 3
    keywords = [Own k kKeyword Keyword | k <- if topLevel then declarationKeywords else statementKeywords ++ ["yield" | collecting]]
    -- `yield` is a statement of the body of a loop whose list is used
    collecting = any ((== KECollect) . nodeKind) trail

declarationKeywords, statementKeywords :: [Text]
declarationKeywords = ["fn", "let", "data", "newtype", "type", "class", "instance", "import", "export"]
statementKeywords = ["let", "var", "fn", "if", "else", "match", "for", "while", "return", "try", "do"]

-- The variables in scope at a token that the nodes around it bind.
locals :: Token -> [Node] -> [Own]
locals cur trail = concat (zipWith bound trail (map Just (drop 1 trail) ++ [Nothing]))
  where
    at = tokIndex cur
    before c = maybe False (\l -> tokIndex l < at) (lastToken c)
    within c = case (firstToken c, lastToken c) of
      (Just a, Just b) -> tokIndex a <= at && at <= tokIndex b
      _ -> False
    variables ts = [Own (tokText t) kVariable Local | t <- ts, tokKind t == TkVarId]
    pats x = concatMap patBinders [p | p <- childNodes x, isPatKind (nodeKind p), nodeKind p /= KError]
    params x = concatMap pats (concatMap (below [KParam]) (below [KParamList] x) ++ below [KParam] x)
    qualifiers x = concatMap pats (filter before (below [KQBind, KQLet] x))
    conditions x = concatMap (\c -> concatMap pats (below [KQBind, KQLet] c)) (below [KECond] x)
    statement c = case nodeKind c of
      KDFn -> [Own (tokText t) kFunction Local | Just t <- [declName c]]
      KBlockParams -> variables (pats c ++ params c)
      k | k `elem` [KDLet, KSBind, KSVar, KSLetElse] -> variables (pats c)
      _ -> []
    -- a node around the token, and the node around that
    bound n parent = case nodeKind n of
      KDFn
        | any within [c | c <- childNodes n, nodeKind c `notElem` [KParamList, KName, KParenOp, KGenerics, KModifiers, KTypeAnn, KWhereConstraints]] ->
            variables (params n) ++ [Own (tokText t) kFunction Local | Just t <- [declName n], fmap nodeKind parent == Just KEBlock]
      KELambda
        | any (\t -> tokText t == "=>" && tokIndex t < at) (childTokens n) -> variables (pats n ++ params n)
      -- the statements above; the later ones of a block are not offered
      KEBlock -> concatMap statement (reverse (filter before (childNodes n)))
      KAlt
        | any within (below [KArrowRhs, KGuardAlt] n) -> variables (pats n)
      -- the exception of a `catch` clause, in its block
      KCatch
        | any within (below [KEBlock] n) -> variables (pats n)
      KGuardAlt -> variables (qualifiers n)
      KECond -> variables (qualifiers n)
      KQuals -> variables (qualifiers n)
      KEIf
        | (branch : _) <- [c | c <- childNodes n, nodeKind c /= KECond], within branch -> variables (conditions n)
      k | k `elem` [KEFor, KEWhile], any within (below [KEBlock] n) -> variables (conditions n)
      KEListComp
        | not (any within (below [KQuals] n)) -> variables (concatMap (\q -> concatMap pats (below [KQBind, KQLet] q)) (below [KQuals] n))
      _ -> []

data Class = Values | Constructors | Fields | Types | Modules
  deriving Eq

-- The names the module declares and those its imports list.  The name at
-- the cursor itself is not one of them.
globals :: Token -> ParseResult -> [(Class, Own)]
globals cur parsed = filter (plain . ownLabel . snd) (concatMap declared (symbols parsed) ++ concatMap imported (below [KImport] (parseTree parsed)))
  where
    plain name = case T.uncons name of
      Just (c, _) -> T.all identChar name && not (isDigit c) && c /= '\''
      Nothing -> False
    here sp = spanStart sp == spanStart (tokSpan cur)
    declared s
      | here (symNameSpan s) = []
      | k == O.kFunction = [(Values, Own (symName s) kFunction Global)]
      | k == O.kVariable = [(Values, Own (symName s) kVariable Global)]
      | k == O.kMethod = [(Values, Own (symName s) kMethod Global)]
      | k == O.kStruct = (Types, Own (symName s) kStruct Global) : concatMap declared (symChildren s)
      | k == O.kTypeParameter = [(Types, Own (symName s) kStruct Global)]
      -- a class is named by its head: `Area<a>`
      | k == O.kInterface = (Types, Own (T.takeWhile identChar (symName s)) kClass Global) : concatMap declared (symChildren s)
      | k == O.kConstructor = (Constructors, Own (symName s) kConstructor Global) : concatMap declared (symChildren s)
      | k == O.kField = [(Fields, Own (symName s) kField Global)]
      -- an instance declares no name
      | otherwise = []
      where k = symKind s
    imported i =
      [ (Modules, Own (tokText t) kModule Global)
      | (a, name) <- zip (nodeChildren i) (drop 1 (nodeChildren i)), CTok a' <- [a], tokText a' == "as"
      , CNode name' <- [name], t <- childTokens name' ]
      ++ concat [entity e | l <- below [KEntityList] i, e <- below [KEntity] l]
    entity e = case [t | name <- take 1 (below [KName] e), t <- childTokens name] of
      (t : _)
        | tokKind t == TkVarId -> [(Values, Own (tokText t) kFunction Global)]
        | tokKind t == TkConId ->
            (Types, Own (tokText t) kStruct Global)
              : [ if tokKind s == TkConId then (Constructors, Own (tokText s) kConstructor Global) else (Values, Own (tokText s) kFunction Global)
                | l <- below [KSubList] e, name <- below [KName] l, s <- childTokens name, tokKind s `elem` [TkConId, TkVarId] ]
      _ -> []

-- ---------------------------------------------------------------------------
-- The other language server

-- | What haskell-language-server is asked to complete for a site, and in
-- which context; 'Nothing' if it has nothing to say there.
askFor :: Site -> Maybe (Context, Text)
askFor site = case siteMode site of
  Expression -> Just (AtValue, qualified)
  Pattern -> Just (AtValue, qualified)
  Type -> Just (AtType, qualified)
  -- it does not know the type of the record: the fields in scope
  Field -> Just (AtValue, siteWord site)
  ImportModule -> Just (AtImport, qualified)
  ImportList _ -> Just (AtNothing, siteWord site)
  _ -> Nothing
  where
    qualified
      | T.null (siteQualifier site) = siteWord site
      | otherwise = siteQualifier site <> "." <> siteWord site

-- | The answer without haskell-language-server.  One that is marked
-- incomplete is asked for again at the next keystroke and has only the
-- names the word can become; a complete one has all of them and the editor
-- does the choosing.
ownAnswer :: Bool -> Site -> Value
ownAnswer incomplete site = JObject
  [ ("isIncomplete", JBool incomplete)
  , ("items", JArray (map snd (ownItems (if incomplete then siteWord site else "") site))) ]

-- The items for curly's own names that a word can become, with their labels.
ownItems :: Text -> Site -> [(Own, Value)]
ownItems word site =
  [ (o, JObject ([("label", JString (ownLabel o)), ("kind", JInt (toInteger (ownKind o))), ("sortText", JString (sortText o n))]
                 ++ [("detail", JString "local") | ownRank o == Local]))
  | (n, o) <- zip [0 :: Int ..] (filter (matches . ownLabel) (siteOwn site)) ]
  where
    -- in front of what the other server ranks with digits, or behind it
    sortText o n = (case ownRank o of
      Local -> "!0"
      Global -> "!1"
      Keyword -> "~") <> T.justifyRight 4 '0' (T.pack (show n))
    matches label = subsequence (T.unpack (T.toLower word)) (T.unpack (T.toLower label))
    subsequence [] _ = True
    subsequence _ [] = False
    subsequence (a : as) (b : bs)
      | a == b = subsequence as bs
      | otherwise = subsequence (a : as) bs

-- | One list out of curly's own names and the answer of
-- haskell-language-server (a list of items or an object with @items@).
--
-- * Its keywords and pragmas are those of Haskell and are left out.
-- * A name curly knows is offered once, in curly's place in the order, as
--   the item of the other server if it has one for the same thing (that one
--   has the type).
-- * With @strict@ the items are also reduced to the kinds the site wants;
--   that is for an answer to a probe, where the other server could not see
--   the context.  Behind the dot of a record they always are: the other
--   server offers every name there.
merge :: Bool -> Site -> Value -> Value
merge strict site result = JObject [("isIncomplete", JBool True), ("items", JArray (map snd mine ++ others))]
  where
    given = case result of
      JArray items -> items
      JObject _ -> fromMaybe [] (field "items" result >>= asArray)
      _ -> []
    label i = fromMaybe "" (field "label" i >>= asText)
    kind i = maybe 0 fromInteger (field "kind" i >>= asInteger) :: Int
    theirs = narrowed [i | i <- given, kind i /= kKeyword, not (strict || siteMode site == Field) || wanted i]
    wanted i = case siteMode site of
      Expression -> kind i `notElem` [kStruct, kTypeParameter]
      Pattern -> kind i `elem` [kConstructor, kModule]
      Type -> kind i `elem` [kStruct, kClass, kInterface, kTypeParameter, kModule]
      -- a field has the kind of a variable there; with a word to go by, a
      -- function may be one as well
      Field
        | T.null (siteWord site) -> kind i `elem` [kField, kVariable]
        | otherwise -> kind i `elem` [kMethod, kFunction, kField, kVariable] && maybe False (not . isUpper . fst) (T.uncons (label i))
      ImportModule -> kind i == kModule
      _ -> True
    -- in an import list: the names of that module, if it is known which they are, each once
    narrowed items = case siteMode site of
      ImportList m ->
        let from i = maybe False ((== "from " <> m) . last . T.splitOn "\n") (field "detail" i >>= asText)
            chosen = if any from items then filter from items else items
        in nubBy ((==) `on` label) chosen
      _ -> items
    mine =
      [ case [i | i <- theirs, label i == ownLabel o, adopts o i] of
          (i : _) -> (o, ranked (field "sortText" item) i)
          [] -> (o, item)
      | (o, item) <- ownItems (siteWord site) site ]
    -- the item of the other server is the same thing: a name of the module,
    -- or a local name where the other server saw the place itself and does
    -- not say the name is from elsewhere
    adopts o i = case ownRank o of
      Global -> True
      Local -> not strict && not (maybe False (any ("from " `T.isPrefixOf`) . T.splitOn "\n") (field "detail" i >>= asText))
      Keyword -> False
    ranked sortText i = case (sortText, i) of
      (Just s, JObject members) -> JObject ([m | m@(k, _) <- members, k /= "sortText"] ++ [("sortText", s)])
      _ -> i
    known = S.fromList [ownLabel o | (o, _) <- mine, ownRank o /= Keyword]
    others = [i | i <- theirs, not (S.member (label i) known)]
