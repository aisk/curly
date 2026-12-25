-- |
-- Module      : Curly.Cst
-- Description : The lossless concrete syntax tree
--
-- A node is a kind tag plus a sequence of children; the leaves are tokens,
-- each carrying its leading and trailing trivia.  Concatenating all leaves in
-- order gives back the source text ('nodeSource'), also for files with syntax
-- errors: tokens the parser could not place are kept inside 'KError' nodes.
--
-- The tree represents curly's surface constructs as written: sugar is
-- kept, infix sequences are flat (@[operand, op, operand, ...]@ under
-- 'KEOpSeq', 'KPInfix', 'KTInfix'), names keep their spelling.  Atoms are
-- wrapped in nodes of their own ('KEVar', 'KPVar', 'KTCon', 'KName', ...), so
-- that in every node the child /nodes/ are the syntactic parts and the child
-- /tokens/ are keywords and punctuation.  "Curly.Syntax" is the typed view.
--
-- This is an internal API until 1.0.
module Curly.Cst
  ( Node (..)
  , Child (..)
  , NodeKind (..)
    -- * Queries
  , nodeTokens
  , nodeSource
  , nodeSpan
  , childSpan
  , childNodes
  , childTokens
  , firstToken
  , lastToken
  , isExprKind
  , isPatKind
  , isTypeKind
  , isDeclKind
  , isDeclStmtKind
    -- * Names
  , modifiers
  , declName
  , isUnit
  , isUnitName
  , patBinders
  , isVarPat
  , freeUses
    -- * Stable text form
  , DumpOptions (..)
  , defaultDumpOptions
  , dumpNode
  ) where

import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as B

import Curly.Position
import Curly.Token

data Node = Node
  { nodeKind     :: !NodeKind
  , nodeChildren :: [Child]
  } deriving (Eq, Show)

data Child
  = CNode !Node
  | CTok !Token
  deriving (Eq, Show)

-- | Node kinds.  Prefixes: @KE@ expressions, @KP@ patterns, @KT@ types,
-- @KD@ declarations, @KS@ statements and qualifiers; the rest are parts.
data NodeKind
  -- module level
  = KModule            -- ^ the root: file pragmas, header, imports and declarations, EOF
  | KFilePragma        -- ^ the @OPTIONS_GHC@ pragma of the file header
  | KModuleHeader      -- ^ @[export] module M@
  | KImport            -- ^ @[export] import M [as N] [[hiding] { entities }]@
  | KExportList        -- ^ @export { entities }@
  | KEntityList        -- ^ @{ entities , }@
  | KEntity            -- ^ @[type|pattern] name [sublist]@
  | KSubList           -- ^ @( .. )@ or @( names , )@
  -- names
  | KName              -- ^ a name token: identifier, constructor, module name or backtick escape
  | KParenOp           -- ^ @( op )@ used as a name
  -- declarations
  | KModifiers         -- ^ attributes, @export@ and @opaque@ in front of a declaration
  | KAttribute         -- ^ @\@name@ or @\@name(args)@
  | KDLet              -- ^ @let pat [: type [where ctx]] [= expr]@
  | KDFn               -- ^ @fn name [generics] ( params ) [: type [where ctx]] [body]@
  | KDFixity           -- ^ @infixl 6 ops@
  | KDSplice           -- ^ a declaration splice: @$(e)@ or a quasi-quote at declaration level
  | KDData             -- ^ @data head [( fields )] derivings [{ constructors | fields }]@
  | KDNewtype
  | KDTypeAlias        -- ^ @type head = type@
  | KDTypeFamily       -- ^ @type family head [: kind] { equations }@, or an associated type @type head [: kind]@
  | KDTypeInstance     -- ^ @[type [instance]] lhs = type@; without keywords, an equation of a closed family
  | KDDataInstance     -- ^ @(data | newtype) [instance] head derivings { constructors }@
  | KDDeriving         -- ^ @instance deriving [strategy] type [via type] [where ctx]@
  | KDClass            -- ^ @class head [where ctx] [{ members }]@
  | KDInstance         -- ^ @instance head [where ctx] [{ members }]@
  | KDeclBody          -- ^ @{ seq(decl) }@ of a class, an instance or a closed type family
  | KEqRhs             -- ^ @= expr@
  | KTypeAnn           -- ^ @: type@
  | KGenerics          -- ^ @\< tvbinds >@ after the name of a function or a constructor, or after @forall@
  | KTvBind            -- ^ @a@ or @a : kind@ in a binder list
  | KParamList         -- ^ @( params , )@
  | KParam             -- ^ @pat [: type]@
  | KWhereConstraints  -- ^ @where C1, C2@; with parentheses after a constructor
  | KConstrList        -- ^ @{ constructors , }@
  | KConstr            -- ^ a constructor declaration
  | KConFields         -- ^ @( fields , )@
  | KField             -- ^ @[\@unpack] [!] type@, if it has an attribute or a strictness mark
  | KFieldDeclList     -- ^ @{ fielddecls , }@
  | KFieldDecl         -- ^ @name : field@
  | KDeriving          -- ^ @deriving [strategy] classes@ or @deriving ( classes ) via type@
  -- statements and qualifiers
  | KSBind             -- ^ @let pat [: type] = expr?@, or the @let pat [: type] <- expr@ that is an error
  | KSVar              -- ^ @var pat [: type] = expr@
  | KSAssign           -- ^ @name = expr@
  | KSLetElse          -- ^ @let pat [: type] = expr else block@
  | KSYield            -- ^ @yield expr@, in the body of a collecting loop
  | KQBind             -- ^ generator @let pat [: type] in expr@
  | KQLet              -- ^ qualifier @let pat [: type] = expr@
  | KQuals             -- ^ the @| quals@ of a list comprehension
  -- expressions
  | KEVar | KECon | KELit
  | KEWild             -- ^ @_@: a typed hole
  | KEOpSeq            -- ^ flat infix sequence
  | KENeg              -- ^ @-operand@
  | KELambda           -- ^ @x => e@ or @(params) => e@
  | KEIf               -- ^ @if (quals) a [else b]@; without @else@ only as a statement
  | KECond             -- ^ @( quals )@ of an @if@, a @for@ or a @while@
  | KEFor              -- ^ @for (quals) block@
  | KEWhile            -- ^ @while (quals) block@
  | KECollect          -- ^ a @for@ or a @while@ whose value is used: the list of what its body yields
  | KEReturn           -- ^ @return [expr]@
  | KECall             -- ^ @f(args)@
  | KArgList
  | KETrailing         -- ^ @f(args) { block }@: call with a trailing block argument
  | KEField            -- ^ @e.x@
  | KETypeApp          -- ^ @e\<T, U>@
  | KERecordCon        -- ^ @Con { fields }@
  | KFieldBind         -- ^ @name [= expr]@
  | KERecordUpdate     -- ^ @{ ...e, fields }@
  | KEBlock            -- ^ @[do] { [params =>] stmts; expr }@
  | KBlockParams       -- ^ @x =>@ or @(params) =>@ at the start of a trailing block
  | KEMatch            -- ^ @match (es) { alts }@
  | KEMatchLambda      -- ^ @match { alts }@
  | KEInterp           -- ^ @"text ${expr} text"@
  | KAlt               -- ^ @pat {, pat} rhs@
  | KArrowRhs          -- ^ @-> expr@
  | KGuardAlt          -- ^ @| quals -> expr@
  | KPatList           -- ^ @( pats , )@
  | KEParen | KETyped  -- ^ @(e)@, @(e : T)@
  | KETuple
  | KEUnit | KETupleCon | KEOpRef  -- ^ @()@, @(,)@, @(op)@
  | KEList             -- ^ @[a, b, ...rest]@
  | KERange | KEListComp
  | KEQuasiQuote       -- ^ @[name| ... |]@
  | KESplice           -- ^ @$(e)@
  | KEQuote            -- ^ @[| e |]@ or @[t| type |]@
  | KEBind             -- ^ @e?@: the result of the action @e@, taken before the statement it stands in
  | KETry              -- ^ @try block {catch} [finally]@, with at least one of the two
  | KCatch             -- ^ @catch ( pat [: type] ) block@
  | KFinally           -- ^ @finally block@
  | KENameQuote        -- ^ @'name@ or @''Type@
  -- patterns
  | KPVar | KPCon | KPLit | KPWild
  | KPInfix            -- ^ flat sequence with constructor operators
  | KPNeg              -- ^ @-1@
  | KPConApp           -- ^ @Con(pats)@
  | KPRecord           -- ^ @Con { fieldpats }@
  | KFieldPat          -- ^ @name [= pat]@
  | KPAs | KPBang
  | KPParen | KPTuple | KPUnit | KPSig
  | KPList             -- ^ @[p, q, ...rest]@
  | KPQuasiQuote
  -- types
  | KTCon | KTVar | KTLit | KTWild
  | KTForall           -- ^ @forall\<binders> type@
  | KTQual             -- ^ @ctx => type@
  | KTFun              -- ^ @a -> b@ or @(a, b) -> c@
  | KTInfix            -- ^ flat sequence with type operators
  | KTApp              -- ^ @T\<args>@
  | KTypeArgs          -- ^ @\< args >@
  | KTypeArg           -- ^ @type : kind@ as an argument
  | KTParen | KTTuple | KTUnit | KTList | KTKindSig
  | KTOpRef            -- ^ @(op)@, @(->)@
  | KTTupleCon         -- ^ @(,)@
  | KTPromoted         -- ^ @'[a, b]@, @'[a, ...as]@, @'(a, b)@
  | KTQuasiQuote | KTSplice
  -- errors
  | KError             -- ^ tokens that could not be parsed
  deriving (Eq, Ord, Show, Enum, Bounded)

isExprKind, isPatKind, isTypeKind, isDeclKind :: NodeKind -> Bool
isExprKind k = (k >= KEVar && k <= KENameQuote && k `notElem` exprParts) || k == KError
  where exprParts = [KECond, KArgList, KFieldBind, KBlockParams, KAlt, KArrowRhs, KGuardAlt, KPatList, KCatch, KFinally]
isPatKind k = (k >= KPVar && k <= KPQuasiQuote && k /= KFieldPat) || k == KError
isTypeKind k = (k >= KTCon && k <= KTSplice && k `notElem` [KTypeArgs, KTypeArg]) || k == KError
isDeclKind k = (k >= KDLet && k <= KDInstance) || k == KImport || k == KError

-- | Statement kinds that are declarations.  Consecutive declaration
-- statements of a block form one @let@ group: the parser checks
-- duplicate bindings per group and the emitter merges the group into one
-- Haskell @let@.
isDeclStmtKind :: NodeKind -> Bool
isDeclStmtKind k = k `elem` [KDLet, KDFn, KDFixity]

-- ---------------------------------------------------------------------------
-- Queries

-- | All leaves in source order.
nodeTokens :: Node -> [Token]
nodeTokens n = go (CNode n) []
  where
    go (CTok t) acc = t : acc
    go (CNode m) acc = foldr go acc (nodeChildren m)

-- | The source text covered by a node, trivia included.  For the root this is
-- the whole file.
nodeSource :: Node -> Text
nodeSource = tokensSource . nodeTokens

firstToken, lastToken :: Node -> Maybe Token
firstToken n = listToMaybe (mapMaybe first (nodeChildren n))
  where
    first (CTok t) = Just t
    first (CNode c) = firstToken c
lastToken n = listToMaybe (mapMaybe final (reverse (nodeChildren n)))
  where
    final (CTok t) = Just t
    final (CNode c) = lastToken c

-- | The span from the first to the last token (trivia excluded); 'Nothing'
-- for a node without tokens.
nodeSpan :: Node -> Maybe Span
nodeSpan n = case (firstToken n, lastToken n) of
  (Just a, Just b) -> Just (Span (spanStart (tokSpan a)) (spanEnd (tokSpan b)))
  _ -> Nothing

childSpan :: Child -> Maybe Span
childSpan (CTok t) = Just (tokSpan t)
childSpan (CNode n) = nodeSpan n

childNodes :: Node -> [Node]
childNodes n = [c | CNode c <- nodeChildren n]

childTokens :: Node -> [Token]
childTokens n = [t | CTok t <- nodeChildren n]

-- ---------------------------------------------------------------------------
-- Names

-- | The modifiers in front of a declaration: the names of its attributes,
-- whether it is exported and whether it is opaque.
modifiers :: Node -> ([Text], Bool, Bool)
modifiers d = case [k | k <- childNodes d, nodeKind k == KModifiers] of
  (k : _) ->
    let words' = map tokText (childTokens k)
    in ( [tokText t | a <- childNodes k, nodeKind a == KAttribute, n <- take 1 (childNodes a), t <- childTokens n]
       , "export" `elem` words', "opaque" `elem` words' )
  [] -> ([], False, False)

-- | The name of the unit type and of its one value, Haskell's @()@.  It is
-- reserved; in backticks it is an ordinary name.
isUnitName :: Token -> Bool
isUnitName t = tokKind t == TkConId && tokText t == "Unit"

-- | Is this type, expression or pattern @Unit@?
isUnit :: Node -> Bool
isUnit n = nodeKind n `elem` [KTCon, KECon, KPCon] && any isUnitName (childTokens n)

-- | The name token a function or a type declaration defines.
declName :: Node -> Maybe Token
declName d = case nodeKind d of
  KDFn -> listToMaybe [k | k <- childNodes d, nodeKind k `elem` [KName, KParenOp]] >>= nameToken
  _ -> listToMaybe [k | k <- childNodes d, isTypeKind (nodeKind k)] >>= typeName
  where
    nameToken k = listToMaybe [t | t <- childTokens k, tokKind t `notElem` [TkOpenParen, TkCloseParen]]
    typeName k = case nodeKind k of
      KTInfix -> listToMaybe (childTokens k)
      KTApp -> listToMaybe (childNodes k) >>= typeName
      _ -> nameToken k

-- | The variables a pattern node binds (the tokens of their binding
-- occurrences), in source order.
patBinders :: Node -> [Token]
patBinders p = case nodeKind p of
  -- `let (<+>) = …` names an operator
  KPVar -> [t | t <- childTokens p, tokKind t `elem` [TkVarId, TkBacktick, TkVarSym]]
  KPSig -> concatMap patBinders (take 1 (childNodes p))
  KPConApp -> concatMap patBinders (concat [childNodes l | l <- childNodes p, nodeKind l == KPatList])
  KPRecord -> concatMap field [f | f <- childNodes p, nodeKind f == KFieldPat]
  KError -> []
  _ -> concatMap patBinders (filter (isPat . nodeKind) (childNodes p))
  where
    isPat k = isPatKind k && k /= KError
    field f = case filter (isPat . nodeKind) (childNodes f) of
      [] -> [t | nm <- childNodes f, nodeKind nm == KName, t <- childTokens nm, tokKind t == TkVarId]
      ps -> concatMap patBinders ps

-- | Is the pattern just a variable?
isVarPat :: Node -> Bool
isVarPat p = nodeKind p == KPVar

-- | The variables a part of the tree uses and does not bind itself.  A name
-- that a block binds is left out for all of the block.
freeUses :: Node -> [Token]
freeUses n = case nodeKind n of
  KEVar -> [t | t <- childTokens n, tokKind t == TkVarId]
  -- a pun: `C { x }`
  KFieldBind | [f] <- childNodes n -> [t | t <- childTokens f, tokKind t == TkVarId]
  k | isPatKind k || isTypeKind k -> []
  _ -> filter ((`notElem` map tokText (bound n)) . tokText) (concatMap freeUses (childNodes n))
  where
    pats x = concatMap patBinders [p | p <- childNodes x, isPatKind (nodeKind p)]
    quals x = concatMap pats [q | q <- childNodes x, nodeKind q `elem` [KQBind, KQLet]]
    below ks x = [c | c <- childNodes x, nodeKind c `elem` ks]
    bound x = case nodeKind x of
      KELambda -> pats x ++ params x
      KDFn -> params x
      KAlt -> pats x
      KCatch -> pats x
      KGuardAlt -> quals x
      KEBlock -> concatMap pats (below [KDLet, KSBind, KSVar, KSLetElse, KBlockParams] x)
        ++ concatMap params (below [KBlockParams] x) ++ [t | f <- below [KDFn] x, Just t <- [declName f]]
      _ -> concatMap quals (below [KECond, KQuals] x)
    params x = concatMap pats (concatMap (below [KParam]) (below [KParamList] x) ++ below [KParam] x)

-- ---------------------------------------------------------------------------
-- Stable text form (used by golden tests and @curly check --dump-cst@)

data DumpOptions = DumpOptions
  { dumpPositions :: Bool  -- ^ append @line:col@ to every token
  , dumpTrivia    :: Bool  -- ^ list comments attached to tokens
  }

defaultDumpOptions :: DumpOptions
defaultDumpOptions = DumpOptions False False

-- | One line per node and per token, children indented by two spaces:
--
-- > KECall
-- >   KEVar
-- >     TkVarId "f"
-- >   KArgList
-- >     TkOpenParen "("
-- >     ...
--
-- Sensitive symbols show their occurrence class, automatic semicolons are
-- shown as @TkSemi auto@.
dumpNode :: DumpOptions -> Node -> Text
dumpNode opts root = TL.toStrict (B.toLazyText (goNode 0 root))
  where
    indent d = B.fromText (T.replicate (2 * d) " ")
    goNode d n = indent d <> B.fromString (show (nodeKind n)) <> "\n" <> foldMap (goChild (d + 1)) (nodeChildren n)
    goChild d (CNode n) = goNode d n
    goChild d (CTok t) = indent d <> B.fromText (tokLine t) <> "\n" <> triviaLines d t
    tokLine t = T.concat
      [ T.pack (show (tokKind t))
      , if tokAuto t then " auto" else if tokKind t == TkEOF then "" else " " <> T.pack (show (tokText t))
      , case tokOcc t of
          OccNone -> ""
          OccPrefix -> " prefix"
          OccTight -> " tight"
          OccLoose -> " loose"
      , if tokMismatched t then " mismatched" else ""
      , if dumpPositions opts
          then let p = spanStart (tokSpan t) in " @" <> T.pack (show (posLine p)) <> ":" <> T.pack (show (posCol p))
          else ""
      ]
    triviaLines d t
      | dumpTrivia opts = foldMap (triviaLine (d + 1)) (filter interesting (tokLeading t ++ tokTrailing t))
      | otherwise = mempty
    interesting tr = triviaKind tr `notElem` [TrWhitespace, TrNewline]
    triviaLine d tr = indent d <> B.fromString (show (triviaKind tr)) <> " " <> B.fromString (show (triviaText tr)) <> "\n"
