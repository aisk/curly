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
  | KDLet              -- ^ @let pat [: type] [= expr]@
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
  | KSBind             -- ^ @let pat [: type] <- expr@
  | KQBind             -- ^ generator @let pat [: type] <- expr@
  | KQLet              -- ^ qualifier @let pat [: type] = expr@
  | KQuals             -- ^ the @| quals@ of a list comprehension
  -- expressions
  | KEVar | KECon | KELit
  | KEWild             -- ^ @_@: a typed hole
  | KEOpSeq            -- ^ flat infix sequence
  | KENeg              -- ^ @-operand@
  | KELambda           -- ^ @x => e@ or @(params) => e@
  | KEIf               -- ^ @if (quals) a else b@
  | KECond             -- ^ @( quals )@ of an @if@
  | KECall             -- ^ @f(args)@
  | KArgList
  | KETrailing         -- ^ @f(args) { block }@: call with a trailing block argument
  | KEField            -- ^ @e.x@
  | KETypeApp          -- ^ @e\<T, U>@
  | KERecordCon        -- ^ @Con { fields }@
  | KFieldBind         -- ^ @name [= expr]@
  | KERecordUpdate     -- ^ @{ ...e, fields }@
  | KEBlock            -- ^ @{ [params =>] stmts; expr }@
  | KBlockParams       -- ^ @x =>@ or @(params) =>@ at the start of a trailing block
  | KEMatch            -- ^ @match (es) { alts }@
  | KEMatchLambda      -- ^ @match { alts }@
  | KAlt               -- ^ @pat rhs@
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
  where exprParts = [KECond, KArgList, KFieldBind, KBlockParams, KAlt, KArrowRhs, KGuardAlt, KPatList]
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
