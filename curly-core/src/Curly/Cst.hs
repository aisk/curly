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
  | KFilePragma        -- ^ a @LANGUAGE@ \/ @OPTIONS_*@ pragma of the file header
  | KModuleHeader      -- ^ @module M [pragma] [exports]@
  | KEntityList        -- ^ @( entities , )@: export list or import list
  | KEntity            -- ^ @[type|data|pattern] name [sublist]@
  | KEntityModule      -- ^ @module M@ (re-export)
  | KSubList           -- ^ @( .. )@ or @( names , )@
  | KImport            -- ^ @import [pragma] [safe] [qualified] ["pkg"] M [as N] [[hiding] (..)]@
  -- names
  | KName              -- ^ a name token: identifier, constructor, module name or backtick escape
  | KParenOp           -- ^ @( op )@ used as a name
  -- declarations
  | KDSig              -- ^ @names : type@
  | KDLet              -- ^ @let pat [: type] rhs@
  | KDFn               -- ^ @fn name [generics] ( params ) [: type [where ctx]] body@
  | KDFixity           -- ^ @infixl 6 ops@
  | KDPragma           -- ^ a declaration-level pragma: one opaque token, or @{-\# NAME content \#-}@
  | KDRaw              -- ^ a raw block in declaration position
  | KDCpp              -- ^ a preprocessor directive line between items
  | KDSplice           -- ^ a declaration splice: @$(e)@, @$name@ or a quasi-quote at declaration level
  | KDImplicit         -- ^ @let ?x = expr@ in a block
  | KDData             -- ^ @data head [= constrs | { fields } | [: kind] [where { gadtcons }]] derivings@
  | KDNewtype
  | KDTypeAlias        -- ^ @type head = type@
  | KDKindSig          -- ^ @type T : kind@ (a standalone kind signature)
  | KDTypeFamily       -- ^ @type [family] head [: kind | = r | r -> a] [where { equations }]@
  | KDDataFamily       -- ^ @data [family] head [: kind]@
  | KDTypeInstance     -- ^ @[type [instance]] [forall binders .] lhs = type@; without keywords, an equation of a closed family
  | KDDataInstance     -- ^ @(data | newtype) [instance] head [: kind] [= constrs | where { }] derivings@
  | KDRole             -- ^ @type role T roles@
  | KDDeriving         -- ^ @instance deriving [strategy | via type] [ctx =>] head@
  | KDPatSyn           -- ^ @pattern head (= pat | <- pat [where { fn ... }])@
  | KDPatSynSig        -- ^ @pattern names : type@
  | KDForeign          -- ^ @foreign (import | export) spec name : type@
  | KDDefault          -- ^ @default ( types , )@
  | KDDefaultSig       -- ^ @default names : type@ in a class body
  | KDClass            -- ^ @class [ctx =>] head [body]@
  | KDInstance         -- ^ @instance [pragma] [ctx =>] head [body]@
  | KDeclBody          -- ^ @{ seq(decl) }@ of a class, an instance or a where clause
  | KWhereClause       -- ^ @where { decls }@
  | KEqRhs             -- ^ @= expr@
  | KGuardRhs          -- ^ @| quals = expr@
  | KTypeAnn           -- ^ @: type@
  | KGenerics          -- ^ @\< tvbinds >@ after a function name
  | KTvBind            -- ^ @a@ or @a : kind@ in a binder list
  | KParamList         -- ^ @( params , )@
  | KParam             -- ^ @pat [: type]@
  | KWhereConstraints  -- ^ @where C1, C2@ after a return type
  | KContext           -- ^ @ctx =>@ in a class, instance or constructor head
  | KConstr            -- ^ a constructor declaration
  | KConFields         -- ^ @( fields , )@
  | KStrictField       -- ^ @[pragma] (! | ~) type@
  | KFieldDeclList     -- ^ @{ fielddecls , }@
  | KFieldDecl         -- ^ @names : field@
  | KDeriving          -- ^ @deriving [strategy] classes [via type]@
  | KGadtBody          -- ^ @{ seq(gadtcon) }@ after the @where@ of a data declaration
  | KGadtCon           -- ^ @names : [forall binders .] [ctx =>] (fields -> result | { fielddecls } -> result)@
  | KFunDeps           -- ^ @| fundep , ...@ in a class head
  | KFunDep            -- ^ @tyvars -> tyvars@
  | KInjectivity       -- ^ @= r | r -> a@ in a type family head
  | KPatSynArgs        -- ^ @( vars , )@ or @{ fields , }@ in a pattern synonym head
  | KRule              -- ^ one rule of a @RULES@ pragma: @"name" [phase] [forall binders .] expr = expr@
  | KRuleBinder        -- ^ @( name : type )@ among the binders of a rule
  -- statements and qualifiers
  | KSBind             -- ^ @let pat [: type] <- expr@
  | KSRec              -- ^ @rec { stmts }@
  | KQBind             -- ^ qualifier @let pat [: type] <- expr@
  | KQLet              -- ^ qualifier @let pat [: type] = expr@
  | KQuals             -- ^ one @| quals@ segment of a list comprehension
  -- expressions
  | KEVar | KECon | KELit
  | KEWild             -- ^ @_@: typed hole, or placeholder when it is a whole argument
  | KEOpSeq            -- ^ flat infix sequence
  | KENeg              -- ^ @-operand@
  | KELambda           -- ^ @x => e@ or @(params) => e@
  | KEIf               -- ^ @if (c) a else b@
  | KEMultiIf          -- ^ @if { | c -> a ... }@
  | KECall             -- ^ @f(args)@
  | KArgList
  | KETrailing         -- ^ @f(args) { block }@: call with a trailing block argument
  | KEField            -- ^ @e.x@
  | KETypeApp          -- ^ @e\@T@
  | KERecordCon        -- ^ @Con { fields }@
  | KFieldBind         -- ^ @name [= expr]@
  | KERecordUpdate     -- ^ @{ ...e, fields }@
  | KEBlock            -- ^ @{ stmts; expr }@
  | KEMDo              -- ^ @mdo { }@ or @M.do { }@
  | KEMatch            -- ^ @match (e) { alts }@
  | KEMatchLambda      -- ^ @match { alts }@
  | KAlt               -- ^ @pat rhs [where]@
  | KArrowRhs          -- ^ @-> expr@
  | KGuardAlt          -- ^ @| quals -> expr@
  | KEFnCases          -- ^ @fn { clauses }@
  | KClause            -- ^ @( pats ) rhs [where]@
  | KPatList           -- ^ @( pats , )@
  | KEParen | KETyped  -- ^ @(e)@, @(e : T)@
  | KETuple            -- ^ tuple or tuple section
  | KEUnit | KETupleCon | KEOpRef  -- ^ @()@, @(,)@, @(op)@
  | KERightSection | KELeftSection
  | KEFieldSelector    -- ^ @(.x.y)@
  | KEList | KERange | KEListComp
  | KELabel            -- ^ @\#name@
  | KEImplicitParam    -- ^ @?name@
  | KEQuasiQuote       -- ^ @[name| ... |]@
  | KESplice           -- ^ @$name@, @$(e)@, @$$name@, @$$(e)@
  | KEQuote            -- ^ @[| e |]@, @[e| e |]@, @[|| e ||]@, @[d| decls |]@, @[t| type |]@, @[p| pat |]@
  | KENameQuote        -- ^ @'name@ or @''Type@
  | KEUnboxed          -- ^ @(\# a, b \#)@ or one alternative of an unboxed sum
  | KERaw              -- ^ raw block in expression position
  | KEPragma           -- ^ @{-\# SCC ... \#-} e@
  -- patterns
  | KPVar | KPCon | KPLit | KPWild
  | KPInfix            -- ^ flat sequence with constructor operators
  | KPNeg              -- ^ @-1@
  | KPConApp           -- ^ @Con(pats)@
  | KPRecord           -- ^ @Con { fieldpats }@
  | KFieldPat          -- ^ @name [= pat]@
  | KPAs | KPBang | KPLazy | KPTypeAbs
  | KPParen | KPTuple | KPUnit | KPSig | KPView | KPList
  | KPQuasiQuote | KPSplice | KPUnboxed
  | KPRaw
  -- types
  | KTCon | KTVar | KTLit | KTWild
  | KTForall           -- ^ @forall binders. type@ or @forall binders -> type@
  | KTvBinder          -- ^ @(a : k)@ or @{a}@ in a forall
  | KTQual             -- ^ @ctx => type@
  | KTFun              -- ^ @a -> b@
  | KTInfix            -- ^ flat sequence with type operators
  | KTApp              -- ^ @T\<args>@
  | KTypeArgs          -- ^ @\< args >@
  | KTypeArg           -- ^ @type : kind@ as an argument
  | KTKindApp          -- ^ @T\@k@
  | KTParen | KTTuple | KTUnit | KTList | KTKindSig
  | KTOpRef            -- ^ @(op)@, @(->)@
  | KTTupleCon         -- ^ @(,)@
  | KTPromoted         -- ^ @'Con@, @'[a, b]@, @'(a, b)@
  | KTMult             -- ^ @%m@ in front of the arrow of a linear function type
  | KTImplicit         -- ^ @?x : type@, in parentheses or among the constraints of a tuple
  | KTQuasiQuote | KTSplice
  | KTUnboxed          -- ^ @(\# a, b \#)@ or @(\# a | b \#)@
  | KTRaw
  -- errors
  | KError             -- ^ tokens that could not be parsed
  deriving (Eq, Ord, Show, Enum, Bounded)

isExprKind, isPatKind, isTypeKind, isDeclKind :: NodeKind -> Bool
isExprKind k = (k >= KEVar && k <= KEPragma && k `notElem` exprParts) || k == KError
  where exprParts = [KArgList, KFieldBind, KAlt, KArrowRhs, KGuardAlt, KClause, KPatList]
isPatKind k = (k >= KPVar && k <= KPRaw && k /= KFieldPat) || k == KError
isTypeKind k = (k >= KTCon && k <= KTRaw && k `notElem` [KTvBinder, KTypeArgs, KTypeArg, KTMult]) || k == KError
isDeclKind k = (k >= KDSig && k <= KDInstance) || k == KImport || k == KError

-- | Statement kinds that are declarations.  Consecutive declaration
-- statements of a block form one @let@ group: the parser checks
-- duplicate bindings per group and the emitter merges the group into one
-- Haskell @let@.
isDeclStmtKind :: NodeKind -> Bool
isDeclStmtKind k = k `elem` [KDLet, KDFn, KDSig, KDFixity, KDPragma, KDRaw, KDImplicit]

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
