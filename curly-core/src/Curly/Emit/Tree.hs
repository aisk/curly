-- |
-- Module      : Curly.Emit.Tree
-- Description : The tree walk: declarations, expressions and patterns
--
-- The rewriting rules, construct by construct (docs/language.md).  The
-- walk goes over the lossless tree ("Curly.Cst") in source order and decides
-- for every token whether it is copied, respelled or dropped, adding
-- synthesized text where Haskell needs more than curly wrote.  It does not
-- deal with lines, columns or blanks; that is the layout pass
-- ("Curly.Emit.Layout").
--
-- The walk reads the tree directly rather than through "Curly.Syntax": an
-- in-place rewriter has to account for every token, punctuation included,
-- and the typed view deliberately hides those.
--
-- Conventions used throughout:
--
-- * A function named after a construct takes the node of that construct.
-- * \"Atomic\" means Haskell's @aexp@ \/ @apat@ \/ @atype@: something that
--   can stand as an argument without parentheses.
-- * The @{@ that follows a layout keyword in the output is always marked
--   'pcNoPragma' (E2): GHC opens an implicit block if anything but the brace
--   follows the keyword, a pragma included.
module Curly.Emit.Tree
  ( emitModuleTree
  , emitExpr
  ) where

import Control.Monad (forM, unless, when)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Diagnostic
import Curly.Emit.Monad
import Curly.Emit.Piece
import Curly.Emit.Raw
import Curly.Emit.Type
import Curly.Position
import Curly.Syntax (importAliasQualifies)
import Curly.Token

-- ---------------------------------------------------------------------------
-- Module

-- | The whole file.  @keepPragma@ filters the file header pragmas: the
-- preprocessor entry point removes the @-F -pgmF@ options there.
emitModuleTree :: (Token -> Maybe Text) -> Node -> E ()
emitModuleTree filePragma root = walk False False (nodeChildren root)
  where
    -- `opened`: the module body's brace has been written; `begun`: so has
    -- its first item
    walk opened begun cs = case cs of
      [] -> pure ()
      (CTok t : rest)
        | tokKind t == TkEOF -> do
            unless opened (lead "{")
            dropTok t
            anchoredAt (tokenPos t) "}"
        -- semicolons in front of the first item separate nothing
        | tokKind t == TkSemi, not begun -> dropTok t >> walk opened begun rest
        | otherwise -> tok t >> walk opened begun rest
      (CNode n : rest) -> case nodeKind n of
        KFilePragma -> mapM_ pragma (childTokens n) >> walk opened begun rest
        KModuleHeader -> do
          copyChildren moduleHeaderPart n
          trail "where {"
          walk True False rest
        _ -> do
          unless opened (lead "{")
          topItem n
          walk True True rest
    pragma t = case filePragma t of
      Just text | text == tokText t -> tok t
                | T.null text -> dropTok t
                | otherwise -> tokAs text t
      Nothing -> tok t
    moduleHeaderPart n = case nodeKind n of
      KEntityList -> entityList n
      _ -> emitName n

topItem :: Node -> E ()
topItem n = case nodeKind n of
  KImport | importAliasQualifies n -> qualifiedImport (nodeChildren n)
          | otherwise -> copyChildren importPart n
  _ -> decl False n
  where
    -- `import M as N`: Haskell's `qualified` goes in front of the package
    -- name or, without one, the module name
    qualifiedImport cs = case cs of
      (CTok t : rest) | tokKind t == TkString -> trail "qualified" >> tok t >> mapM_ child rest
                      | otherwise -> tok t >> qualifiedImport rest
      (CNode c : rest) -> trail "qualified" >> emitName c >> mapM_ child rest
      [] -> pure ()
    child c = case c of
      CTok t -> tok t
      CNode m -> emitName m
    importPart c = case nodeKind c of
      KEntityList -> entityList c
      _ -> emitName c

-- Export and import lists: Haskell syntax, names unescaped.
entityList :: Node -> E ()
entityList = copyChildren entity
  where
    entity e = copyChildren part e
    part p = case nodeKind p of
      KSubList -> copyChildren emitName p
      _ -> emitName p

-- ---------------------------------------------------------------------------
-- Declarations

-- | A declaration.  @keepLet@: the declaration opens a @let@ group in a
-- block and its own @let@ keyword serves as the group's keyword.
decl :: Bool -> Node -> E ()
decl keepLet n = case nodeKind n of
  KDSig -> copyChildren sigPart n
  KDLet -> letDecl keepLet n
  KDFn -> fnDecl n
  KDRaw -> mapM_ rawDecl (childTokens n)
  KDData -> dataDecl n
  KDNewtype -> dataDecl n
  KDDataInstance -> dataDecl n
  KDTypeAlias -> copyChildren (emitType TyAny) n
  KDKindSig -> copyChildren (emitType TyAny) n
  KDTypeFamily -> family n
  KDDataFamily -> family n
  KDTypeInstance -> copyChildren (emitType TyAny) n
  KDRole -> copyChildren (emitType TyAny) n
  KDDeriving -> standaloneDeriving n
  KDPatSyn -> patternSynonym n
  KDPatSynSig -> copyChildren sigPart n
  KDForeign -> copyChildren sigPart n
  KDDefault -> copyChildren (emitType TyAny) n
  KDDefaultSig -> copyChildren (decl False) n
  KDClass -> classLike n
  KDInstance -> classLike n
  KDPragma -> pragmaDecl n
  KDSplice -> copyChildren expr n
  KDImplicit -> implicitBinding n
  -- KDFixity, and KDCpp (a directive line): token for token
  _ -> copyChildren (const (pure ())) n
  where
    sigPart c
      | isTypeKind (nodeKind c) = emitType TyAny c
      | otherwise = emitName c

-- A type or data family: the head, then a kind or an injectivity annotation,
-- then the equations of a closed family.
--
-- > type family If<c: Bool, t: k, e: k> : k where { If<'True, t, _> = t }
-- > type family If (c :: Bool) (t :: k) (e :: k) :: k where { If 'True t _ = t }
family :: Node -> E ()
family = copyChildren part
  where
    part c = case nodeKind c of
      KTypeAnn -> typeAnn c
      KInjectivity -> copyChildren part c
      KFunDep -> copyChildren (emitType TyAny) c
      KDeclBody -> declBody c
      _ -> emitType TyAny c

-- Standalone deriving: curly writes `instance deriving`, Haskell `deriving
-- instance`, with the strategy between the two words.  The two keywords are
-- equally long, so the plain form is a swap in place; with a strategy or a
-- `via` type, `instance` is written again behind it.
--
-- > instance deriving stock Eq<a> => Eq<Box<a>>
-- > deriving stock instance Eq a => Eq (Box a)
standaloneDeriving :: Node -> E ()
standaloneDeriving n = start (nodeChildren n)
  where
    start cs = case cs of
      (CTok inst : CTok der : rest) -> do
        tokAs "deriving" inst
        case rest of
          (CTok s : more) | tokIsKw "newtype" s || isWord "stock" s || isWord "anyclass" s ->
            dropTok der >> tok s >> lead "instance" >> mapM_ headPart more
          (CTok v : CNode ty : more) | isWord "via" v ->
            dropTok der >> tok v >> emitType TyArg ty >> lead "instance" >> mapM_ headPart more
          _ -> tokAs "instance" der >> mapM_ headPart rest
      _ -> mapM_ headPart cs
    isWord w t = tokKind t == TkVarId && tokText t == w
    headPart c = case c of
      CTok t -> tok t
      CNode m | nodeKind m == KContext -> context m
              | otherwise -> emitType TyAny m

-- A pattern synonym.  The parameters lose their parentheses and commas like
-- those of a function; the record form keeps its braces.
--
-- > pattern Pos(n) <- (positive -> Just(n)) where { fn Pos(n) = abs(n) }
-- > pattern Pos n <- (positive -> Just n) where { Pos n = abs n }
patternSynonym :: Node -> E ()
patternSynonym n = mapM_ part (nodeChildren n)
  where
    part c = case c of
      CTok t -> tok t
      CNode m -> case nodeKind m of
        KName -> emitName m
        KParenOp -> emitName m
        KPatSynArgs
          | any (tokIs TkOpenBrace) (childTokens m) -> copyChildren emitName m
          | otherwise -> mapM_ (\a -> case a of { CTok t -> dropTok t; CNode v -> emitName v }) (nodeChildren m)
        KDeclBody -> declBody m
        _ -> pattern_ PatAny m

-- A declaration pragma.  Most are one token and copied.  The content of
-- `SPECIALIZE`, `RULES`, `ANN` and `COMPLETE` is curly notation: its tokens
-- are translated like the same constructs elsewhere and keep their source
-- positions, so GHC reports a misspelt type inside a pragma where it stands.
--
-- > {-# SPECIALIZE f : Map<Int, a> -> a #-}    {-# SPECIALIZE f :: Map Int a -> a #-}
-- > {-# ANN f Just("x") #-}                    {-# ANN f (Just "x") #-}
pragmaDecl :: Node -> E ()
pragmaDecl n = mapM_ part (nodeChildren n)
  where
    part c = case c of
      CTok t -> tok t
      CNode m -> case nodeKind m of
        KRule -> mapM_ rulePart (nodeChildren m)
        KName -> emitName m
        KParenOp -> emitName m
        k | isTypeKind k -> emitType TyAny m
          -- the annotation of `ANN` is an argument (Haskell's `aexp`)
          | otherwise -> argument m
    rulePart c = case c of
      -- a line break after the name of a rule separates nothing
      CTok t | tokKind t == TkSemi -> dropTok t
             | otherwise -> tok t
      CNode m -> case nodeKind m of
        KName -> emitName m
        KRuleBinder -> copyChildren (\b -> if nodeKind b == KName then emitName b else emitType TyAny b) m
        _ -> expr m

-- A sequence of declarations between braces: the body of a class, an
-- instance or a where clause.
declBody :: Node -> E ()
declBody n = mapM_ part (nodeChildren n)
  where
    part c = case c of
      CTok t | tokKind t == TkOpenBrace -> layoutBrace t
             | otherwise -> tok t
      CNode d -> decl False d

-- The `{` of a layout block (E2: no pragma between the keyword and it).
layoutBrace :: Token -> E ()
layoutBrace = tokWith (\p -> p { pcNoPragma = True })

classLike :: Node -> E ()
classLike n = mapM_ part (nodeChildren n)
  where
    part c = case c of
      CTok t -> tok t
      CNode m -> case nodeKind m of
        KContext -> context m
        KDeclBody -> lead "where" >> declBody m
        KFunDeps -> copyChildren (copyChildren (emitType TyAny)) m
        _ -> emitType TyAny m

context :: Node -> E ()
context = copyChildren (emitType TyOperand)

whereClause :: Node -> E ()
whereClause = copyChildren declBody

-- `let pat [: type] rhs`.  With an annotation, a variable becomes a
-- signature followed by the binding (the second copy of the name points back
-- at the name, E2); any other pattern becomes a pattern signature.
letDecl :: Bool -> Node -> E ()
letDecl keepLet n = do
  let kids = nodeChildren n
      ann = listToMaybe [a | CNode a <- kids, nodeKind a == KTypeAnn]
      pat = listToMaybe [p | CNode p <- kids, isPatKind (nodeKind p)]
  mapM_ (\t -> if keepLet then tok t >> lead "{" else dropTok t) [t | CTok t <- take 1 kids]
  case (pat, ann) of
    (Just p, Just a)
      | nodeKind p == KPVar -> do
          inSignature (pattern_ PatAny p >> typeAnn a >> trail ";")
          mapM_ (\t -> anchoredAt (tokenPos t) (nameText p)) (firstToken p)
      | otherwise -> parens (pattern_ PatAny p >> typeAnn a)
    (Just p, Nothing) -> pattern_ PatAny p
    _ -> pure ()
  mapM_ rhsPart [c | CNode c <- kids, not (isPatKind (nodeKind c)), nodeKind c /= KTypeAnn]

-- `let ?x = e`: always the only member of its `let` group, whose closing
-- brace the block writes.
implicitBinding :: Node -> E ()
implicitBinding n = mapM_ part (nodeChildren n)
  where
    part c = case c of
      CTok t | tokIsKw "let" t -> tok t >> lead "{"
             | otherwise -> tok t
      CNode e -> expr e

-- `: type`
typeAnn :: Node -> E ()
typeAnn = copyChildren (emitType TyAny)

-- The parts of a right-hand side as they occur under a `let`, an `fn` or a
-- qualifier: `= e`, guards, a block body, and the where clause.
rhsPart :: Node -> E ()
rhsPart c = case nodeKind c of
  KEqRhs -> copyChildren expr c
  KGuardRhs -> guarded c
  KWhereClause -> whereClause c
  -- a block (or, after an error-free parse, nothing else) as function body
  _ -> lead "=" >> expr c

-- `| quals = e` and `| quals -> e`
guarded :: Node -> E ()
guarded = copyChildren qualifier

-- Qualifiers: `let p <- e` is a generator or pattern guard, `let p = e` a local
-- binding, anything else a condition.
qualifier :: Node -> E ()
qualifier q = case nodeKind q of
  KQBind -> bindLike q
  KQLet -> do
    let ann = listToMaybe [a | a <- childNodes q, nodeKind a == KTypeAnn]
        part c = case c of
          CTok t | tokIsKw "let" t -> tok t >> lead "{"
                 | otherwise -> tok t
          CNode m
            | nodeKind m == KTypeAnn -> pure ()
            | isPatKind (nodeKind m) -> case ann of
                Just a -> parens (pattern_ PatAny m >> typeAnn a)
                Nothing -> pattern_ PatAny m
            | otherwise -> expr m
    mapM_ part (nodeChildren q)
    trail "}"
  _ -> expr q

-- `let pat [: type] <- e` as a statement or qualifier: Haskell has no keyword
-- there.
bindLike :: Node -> E ()
bindLike n = do
  let kids = nodeChildren n
      ann = listToMaybe [a | CNode a <- kids, nodeKind a == KTypeAnn]
      part c = case c of
        CTok t | tokIsKw "let" t -> dropTok t
               | otherwise -> tok t
        CNode m
          | nodeKind m == KTypeAnn -> pure ()
          | isPatKind (nodeKind m) -> case ann of
              Just a -> parens (pattern_ PatAny m >> typeAnn a)
              Nothing -> pattern_ PatAny m
          | otherwise -> expr m
  mapM_ part kids

-- A function clause.  With inline annotations the signature is
-- synthesized in front of the clause:
--
-- > fn name<a>(p1: T1, p2: T2): R where C = e
-- > name :: forall a. C => T1 -> T2 -> R; name p1 p2 = e
--
-- The tokens of the signature come from all over the function head, so their
-- lines and columns go back and forth; the layout pass restores them (E1,
-- E2) because the pieces are marked with 'inSignature'.
fnDecl :: Node -> E ()
fnDecl n = do
  let kids = nodeChildren n
      nodes = childNodes n
      name = listToMaybe [c | c <- nodes, nodeKind c `elem` [KName, KParenOp]]
      generics = listToMaybe [c | c <- nodes, nodeKind c == KGenerics]
      params = listToMaybe [c | c <- nodes, nodeKind c == KParamList]
      ret = listToMaybe [c | c <- nodes, nodeKind c == KTypeAnn]
      constraints = listToMaybe [c | c <- nodes, nodeKind c == KWhereConstraints]
      paramNodes = maybe [] (\p -> [c | c <- childNodes p, nodeKind c == KParam]) params
      headKinds = [KName, KParenOp, KGenerics, KParamList, KTypeAnn, KWhereConstraints]
  mapM_ dropTok [t | CTok t <- kids]   -- the `fn` keyword
  case ret of
    Nothing -> do
      mapM_ emitName name
      mapM_ (mapM_ dropTok . nodeTokens) generics
      mapM_ (paramList (const (pure ()))) params
    Just r -> do
      inSignature $ do
        mapM_ emitName name
        trail "::"
        mapM_ generics_ generics
        mapM_ constraints_ constraints
        mapM_ (\p -> mapM_ (\a -> dropColon a (emitType TyOperand) >> trail "->") [a | a <- childNodes p, nodeKind a == KTypeAnn]) paramNodes
        dropColon r (emitType TyAny)
        trail ";"
      mapM_ (\nm -> mapM_ (\t -> anchoredAt (tokenPos t) (nameText nm)) (firstToken nm)) name
      withoutDocs (mapM_ (paramList (const (pure ()))) params)
  mapM_ rhsPart [c | c <- nodes, nodeKind c `notElem` headKinds]
  where
    -- `<a, b: k>` becomes `forall a (b :: k).`
    generics_ g = do
      lead "forall"
      mapM_ binder (nodeChildren g)
      emitPiece (trailPiece ".") { pcGlue = True, pcSepNext = True }
    binder c = case c of
      CTok t -> dropTok t
      CNode b
        | any (tokIsSym ":") (childTokens b) -> parens (copyChildren binderPart b)
        | otherwise -> copyChildren binderPart b
    binderPart p
      | isTypeKind (nodeKind p) = emitType TyAny p
      | otherwise = emitName p
    -- `where C1, C2` becomes `C1 =>` or `(C1, C2) =>`
    constraints_ w = do
      let cs = childNodes w
          part c = case c of
            CTok t | tokIsKw "where" t -> dropTok t
                   | otherwise -> tok t
            CNode ty -> emitType (if length cs > 1 then TyAny else TyOperand) ty
      if length cs > 1 then parens (mapM_ part (nodeChildren w)) else mapM_ part (nodeChildren w)
      trail "=>"
    -- a type annotation without its colon
    dropColon a f = mapM_ (\c -> case c of { CTok t -> dropTok t; CNode ty -> f ty }) (nodeChildren a)

-- The parameter list of a function clause or a lambda: the parentheses and
-- commas go, every parameter is an atomic pattern.  Type annotations have
-- been used for the signature already when @onAnn@ ignores them.
paramList :: (Node -> E ()) -> Node -> E ()
paramList onAnn pl = mapM_ part (nodeChildren pl)
  where
    part c = case c of
      CTok t -> dropTok t
      CNode p -> param onAnn p

param :: (Node -> E ()) -> Node -> E ()
param onAnn p = case nodeKind p of
  KParam -> mapM_ part (childNodes p)
  _ -> pattern_ PatArg p
  where
    part c
      | nodeKind c == KTypeAnn = onAnn c
      | otherwise = pattern_ PatArg c

-- ---------------------------------------------------------------------------
-- Data declarations

dataDecl :: Node -> E ()
dataDecl n = mapM_ part (nodeChildren n)
  where
    headCon = listToMaybe [t | c <- take 1 (childNodes n), t <- nodeTokens c, tokKind t == TkConId]
    part c = case c of
      CTok t -> tok t
      CNode m -> case nodeKind m of
        KConstr -> constructor m
        KDeriving -> deriving_ m
        KTypeAnn -> typeAnn m
        KGadtBody -> gadtBody m
        -- `data T { fields }` is `data T = T { fields }`; the
        -- constructor name stands at the position of the type name
        KFieldDeclList -> do
          lead "="
          case (headCon, firstToken m) of
            (Just h, Just brace) | fst (tokenPos h) == fst (tokenPos brace) -> anchoredAt (tokenPos h) (tokText h)
            (Just h, _) -> lead (tokText h)
            _ -> pure ()
          fieldDeclList m
        _ -> emitType TyAny m

constructor :: Node -> E ()
constructor n = walk False (nodeChildren n)
  where
    -- `inForall`: between `forall` and its dot the type variables are binders
    walk inForall cs = case cs of
      [] -> pure ()
      (CTok t : rest)
        | tokIsKw "forall" t -> tok t >> walk True rest
        | inForall, tokText t == "." -> tok t >> walk False rest
        | otherwise -> tok t >> walk inForall rest
      (CNode m : rest) -> do
        case nodeKind m of
          KName -> emitName m
          KContext -> context m
          KConFields -> mapM_ conField (nodeChildren m)
          KFieldDeclList -> fieldDeclList m
          _ | inForall -> emitType TyAny m
            | otherwise -> field TyOperand m   -- operand of an infix constructor
        walk inForall rest
    conField c = case c of
      CTok t -> dropTok t
      CNode f -> field TyArg f

-- The constructors of a GADT-style declaration, between the braces that
-- follow its `where`.
--
-- > Pair : { l: Expr<a>, r: Expr<b> } -> Expr<(a, b)>
-- > Pair :: { l :: Expr a, r :: Expr b } -> Expr (a, b)
gadtBody :: Node -> E ()
gadtBody n = mapM_ part (nodeChildren n)
  where
    part c = case c of
      CTok t | tokKind t == TkOpenBrace -> layoutBrace t
             | otherwise -> tok t
      CNode m -> gadtConstructor m

gadtConstructor :: Node -> E ()
gadtConstructor n = walk False (nodeChildren n)
  where
    walk inForall cs = case cs of
      [] -> pure ()
      (CTok t : rest)
        | tokIsKw "forall" t -> tok t >> walk True rest
        | inForall, tokText t == "." -> tok t >> walk False rest
        | otherwise -> tok t >> walk inForall rest
      (CNode m : rest) -> do
        case nodeKind m of
          KName -> emitName m
          KParenOp -> emitName m
          KContext -> context m
          KFieldDeclList -> fieldDeclList m
          _ | inForall -> emitType TyAny m
            | otherwise -> field TyOperand m   -- a field, or the result type
        walk inForall rest

-- A constructor field: a type, possibly with a strictness mark and a pragma.
field :: TypeCtx -> Node -> E ()
field ctx f = case nodeKind f of
  KStrictField -> copyChildren (emitType TyArg) f
  _ -> emitType ctx f

fieldDeclList :: Node -> E ()
fieldDeclList = copyChildren fieldDecl
  where
    fieldDecl d = copyChildren fieldPart d
    fieldPart p
      | nodeKind p == KName = emitName p
      | otherwise = field TyAny p

deriving_ :: Node -> E ()
deriving_ n = walk False (nodeChildren n)
  where
    parenthesised = any (tokIs TkOpenParen) (childTokens n)
    walk via cs = case cs of
      [] -> pure ()
      (CTok c : rest@(CTok close : _)) | isComma c, tokKind close == TkCloseParen -> dropTok c >> walk via rest
      (CTok t : rest) -> tok t >> walk (via || (tokKind t == TkVarId && tokText t == "via")) rest
      (CNode ty : rest) -> emitType (if via || not parenthesised then TyArg else TyAny) ty >> walk via rest

-- ---------------------------------------------------------------------------
-- Raw declaration blocks

rawDecl :: Token -> E ()
rawDecl t = do
  recursiveDo <- recursiveDoOn
  cpp <- cppOn
  let parts = splitRaw (tokText t)
      start = advanceText (rawOpen parts) (spanStart (tokSpan t))
      end = spanEnd (tokSpan t)
      rd = completeSemicolons recursiveDo cpp (posLine start, posCol start) (rawContent parts)
      lastLine = T.takeWhileEnd (/= '\n') (rawContent parts)
      closeCol = posCol end - T.length (rawClose parts)
      closeOwn = T.any (== '\n') (rawContent parts) && T.all (\c -> c == ' ' || c == '\t') lastLine
  dropTok t
  mapM_ (\(l, c) -> report (mkError "raw/dedent" (pointSpan (Pos l c 0))
           "this line of the raw declaration block starts to the left of the block's base column (the column of the first token in the block); the declarations in a block must be aligned to the same column"))
        (take 1 (rdDedent rd))
  emitPiece (piece (rdText rd) (posLine start, posCol start)) { pcForce = True }
  case rdBaseCol rd of
    Just c | rdOpenBlock rd -> setRawSeparator RawSeparator
      { rsBaseCol = c
      , rsEndLine = posLine end
      , rsCloseOwn = if closeOwn then Just closeCol else Nothing
      , rsSpan = tokSpan t }
    _ -> pure ()

-- ---------------------------------------------------------------------------
-- Blocks

data BlockForm
  = BlockDo     -- ^ a plain block: `do { }`, or `let { } in` for a pure block
  | BlockBare   -- ^ the keyword (`mdo`, `M.do`, `rec`) is already written

-- Statement kinds that are declarations; consecutive ones form one `let`
-- group.
isDeclStmt :: Node -> Bool
isDeclStmt = isDeclStmtKind . nodeKind

-- Do two adjacent declaration statements belong to one `let` group?  An
-- implicit-parameter binding is a group of its own: Haskell does not mix
-- the two kinds of binding in one `let`.
sameGroup :: Node -> Node -> Bool
sameGroup a b = isDeclStmt a && isDeclStmt b && nodeKind a /= KDImplicit && nodeKind b /= KDImplicit

-- | A pure block: declarations followed by one expression.  It is emitted
-- as `(let { decls } in e)`, the braces of the block turning into the
-- parentheses.
isPureBlock :: Node -> Bool
isPureBlock n =
  let stmts = childNodes n
  in nodeKind n == KEBlock && length stmts >= 2 && all isDeclStmt (init stmts) && not (isDeclStmt (last stmts))

block :: BlockForm -> Node -> E ()
block form n
  | BlockDo <- form, isPureBlock n = pureBlock n
  | otherwise = do
      case form of
        BlockDo -> lead "do"
        BlockBare -> pure ()
      statements False (nodeChildren n)
  where
    statements inGroup cs = case cs of
      [] -> pure ()
      (CTok t : rest)
        | tokKind t == TkOpenBrace -> layoutBrace t >> statements inGroup rest
        | otherwise -> tok t >> statements inGroup rest
      (CNode s : rest)
        | isDeclStmt s -> do
            groupMember (not inGroup) s
            let more = maybe False (sameGroup s) (listToMaybe [m | CNode m <- rest])
            unless more (trail "}")
            statements more rest
        | otherwise -> statement s >> statements False rest

-- A declaration inside a `let` group; the first one opens the group.
groupMember :: Bool -> Node -> E ()
groupMember first s
  | first, nodeKind s `elem` [KDLet, KDImplicit] = decl True s
  | first = lead "let {" >> decl False s
  | otherwise = decl False s

pureBlock :: Node -> E ()
pureBlock n = walk (0 :: Int) (nodeChildren n)
  where
    declCount = length (childNodes n) - 1
    decls = take declCount (childNodes n)
    -- the group ends after the declaration with this index
    closesAt k = k == declCount - 1 || not (sameGroup (decls !! k) (decls !! (k + 1)))
    walk k cs = case cs of
      [] -> pure ()
      (CTok t : rest)
        | tokKind t == TkOpenBrace -> tokAs "(" t >> walk k rest
        | tokKind t == TkCloseBrace -> tokAs ")" t >> walk k rest
        -- no separator between a group and its `in`, none after the result
        | tokKind t == TkSemi, k >= declCount || (k > 0 && closesAt (k - 1)) -> dropTok t >> walk k rest
        | otherwise -> tok t >> walk k rest
      (CNode s : rest)
        | k < declCount -> do
            groupMember (k == 0 || closesAt (k - 1)) s
            when (closesAt k) (trail "} in")
            walk (k + 1) rest
        | otherwise -> expr s >> walk (k + 1) rest

statement :: Node -> E ()
statement s = case nodeKind s of
  KSBind -> bindLike s
  -- `rec { stmts }`: the statements are direct children
  KSRec -> block BlockBare s
  _ -> expr s

-- ---------------------------------------------------------------------------
-- Expressions

-- | Can the expression stand as an argument without parentheses, the way it
-- is emitted?  (Calls with placeholders, pure blocks and raw blocks bring
-- their own parentheses.)
atomic :: Node -> Bool
atomic n = case nodeKind n of
  KECall -> hasPlaceholder n || (null (callArgs n) && maybe True atomic (listToMaybe (childNodes n)))
  KEBlock -> isPureBlock n
  k -> k `elem`
    [ KEVar, KECon, KELit, KEWild, KEParen, KETyped, KETuple, KEUnit, KETupleCon, KEOpRef
    , KERightSection, KELeftSection, KEFieldSelector, KEList, KERange, KEListComp
    , KERecordCon, KERecordUpdate, KEField, KERaw
    , KELabel, KEImplicitParam, KEQuasiQuote, KESplice, KEQuote, KENameQuote, KEUnboxed ]

callArgs :: Node -> [Node]
callArgs n = concat [childNodes l | l <- childNodes n, nodeKind l == KArgList]

hasPlaceholder :: Node -> Bool
hasPlaceholder n = any ((== KEWild) . nodeKind) (callArgs n)

argument :: Node -> E ()
argument e
  | atomic e = expr e
  | otherwise = parens (expr e)

-- The function of an application: calls curry (`f(a)(b)` is `f a b`).
callee :: Node -> E ()
callee e
  | atomic e || nodeKind e `elem` [KECall, KETypeApp] = expr e
  | otherwise = parens (expr e)

-- An operand that a tight symbol follows (E4).  The symbol must keep
-- touching its left operand; a call loses its closing parenthesis, so it is
-- parenthesised and the new parenthesis takes the old one's place.
tightOperand :: Node -> E ()
tightOperand e
  | nodeKind e == KECall, not (hasPlaceholder e) = do
      lead "("
      expr e
      mapM_ (\t -> anchoredAt (tokenPos t) ")") (lastToken e)
  | atomic e = expr e
  | otherwise = parens (expr e)

-- | An expression (for the walk over a type, which meets one in a splice).
emitExpr :: Node -> E ()
emitExpr = expr

expr :: Node -> E ()
expr n = case nodeKind n of
  KEOpSeq -> opSeq (nodeChildren n)
  KENameQuote -> copyChildren emitName n
  KEQuote -> quote n
  KENeg -> negation n
  KELambda -> lambda n
  KEIf -> mapM_ ifPart (nodeChildren n)
  KEMultiIf -> multiIf n
  KECall -> call n
  KETrailing -> trailing n
  KEField -> fieldAccess n
  KETypeApp -> typeApp n
  KERecordCon -> copyChildren recordPart n
  KERecordUpdate -> recordUpdate n
  KEBlock -> block BlockDo n
  KEMDo -> mapM_ (\c -> case c of { CTok t -> tok t; CNode b -> block BlockBare b }) (nodeChildren n)
  KEMatch -> match n
  KEMatchLambda -> alternatives "\\case" n
  KEFnCases -> alternatives "\\cases" n
  KEOpRef -> opRef n
  KERightSection -> section n
  KELeftSection -> section n
  KEFieldSelector -> copyChildren emitName n
  KEListComp -> copyChildren listCompPart n
  KERaw -> mapM_ rawParens (childTokens n)
  -- atoms, parentheses, tuples, lists, ranges, typed expressions, pragmas
  _ -> copyChildren any_ n
  where
    ifPart c = case c of
      CTok t | tokKind t == TkCloseParen -> tok t >> trail "then"
             | otherwise -> tok t
      CNode e -> expr e
    listCompPart c = case nodeKind c of
      KQuals -> copyChildren qualifier c
      _ -> expr c

-- A quotation bracket.  Its content is translated like the same construct
-- outside of it; the declarations of `[d| … |]` get the explicit braces
-- every declaration list has in the output.
--
-- > [d| fn inc(x) = x + 1 |]
-- > [d| {inc x = x + 1} |]
quote :: Node -> E ()
quote n = case map tokText (take 1 (childTokens n)) of
  ["[d|"] -> mapM_ declPart (nodeChildren n)
  ["[t|"] -> copyChildren (emitType TyAny) n
  ["[p|"] -> copyChildren (pattern_ PatAny) n
  _ -> copyChildren expr n
  where
    declPart c = case c of
      CTok t | tokKind t == TkThOpen -> tok t >> trail "{"
             | tokKind t == TkThClose -> trail "}" >> tok t
             | otherwise -> tok t
      CNode d -> topItem d

-- A child of a generic expression node: an expression, or the type of
-- `(e : T)`.
any_ :: Node -> E ()
any_ c
  | isTypeKind (nodeKind c) = emitType TyAny c
  | isPatKind (nodeKind c), nodeKind c /= KError = pattern_ PatAny c
  | otherwise = expr c

recordPart :: Node -> E ()
recordPart c = case nodeKind c of
  KFieldBind -> copyChildren (\p -> if nodeKind p == KName then emitName p else expr p) c
  _ -> expr c

-- A flat operator sequence: operands and operators in order, fixity
-- left to GHC.
opSeq :: [Child] -> E ()
opSeq cs = case cs of
  (CNode e : rest@(CTok o : _)) | tokOcc o == OccTight -> tightOperand e >> opSeq rest
  (CNode e : rest) -> expr e >> opSeq rest
  (CTok t : rest) -> tok t >> opSeq rest
  [] -> pure ()

-- E5: prefix minus applies to one atom; anything else is parenthesised, the
-- parenthesis touching the minus.
negation :: Node -> E ()
negation n = mapM_ part (nodeChildren n)
  where
    part c = case c of
      CTok t -> tok t
      CNode e | atomic e -> expr e
              | otherwise -> parens (expr e)

-- E5: a negated operand of a section needs parentheses unless it is a
-- literal (GHC's section check still treats negation as `infixl 6`).
section :: Node -> E ()
section n = walk (nodeChildren n)
  where
    walk cs = case cs of
      (CNode e : rest)
        | negatedNonLiteral e -> parens (expr e) >> walk rest
        | (CTok o : _) <- rest, tokOcc o == OccTight -> tightOperand e >> walk rest
        | otherwise -> expr e >> walk rest
      (CTok t : rest) -> tok t >> walk rest
      [] -> pure ()
    negatedNonLiteral e = nodeKind e == KENeg && any ((/= KELit) . nodeKind) (childNodes e)

-- `(op)`: an operator as a value.  A backtick name in parentheses is the
-- prefix form of an escaped name: `(`match`)` is `(match)`.
opRef :: Node -> E ()
opRef n = mapM_ (\t -> nameTok t) (nodeTokens n)

-- Lambdas: `x => e`, `(x, y) => e`, `() => e`.
lambda :: Node -> E ()
lambda n = case nodeChildren n of
  (CNode ps : rest) | nodeKind ps == KParamList ->
    if null (childNodes ps)
      -- `() => e` is `e`
      then mapM_ dropTok (childTokens ps) >> mapM_ (\c -> case c of { CTok t -> dropTok t; CNode b -> expr b }) rest
      else params True (nodeChildren ps) >> body rest
  (CNode p : rest) -> lead "\\" >> lambdaParam True p >> body rest
  _ -> copyChildren expr n
  where
    -- the opening parenthesis turns into the backslash
    params isFirst cs = case cs of
      [] -> pure ()
      (CTok t : more)
        | tokKind t == TkOpenParen -> tokAs "\\" t >> params isFirst more
        | otherwise -> dropTok t >> params isFirst more
      (CNode p : more) -> lambdaParam isFirst p >> params False more
    body = mapM_ (\c -> case c of
                     CTok t | tokIsSym "=>" t -> tokAs "->" t
                            | otherwise -> tok t
                     CNode b -> expr b)

-- One lambda parameter.  E11: a first parameter named `cases` is
-- parenthesised, or GHC reads `\cases`.  An annotated parameter is a pattern
-- signature.
lambdaParam :: Bool -> Node -> E ()
lambdaParam isFirst p
  | nodeKind p == KParam, any ((== KTypeAnn) . nodeKind) (childNodes p) =
      parens (mapM_ (\c -> if nodeKind c == KTypeAnn then typeAnn c else pattern_ PatAny c) (childNodes p))
  | isFirst, [t] <- nodeTokens p, tokKind t == TkVarId, tokText t == "cases" = parens (param (const (pure ())) p)
  | otherwise = param (const (pure ())) p

-- `if { | c -> a ... }`: Haskell's multiway if, in explicit braces.  There
-- must be no semicolon between the guards (E10).
multiIf :: Node -> E ()
multiIf n = mapM_ part (nodeChildren n)
  where
    part c = case c of
      CTok t | tokKind t == TkSemi -> dropTok t
             | tokKind t == TkOpenBrace -> layoutBrace t
             | otherwise -> tok t
      CNode g -> guarded g

-- Calls: `f(a, b)` is `f a b`; an argument that is exactly `_` turns the call
-- into a lambda with one parameter per placeholder (E7).
call :: Node -> E ()
call n
  | hasPlaceholder n = do
      names <- forM [a | a <- callArgs n, nodeKind a == KEWild] (const freshArg)
      lead ("(\\" <> T.unwords names <> " ->")
      application names
      trail ")"
  | otherwise = application []
  where
    application names = walk names (nodeChildren n)
    walk names cs = case cs of
      [] -> pure ()
      (CNode l : rest) | nodeKind l == KArgList -> args names (nodeChildren l) >> walk [] rest
      (CNode f : rest) -> callee f >> walk names rest
      (CTok t : rest) -> tok t >> walk names rest
    args names cs = case cs of
      [] -> pure ()
      (CTok t : rest) -> dropTok t >> args names rest
      (CNode a : rest)
        | nodeKind a == KEWild, (nm : more) <- names -> mapM_ (tokAs nm) (childTokens a) >> args more rest
        | otherwise -> argument a >> args names rest

-- A trailing block is one more argument.
trailing :: Node -> E ()
trailing n = case childNodes n of
  [f, b] -> do
    callee f
    if isPureBlock b then expr b else parens (expr b)
  _ -> copyChildren expr n

-- Field access: `e.x`.  The dot must touch its left operand (E4); a left operand that
-- does not end in a token of its own is parenthesised.  A dot at the start
-- of a line continues the previous line: the operand is parenthesised
-- and the closing parenthesis is written in front of the dot.
fieldAccess :: Node -> E ()
fieldAccess n = case nodeChildren n of
  (CNode e : CTok dot : rest)
    | tokOcc dot == OccPrefix -> do
        lead "("
        expr e
        lead ")"
        tokWith (\p -> p { pcPrefix = False, pcGlue = True }) dot
        mapM_ name rest
    | otherwise -> tightOperand e >> tok dot >> mapM_ name rest
  cs -> mapM_ (\c -> case c of { CTok t -> tok t; CNode m -> expr m }) cs
  where
    name c = case c of
      CTok t -> nameTok t
      CNode m -> emitName m

-- `e@T`: the `@` becomes a prefix occurrence (E4).
typeApp :: Node -> E ()
typeApp n = mapM_ part (zip [0 :: Int ..] (nodeChildren n))
  where
    part (i, c) = case c of
      CTok t -> tokWith (\p -> p { pcGlue = False, pcPrefix = True, pcGlueNext = True }) t
      CNode m | i == 0 -> if atomic m || nodeKind m == KETypeApp then expr m else parens (expr m)
              | otherwise -> emitType TyArg m

-- E9: `{ ...e, fs }` is `e { fs }` when `e` is a variable or a field access
-- chain of one, and `(e) { fs }` otherwise.  The brace of the Haskell update
-- is written where the comma after the source was.
recordUpdate :: Node -> E ()
recordUpdate n = case nodeChildren n of
  (CTok open : CTok spread : CNode src : CTok comma : rest) -> do
    if simpleSource src
      then dropTok open >> dropTok spread >> expr src
      else tokAs "(" open >> dropTok spread >> expr src >> trail ")"
    tokAs "{" comma
    fields rest
  cs -> mapM_ (\c -> case c of { CTok t -> tok t; CNode m -> expr m }) cs
  where
    simpleSource e = case nodeKind e of
      KEVar -> all (\t -> tokKind t `elem` [TkVarId, TkQVarId]) (childTokens e)
      KEField -> case nodeChildren e of
        (CNode b : CTok dot : _) -> tokOcc dot == OccTight && simpleSource b
        _ -> False
      _ -> False
    fields cs = case cs of
      (CTok c : more@(CTok close : _)) | isComma c, tokKind close == TkCloseBrace -> dropTok c >> fields more
      (CTok t : more) -> tok t >> fields more
      (CNode f : more) -> recordPart f >> fields more
      [] -> pure ()

-- `match (e) { alts }` is `case (e) of { alts }`.
match :: Node -> E ()
match n = mapM_ part (nodeChildren n)
  where
    part c = case c of
      CTok t | tokIsKw "match" t -> tokAs "case" t
             | tokKind t == TkCloseParen -> tok t >> trail "of"
             | tokKind t == TkOpenBrace -> layoutBrace t
             | otherwise -> tok t
      CNode m | nodeKind m == KAlt -> alternative m
              | nodeKind m == KDCpp -> decl False m
              | otherwise -> expr m

-- `match { alts }` is `\case { alts }`, `fn { clauses }` is `\cases { }`.
alternatives :: Text -> Node -> E ()
alternatives keyword n = mapM_ part (nodeChildren n)
  where
    part c = case c of
      CTok t | tokKind t == TkKeyword -> tokAs keyword t
             | tokKind t == TkOpenBrace -> layoutBrace t
             | otherwise -> tok t
      CNode m | nodeKind m == KDCpp -> decl False m
              | otherwise -> alternative m

-- A `match` alternative or an `fn { }` clause: patterns, right-hand side,
-- optional where clause.
alternative :: Node -> E ()
alternative n = mapM_ part (childNodes n)
  where
    part c = case nodeKind c of
      KPatList -> paramList (const (pure ())) c
      KArrowRhs -> copyChildren expr c
      KGuardAlt -> guarded c
      KWhereClause -> whereClause c
      _ -> pattern_ PatAny c

-- ---------------------------------------------------------------------------
-- Patterns

data PatCtx
  = PatAny   -- ^ a full pattern
  | PatArg   -- ^ an argument: must be atomic
  deriving Eq

atomicPat :: Node -> Bool
atomicPat p = case nodeKind p of
  KPConApp -> null [a | l <- childNodes p, nodeKind l == KPatList, a <- childNodes l]
              && not (any (tokIsSym "@") (childTokens p))
  KPInfix -> False
  _ -> True

pattern_ :: PatCtx -> Node -> E ()
pattern_ ctx p
  | ctx == PatArg, not (atomicPat p) = parens (go p)
  | otherwise = go p
  where
    go n = case nodeKind n of
      KPVar -> emitName n
      KPConApp -> mapM_ conPart (nodeChildren n)
      -- E5: a negative literal pattern is always parenthesised
      KPNeg -> parens (copyChildren (pattern_ PatAny) n)
      KPRecord -> copyChildren fieldPat n
      KPAs -> copyChildren (pattern_ PatArg) n
      KPBang -> copyChildren (pattern_ PatArg) n
      KPLazy -> copyChildren (pattern_ PatArg) n
      KPTypeAbs -> copyChildren (emitType TyArg) n
      KPRaw -> mapM_ rawParens (childTokens n)
      -- atoms, infix sequences, parentheses, tuples, lists, signatures, views
      _ -> copyChildren any_ n
    conPart c = case c of
      CTok t | tokIsSym "@" t -> tokWith (\q -> q { pcGlue = False, pcPrefix = True, pcGlueNext = True }) t
             | otherwise -> tok t
      CNode m
        | nodeKind m == KPatList -> paramList (const (pure ())) m
        | isTypeKind (nodeKind m) -> emitType TyArg m
        | otherwise -> pattern_ PatAny m
    fieldPat f = case nodeKind f of
      KFieldPat -> copyChildren (\c -> if nodeKind c == KName then emitName c else pattern_ PatAny c) f
      _ -> pattern_ PatAny f
