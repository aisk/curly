-- |
-- Module      : Curly.Syntax
-- Description : Typed view of the lossless syntax tree
--
-- One Haskell type per syntactic category (declarations, statements,
-- expressions, patterns, types), built lazily from a "Curly.Cst" node.  Every
-- value keeps the node (or token) it was made from, so consumers get exact
-- positions, whitespace flags and trivia through it: the emitter rewrites the
-- source token by token, the formatter needs the trivia, lint and the hint
-- layer look nodes up by span.
--
-- The view keeps what was written:
--
-- * sugar is kept (inline annotations, placeholders, trailing blocks, blocks,
--   @match { }@, both record declaration forms); nothing is desugared;
-- * infix sequences are flat lists of 'OpItem's, negation is part of an
--   operand ('ENeg', 'PNeg');
-- * names keep their source spelling and whether they were escaped ('Name');
-- * statement lists are in source order; @let@ groups are not merged.
--
-- * a declaration that stands in a class or instance body is the same value
--   as at the top level ('DTypeFamily', 'DDataFamily', 'DTypeInstance',
--   'DDataInstance'); the keywords @family@ and @instance@, optional there,
--   are not recorded.
--
-- The conversion is total: on a tree with syntax errors the parts that could
-- not be parsed show up as 'EError' \/ 'PError' \/ 'TError' \/ 'DError', and
-- parts that are absent as 'EMissing' \/ 'PMissing' \/ 'TMissing'.
--
-- Internal API until 1.0.
module Curly.Syntax
  ( -- * Names
    Name (..)
  , nameText
  , nameSpan
    -- * Modules
  , Module (..)
  , ModuleHeader (..)
  , Item (..)
  , Import (..)
  , Entity (..)
  , SubList (..)
  , moduleView
  , moduleImports
  , importAliasQualifies
  , moduleDecls
    -- * Declarations
  , Decl (..)
  , FnDecl (..)
  , Param (..)
  , TvBind (..)
  , Rhs (..)
  , RhsBody (..)
  , Guard (..)
  , Qual (..)
  , DataDecl (..)
  , DataBody (..)
  , Constr (..)
  , ConBody (..)
  , GadtCon (..)
  , GadtBody (..)
  , Field (..)
  , FieldDecl (..)
  , Deriving (..)
  , FamilyDecl (..)
  , Injectivity (..)
  , FunDep (..)
  , TyEqn (..)
  , ClassDecl (..)
  , InstDecl (..)
  , StandaloneDeriving (..)
  , PatSyn (..)
  , PatSynArgs (..)
  , PatSynDir (..)
  , ForeignDecl (..)
  , declView
  , declNode
    -- * Statements and expressions
  , Stmt (..)
  , Expr (..)
  , Arg (..)
  , OpItem (..)
  , FieldBind (..)
  , Alt (..)
  , AltRhs (..)
  , Clause (..)
  , exprView
  , exprNode
    -- * Patterns
  , Pat (..)
  , FieldPat (..)
  , patView
  , patNode
    -- * Types
  , Type (..)
  , TypeArg (..)
  , TvBinder (..)
  , typeView
  , typeNode
  ) where

import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)

import Curly.Cst
import Curly.Position
import Curly.Token

-- ---------------------------------------------------------------------------
-- Names

-- | A name as written.  'nameToken' is the identifier, operator or backtick
-- token itself; nothing is normalised.
data Name = Name
  { nameNode     :: Node
  , nameToken    :: Token
  , nameEscaped  :: Bool   -- ^ written in backticks
  , nameParenOp  :: Bool   -- ^ an operator in parentheses: @(\<+>)@
  } deriving Show

-- | The bare name: without backticks and parentheses.
nameText :: Name -> Text
nameText n
  | nameEscaped n = backtickBody (nameToken n)
  | otherwise = tokText (nameToken n)

nameSpan :: Name -> Span
nameSpan = tokSpan . nameToken

nameView :: Node -> Maybe Name
nameView n = case nodeKind n of
  KParenOp -> mk True <$> listToMaybe [t | t <- childTokens n, tokKind t `notElem` [TkOpenParen, TkCloseParen]]
  _ -> mk False <$> listToMaybe (childTokens n)
  where mk paren t = Name n t (tokKind t == TkBacktick) paren

names :: Node -> [Name]
names n = mapMaybe nameView [c | c <- childNodes n, nodeKind c `elem` [KName, KParenOp]]

-- ---------------------------------------------------------------------------
-- Modules

data Module = Module
  { modNode        :: Node
  , modFilePragmas :: [Token]
  , modHeader      :: Maybe ModuleHeader
  , modItems       :: [Item]            -- ^ imports and declarations in source order
  } deriving Show

data ModuleHeader = ModuleHeader
  { mhNode    :: Node
  , mhName    :: Maybe Name
  , mhPragma  :: Maybe Token
  , mhExports :: Maybe [Entity]
  } deriving Show

data Item = ItemImport Import | ItemDecl Decl
  deriving Show

data Import = Import
  { impNode      :: Node
  , impPragma    :: Maybe Token
  , impSafe      :: Bool
  , impQualified :: Bool
  , impPackage   :: Maybe Token
  , impModule    :: Maybe Name
  , impAs        :: Maybe Name
  , impHiding    :: Bool
  , impList      :: Maybe [Entity]
  } deriving Show

data Entity
  = EntityModule Node (Maybe Name)                          -- ^ @module M@
  | Entity Node (Maybe Token) (Maybe Name) (Maybe SubList)  -- ^ namespace keyword, name, sub-list
  deriving Show

data SubList = SubAll | SubNames [Name]
  deriving Show

moduleView :: Node -> Module
moduleView n = Module
  { modNode = n
  , modFilePragmas = concat [childTokens c | c <- childNodes n, nodeKind c == KFilePragma]
  , modHeader = header <$> listToMaybe [c | c <- childNodes n, nodeKind c == KModuleHeader]
  , modItems = [ if nodeKind c == KImport then ItemImport (importView c) else ItemDecl (declView c)
               | c <- childNodes n, isDeclKind (nodeKind c) ]
  }
  where
    header h = ModuleHeader
      { mhNode = h
      , mhName = listToMaybe (names h)
      , mhPragma = listToMaybe [t | t <- childTokens h, tokKind t == TkPragma]
      , mhExports = entities <$> listToMaybe [c | c <- childNodes h, nodeKind c == KEntityList]
      }

moduleImports :: Module -> [Import]
moduleImports m = [i | ItemImport i <- modItems m]

moduleDecls :: Module -> [Decl]
moduleDecls m = [d | ItemDecl d <- modItems m]

entities :: Node -> [Entity]
entities l = [entity c | c <- childNodes l, nodeKind c `elem` [KEntity, KEntityModule]]
  where
    entity c
      | nodeKind c == KEntityModule = EntityModule c (listToMaybe (names c))
      | otherwise = Entity c (listToMaybe [t | t <- childTokens c, tokKind t == TkKeyword])
                      (listToMaybe (names c))
                      (sub <$> listToMaybe [s | s <- childNodes c, nodeKind s == KSubList])
    sub s | any (tokIsSym "..") (childTokens s) = SubAll
          | otherwise = SubNames (names s)

importView :: Node -> Import
importView n = Import
  { impNode = n
  , impPragma = listToMaybe [t | t <- toks, tokKind t == TkPragma]
  , impSafe = ctx "safe"
  , impQualified = ctx "qualified" || importAliasQualifies n
  , impPackage = listToMaybe [t | t <- toks, tokKind t == TkString]
  , impModule = listToMaybe ns
  , impAs = if ctx "as" then listToMaybe (drop 1 ns) else Nothing
  , impHiding = ctx "hiding"
  , impList = entities <$> listToMaybe [c | c <- childNodes n, nodeKind c == KEntityList]
  }
  where
    toks = childTokens n
    ns = names n
    ctx s = any (\t -> tokKind t == TkVarId && tokText t == s) toks

-- | @import M as N@ without @qualified@ and without a list: the alias alone
-- makes the import a qualified one.
importAliasQualifies :: Node -> Bool
importAliasQualifies n = ctx "as" && not (ctx "qualified" || ctx "hiding")
    && null [c | c <- childNodes n, nodeKind c == KEntityList]
  where ctx s = any (\t -> tokKind t == TkVarId && tokText t == s) (childTokens n)

-- ---------------------------------------------------------------------------
-- Declarations

data Decl
  = DSig Node [Name] Type
  | DLet Node Pat (Maybe Type) Rhs
  | DFn Node FnDecl
  | DFixity Node Token (Maybe Token) [Token]   -- ^ keyword, precedence, operators
  | DPragma Node Token
  | DRaw Node Token
  | DCpp Node Token                            -- ^ a preprocessor directive line
  | DSplice Node Expr                          -- ^ a declaration splice or a quasi-quote
  | DImplicit Node Token Expr                  -- ^ @let ?x = e@
  | DData Node DataDecl
  | DNewtype Node DataDecl
  | DTypeAlias Node Type Type                  -- ^ head, right-hand side
  | DKindSig Node Type Type                    -- ^ @type T : kind@: the type constructor, its kind
  | DTypeFamily Node FamilyDecl
  | DDataFamily Node Type (Maybe Type)         -- ^ head, kind
  | DTypeInstance Node TyEqn                   -- ^ a type instance, an associated type default, or an equation of a closed family
  | DDataInstance Node Bool DataDecl           -- ^ True for @newtype@
  | DRole Node Type [Token]                    -- ^ type constructor, roles (@nominal@, ..., @_@)
  | DDeriving Node StandaloneDeriving
  | DPatSyn Node PatSyn
  | DPatSynSig Node [Name] Type
  | DForeign Node ForeignDecl
  | DDefault Node [Type]
  | DDefaultSig Node [Name] Type               -- ^ @default name : type@ in a class body
  | DClass Node ClassDecl
  | DInstance Node InstDecl
  | DError Node
  deriving Show

data FnDecl = FnDecl
  { fnName        :: Maybe Name
  , fnGenerics    :: Maybe [TvBind]   -- ^ @\<a, b: k>@; 'Nothing' if not written
  , fnParams      :: [Param]
  , fnReturn      :: Maybe Type
  , fnConstraints :: [Type]           -- ^ the @where C1, C2@ clause
  , fnRhs         :: Rhs
  } deriving Show

data Param = Param
  { paramNode :: Node
  , paramPat  :: Pat
  , paramType :: Maybe Type
  } deriving Show

data TvBind = TvBind
  { tvbNode :: Node
  , tvbName :: Maybe Name
  , tvbKind :: Maybe Type
  } deriving Show

data Rhs = Rhs
  { rhsBody  :: RhsBody
  , rhsWhere :: Maybe [Decl]
  } deriving Show

data RhsBody
  = RhsExpr Expr        -- ^ @= e@
  | RhsGuards [Guard]   -- ^ @| quals = e@ ...
  | RhsBlock Expr       -- ^ a block body @{ ... }@ ('EBlock')
  | RhsMissing
  deriving Show

-- | @| quals = e@ or @| quals -> e@.
data Guard = Guard
  { guardNode  :: Node
  , guardQuals :: [Qual]
  , guardExpr  :: Expr
  } deriving Show

data Qual
  = QBind Node Pat (Maybe Type) Expr   -- ^ @let p <- e@
  | QLet Node Pat (Maybe Type) Expr    -- ^ @let p = e@
  | QExpr Expr
  deriving Show

data DataDecl = DataDecl
  { dataHead     :: Type
  , dataKind     :: Maybe Type       -- ^ @data T : kind@
  , dataBody     :: DataBody
  , dataDeriving :: [Deriving]
  } deriving Show

data DataBody
  = DataEmpty
  | DataConstrs [Constr]
  | DataShorthand Node [FieldDecl]   -- ^ @data T { fields }@
  | DataGadt Node [GadtCon]          -- ^ @data T where { Con : type }@
  deriving Show

-- | One signature of a GADT-style declaration; it may name several
-- constructors.
data GadtCon = GadtCon
  { gcNode    :: Node
  , gcNames   :: [Name]
  , gcForall  :: [TvBinder]
  , gcContext :: Maybe Type
  , gcBody    :: GadtBody
  } deriving Show

data GadtBody
  = GadtPrefix [Field] Type          -- ^ @a -> !b -> T@: the fields and the result
  | GadtRecord [FieldDecl] Type      -- ^ @{ x: a } -> T@
  deriving Show

data Constr = Constr
  { conNode    :: Node
  , conForall  :: [TvBinder]
  , conContext :: Maybe Type
  , conBody    :: ConBody
  } deriving Show

data ConBody
  = ConPrefix Name [Field]
  | ConRecord Name [FieldDecl]
  | ConInfix Field [Token] Field
  | ConError
  deriving Show

data Field = Field
  { fieldPragma     :: Maybe Token
  , fieldStrictness :: Maybe Token   -- ^ @!@ or @~@
  , fieldType       :: Type
  } deriving Show

data FieldDecl = FieldDecl
  { fdNode  :: Node
  , fdNames :: [Name]
  , fdField :: Field
  } deriving Show

data Deriving = Deriving
  { derNode     :: Node
  , derStrategy :: Maybe Token
  , derClasses  :: [Type]
  , derVia      :: Maybe Type
  } deriving Show

-- | A type family: open, closed (with equations) or associated.
data FamilyDecl = FamilyDecl
  { famHead        :: Type
  , famKind        :: Maybe Type
  , famInjectivity :: Maybe Injectivity
  , famEquations   :: Maybe [TyEqn]    -- ^ 'Just' for a closed family
  } deriving Show

-- | @= r | r -> a@
data Injectivity = Injectivity
  { injNode   :: Node
  , injResult :: Maybe TvBinder
  , injDep    :: Maybe FunDep
  } deriving Show

-- | @a b -> c@
data FunDep = FunDep
  { fdepNode :: Node
  , fdepFrom :: [Name]
  , fdepTo   :: [Name]
  } deriving Show

-- | @[forall binders .] lhs = rhs@
data TyEqn = TyEqn
  { eqnForall :: [TvBinder]
  , eqnLhs    :: Type
  , eqnRhs    :: Type
  } deriving Show

data ClassDecl = ClassDecl
  { classContext :: Maybe Type
  , classHead    :: Type
  , classFunDeps :: [FunDep]
  , classBody    :: Maybe [Decl]
  } deriving Show

data InstDecl = InstDecl
  { instPragma  :: Maybe Token
  , instForall  :: [TvBinder]
  , instContext :: Maybe Type
  , instHead    :: Type
  , instBody    :: Maybe [Decl]
  } deriving Show

-- | @instance deriving [strategy | via T] [ctx =>] head@
data StandaloneDeriving = StandaloneDeriving
  { sdStrategy :: Maybe Token   -- ^ @stock@, @anyclass@ or @newtype@
  , sdVia      :: Maybe Type
  , sdPragma   :: Maybe Token
  , sdForall   :: [TvBinder]
  , sdContext  :: Maybe Type
  , sdHead     :: Type
  } deriving Show

data PatSyn = PatSyn
  { psName :: Maybe Name
  , psArgs :: PatSynArgs
  , psDir  :: PatSynDir
  , psPat  :: Pat
  } deriving Show

data PatSynArgs
  = PatSynPrefix [Name]    -- ^ @P(x, y)@; empty for a pattern synonym without parameters
  | PatSynRecord [Name]    -- ^ @P { x, y }@
  deriving Show

data PatSynDir
  = PatSynBidirectional          -- ^ @pattern P(x) = pat@
  | PatSynUnidirectional         -- ^ @pattern P(x) <- pat@
  | PatSynExplicit [Decl]        -- ^ @pattern P(x) <- pat where { fn P(x) = e }@
  deriving Show

data ForeignDecl = ForeignDecl
  { forExport :: Bool
  , forSpec   :: [Token]     -- ^ calling convention, safety, entity string: as written
  , forName   :: Maybe Name
  , forType   :: Type
  } deriving Show

declNode :: Decl -> Node
declNode d = case d of
  DSig n _ _ -> n; DLet n _ _ _ -> n; DFn n _ -> n; DFixity n _ _ _ -> n; DPragma n _ -> n; DRaw n _ -> n
  DCpp n _ -> n; DSplice n _ -> n; DImplicit n _ _ -> n
  DData n _ -> n; DNewtype n _ -> n; DTypeAlias n _ _ -> n; DClass n _ -> n; DInstance n _ -> n
  DKindSig n _ _ -> n; DTypeFamily n _ -> n; DDataFamily n _ _ -> n; DTypeInstance n _ -> n
  DDataInstance n _ _ -> n; DRole n _ _ -> n; DDeriving n _ -> n; DPatSyn n _ -> n; DPatSynSig n _ _ -> n
  DForeign n _ -> n; DDefault n _ -> n; DDefaultSig n _ _ -> n; DError n -> n

kindsOf :: (NodeKind -> Bool) -> Node -> [Node]
kindsOf p n = [c | c <- childNodes n, p (nodeKind c)]

firstKind :: NodeKind -> Node -> Maybe Node
firstKind k = listToMaybe . kindsOf (== k)

exprs :: Node -> [Expr]
exprs = map exprView . kindsOf isExprKind

types :: Node -> [Type]
types = map typeView . kindsOf isTypeKind

pats :: Node -> [Pat]
pats = map patView . kindsOf isPatKind

firstType :: Node -> Type
firstType n = case types n of (t : _) -> t; [] -> TMissing

firstPat :: Node -> Pat
firstPat n = case pats n of (p : _) -> p; [] -> PMissing

firstExpr :: Node -> Expr
firstExpr n = case exprs n of (e : _) -> e; [] -> EMissing

typeAnn :: Node -> Maybe Type
typeAnn n = firstType <$> firstKind KTypeAnn n

declsOf :: Node -> [Decl]
declsOf body = map declView (kindsOf isDeclKind body)

whereOf :: Node -> Maybe [Decl]
whereOf n = do
  w <- firstKind KWhereClause n
  pure (maybe [] declsOf (firstKind KDeclBody w))

rhsView :: Node -> Rhs
rhsView n = Rhs body (whereOf n)
  where
    body
      | Just e <- firstKind KEqRhs n = RhsExpr (firstExpr e)
      | gs@(_ : _) <- kindsOf (== KGuardRhs) n = RhsGuards (map guardView gs)
      | Just b <- listToMaybe (kindsOf (`elem` [KEBlock, KERecordUpdate]) n) = RhsBlock (exprView b)
      | otherwise = RhsMissing

-- Qualifiers before the @=@ \/ @->@ token, the expression after it.
guardView :: Node -> Guard
guardView g = Guard g (map qualView [c | CNode c <- before, isQualKind (nodeKind c)])
                      (case [exprView c | CNode c <- after, isExprKind (nodeKind c)] of (e : _) -> e; [] -> EMissing)
  where
    isArrow c = case c of
      CTok t -> tokIsSym "=" t || tokIsSym "->" t
      _ -> False
    (before, after) = break isArrow (nodeChildren g)

isQualKind :: NodeKind -> Bool
isQualKind k = k `elem` [KQBind, KQLet] || isExprKind k

qualView :: Node -> Qual
qualView q = case nodeKind q of
  KQBind -> QBind q (firstPat q) (typeAnn q) (lastExpr q)
  KQLet -> QLet q (firstPat q) (typeAnn q) (lastExpr q)
  _ -> QExpr (exprView q)
  where lastExpr n = case reverse (exprs n) of (e : _) -> e; [] -> EMissing

declView :: Node -> Decl
declView n = case nodeKind n of
  KDSig -> DSig n (names n) (firstType n)
  KDLet -> DLet n (firstPat n) (typeAnn n) (rhsView n)
  KDFn -> DFn n FnDecl
    { fnName = listToMaybe (names n)
    , fnGenerics = map tvBind . kindsOf (== KTvBind) <$> firstKind KGenerics n
    , fnParams = maybe [] (map paramView . kindsOf (== KParam)) (firstKind KParamList n)
    , fnReturn = typeAnn n
    , fnConstraints = maybe [] types (firstKind KWhereConstraints n)
    , fnRhs = rhsView n
    }
  KDFixity -> case childTokens n of
    (kw : rest) -> DFixity n kw (listToMaybe [t | t <- rest, tokKind t == TkInteger])
                     [t | t <- rest, tokKind t `notElem` [TkInteger, TkComma]]
    [] -> DError n
  KDPragma -> maybe (DError n) (DPragma n) (listToMaybe (childTokens n))
  KDRaw -> maybe (DError n) (DRaw n) (listToMaybe (childTokens n))
  KDCpp -> maybe (DError n) (DCpp n) (listToMaybe (childTokens n))
  KDSplice -> DSplice n (firstExpr n)
  KDImplicit -> case [t | t <- childTokens n, tokKind t == TkImplicitParam] of
    (t : _) -> DImplicit n t (firstExpr n)
    [] -> DError n
  KDData -> DData n (dataView n)
  KDNewtype -> DNewtype n (dataView n)
  KDTypeAlias -> case types n of
    [h, r] -> DTypeAlias n h r
    [h] -> DTypeAlias n h TMissing
    _ -> DError n
  KDKindSig -> case types n of
    (h : k : _) -> DKindSig n h k
    [h] -> DKindSig n h TMissing
    [] -> DError n
  KDTypeFamily -> DTypeFamily n FamilyDecl
    { famHead = firstType n
    , famKind = typeAnn n
    , famInjectivity = injectivity <$> firstKind KInjectivity n
    , famEquations = map tyEqn . kindsOf (== KDTypeInstance) <$> firstKind KDeclBody n
    }
  KDDataFamily -> DDataFamily n (firstType n) (typeAnn n)
  KDTypeInstance -> DTypeInstance n (tyEqn n)
  KDDataInstance -> DDataInstance n (any (tokIsKw "newtype") (take 1 (childTokens n))) (dataView n)
  KDRole -> DRole n (firstType n) [t | t <- drop 2 (childTokens n)]
  KDDeriving ->
    let (via, hd) = instParts n
        toks = childTokens n
    in DDeriving n StandaloneDeriving
         { sdStrategy = listToMaybe [t | t <- drop 2 toks, tokText t `elem` ["stock", "anyclass", "newtype"]]
         , sdVia = via
         , sdPragma = listToMaybe [t | t <- toks, tokKind t == TkPragma]
         , sdForall = instBinders n
         , sdContext = contextOf n
         , sdHead = hd
         }
  KDPatSyn ->
    let args = firstKind KPatSynArgs n
        record = maybe False (any (tokIs TkOpenBrace) . childTokens) args
        unidirectional = any (tokIsSym "<-") (childTokens n)
    in DPatSyn n PatSyn
         { psName = listToMaybe (names n)
         , psArgs = (if record then PatSynRecord else PatSynPrefix) (maybe [] names args)
         , psDir = case firstKind KDeclBody n of
             Just b -> PatSynExplicit (declsOf b)
             Nothing | unidirectional -> PatSynUnidirectional
                     | otherwise -> PatSynBidirectional
         , psPat = firstPat n
         }
  KDPatSynSig -> DPatSynSig n (names n) (firstType n)
  KDForeign ->
    let toks = childTokens n
    in DForeign n ForeignDecl
         { forExport = any (\t -> tokKind t == TkVarId && tokText t == "export") (take 1 (drop 1 toks))
         , forSpec = [t | t <- drop 2 toks, tokKind t `elem` [TkVarId, TkString]]
         , forName = listToMaybe (names n)
         , forType = firstType n
         }
  KDDefault -> DDefault n (types n)
  KDDefaultSig -> case firstKind KDSig n of
    Just sig -> DDefaultSig n (names sig) (firstType sig)
    Nothing -> DError n
  KDClass -> DClass n ClassDecl
    { classContext = contextOf n
    , classHead = firstType n
    , classFunDeps = maybe [] (map funDep . kindsOf (== KFunDep)) (firstKind KFunDeps n)
    , classBody = declsOf <$> firstKind KDeclBody n
    }
  KDInstance -> DInstance n InstDecl
    { instPragma = listToMaybe [t | t <- childTokens n, tokKind t == TkPragma]
    , instForall = instBinders n
    , instContext = contextOf n
    , instHead = snd (instParts n)
    , instBody = declsOf <$> firstKind KDeclBody n
    }
  _ -> DError n
  where
    tvBind b = TvBind b (listToMaybe (names b)) (listToMaybe (types b))

-- The binders of the optional @forall binders .@ in front of an instance
-- head or a type equation.
instBinders :: Node -> [TvBinder]
instBinders n
  | any (tokIsKw "forall") (childTokens n) = mapMaybe tvBinder [c | CNode c <- takeWhile (not . isDotTok) (nodeChildren n)]
  | otherwise = []

isDotTok :: Child -> Bool
isDotTok c = case c of
  CTok t -> tokKind t == TkReservedOp && tokText t == "."
  _ -> False

-- The type children of an instance-like node after its binders and without
-- its context: the type after @via@, if there is one, and the head.
instParts :: Node -> (Maybe Type, Type)
instParts n =
  let hasForall = any (tokIsKw "forall") (childTokens n)
      hasVia = any (\t -> tokKind t == TkVarId && tokText t == "via") (childTokens n)
      (front, back) = break isDotTok (nodeChildren n)
      viaTypes = [typeView c | hasVia, CNode c <- take 1 [x | x@(CNode k) <- if hasForall then front else nodeChildren n, isTypeKind (nodeKind k)]]
      rest = [typeView c | CNode c <- if hasForall then drop 1 back else nodeChildren n, isTypeKind (nodeKind c)]
      heads = if hasVia && not hasForall then drop 1 rest else rest
  in (listToMaybe viaTypes, case heads of (h : _) -> h; [] -> TMissing)

funDep :: Node -> FunDep
funDep d =
  let (from, to) = break isArrow (nodeChildren d)
      isArrow c = case c of
        CTok t -> tokIsSym "->" t
        _ -> False
      vars cs = mapMaybe nameView [c | CNode c <- cs, nodeKind c == KTVar]
  in FunDep d (vars from) (vars to)

injectivity :: Node -> Injectivity
injectivity i = Injectivity
  { injNode = i
  , injResult = listToMaybe (mapMaybe tvBinder (childNodes i))
  , injDep = funDep <$> firstKind KFunDep i
  }

tyEqn :: Node -> TyEqn
tyEqn e =
  let hasForall = any (tokIsKw "forall") (childTokens e)
      body = [typeView c | CNode c <- if hasForall then drop 1 (dropWhile (not . isDotTok) (nodeChildren e)) else nodeChildren e
                         , isTypeKind (nodeKind c)]
  in case body of
       (l : r : _) -> TyEqn (instBinders e) l r
       [l] -> TyEqn (instBinders e) l TMissing
       [] -> TyEqn (instBinders e) TMissing TMissing

contextOf :: Node -> Maybe Type
contextOf n = firstType <$> firstKind KContext n

paramView :: Node -> Param
paramView p = case nodeKind p of
  KParam -> Param p (firstPat p) (typeAnn p)
  _ -> Param p (patView p) Nothing

dataView :: Node -> DataDecl
dataView n = DataDecl
  { dataHead = firstType n
  , dataKind = typeAnn n
  , dataBody = body
  , dataDeriving = map deriving_ (kindsOf (== KDeriving) n)
  }
  where
    body
      | Just g <- firstKind KGadtBody n = DataGadt g (map gadtConView (kindsOf (== KGadtCon) g))
      | cs@(_ : _) <- kindsOf (== KConstr) n = DataConstrs (map constrView cs)
      | Just fl <- firstKind KFieldDeclList n = DataShorthand fl (map fieldDecl (kindsOf (== KFieldDecl) fl))
      | otherwise = DataEmpty
    deriving_ d =
      let toks = childTokens d
          via = any (\t -> tokKind t == TkVarId && tokText t == "via") toks
          ts = types d
      in Deriving
           { derNode = d
           , derStrategy = listToMaybe [t | t <- drop 1 toks, tokText t `elem` ["stock", "anyclass", "newtype"]]
           , derClasses = if via then take (length ts - 1) ts else ts
           , derVia = if via then listToMaybe (reverse ts) else Nothing
           }

constrView :: Node -> Constr
constrView c = Constr
  { conNode = c
  , conForall = binders [k | CNode k <- takeWhile (not . isDot) (nodeChildren c)]
  , conContext = contextOf c
  , conBody = body
  }
  where
    hasForall = any (tokIsKw "forall") (childTokens c)
    isDot ch = case ch of
      CTok t -> tokKind t == TkReservedOp && tokText t == "."
      _ -> not hasForall
    binders ns = if hasForall then mapMaybe tvBinder ns else []
    afterHead = drop 1 (dropWhile (not . isDot) (nodeChildren c))
    rest = [k | CNode k <- if hasForall then afterHead else nodeChildren c, nodeKind k /= KContext]
    body = case rest of
      (nm : more) | nodeKind nm == KName, Just name <- nameView nm -> case more of
        (fl : _) | nodeKind fl == KFieldDeclList -> ConRecord name (map fieldDecl (kindsOf (== KFieldDecl) fl))
        (fs : _) | nodeKind fs == KConFields -> ConPrefix name (map fieldView (childNodes fs))
        _ -> ConPrefix name []
      [l, r] -> ConInfix (fieldView l) [t | t <- childTokens c, tokKind t `elem` [TkConSym, TkQConSym, TkBacktick]] (fieldView r)
      _ -> ConError

gadtConView :: Node -> GadtCon
gadtConView c = GadtCon
  { gcNode = c
  , gcNames = names c
  , gcForall = instBinders c
  , gcContext = contextOf c
  , gcBody = body
  }
  where
    hasForall = any (tokIsKw "forall") (childTokens c)
    afterColon = drop 1 (dropWhile (not . isColon) (nodeChildren c))
    isColon ch = case ch of
      CTok t -> tokIsSym ":" t
      _ -> False
    sig = [k | CNode k <- if hasForall then drop 1 (dropWhile (not . isDotTok) afterColon) else afterColon, nodeKind k /= KContext]
    body = case sig of
      (fl : rest) | nodeKind fl == KFieldDeclList ->
        GadtRecord (map fieldDecl (kindsOf (== KFieldDecl) fl)) (case rest of (r : _) -> typeView r; [] -> TMissing)
      [] -> GadtPrefix [] TMissing
      _ -> GadtPrefix (map fieldView (init sig)) (typeView (last sig))

fieldView :: Node -> Field
fieldView f = case nodeKind f of
  KStrictField ->
    let toks = childTokens f
    in Field (listToMaybe [t | t <- toks, tokKind t == TkPragma])
             (listToMaybe [t | t <- toks, tokKind t == TkVarSym])
             (firstType f)
  _ -> Field Nothing Nothing (typeView f)

fieldDecl :: Node -> FieldDecl
fieldDecl d = FieldDecl d (names d) $
  case [c | c <- childNodes d, nodeKind c /= KName] of
    (f : _) -> fieldView f
    [] -> Field Nothing Nothing TMissing

-- ---------------------------------------------------------------------------
-- Statements and expressions

data Stmt
  = SBind Node Pat (Maybe Type) Expr   -- ^ @let p [: t] <- e@
  | SDecl Decl                         -- ^ a declaration statement
  | SRec Node [Stmt]                   -- ^ @rec { ... }@
  | SExpr Expr
  deriving Show

data OpItem a
  = Operand a
  | Operator [Token]   -- ^ one operator; two tokens for a promoted type operator (@'@ and the symbol)
  deriving Show

data Arg
  = ArgPlaceholder Node   -- ^ an argument that is exactly @_@
  | ArgExpr Expr
  deriving Show

data FieldBind = FieldBind
  { fbNode  :: Node
  , fbName  :: Maybe Name
  , fbValue :: Maybe Expr   -- ^ 'Nothing' for a pun
  } deriving Show

data Alt = Alt
  { altNode  :: Node
  , altPat   :: Pat
  , altRhs   :: AltRhs
  , altWhere :: Maybe [Decl]
  } deriving Show

data AltRhs
  = AltArrow Expr
  | AltGuards [Guard]
  | AltMissing
  deriving Show

data Clause = Clause
  { clauseNode  :: Node
  , clausePats  :: [Pat]
  , clauseRhs   :: AltRhs
  , clauseWhere :: Maybe [Decl]
  } deriving Show

data Expr
  = EVar Node Token
  | ECon Node Token
  | ELit Node Token
  | EWild Node                              -- ^ @_@ outside an argument list: a typed hole
  | EOpSeq Node [OpItem Expr]               -- ^ flat; fixity is left to GHC
  | ENeg Node Expr
  | ELambda Node [Param] Expr
  | EIf Node Expr Expr Expr
  | EMultiIf Node [Guard]
  | ECall Node Expr [Arg]
  | ETrailing Node Expr Expr                -- ^ callee chain and the trailing block
  | EField Node Expr (Maybe Name)
  | ETypeApp Node Expr Type
  | ERecordCon Node Expr [FieldBind] Bool   -- ^ constructor, fields, trailing @..@
  | ERecordUpdate Node Expr [FieldBind]
  | EBlock Node [Stmt]
  | EMDo Node Token Expr                    -- ^ @mdo@ or @M.do@, and its block
  | EMatch Node Expr [Alt]
  | EMatchLambda Node [Alt]
  | EFnCases Node [Clause]
  | EParen Node Expr
  | ETyped Node Expr Type
  | ETuple Node [Maybe Expr]                -- ^ 'Nothing' components make a tuple section
  | EUnit Node
  | ETupleCon Node Int                      -- ^ arity
  | EOpRef Node Token
  | ERightSection Node Token Expr
  | ELeftSection Node [OpItem Expr]         -- ^ ends with an operator
  | EFieldSelector Node [Name]
  | EList Node [Expr]
  | ERange Node [Expr] (Maybe Expr)         -- ^ one or two elements before @..@, optional upper bound
  | EListComp Node Expr [[Qual]]
  | ERaw Node Token
  | ELabel Node Token                       -- ^ @\#name@
  | EImplicitParam Node Token               -- ^ @?name@
  | EQuasiQuote Node Token
  | ESplice Node Token Expr                 -- ^ the @$@ or @$$@, and the name or the parenthesised expression
  | EQuote Node Token Quote                 -- ^ the opening bracket and the content
  | ENameQuote Node Token [Token]           -- ^ the tick (@'@ or @''@) and the tokens of the name
  | EUnboxed Node [Expr]                    -- ^ the components that are written
  | EPragma Node Token Expr
  | EError Node
  | EMissing
  deriving Show

-- | The content of a quotation bracket.
data Quote
  = QuoteExpr Expr
  | QuoteDecls [Decl]
  | QuoteType Type
  | QuotePat Pat
  deriving Show

exprNode :: Expr -> Maybe Node
exprNode e = case e of
  ELabel n _ -> Just n; EImplicitParam n _ -> Just n; EQuasiQuote n _ -> Just n; ESplice n _ _ -> Just n
  EQuote n _ _ -> Just n; ENameQuote n _ _ -> Just n; EUnboxed n _ -> Just n
  EVar n _ -> Just n; ECon n _ -> Just n; ELit n _ -> Just n; EWild n -> Just n; EOpSeq n _ -> Just n
  ENeg n _ -> Just n; ELambda n _ _ -> Just n; EIf n _ _ _ -> Just n; EMultiIf n _ -> Just n
  ECall n _ _ -> Just n; ETrailing n _ _ -> Just n; EField n _ _ -> Just n; ETypeApp n _ _ -> Just n
  ERecordCon n _ _ _ -> Just n; ERecordUpdate n _ _ -> Just n; EBlock n _ -> Just n; EMDo n _ _ -> Just n
  EMatch n _ _ -> Just n; EMatchLambda n _ -> Just n; EFnCases n _ -> Just n; EParen n _ -> Just n
  ETyped n _ _ -> Just n; ETuple n _ -> Just n; EUnit n -> Just n; ETupleCon n _ -> Just n; EOpRef n _ -> Just n
  ERightSection n _ _ -> Just n; ELeftSection n _ -> Just n; EFieldSelector n _ -> Just n; EList n _ -> Just n
  ERange n _ _ -> Just n; EListComp n _ _ -> Just n; ERaw n _ -> Just n; EPragma n _ _ -> Just n
  EError n -> Just n; EMissing -> Nothing

-- Alternating operands (nodes) and operators (tokens).
opItems :: (Node -> a) -> Node -> [OpItem a]
opItems view n = go (nodeChildren n)
  where
    go [] = []
    go (CNode c : r) = Operand (view c) : go r
    go cs@(CTok _ : _) =
      let (ts, r) = span isTok cs
          ops = [t | CTok t <- ts, tokKind t `notElem` [TkOpenParen, TkCloseParen]]
      in [Operator ops | not (null ops)] ++ go r
    isTok c = case c of CTok _ -> True; _ -> False

stmtView :: Node -> Stmt
stmtView s = case nodeKind s of
  KSBind -> SBind s (firstPat s) (typeAnn s) (case reverse (exprs s) of (e : _) -> e; [] -> EMissing)
  KSRec -> SRec s (stmts s)
  k | k /= KError, isDeclKind k -> SDecl (declView s)
    | otherwise -> SExpr (exprView s)

stmts :: Node -> [Stmt]
stmts n = map stmtView (kindsOf (\k -> k `elem` [KSBind, KSRec] || isDeclKind k || isExprKind k) n)

fieldBinds :: Node -> [FieldBind]
fieldBinds n = [FieldBind f (listToMaybe (names f)) (listToMaybe (exprs f)) | f <- kindsOf (== KFieldBind) n]

altRhsOf :: Node -> AltRhs
altRhsOf a
  | Just r <- firstKind KArrowRhs a = AltArrow (firstExpr r)
  | gs@(_ : _) <- kindsOf (== KGuardAlt) a = AltGuards (map guardView gs)
  | otherwise = AltMissing

alts :: Node -> [Alt]
alts n = [Alt a (firstPat a) (altRhsOf a) (whereOf a) | a <- kindsOf (== KAlt) n]

-- Components of a tuple: the expressions between the commas, 'Nothing' where omitted.
tupleParts :: Node -> [Maybe Expr]
tupleParts n = go Nothing [c | c <- nodeChildren n, not (isParen c)]
  where
    isParen c = case c of
      CTok t -> tokKind t `elem` [TkOpenParen, TkCloseParen]
      _ -> False
    go acc [] = [acc]
    go acc (CTok t : r) | tokKind t == TkComma = acc : go Nothing r
    go _ (CNode c : r) = go (Just (exprView c)) r
    go acc (_ : r) = go acc r

exprView :: Node -> Expr
exprView n = case nodeKind n of
  KEVar -> leaf EVar
  KECon -> leaf ECon
  KELit -> leaf ELit
  KEWild -> EWild n
  KEOpSeq -> EOpSeq n (opItems exprView n)
  KENeg -> ENeg n (firstExpr n)
  KELambda ->
    let params = case childNodes n of
          (p : _) | nodeKind p == KParamList -> map paramView (kindsOf (== KParam) p)
                  | isPatKind (nodeKind p), nodeKind p /= KError -> [paramView p]
          _ -> []
        body = case reverse (kindsOf (\k -> isExprKind k && k /= KError) n) of
          (b : _) -> exprView b
          [] -> EMissing
    in ELambda n params body
  KEIf -> case exprs n of
    [c, a, b] -> EIf n c a b
    [c, a] -> EIf n c a EMissing
    [c] -> EIf n c EMissing EMissing
    _ -> EIf n EMissing EMissing EMissing
  KEMultiIf -> EMultiIf n (map guardView (kindsOf (== KGuardAlt) n))
  KECall -> ECall n (firstExpr n) (maybe [] args (firstKind KArgList n))
  KETrailing -> case exprs n of
    (f : b : _) -> ETrailing n f b
    _ -> ETrailing n (firstExpr n) EMissing
  KEField -> EField n (firstExpr n) (listToMaybe (names n))
  KETypeApp -> ETypeApp n (firstExpr n) (case reverse (types n) of (t : _) -> t; [] -> TMissing)
  KERecordCon -> ERecordCon n (firstExpr n) (fieldBinds n) (any (tokIsSym "..") (childTokens n))
  KERecordUpdate -> ERecordUpdate n (firstExpr n) (fieldBinds n)
  KEBlock -> EBlock n (stmts n)
  KEMDo -> case childTokens n of
    (kw : _) -> EMDo n kw (firstExpr n)
    [] -> EError n
  KEMatch -> EMatch n (firstExpr n) (alts n)
  KEMatchLambda -> EMatchLambda n (alts n)
  KEFnCases -> EFnCases n
    [ Clause c (maybe [] pats (firstKind KPatList c)) (altRhsOf c) (whereOf c) | c <- kindsOf (== KClause) n ]
  KEParen -> EParen n (firstExpr n)
  KETyped -> ETyped n (firstExpr n) (case reverse (types n) of (t : _) -> t; [] -> TMissing)
  KETuple -> ETuple n (tupleParts n)
  KEUnit -> EUnit n
  KETupleCon -> ETupleCon n (length [() | t <- childTokens n, tokKind t == TkComma] + 1)
  KEOpRef -> case [t | t <- childTokens n, tokKind t `notElem` [TkOpenParen, TkCloseParen]] of
    (t : _) -> EOpRef n t
    [] -> EError n
  KERightSection -> case [t | t <- childTokens n, tokKind t `notElem` [TkOpenParen, TkCloseParen]] of
    (t : _) -> ERightSection n t (firstExpr n)
    [] -> EError n
  KELeftSection -> ELeftSection n (opItems exprView n)
  KEFieldSelector -> EFieldSelector n (names n)
  KEList -> EList n (exprs n)
  KERange ->
    let (before, after) = break isDotToks (nodeChildren n)
        isDotToks c = case c of CTok t -> tokIsSym ".." t; _ -> False
        es cs = [exprView c | CNode c <- cs, isExprKind (nodeKind c)]
    in ERange n (es before) (listToMaybe (es after))
  KEListComp -> EListComp n (firstExpr n)
    [ map qualView (kindsOf isQualKind q) | q <- kindsOf (== KQuals) n ]
  KERaw -> leaf ERaw
  KELabel -> leaf ELabel
  KEImplicitParam -> leaf EImplicitParam
  KEQuasiQuote -> leaf EQuasiQuote
  KESplice -> leaf (\m t -> ESplice m t (firstExpr m))
  KEQuote -> leaf $ \m t -> EQuote m t $ case tokText t of
    "[d|" -> QuoteDecls (map declView (kindsOf (\k -> isDeclKind k && k /= KError) m))
    "[t|" -> QuoteType (firstType m)
    "[p|" -> QuotePat (firstPat m)
    _ -> QuoteExpr (firstExpr m)
  KENameQuote -> leaf (\m t -> ENameQuote m t (concatMap nodeTokens (childNodes m)))
  KEUnboxed -> EUnboxed n (exprs n)
  KEPragma -> case childTokens n of
    (p : _) -> EPragma n p (firstExpr n)
    [] -> EError n
  _ -> EError n
  where
    leaf con = maybe (EError n) (con n) (listToMaybe (childTokens n))
    args l = [ if nodeKind a == KEWild then ArgPlaceholder a else ArgExpr (exprView a) | a <- kindsOf isExprKind l ]

-- ---------------------------------------------------------------------------
-- Patterns

data FieldPat = FieldPat
  { fpNode :: Node
  , fpName :: Maybe Name
  , fpPat  :: Maybe Pat   -- ^ 'Nothing' for a pun
  } deriving Show

data Pat
  = PVar Node Name
  | PCon Node Token
  | PLit Node Token
  | PWild Node
  | PInfix Node [OpItem Pat]
  | PNeg Node Token                       -- ^ the numeric literal being negated
  | PConApp Node Token [Type] [Pat]       -- ^ constructor, type applications, arguments
  | PRecord Node Token [FieldPat] Bool    -- ^ trailing @..@
  | PAs Node Name Pat
  | PBang Node Pat
  | PLazy Node Pat
  | PTypeAbs Node Type
  | PParen Node Pat
  | PTuple Node [Pat]
  | PUnit Node
  | PSig Node Pat Type
  | PView Node Expr Pat
  | PList Node [Pat]
  | PRaw Node Token
  | PQuasiQuote Node Token
  | PSplice Node Token Expr
  | PUnboxed Node [Pat]
  | PError Node
  | PMissing
  deriving Show

patNode :: Pat -> Maybe Node
patNode p = case p of
  PQuasiQuote n _ -> Just n; PSplice n _ _ -> Just n; PUnboxed n _ -> Just n
  PVar n _ -> Just n; PCon n _ -> Just n; PLit n _ -> Just n; PWild n -> Just n; PInfix n _ -> Just n
  PNeg n _ -> Just n; PConApp n _ _ _ -> Just n; PRecord n _ _ _ -> Just n; PAs n _ _ -> Just n
  PBang n _ -> Just n; PLazy n _ -> Just n; PTypeAbs n _ -> Just n; PParen n _ -> Just n; PTuple n _ -> Just n
  PUnit n -> Just n; PSig n _ _ -> Just n; PView n _ _ -> Just n; PList n _ -> Just n; PRaw n _ -> Just n
  PError n -> Just n; PMissing -> Nothing

patView :: Node -> Pat
patView n = case nodeKind n of
  KPVar -> maybe (PError n) (PVar n) (nameView n)
  KPCon -> leaf PCon
  KPLit -> leaf PLit
  KPWild -> PWild n
  KPInfix -> PInfix n (opItems patView n)
  KPNeg -> case concatMap childTokens (kindsOf (== KPLit) n) of
    (t : _) -> PNeg n t
    [] -> PError n
  KPConApp -> withCon $ \c -> PConApp n c (types n) (maybe [] pats (firstKind KPatList n))
  KPRecord -> withCon $ \c -> PRecord n c
    [ FieldPat f (listToMaybe (names f)) (listToMaybe (pats f)) | f <- kindsOf (== KFieldPat) n ]
    (any (tokIsSym "..") (childTokens n))
  KPAs -> case childNodes n of
    (v : p : _) | Just nm <- nameView v -> PAs n nm (patView p)
    _ -> PError n
  KPBang -> PBang n (firstPat n)
  KPLazy -> PLazy n (firstPat n)
  KPTypeAbs -> PTypeAbs n (firstType n)
  KPParen -> PParen n (firstPat n)
  KPTuple -> PTuple n (pats n)
  KPUnit -> PUnit n
  KPSig -> case childNodes n of
    (p : t : _) -> PSig n (patView p) (typeView t)
    _ -> PSig n (firstPat n) TMissing
  KPView -> case childNodes n of
    (e : p : _) -> PView n (exprView e) (patView p)
    (e : _) -> PView n (exprView e) PMissing
    [] -> PError n
  KPList -> PList n (pats n)
  KPRaw -> leaf PRaw
  KPQuasiQuote -> leaf PQuasiQuote
  KPSplice -> leaf (\m t -> PSplice m t (case kindsOf isExprKind m of (e : _) -> exprView e; [] -> EMissing))
  KPUnboxed -> PUnboxed n (pats n)
  _ -> PError n
  where
    leaf con = maybe (PError n) (con n) (listToMaybe (childTokens n))
    withCon k = case concatMap childTokens (kindsOf (== KPCon) n) of
      (c : _) -> k c
      [] -> PError n

-- ---------------------------------------------------------------------------
-- Types

data TypeArg = TypeArg
  { taType :: Type
  , taKind :: Maybe Type   -- ^ @a : kind@ as written in a declaration head or argument
  } deriving Show

-- | A binder of a @forall@.
data TvBinder = TvBinder
  { tvName     :: Name
  , tvKind     :: Maybe Type
  , tvInferred :: Bool      -- ^ @{a}@
  } deriving Show

data Type
  = TCon Node Token
  | TVar Node Name
  | TLit Node Token
  | TWild Node
  | TForall Node [TvBinder] Bool Type   -- ^ True for the visible form @forall a -> t@
  | TQual Node Type Type                -- ^ @ctx => t@
  | TFun Node Type Type
  | TLinearFun Node Type Type Type      -- ^ @a %m -> b@: argument, multiplicity, result
  | TInfix Node [OpItem Type]
  | TApp Node Type [TypeArg]
  | TKindApp Node Type Type             -- ^ @T\@k@
  | TParen Node Type
  | TTuple Node [Type]
  | TUnit Node
  | TList Node [Type]                   -- ^ @[]@, @[a]@, or a promoted list's elements
  | TKindSig Node Type Type             -- ^ @(t : k)@
  | TOpRef Node [Token]                 -- ^ @(op)@, @(->)@
  | TTupleCon Node Int
  | TPromoted Node Type                 -- ^ @'T@, @'[..]@, @'(..)@
  | TRaw Node Token
  | TImplicit Node Token Type           -- ^ @(?x : t)@
  | TQuasiQuote Node Token
  | TSplice Node Token Expr
  | TUnboxed Node [Type]                -- ^ the components of a tuple, or the alternatives of a sum
  | TError Node
  | TMissing
  deriving Show

typeNode :: Type -> Maybe Node
typeNode t = case t of
  TLinearFun n _ _ _ -> Just n; TImplicit n _ _ -> Just n; TQuasiQuote n _ -> Just n; TSplice n _ _ -> Just n
  TUnboxed n _ -> Just n
  TCon n _ -> Just n; TVar n _ -> Just n; TLit n _ -> Just n; TWild n -> Just n; TForall n _ _ _ -> Just n
  TQual n _ _ -> Just n; TFun n _ _ -> Just n; TInfix n _ -> Just n; TApp n _ _ -> Just n; TKindApp n _ _ -> Just n
  TParen n _ -> Just n; TTuple n _ -> Just n; TUnit n -> Just n; TList n _ -> Just n; TKindSig n _ _ -> Just n
  TOpRef n _ -> Just n; TTupleCon n _ -> Just n; TPromoted n _ -> Just n; TRaw n _ -> Just n
  TError n -> Just n; TMissing -> Nothing

tvBinder :: Node -> Maybe TvBinder
tvBinder b = case nodeKind b of
  KTVar -> (\nm -> TvBinder nm Nothing False) <$> nameView b
  KTvBinder -> do
    v <- firstKind KTVar b
    nm <- nameView v
    pure (TvBinder nm (listToMaybe (drop 1 (types b))) (any (tokIs TkOpenBrace) (childTokens b)))
  _ -> Nothing

typeView :: Node -> Type
typeView n = case nodeKind n of
  KTCon -> leaf TCon
  KTVar -> maybe (TError n) (TVar n) (nameView n)
  KTLit -> leaf TLit
  KTWild -> TWild n
  KTForall ->
    let (before, after) = break isEnd (nodeChildren n)
        isEnd c = case c of
          CTok t -> tokKind t == TkReservedOp && tokText t `elem` [".", "->"]
          _ -> False
        visible = case after of
          (CTok t : _) -> tokText t == "->"
          _ -> False
        body = case [typeView c | CNode c <- after, isTypeKind (nodeKind c)] of (t : _) -> t; [] -> TMissing
    in TForall n (mapMaybe tvBinder [c | CNode c <- before]) visible body
  KTQual -> two TQual
  KTFun -> case firstKind KTMult n of
    Just m -> two (\f a b -> TLinearFun f a (firstType m) b)
    Nothing -> two TFun
  KTInfix -> TInfix n (opItems typeView n)
  KTApp -> TApp n (firstType n) (maybe [] (map arg . childNodes) (firstKind KTypeArgs n))
  KTKindApp -> two TKindApp
  KTParen -> TParen n (firstType n)
  KTTuple -> TTuple n (types n)
  KTUnit -> TUnit n
  KTList -> TList n (types n)
  KTKindSig -> two TKindSig
  KTOpRef -> TOpRef n [t | t <- childTokens n, tokKind t `notElem` [TkOpenParen, TkCloseParen]]
  KTTupleCon -> TTupleCon n (length [() | t <- childTokens n, tokKind t == TkComma] + 1)
  KTPromoted -> TPromoted n (firstType n)
  KTRaw -> leaf TRaw
  KTImplicit -> case [t | t <- childTokens n, tokKind t == TkImplicitParam] of
    (t : _) -> TImplicit n t (firstType n)
    [] -> TError n
  KTQuasiQuote -> leaf TQuasiQuote
  KTSplice -> leaf (\m t -> TSplice m t (case kindsOf isExprKind m of (e : _) -> exprView e; [] -> EMissing))
  KTUnboxed -> TUnboxed n (types n)
  _ -> TError n
  where
    leaf con = maybe (TError n) (con n) (listToMaybe (childTokens n))
    two con = case types n of
      (a : b : _) -> con n a b
      [a] -> con n a TMissing
      [] -> con n TMissing TMissing
    arg a = case nodeKind a of
      KTypeArg -> case types a of
        (t : k : _) -> TypeArg t (Just k)
        ts -> TypeArg (case ts of (t : _) -> t; [] -> TMissing) Nothing
      _ -> TypeArg (typeView a) Nothing
