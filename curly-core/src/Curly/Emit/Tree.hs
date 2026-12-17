-- |
-- Module      : Curly.Emit.Tree
-- Description : The tree walk: declarations, expressions and patterns
--
-- The translation, construct by construct (docs/language.md).  The walk goes
-- over the lossless tree ("Curly.Cst") and writes Haskell with explicit
-- braces.  Tokens may be written in any order and more than once; every one
-- has to be written or dropped.  Lines, columns and blanks are the business
-- of the layout pass ("Curly.Emit.Layout").
--
-- Conventions used throughout:
--
-- * A function named after a construct takes the node of that construct.
-- * \"Atomic\" means Haskell's @aexp@ \/ @apat@ \/ @atype@: something that
--   can stand as an argument without parentheses.
-- * The @{@ after a layout keyword is written as text together with the
--   keyword: GHC opens an implicit block if anything stands between the two,
--   a position pragma included.
module Curly.Emit.Tree
  ( emitModuleTree
  , emitExpr
  ) where

import Control.Monad (forM_, unless, when)
import Data.Maybe (listToMaybe, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Emit.Monad
import Curly.Emit.Piece
import Curly.Emit.Type
import Curly.Parser (declName, isVarPat, modifiers, patBinders)
import Curly.Token

-- ---------------------------------------------------------------------------
-- Small helpers

firstKind :: [NodeKind] -> Node -> Maybe Node
firstKind ks n = listToMaybe [c | c <- childNodes n, nodeKind c `elem` ks]

kindsOf :: [NodeKind] -> Node -> [Node]
kindsOf ks n = [c | c <- childNodes n, nodeKind c `elem` ks]

dropTokens :: Node -> E ()
dropTokens = mapM_ dropTok . childTokens

-- Run with more type variables in scope.
withTyVars :: [Text] -> E a -> E a
withTyVars vs = local (\env -> env { envTyVars = S.union (S.fromList vs) (envTyVars env) })

-- The type variables of some types that are not in scope.
newTyVars :: [Node] -> E [Text]
newTyVars ts = do
  bound <- asks envTyVars
  pure [v | v <- freeTyVars ts, not (S.member v bound)]

-- The type of a `: type` node.
annType :: Node -> Maybe Node
annType = listToMaybe . filter (isTypeKind . nodeKind) . childNodes

-- ---------------------------------------------------------------------------
-- Module

-- | The whole file.  @keepPragma@ filters the file header pragmas: the
-- preprocessor entry point removes the @-F -pgmF@ options there.
emitModuleTree :: Bool -> (Token -> Maybe Text) -> Node -> E ()
emitModuleTree overloadedStrings filePragma root = do
  mapM_ (mapM_ pragma . childTokens) (kindsOf [KFilePragma] root)
  moduleHead root
  trail "{"
  mapM_ dropTok [t | t <- childTokens root, tokKind t /= TkEOF]
  let items = [k | k <- childNodes root, nodeKind k `notElem` [KFilePragma, KModuleHeader, KExportList]]
      (imports, decls) = span ((== KImport) . nodeKind) items
      support = [importText "Data.Text" | overloadedStrings]
      defaults = ["default (Integer, Double, Curly.Text)" | overloadedStrings]
  mapM_ dropNode (kindsOf [KExportList] root)
  semicolons (map trail support ++ map import_ imports ++ map trail defaults ++ map (decl TopLevel) decls)
  forM_ [t | t <- childTokens root, tokKind t == TkEOF] $ \t -> do
    dropTok t
    anchoredAt (tokenPos t) "}"
  where
    importText m = "import qualified " <> m <> " as Curly"
    pragma t = case filePragma t of
      Just text | text == tokText t -> tok t
                | T.null text -> dropTok t
                | otherwise -> tokAs text t
      Nothing -> tok t

-- Separate items by semicolons.
semicolons :: [E ()] -> E ()
semicolons = sepByTrail ";"

-- The module header.  The export list is put together from the declarations
-- marked `export`:
--
-- > export fn f(x: Int): Int = x          M.f
-- > export data T { A, B }                M.T(..)
-- > export import Data.List { sort }      Data.List.sort
--
-- The names carry the name of their module, because a name that is defined
-- here and also comes from the Prelude would be ambiguous.
moduleHead :: Node -> E ()
moduleHead root
  | Just h <- header, exportsAll h = do
      mapM_ dropTok [t | t <- childTokens h, tokText t == "export"]
      name h
      trail "where"
  | Just h <- header = name h >> entries >> trail "where"
  | null exported = pure ()
  | otherwise = trail "module Main" >> entries >> trail "where"
  where
    header = firstKind [KModuleHeader] root
    exportsAll h = any ((== "export") . tokText) (childTokens h)
    name h = mapM_ tok [t | t <- childTokens h, tokText t /= "export"] >> mapM_ emitName (childNodes h)
    ownName = maybe "Main" nameText (header >>= firstKind [KName])
    kids = childNodes root
    exported = concatMap exportEntries kids
    entries = trail ("(" <> T.intercalate ", " (joinTitles (concatMap titled kids ++ map Right mainEntry)) <> ")")
    titled k = map Left (maybe [] titles (firstToken k)) ++ map Right (exportEntries k)
    titles t = mapMaybe sectionTitle (tokLeading t)
    -- a title is written in front of the entry after it
    joinTitles xs = case xs of
      [] -> []
      (Right e : more) -> e : joinTitles more
      (Left t : more) -> case joinTitles more of
        (e : es) -> ("{-" <> t <> " -}" <> e) : es
        [] -> []
    -- GHC wants `main` exported from `Main`
    mainEntry
      | ownName /= "Main" || any (`elem` ["Main.main", "main"]) exported = []
      | any ((== Just "main") . fmap tokText . declName) (kindsOf [KDFn] root)
          || any (any ((== "main") . tokText) . patBinders) [p | l <- kindsOf [KDLet] root, p <- childNodes l, isPatKind (nodeKind p)] = ["Main.main"]
      | otherwise = ["main" | any importsMain (kindsOf [KImport] root)]
    importsMain i = or [nameText e == "main" | l <- kindsOf [KEntityList] i, ent <- childNodes l, e <- take 1 (childNodes ent)]

    exportEntries k
      | nodeKind k == KExportList = map (entity "") (concatMap childNodes (kindsOf [KEntityList] k))
      | (_, True, opaque) <- modifiers k = case nodeKind k of
          KImport -> importEntries k
          KDLet -> [value (tokenText t) | p <- take 1 [p | p <- childNodes k, isPatKind (nodeKind p)], t <- patBinders p]
          KDFn -> [value (tokenText t) | Just t <- [declName k]]
          KDClass -> [typeEntry k <> (if null (concatMap childNodes (kindsOf [KDeclBody] k)) then "" else "(..)")]
          KDData -> [typeEntry k <> (if opaque || not (hasConstructors k) then "" else "(..)")]
          KDNewtype -> [typeEntry k <> (if opaque then "" else "(..)")]
          _ -> [typeEntry k]
      | otherwise = []
    hasConstructors k = not (null (kindsOf [KConstrList, KFieldDeclList, KConFields] k))
    tokenText t = if tokKind t == TkBacktick then backtickBody t else respell t
    isOperator s = maybe False (not . wordChar . snd) (T.unsnoc s)
    wordChar c = c == '_' || c == '\'' || c `notElem` ("!#$%&*+./<=>?@\\^|-~:" :: String)
    qualify m s | isOperator s = "(" <> m <> "." <> s <> ")"
                | otherwise = m <> "." <> s
    value = qualify ownName
    typeEntry k = case declName k of
      Just t | isOperator (tokenText t) -> "type " <> value (tokenText t)
             | otherwise -> value (tokenText t)
      Nothing -> ""

    importEntries k =
      let m = maybe "" nameText (firstKind [KName] k)
          hiding = any ((== "hiding") . tokText) (childTokens k)
      in case firstKind [KEntityList] k of
           Just l | not hiding -> map (entity (m <> ".")) (childNodes l)
           _ -> ["module " <> m]

    -- an entry of a list, with its name qualified by the prefix
    entity prefix e =
      let kw = T.concat [tokText t <> " " | t <- childTokens e, tokKind t == TkKeyword]
          nm n = case nodeKind n of
            KParenOp -> "(" <> prefix <> T.dropEnd 1 (T.drop 1 (nameText n)) <> ")"
            _ -> prefix <> nameText n
          sub s | any (tokIsSym "..") (childTokens s) = "(..)"
                | otherwise = "(" <> T.intercalate ", " (map nameText (childNodes s)) <> ")"
      in kw <> T.concat (map nm (kindsOf [KName, KParenOp] e)) <> T.concat (map sub (kindsOf [KSubList] e))

-- `import M as N` is a qualified import.  With a list, the names of the list
-- come in unqualified as well, which takes two imports in Haskell.
import_ :: Node -> E ()
import_ n = do
  mapM_ dropNode (kindsOf [KModifiers] n)
  mapM_ tok [t | t <- toks, tokKind t == TkKeyword]
  case (kindsOf [KName] n, firstKind [KEntityList] n) of
    ([m, alias], Just l) -> do
      emitName m >> entityList l
      trail ";" >> lead "import qualified"
      emitName m >> asName alias
    ([m, alias], Nothing) -> trail "qualified" >> emitName m >> asName alias
    (ms, l) -> do
      mapM_ emitName ms
      mapM_ tok [t | t <- toks, tokText t == "hiding"]
      mapM_ entityList l
  where
    toks = childTokens n
    asName a = mapM_ tok [t | t <- toks, tokText t == "as"] >> emitName a

entityList :: Node -> E ()
entityList l = do
  dropTokens l
  trail "("
  sepByTrail "," (map entity (childNodes l))
  trail ")"
  where
    entity = copyChildren part
    part p = case nodeKind p of
      KSubList -> copyChildren emitName p
      _ -> emitName p

-- ---------------------------------------------------------------------------
-- Declarations

data Place = TopLevel | ClassBody | InstanceBody | Local
  deriving Eq

decl :: Place -> Node -> E ()
decl place n = do
  mapM_ dropNode (kindsOf [KModifiers] n)
  case nodeKind n of
    KDLet -> letDecl n
    KDFn -> fnDecl place n
    KDData -> dataDecl n
    KDNewtype -> dataDecl n
    KDDataInstance -> dataDecl n
    KDTypeAlias -> plain n
    KDTypeFamily -> do
      mapM_ tok (childTokens n)
      forM_ (childNodes n) $ \c -> case nodeKind c of
        KModifiers -> pure ()
        KTypeAnn -> typeAnn c
        KDeclBody -> whereBody (map (decl Local) (childNodes c)) c
        _ -> emitType TyAny c
    KDTypeInstance -> plain n
    KDDeriving -> standaloneDeriving n
    KDClass -> classLike n
    KDInstance -> classLike n
    KDSplice -> mapM_ expr [c | c <- childNodes n, nodeKind c /= KModifiers]
    -- a fixity declaration: token for token
    _ -> mapM_ tok (childTokens n)
  attributePragmas n
  where
    plain d = mapM_ (\c -> case c of
                        CTok t -> tok t
                        CNode m | nodeKind m == KModifiers -> pure ()
                                | otherwise -> emitType TyAny m) (nodeChildren d)

-- `where { … }` for a body in braces, whose own tokens are dropped.
whereBody :: [E ()] -> Node -> E ()
whereBody items body = do
  trail "where {"
  dropTokens body
  semicolons items
  mapM_ (\t -> anchoredAt (tokenPos t) "}") (take 1 (reverse (childTokens body)))

-- The attributes that become pragmas after the declaration.  Those of
-- classes, instances and fields stand inside the declaration and are
-- written there.
attributePragmas :: Node -> E ()
attributePragmas n = forM_ (attributes n) $ \(name, a) -> case name of
  "inline" -> simple "INLINE"
  "noinline" -> simple "NOINLINE"
  "inlinable" -> simple "INLINABLE"
  "specialize" -> forM_ (argNodes a) $ \ty ->
    trail (";{-# SPECIALIZE " <> target <> " ::") >> emitType TyAny ty >> trail "#-}"
  "deprecated" ->
    trail (";{-# DEPRECATED " <> target <> " [" <> T.intercalate ", " [tokText t | t <- childTokens a, tokKind t == TkString] <> "] #-}")
  "role" ->
    trail ("; type role " <> target <> " " <> T.unwords [tokText t | t <- drop 1 (childTokens a), tokKind t `elem` [TkVarId, TkUnderscore]])
  _ -> pure ()
  where
    simple p = forM_ targets $ \x -> trail (";{-# " <> p <> " " <> x <> " #-}")
    target = T.intercalate ", " targets
    targets = case nodeKind n of
      KDLet -> map spelled (concatMap patBinders (take 1 [p | p <- childNodes n, isPatKind (nodeKind p)]))
      _ -> [spelled t | Just t <- [declName n]]
    spelled t = let s = if tokKind t == TkBacktick then backtickBody t else respell t
                in if isSymbolKind (tokKind t) || T.all (`elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)) s then "(" <> s <> ")" else s
    argNodes a = drop 1 (childNodes a)

-- The attributes in front of a declaration or a field.
attributes :: Node -> [(Text, Node)]
attributes n = [ (nameText nm, a) | m <- kindsOf [KModifiers] n, a <- kindsOf [KAttribute] m, nm <- take 1 (childNodes a) ]

-- Constraints in front of what they constrain: `C =>` or `(C, D) =>`.
context :: [Node] -> E ()
context ws = do
  mapM_ dropTokens ws
  let cs = concatMap childNodes ws
  case cs of
    [] -> pure ()
    [c] -> emitType TyOperand c >> trail "=>"
    _ -> trail "(" >> sepByTrail "," (map (emitType TyAny) cs) >> trail ") =>"

-- Standalone deriving: curly writes `instance deriving`, Haskell `deriving
-- instance`, with the strategy between the two words.
--
-- > instance deriving Eq<Box<a>> where Eq<a>
-- > deriving stock instance Eq a => Eq (Box a)
standaloneDeriving :: Node -> E ()
standaloneDeriving n = do
  let toks = childTokens n
      types = [c | c <- childNodes n, isTypeKind (nodeKind c)]
      strategy = [tokText t | t <- toks, tokText t `elem` ["newtype", "anyclass", "stock"]]
  mapM_ dropTok (drop 1 toks)
  mapM_ (tokAs "deriving") (take 1 toks)
  case types of
    (_ : v : _) -> trail "via" >> emitType TyArg v
    _ -> trail (if null strategy then "stock" else T.unwords strategy)
  trail "instance"
  context (kindsOf [KWhereConstraints] n)
  mapM_ (emitType TyAny) (take 1 types)

-- Classes and instances:
--
-- > class Pretty<a> where Show<a> { … }        class Show a => Pretty a where { … }
-- > @overlapping instance Pretty<[a]> { … }    instance {-# OVERLAPPING #-} Pretty [a] where { … }
classLike :: Node -> E ()
classLike n = do
  let heads = [c | c <- childNodes n, isTypeKind (nodeKind c)]
      inside = if nodeKind n == KDClass then ClassBody else InstanceBody
      overlap = [T.toUpper a | (a, _) <- attributes n, a `elem` ["overlapping", "overlappable", "overlaps"]]
      minimal = [trail ("{-# MINIMAL " <> formula a <> " #-}") | ("minimal", a) <- attributes n]
  mapM_ tok (childTokens n)
  mapM_ (\o -> trail ("{-# " <> o <> " #-}")) overlap
  context (kindsOf [KWhereConstraints] n)
  mapM_ (emitType TyAny) heads
  case firstKind [KDeclBody] n of
    Just b -> withTyVars (freeTyVars heads) (whereBody (minimal ++ map (decl inside) (childNodes b)) b)
    Nothing -> unless (null minimal) (trail "where {" >> semicolons minimal >> trail "}")
  where
    -- the argument of `@minimal`, parentheses included
    formula a = T.concat (map spaced (drop 1 (dropWhile (not . tokIs TkOpenParen) (concatMap (nodeTokens' ) [a]))))
    nodeTokens' a = take (length (nodeTokens a) - 1) (nodeTokens a)
    spaced t | tokIsSym "|" t = " | "
             | isComma t = ", "
             | tokKind t == TkBacktick = backtickBody t
             | otherwise = respell t

-- `let pat [: type] = e`.  With an annotation, a variable becomes a
-- signature followed by the binding; any other pattern becomes a pattern
-- signature.
letDecl :: Node -> E ()
letDecl n = do
  let pat = listToMaybe [p | p <- childNodes n, isPatKind (nodeKind p)]
  dropTokens n
  case (pat, firstKind [KTypeAnn] n >>= annType) of
    (Just p, Just ty) | nodeKind p == KPVar -> do
      vs <- newTyVars [ty]
      inSignature (pattern_ PatAny p >> trail "::" >> forall_ vs >> mapM_ typeOnly (firstKind [KTypeAnn] n))
      withTyVars vs $ forM_ (firstKind [KEqRhs] n) $ \r -> do
        trail ";"
        mapM_ (\t -> anchoredAt (tokenPos t) (nameText p)) (firstToken p)
        rhs r
    _ -> do
      mapM_ (annotated (firstKind [KTypeAnn] n)) pat
      mapM_ rhs (kindsOf [KEqRhs] n)

forall_ :: [Text] -> E ()
forall_ vs = unless (null vs) (emitPiece (trailPiece ("forall " <> T.unwords vs <> ".")) { pcSepNext = True })

-- A pattern, with its type if it has one.  A bang stays outside of the
-- signature: inside, the definition would not be strict.
annotated :: Maybe Node -> Node -> E ()
annotated ann p = case ann of
  Nothing -> pattern_ PatAny p
  Just a | nodeKind p == KPBang -> mapM_ tok (childTokens p) >> mapM_ (signed a) (childNodes p)
         | otherwise -> signed a p
  where signed a q = parens (pattern_ PatAny q >> typeAnn a)

-- `: type`
typeAnn :: Node -> E ()
typeAnn = copyChildren (emitType TyAny)

-- A type annotation without its colon.
typeOnly :: Node -> E ()
typeOnly a = dropTokens a >> mapM_ (emitType TyAny) (childNodes a)

-- The body of a definition: `= e` or a block.
rhs :: Node -> E ()
rhs c = case nodeKind c of
  KEqRhs -> copyChildren expr c
  _ -> trail "=" >> expr c

-- A function.  With types, the signature is written in front of it:
--
-- > fn name<a>(p1: T1, p2: T2): R where C = e
-- > name :: forall a. C => T1 -> T2 -> R; name p1 p2 = e
--
-- All type variables that are not in scope are quantified, so that the body
-- can refer to them.
fnDecl :: Place -> Node -> E ()
fnDecl place n = do
  let name = firstKind [KName, KParenOp] n
      generics = firstKind [KGenerics] n
      paramNodes = concatMap (kindsOf [KParam]) (kindsOf [KParamList] n)
      ret = firstKind [KTypeAnn] n
      wheres = kindsOf [KWhereConstraints] n
      body = [c | c <- childNodes n, nodeKind c == KEqRhs || isExprKind (nodeKind c)]
      types = mapMaybe (\p -> firstKind [KTypeAnn] p >>= annType) paramNodes
              ++ maybe [] childNodes ret ++ concatMap childNodes wheres
  dropTokens n
  mapM_ dropTokens (kindsOf [KParamList] n)
  case ret of
    Nothing -> do
      vs <- newTyVars types
      mapM_ emitName name
      mapM_ (\p -> param (firstKind [KTypeAnn] p) p) paramNodes
      withTyVars vs (mapM_ rhs body)
    Just r -> do
      free <- newTyVars types
      let own = maybe [] binderNames generics
          kindVars = maybe [] (\g -> [v | v <- freeTyVars [k | b <- childNodes g, k <- drop 1 (childNodes b)], v `notElem` own]) generics
      extra <- filterFree kindVars
      inSignature $ do
        mapM_ emitName name
        trail "::"
        case generics of
          Just g -> emitBinders extra g
          Nothing -> forall_ free
        context wheres
        forM_ paramNodes $ \p -> do
          mapM_ docsBefore (firstToken p)
          forM_ (firstKind [KTypeAnn] p) $ \a -> dropTokens a >> mapM_ (emitType TyOperand) (childNodes a)
          trail "->"
        typeOnly r
      unless (null body) $ do
        trail ";"
        mapM_ (\nm -> mapM_ (\t -> anchoredAt (tokenPos t) (nameText nm)) (firstToken nm)) name
        -- the variables of a method's signature do not reach its default;
        -- there the types of the parameters bring them into scope
        let scoped = maybe free (const (extra ++ own)) generics
            fromParams = place == ClassBody && not (null scoped)
        withoutDocs (mapM_ (\p -> param (if fromParams then firstKind [KTypeAnn] p else Nothing) p) paramNodes)
        withTyVars (if place == ClassBody then (if fromParams then freeTyVars (mapMaybe (\p -> firstKind [KTypeAnn] p >>= annType) paramNodes) else []) else scoped)
          (mapM_ rhs body)
      when (null body) $ mapM_ dropNode paramNodes
  where
    filterFree vs = do
      bound <- asks envTyVars
      pure [v | v <- vs, not (S.member v bound)]

-- A parameter: an atomic pattern, or a pattern signature in parentheses.
param :: Maybe Node -> Node -> E ()
param ann p = case ann of
  Nothing | nodeKind p == KParam -> forM_ (childNodes p) $ \c ->
              if nodeKind c == KTypeAnn then withoutDocs (dropNode c) else pattern_ PatArg c
          | otherwise -> pattern_ PatArg p
  Just a -> parens (mapM_ (\c -> if nodeKind c == KTypeAnn then typeAnn a else pattern_ PatAny c) (childNodes p))

-- ---------------------------------------------------------------------------
-- Data declarations

-- Data and newtype declarations and instances.  Haskell has the constructors
-- in front of the deriving clauses:
--
-- > data Tree<a> deriving Show { Leaf, Node(Tree<a>, a) }
-- > data Tree a = Leaf | Node (Tree a) a deriving stock (Show)
dataDecl :: Node -> E ()
dataDecl n = do
  mapM_ tok (childTokens n)
  mapM_ (emitType TyAny) heads
  case firstKind [KConstrList, KConFields, KFieldDeclList] n of
    Just b
      | nodeKind b == KConstrList, any (not . null . kindsOf [KTypeAnn]) (childNodes b) ->
          whereBody (map gadtConstructor (childNodes b)) b
      | nodeKind b == KConstrList -> do
          trail "="
          dropTokens b
          sepByTrail "|" (map constructor (childNodes b))
      -- `data T { f: X }` and `data T(X)`: the constructor is named like the type
      | otherwise -> do
          trail "="
          forM_ (declName n) $ \t -> anchoredAt (tokenPos t) (tokText t)
          fields b
    Nothing -> pure ()
  mapM_ deriving_ (kindsOf [KDeriving] n)
  where heads = [c | c <- childNodes n, isTypeKind (nodeKind c)]

fields :: Node -> E ()
fields b
  | nodeKind b == KConFields = dropTokens b >> mapM_ (field TyArg) (childNodes b)
  | otherwise = fieldDeclList b

-- > Some<a>(a) where (Show<a>)      forall a. Show a => Some a
constructor :: Node -> E ()
constructor n = do
  mapM_ docsBefore (firstToken n)
  mapM_ (emitBinders []) (kindsOf [KGenerics] n)
  context (kindsOf [KWhereConstraints] n)
  forM_ (nodeChildren n) $ \c -> case c of
    CTok t -> tok t
    CNode m -> case nodeKind m of
      k | k `elem` [KGenerics, KWhereConstraints] -> pure ()
        | k `elem` [KName, KParenOp] -> emitName m
        | k `elem` [KConFields, KFieldDeclList] -> fields m
        | otherwise -> field TyOperand m   -- operand of an infix constructor

-- > IntE(Int): Expr<Int>            IntE :: Int -> Expr Int
-- > Pair { l: a }: Expr<a>          Pair :: { l :: a } -> Expr a
gadtConstructor :: Node -> E ()
gadtConstructor n = do
  mapM_ emitName (kindsOf [KName, KParenOp] n)
  trail "::"
  context (kindsOf [KWhereConstraints] n)
  forM_ (kindsOf [KConFields, KFieldDeclList] n) $ \b ->
    if nodeKind b == KConFields
      then dropTokens b >> mapM_ (\f -> field TyOperand f >> trail "->") (childNodes b)
      else fieldDeclList b >> trail "->"
  mapM_ typeOnly (kindsOf [KTypeAnn] n)

-- A constructor field: a type, possibly with a strictness mark and `@unpack`.
field :: TypeCtx -> Node -> E ()
field ctx f = case nodeKind f of
  KField -> do
    mapM_ dropNode (kindsOf [KModifiers] f)
    unless (null (attributes f)) (trail "{-# UNPACK #-}")
    mapM_ tok (childTokens f)
    mapM_ (emitType TyArg) [c | c <- childNodes f, nodeKind c /= KModifiers]
  _ -> emitType ctx f

fieldDeclList :: Node -> E ()
fieldDeclList = copyChildren (copyChildren part)
  where
    part p | nodeKind p == KName = emitName p
           | otherwise = field TyAny p

-- The strategy is always written: with `DeriveAnyClass` on, a class that
-- cannot be derived would otherwise get an empty instance.
deriving_ :: Node -> E ()
deriving_ n = do
  let toks = childTokens n
      via = any ((== "via") . tokText) toks
      strategy = [tokText t | t <- toks, tokText t `elem` ["newtype", "anyclass", "stock"]]
      types = childNodes n
      classes = if via then init types else types
  mapM_ docsBefore (firstToken n)
  mapM_ dropTok toks
  trail ("deriving " <> (if via then "" else T.unwords (if null strategy then ["stock"] else strategy) <> " ") <> "(")
  sepByTrail "," (map (emitType TyAny) classes)
  trail ")"
  when via $ trail "via" >> mapM_ (emitType TyArg) (drop (length classes) types)

-- ---------------------------------------------------------------------------
-- Blocks

-- | A pure block: declarations followed by one expression.  It is emitted
-- as `(let { decls } in e)`.
isPureBlock :: Node -> Bool
isPureBlock n =
  let stmts = blockStatements n
  in nodeKind n == KEBlock && length stmts >= 2 && all isDeclStmt (init stmts) && not (isDeclStmt (last stmts))

blockStatements :: Node -> [Node]
blockStatements n = [c | c <- childNodes n, nodeKind c /= KBlockParams]

isDeclStmt :: Node -> Bool
isDeclStmt = isDeclStmtKind . nodeKind

-- A block, with the parameters of a trailing block in front:
--
-- > { let x <- a; f(x) }       do { x <- a; f x }
-- > { let x = 1; f(x) }        (let { x = 1 } in f x)
-- > { (x, y) => f(x); g(y) }   \x y -> do { f x; g y }
block :: Node -> E ()
block n = do
  dropTokens n
  mapM_ blockParams (kindsOf [KBlockParams] n)
  let stmts = blockStatements n
      close = take 1 (reverse (childTokens n))
      closing s = mapM_ (\t -> anchoredAt (tokenPos t) s) close
  if isPureBlock n
    then do
      lead "("
      letGroup (init stmts)
      trail "in"
      expr (last stmts)
      closing ")"
    else do
      trail "do {"
      semicolons (groups stmts)
      closing "}"
  where
    groups ss = case ss of
      [] -> []
      (s : rest)
        | isDeclStmt s -> let (g, more) = span isDeclStmt ss in letGroup g : groups more
        | otherwise -> statement s : groups rest

blockParams :: Node -> E ()
blockParams b = case childNodes b of
  (ps : _) | nodeKind ps == KParamList, null (childNodes ps) -> dropNode b
           | nodeKind ps == KParamList -> dropTokens b >> dropTokens ps >> binders (childNodes ps)
  ps -> dropTokens b >> binders ps
  where binders ps = lead "\\" >> lambdaParams ps >> trail "->"

letGroup :: [Node] -> E ()
letGroup ds = do
  lead "let {"
  semicolons (map (decl Local) ds)
  trail "}"

statement :: Node -> E ()
statement s = case nodeKind s of
  KSBind -> bindLike s
  _ -> expr s

-- `let pat [: type] <- e`: Haskell has no keyword there.
bindLike :: Node -> E ()
bindLike n = do
  let ann = firstKind [KTypeAnn] n
  forM_ (nodeChildren n) $ \c -> case c of
    CTok t | tokIsKw "let" t -> dropTok t
           | otherwise -> tok t
    CNode m | nodeKind m == KTypeAnn -> pure ()
            | isPatKind (nodeKind m) -> annotated ann m
            | otherwise -> expr m

-- ---------------------------------------------------------------------------
-- Qualifiers

data QualPlace = Condition | Comprehension
  deriving Eq

qualifiers :: QualPlace -> [Node] -> E ()
qualifiers place = sepByTrail "," . map (qualifier place)

-- `let p <- e` is a generator.  `let p = e` names a value if `p` is a
-- variable, and otherwise tests whether the value matches.
--
-- > | let Just(x) = m -> e          | Just x <- m -> e
-- > [y | let Just(y) = x]           [y | Just y <- [x]]
qualifier :: QualPlace -> Node -> E ()
qualifier place q = case nodeKind q of
  KQBind -> bindLike q
  KQLet -> do
    let ann = firstKind [KTypeAnn] q
        pats = [p | p <- childNodes q, isPatKind (nodeKind p)]
        values = [e | e <- childNodes q, isExprKind (nodeKind e)]
    dropTokens q
    if all isVarPat pats
      then do
        lead "let {"
        mapM_ (annotated ann) pats
        trail "="
        mapM_ expr values
        trail "}"
      else do
        mapM_ (annotated ann) pats
        trail "<-"
        if place == Comprehension then trail "[" >> mapM_ expr values >> trail "]" else mapM_ expr values
  _ -> expr q

-- ---------------------------------------------------------------------------
-- Expressions

-- | Can the expression stand as an argument without parentheses, the way it
-- is emitted?
atomic :: Node -> Bool
atomic n = case nodeKind n of
  KECall -> null (callArgs n) && maybe True atomic (listToMaybe (childNodes n))
  KEBlock -> isPureBlock n && null (kindsOf [KBlockParams] n)
  k -> k `elem`
    [ KEVar, KECon, KELit, KEWild, KEParen, KETyped, KETuple, KEUnit, KETupleCon, KEOpRef
    , KEList, KERange, KEListComp, KERecordCon, KERecordUpdate, KEField
    , KEQuasiQuote, KESplice, KEQuote, KENameQuote ]

callArgs :: Node -> [Node]
callArgs = concatMap childNodes . kindsOf [KArgList]

argument :: Node -> E ()
argument e
  | atomic e = expr e
  | otherwise = parens (expr e)

-- The function of an application: calls curry (`f(a)(b)` is `f a b`).
callee :: Node -> E ()
callee e
  | nodeKind e `elem` [KECall, KETypeApp] = expr e
  | otherwise = argument e

-- | An expression (for the walk over a type, which meets one in a splice).
emitExpr :: Node -> E ()
emitExpr = expr

expr :: Node -> E ()
expr n = case nodeKind n of
  KEVar -> mapM_ nameTok (childTokens n)
  KECon -> mapM_ nameTok (childTokens n)
  KEOpSeq -> opSeq (nodeChildren n)
  KENameQuote -> copyChildren emitName n
  KEQuote | any ((== "[t|") . tokText) (childTokens n) -> copyChildren (emitType TyAny) n
  KENeg -> mapM_ tok (childTokens n) >> mapM_ argument (childNodes n)
  KELambda -> lambda n
  KEIf -> if_ n
  KECall -> call n
  KETrailing -> trailing n
  KEField -> fieldAccess n
  KETypeApp -> typeApp n
  KERecordCon -> copyChildren recordPart n
  KERecordUpdate -> recordUpdate n
  KEBlock -> block n
  KEMatch -> match n
  KEMatchLambda -> do
    dropTokens n
    forM_ (take 1 (childTokens n)) $ \t -> anchoredAt (tokenPos t) "\\case"
    alternatives n
  KEOpRef -> mapM_ nameTok (childTokens n)
  KEList | any (tokIs TkSpread) (childTokens n) -> consList (map operand (childNodes n)) n
  KEListComp -> do
    let quals = concatMap childNodes (kindsOf [KQuals] n)
    mapM_ dropTokens (kindsOf [KQuals] n)
    forM_ (nodeChildren n) $ \c -> case c of
      CTok t -> tok t
      CNode m | nodeKind m == KQuals -> trail "|" >> qualifiers Comprehension quals
              | otherwise -> expr m
  -- literals, parentheses, tuples, lists, ranges, typed expressions
  _ -> copyChildren any_ n
  where
    operand e = if atomic e || nodeKind e == KECall then expr e else parens (expr e)

-- `[a, b, ...rest]` is `(a : b : rest)`.
consList :: [E ()] -> Node -> E ()
consList items n = do
  dropTokens n
  parens (sepByTrail ":" items)

-- A child of a generic expression node: an expression, or the type of
-- `(e : T)`.
any_ :: Node -> E ()
any_ c
  | nodeKind c == KError = copyChildren any_ c
  | isTypeKind (nodeKind c) = emitType TyAny c
  | isPatKind (nodeKind c) = pattern_ PatAny c
  | otherwise = expr c

recordPart :: Node -> E ()
recordPart c = case nodeKind c of
  KFieldBind -> copyChildren (\p -> if nodeKind p == KName then emitName p else expr p) c
  _ -> expr c

-- A flat operator sequence: operands and operators in order, fixity left to
-- GHC.  Operators are written with blanks on both sides, so that none of
-- them can be read as a prefix or a field access.
opSeq :: [Child] -> E ()
opSeq = mapM_ part
  where
    part c = case c of
      CNode e -> expr e
      CTok t -> operator t

operator :: Token -> E ()
operator t
  | tokText t == "|" = tok t
  | otherwise = tokWith (\p -> p { pcGlue = False, pcGlueNext = False, pcPrefix = True, pcSepNext = True }) t

-- `if (c) a else b`; a condition with patterns becomes guards:
--
-- > if (let Just(x) = m, x > 0) a else b
-- > case () of { _ | Just x <- m, x > 0 -> a; _ -> b }
if_ :: Node -> E ()
if_ n = case childNodes n of
  [c, a, b] -> case childNodes c of
    [e] | nodeKind e `notElem` [KQLet, KQBind] -> do
      mapM_ tok (take 1 (childTokens n))
      copyChildren expr c
      trail "then"
      expr a
      mapM_ tok (drop 1 (childTokens n))
      expr b
    qs -> do
      dropTokens n
      dropTokens c
      trail "case () of { _ |"
      qualifiers Condition qs
      trail "->"
      expr a
      trail "; _ ->"
      expr b
      trail "}"
  _ -> copyChildren expr n

-- Lambdas: `x => e`, `(x, y) => e`, `() => e`.
lambda :: Node -> E ()
lambda n = case childNodes n of
  (ps : body) | nodeKind ps == KParamList -> do
    dropTokens ps
    dropTokens n
    if null (childNodes ps) then mapM_ expr body else binders (childNodes ps) body
  (p : body) -> dropTokens n >> binders [p] body
  [] -> dropTokens n
  where
    binders ps body = do
      vs <- newTyVars [t | p <- ps, a <- kindsOf [KTypeAnn] p, t <- childNodes a]
      lead "\\"
      lambdaParams ps
      trail "->"
      withTyVars vs (mapM_ expr body)

-- E11: a first parameter named `cases` is parenthesised, or GHC reads
-- `\cases`.
lambdaParams :: [Node] -> E ()
lambdaParams ps = mapM_ one (zip [0 :: Int ..] ps)
  where
    one (i, p)
      | i == 0, [t] <- nodeTokens p, tokText t == "cases" = parens (param Nothing p)
      | otherwise = param (if nodeKind p == KParam then firstKind [KTypeAnn] p else Nothing) p

-- Calls: `f(a, b)` is `f a b`.
call :: Node -> E ()
call n = case childNodes n of
  (f : args) -> do
    callee f
    mapM_ (\l -> dropTokens l >> mapM_ argument (childNodes l)) args
  [] -> pure ()

-- A trailing block is one more argument.
trailing :: Node -> E ()
trailing n = case childNodes n of
  [f, b] -> callee f >> argument b
  _ -> copyChildren expr n

-- Field access: the dot must touch its left operand, which must not look
-- like a module name.
fieldAccess :: Node -> E ()
fieldAccess n = case nodeChildren n of
  (CNode e : CTok dot : rest) -> do
    if nodeKind e `elem` [KEVar, KEField, KEParen, KETyped] then expr e else parens (expr e)
    tokWith (\p -> p { pcPrefix = False, pcGlue = True, pcGlueNext = True }) dot
    mapM_ (\c -> case c of { CTok t -> nameTok t; CNode m -> emitName m }) rest
  _ -> copyChildren expr n

-- `e<T, U>` is `e @T @U`.
typeApp :: Node -> E ()
typeApp n = forM_ (childNodes n) $ \m ->
  if nodeKind m /= KTypeArgs then (if nodeKind m == KETypeApp then expr m else callee m) else do
    dropTokens m
    forM_ (childNodes m) $ \ty -> do
      emitPiece (leadPiece "@") { pcPrefix = True, pcGlueNext = True, pcAttach = Trail }
      emitType TyArg ty

-- E9: `{ ...e, fs }` is `e { fs }` when `e` is a variable or a field access
-- chain of one, and `(e) { fs }` otherwise.
recordUpdate :: Node -> E ()
recordUpdate n = case childNodes n of
  (src : fs) -> do
    dropTokens n
    if simpleSource src then expr src else parens (expr src)
    trail "{"
    sepByTrail "," (map recordPart fs)
    trail "}"
  [] -> copyChildren expr n
  where
    simpleSource e = case nodeKind e of
      KEVar -> True
      KEField -> maybe False simpleSource (listToMaybe (childNodes e))
      _ -> False

-- `match (e) { alts }` is `case (e) of { alts }`.
match :: Node -> E ()
match n = do
  let toks = childTokens n
      values = [c | c <- childNodes n, nodeKind c /= KAlt]
  dropTokens n
  forM_ (take 1 toks) $ \t -> anchoredAt (tokenPos t) "case"
  parens (sepByTrail "," (map expr values))
  trail "of"
  alternatives n

-- The alternatives of a match, in braces; the tokens have been dropped.
alternatives :: Node -> E ()
alternatives n = do
  trail "{"
  semicolons (map alternative (kindsOf [KAlt] n))
  mapM_ (\t -> anchoredAt (tokenPos t) "}") (take 1 (reverse (childTokens n)))

alternative :: Node -> E ()
alternative n = forM_ (childNodes n) $ \c -> case nodeKind c of
  KArrowRhs -> copyChildren expr c
  KGuardAlt -> do
    let parts = childNodes c
    dropTokens c
    trail "|"
    qualifiers Condition (init parts)
    trail "->"
    expr (last parts)
  _ -> pattern_ PatAny c

-- ---------------------------------------------------------------------------
-- Patterns

data PatCtx
  = PatAny   -- ^ a full pattern
  | PatArg   -- ^ an argument: must be atomic
  deriving Eq

atomicPat :: Node -> Bool
atomicPat p = case nodeKind p of
  KPConApp -> null (concatMap childNodes (kindsOf [KPatList] p))
  KPInfix -> False
  _ -> True

pattern_ :: PatCtx -> Node -> E ()
pattern_ ctx p
  | ctx == PatArg, not (atomicPat p) = parens (go p)
  | otherwise = go p
  where
    go n = case nodeKind n of
      KPVar -> emitName n
      KPCon -> emitName n
      KPConApp -> forM_ (childNodes n) $ \m ->
        if nodeKind m == KPatList then dropTokens m >> mapM_ (pattern_ PatArg) (childNodes m) else pattern_ PatAny m
      -- E5: a negative literal pattern is always parenthesised
      KPNeg -> parens (copyChildren (pattern_ PatAny) n)
      KPRecord -> copyChildren fieldPat n
      KPAs -> do
        case childNodes n of
          [v, q] -> do
            pattern_ PatAny v
            mapM_ (tokWith (\x -> x { pcGlue = True, pcGlueNext = True })) (childTokens n)
            pattern_ PatArg q
          _ -> copyChildren (pattern_ PatArg) n
      KPBang -> copyChildren (pattern_ PatArg) n
      KPInfix -> forM_ (nodeChildren n) $ \c -> case c of
        CTok t -> operator t
        CNode m -> pattern_ PatAny m
      KPList | any (tokIs TkSpread) (childTokens n) -> consList (map (pattern_ PatArg) (childNodes n)) n
      -- atoms, parentheses, tuples, lists, signatures
      _ -> copyChildren any_ n
    fieldPat f = case nodeKind f of
      KFieldPat -> copyChildren (\c -> if nodeKind c == KName then emitName c else pattern_ PatAny c) f
      _ -> pattern_ PatAny f
