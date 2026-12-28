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

import Control.Applicative ((<|>))
import Control.Monad (forM_, unless, void, when)
import qualified Data.IntMap.Strict as IM
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Control
import Curly.Cst
import Curly.Diagnostic (mkError)
import Curly.Emit.Monad
import Curly.Emit.Piece
import Curly.Emit.Type
import Curly.Position
import Curly.StringLit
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
  helpers <- asks envHelpers
  -- Of "Data.Text" only the type is imported: its @foldr@ and @null@ would
  -- collide with those of "Data.Foldable" under the same alias.
  let support = [importText "Data.Text" <> " (Text)" | overloadedStrings]
        ++ [importText "Data.Foldable" | any (`S.member` helpers) ["for", "null"]]
        ++ [importText "Data.List" <> " (reverse)" | S.member "collect" helpers]
        ++ [importText "Data.Monoid" | S.member "append" helpers]
        ++ [importText "Control.Applicative" | S.member "pure" helpers]
        -- what a `try` needs, name by name: a name that is imported and not
        -- used is a warning
        ++ listed "Control.Exception" [("try", "Exception"), ("evaluate", "evaluate"), ("finally", "finally"), ("try", "tryJust")]
        ++ listed "Control.Monad" [("leave", "join"), ("evaluate", "(=<<)"), ("try", "(>>=)")]
        ++ listed "Data.Either" [("try", "Either (..)"), ("try", "either")]
        ++ listed "Data.Function" [("try", "id")]
        ++ listed "Data.Functor" [("fmap", "fmap")]
        ++ listed "Data.Maybe" [("try", "Maybe (..)")]
        ++ listed "System.IO" [("try", "IO")]
        ++ concat [ [ importText "Data.String" <> " (IsString, String, fromString)", importText "Text.Show" <> " (Show, show)"
                    , importText "Data.Char" <> " (Char)", importText "GHC.TypeLits" <> " (TypeError, ErrorMessage (Text))" ]
                  | S.member "show" helpers ]
      listed m names = case [n | (h, n) <- names, S.member h helpers] of
        [] -> []
        ns -> [importText m <> " (" <> T.intercalate ", " ns <> ")"]
      defaults = ["default (Integer, Double, Curly.Text)" | overloadedStrings]
  mapM_ dropNode (kindsOf [KExportList] root)
  semicolons (map trail support ++ map import_ imports ++ map trail defaults ++ map (decl TopLevel) decls ++ map trail (helperCode overloadedStrings helpers))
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

-- The helper functions of the statements, written into the files that use
-- them.  They only arrange what is there already; their shape decides in
-- which order GHC infers the types.
--
-- @curly'catch@ runs the block of a `try`, whose result is a @Right@.  If
-- the block throws an exception for which the clause gives @Just h@, the
-- result is @Left h@: the clause, as an action that has not run yet.
-- @curly'try@ runs the clause that was chosen.  No clause runs inside the
-- handler of another, so an exception from a clause is not caught by a
-- sibling.  The types say @IO@, so that a `try` in another monad is one
-- mismatch at the `try`.
--
-- @curly'show@ is the `show` of `#{e}`.  Its class has one method, which
-- gives its argument back, and an instance for every type; the instances
-- for the types of strings and characters cannot be used, and say why:
-- `show` would write the quotes.  A type that is not known where the
-- string stands takes the general instance.
helperCode :: Bool -> S.Set Text -> [Text]
helperCode overloadedStrings used = concat [code | (name, code) <- table, S.member name used]
  where
    refused message ty = "instance {-# INCOHERENT #-} Curly.TypeError ('Curly.Text \"" <> message <> "\") => Curly'Shown " <> ty
    string = "`#{…}` shows a value, and a string would be shown with its quotes: insert a string with `${…}`; if the quotes are wanted, `${show(…)}`"
    char = "`#{…}` shows a value, and a character would be shown with its quotes: insert it as a string, `${[c]}`; if the quotes are wanted, `${show(…)}`"
    table =
      [ ("for", [ "curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r"
                , "curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's", "{-# INLINE curly'for #-}" ])
      , ("join", [ "curly'join :: k -> (k -> r) -> r"
                 , "curly'join curly'k curly'f = curly'f curly'k", "{-# INLINE curly'join #-}" ])
      , ("while", [ "curly'while :: (r -> r) -> r"
                  , "curly'while curly'f = let { curly'go = curly'f curly'go } in curly'go", "{-# INLINE curly'while #-}" ])
      , ("set", [ "curly'set :: a -> a -> a"
                , "curly'set _ curly'x = curly'x", "{-# INLINE curly'set #-}" ])
      , ("var", [ "curly'var :: a -> (a -> r) -> a -> r"
                , "curly'var _ curly'f = curly'f", "{-# INLINE curly'var #-}" ])
      -- the list of a collecting loop is built from its end
      , ("yield", [ "curly'yield :: [a] -> a -> [a]"
                  , "curly'yield curly's curly'x = curly'x : curly's", "{-# INLINE curly'yield #-}" ])
      , ("collect", [ "curly'collect :: [a] -> [a]"
                    , "curly'collect curly's = Curly.reverse curly's", "{-# INLINE curly'collect #-}" ])
      , ("show", [ "curly'show :: (Curly'Shown a, Curly.Show a, Curly.IsString s) => a -> s"
                 , "curly'show curly'x = Curly.fromString (Curly.show (curly'shown curly'x))", "{-# INLINE curly'show #-}"
                 , "class Curly'Shown a where { curly'shown :: a -> a; curly'shown curly'x = curly'x }"
                 , "instance {-# OVERLAPPABLE #-} Curly'Shown a"
                 , refused string "Curly.String", refused char "Curly.Char" ]
                 ++ [refused string "Curly.Text" | overloadedStrings])
      , ("try", [ "curly'try :: Curly.IO (Curly.Either (Curly.IO k) k) -> Curly.IO k"
                , "curly'try curly'a = curly'a Curly.>>= Curly.either Curly.id Curly.pure", "{-# INLINE curly'try #-}"
                , "curly'catch :: Curly.Exception e => Curly.IO (Curly.Either h k) -> (e -> Curly.Maybe h) -> Curly.IO (Curly.Either h k)"
                , "curly'catch curly'a curly'f = Curly.tryJust curly'f curly'a Curly.>>= Curly.either (\\curly'h -> Curly.pure (Curly.Left curly'h)) Curly.pure"
                , "{-# INLINE curly'catch #-}" ]) ]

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
moduleHead root = asks (null . helperCode False . envHelpers) >>= moduleHeadWith root

-- A module that exports everything lists its declarations if helper
-- functions, which must stay private, are added to it.
moduleHeadWith :: Node -> Bool -> E ()
moduleHeadWith root noHelpers
  | Just h <- header, exportsAll h, noHelpers = do
      mapM_ dropTok [t | t <- childTokens h, tokText t == "export"]
      name h
      trail "where"
  | Just h <- header = do
      mapM_ dropTok [t | t <- childTokens h, tokText t == "export"]
      forM_ (if exportsAll h then take 1 (kindsOf [KDSplice] root) else []) $ \c -> mapM_ (\sp -> report (mkError "emit/export-of-splice" sp
        "a module that exports everything cannot have both a top-level splice and a loop or an early exit: mark what it exports with `export`")) (nodeSpan c)
      name h >> entries >> trail "where"
  | null exported = pure ()
  | otherwise = trail "module Main" >> entries >> trail "where"
  where
    header = firstKind [KModuleHeader] root
    exportsAll h = any ((== "export") . tokText) (childTokens h)
    name h = mapM_ tok [t | t <- childTokens h, tokText t /= "export"] >> mapM_ emitName (childNodes h)
    ownName = maybe "Main" nameText (header >>= firstKind [KName])
    kids = childNodes root
    exported = map snd (concatMap exportEntries kids)
    -- An entry of an `export { … }` list stands for its place in the source,
    -- so that GHC reports a name it does not know there.  The others are
    -- written where the output stands.  All of it counts as synthesized, as
    -- a signature does: the list comes before the lines it is taken from.
    entries = inSignature (write "(" (joinTitles (concatMap titled kids ++ map (\e -> Right (Nothing, e)) mainEntry)))
    write acc es = case es of
      [] -> trail (acc <> ")")
      ((Nothing, e) : more) -> write (acc <> e <> comma more) more
      ((Just (pos, title), e) : more) -> do
        unless (T.null (acc <> title)) (trail (acc <> title))
        anchoredAt pos e
        write (comma more) more
    comma more = if null more then "" else ", "
    everything = maybe False exportsAll header
    titled k = map Left (maybe [] titles (firstToken k)) ++ map Right (exportEntries k)
    titles t = mapMaybe sectionTitle (tokLeading t)
    -- a title is written in front of the entry after it
    joinTitles xs = case xs of
      [] -> []
      (Right (pos, e) : more) -> (fmap (\at -> (at, "")) pos, e) : joinTitles more
      (Left t : more) -> case joinTitles more of
        ((Nothing, e) : es) -> (Nothing, "{-" <> t <> " -}" <> e) : es
        ((Just (pos, title), e) : es) -> (Just (pos, "{-" <> t <> " -}" <> title), e) : es
        [] -> []
    -- GHC wants `main` exported from `Main`
    mainEntry
      | ownName /= "Main" || any (`elem` ["Main.main", "main"]) exported = []
      | any ((== Just "main") . fmap tokText . declName) (kindsOf [KDFn] root)
          || any (any ((== "main") . tokText) . patBinders) [p | l <- kindsOf [KDLet] root, p <- childNodes l, isPatKind (nodeKind p)] = ["Main.main"]
      | otherwise = ["main" | any importsMain (kindsOf [KImport] root)]
    importsMain i = or [nameText e == "main" | l <- kindsOf [KEntityList] i, ent <- childNodes l, e <- take 1 (childNodes ent)]

    exportEntries k
      | nodeKind k == KExportList = [(tokenPos <$> firstToken e, entity "" e) | e <- concatMap childNodes (kindsOf [KEntityList] k)]
      | (_, marked, opaque) <- modifiers k, marked || (everything && nodeKind k /= KImport) = case nodeKind k of
          KImport -> generated (importEntries k)
          KDLet -> generated [value (tokenText t) | p <- take 1 [p | p <- childNodes k, isPatKind (nodeKind p)], t <- patBinders p]
          KDFn -> generated [value (tokenText t) | Just t <- [declName k]]
          KDClass -> generated [typeEntry k <> (if null (concatMap childNodes (kindsOf [KDeclBody] k)) then "" else "(..)")]
          KDData -> generated [typeEntry k <> (if opaque || not (hasConstructors k) then "" else "(..)")]
          KDNewtype -> generated [typeEntry k <> (if opaque then "" else "(..)")]
          k' | k' `elem` [KDTypeAlias, KDTypeFamily] -> generated [typeEntry k]
          _ -> []
      | otherwise = []
    generated = map ((,) Nothing)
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
    KDLet -> letDecl place n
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
      minimal = [minimalPragma a | ("minimal", a) <- attributes n]
  mapM_ tok (childTokens n)
  mapM_ (\o -> trail ("{-# " <> o <> " #-}")) overlap
  context (kindsOf [KWhereConstraints] n)
  mapM_ (emitType TyAny) heads
  case firstKind [KDeclBody] n of
    Just b -> withTyVars (freeTyVars heads) (whereBody (minimal ++ map (decl inside) (childNodes b)) b)
    Nothing -> unless (null minimal) (trail "where {" >> semicolons minimal >> trail "}")
  where
    -- `@minimal(a | b)` stands in front of the class and the pragma in its
    -- body; the names keep the places they have in the attribute, so that a
    -- misspelt one is reported there
    minimalPragma a = do
      let inner = drop 1 (dropWhile (not . tokIs TkOpenParen) (nodeTokens a))
          formula = take (length inner - 1) inner
      case nodeTokens a of
        (at : _) -> anchoredAt (tokenPos at) "{-# MINIMAL"
        [] -> trail "{-# MINIMAL"
      mapM_ (\t -> if tokKind t == TkBacktick then tokAs (backtickBody t) t else tok t) formula
      trail "#-}"

-- `let pat [: type] = e`.  With an annotation, a variable becomes a
-- signature followed by the binding, with the constraints in front of the
-- type as in the signature of a function; any other pattern becomes a pattern
-- signature.
--
-- At the top level a tuple of names with the type of a tuple also gets a
-- signature for every name, which is what GHC asks of a top-level binding:
--
-- > let (lo, hi): (Int, Bool) = e
-- > lo :: Int; hi :: Bool; ((lo, hi) :: (Int, Bool)) = e
--
-- A type variable cannot stand in the signature of a pattern binding, so a
-- type that has one is written in the signatures of the names alone.
letDecl :: Place -> Node -> E ()
letDecl place n = do
  let pat = listToMaybe [p | p <- childNodes n, isPatKind (nodeKind p)]
  dropTokens n
  case (pat, firstKind [KTypeAnn] n >>= annType) of
    (Just p, Just ty) | place == TopLevel, Just parts@(_ : _) <- tupleParts p ty -> do
      vs <- newTyVars [ty]
      forM_ parts $ \(v, t) -> do
        own <- newTyVars [t]
        inSignature (pattern_ PatAny v >> trail "::" >> forall_ own >> emitType TyAny t)
        trail ";"
      if null vs then annotated (firstKind [KTypeAnn] n) p
        else mapM_ dropNode (firstKind [KTypeAnn] n) >> pattern_ PatAny p
      mapM_ rhs (kindsOf [KEqRhs] n)
    (Just p, Just ty) | nodeKind p == KPVar -> do
      let wheres = kindsOf [KWhereConstraints] n
      vs <- newTyVars (ty : concatMap childNodes wheres)
      inSignature $ do
        foreignImport n
        pattern_ PatAny p >> trail "::" >> forall_ vs >> context wheres >> mapM_ typeOnly (firstKind [KTypeAnn] n)
      withTyVars vs $ forM_ (firstKind [KEqRhs] n) $ \r -> do
        trail ";"
        mapM_ (\t -> anchoredAt (tokenPos t) (nameText p)) (firstToken p)
        named r
    _ -> do
      mapM_ (annotated (firstKind [KTypeAnn] n)) pat
      mapM_ (if maybe False ((== KPVar) . nodeKind) pat then named else rhs) (kindsOf [KEqRhs] n)

-- What follows the name of a definition.  A lambda gives the definition the
-- form a `fn` has: GHC does not generalise the type of `f = \x -> e` over a
-- class, and that of `f x = e` it does.
--
-- > let f = (x, y) => e
-- > f x y = e
named :: Node -> E ()
named r = case childNodes r of
  [l] | nodeKind l == KELambda, (ps@(_ : _), body) <- lambdaParts l -> do
    dropTokens r
    mapM_ dropTokens (kindsOf [KParamList] l)
    vs <- newTyVars [t | p <- ps, a <- kindsOf [KTypeAnn] p, t <- childNodes a]
    lambdaParams ps
    mapM_ (tokAs "=") (childTokens l)
    withTyVars vs (mapM_ ownScope body)
  _ -> rhs r

-- The parameters of a lambda and its body.
lambdaParts :: Node -> ([Node], [Node])
lambdaParts l = case childNodes l of
  (ps : body) | nodeKind ps == KParamList -> (childNodes ps, body)
              | otherwise -> ([ps], body)
  [] -> ([], [])

-- The names of a tuple pattern, each with its part of the type of the
-- tuple: for a pattern that is a tuple of names, `_` and such tuples, and a
-- type of the same shape.
tupleParts :: Node -> Node -> Maybe [(Node, Node)]
tupleParts p0 t0
  | nodeKind (bare p0) == KPTuple = go p0 t0
  | otherwise = Nothing
  where
    bare p = case childNodes p of
      [q] | nodeKind p `elem` [KPParen, KPBang] -> bare q
      _ -> p
    bareType t = case childNodes t of
      [u] | nodeKind t == KTParen -> bareType u
      _ -> t
    go p t = case (nodeKind p, childNodes p) of
      (KPVar, _) -> Just [(p, t)]
      (KPWild, _) -> Just []
      (k, [q]) | k `elem` [KPParen, KPBang] -> go q t
      (KPTuple, ps) | u <- bareType t, nodeKind u == KTTuple, ts <- childNodes u, length ps == length ts ->
        concat <$> sequence (zipWith go ps ts)
      _ -> Nothing

-- `@foreign("math.h sin")` in front of a definition.
foreignImport :: Node -> E ()
foreignImport n = forM_ [t | ("foreign", a) <- attributes n, t <- childTokens a, tokKind t == TkString] $ \t ->
  trail ("foreign import ccall " <> respell t)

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

-- The body of a function.  A `match` or an `if` that is all of it is a
-- statement, as it is in a block: its branches can leave with `return`.
--
-- > fn f(x) = match (x) { A -> { if (c) { return 1 }; 2 }; B -> return 3 }
-- > f x = case (x) of { A -> if c then 1 else 2; B -> 3 }
fnBody :: Node -> E ()
fnBody c = case bodyStatement c of
  Just e | not (isPlain e) -> local ownStatements $ do
    mapM_ tok (childTokens c)
    chain Result [e]
  _ | nodeKind c == KEqRhs, [e] <- childNodes c, marks@(_ : _) <- marksOf e -> mapM_ tok (childTokens c) >> withMarks marks (expr e)
    | otherwise -> rhs c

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
      withTyVars vs (mapM_ fnBody body)
    Just r -> do
      free <- newTyVars types
      let own = maybe [] binderNames generics
          kindVars = maybe [] (\g -> [v | v <- freeTyVars [k | b <- childNodes g, k <- drop 1 (childNodes b)], v `notElem` own]) generics
      extra <- filterFree kindVars
      inSignature $ do
        foreignImport n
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
          (mapM_ fnBody body)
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
  in all isPlain stmts && nodeKind n == KEBlock && length stmts >= 2 && all isDeclStmt (init stmts) && not (isDeclStmt (last stmts))
     && not (hasMarks (last stmts))

-- A `let` that takes the result of an action is a statement of its own.
isDeclStmt :: Node -> Bool
isDeclStmt = isDeclaration

-- A block, with the parameters of a trailing block in front:
--
-- > { let x <- a; f(x) }       do { x <- a; f x }
-- > { let x = 1; f(x) }        (let { x = 1 } in f x)
-- > { (x, y) => f(x); g(y) }   \x y -> do { f x; g y }
--
-- A block with statements that leave, or with variables, is translated by
-- 'chain'.
block :: Node -> E ()
block n = local ownStatements $ do
  dropTokens n
  mapM_ blockParams (kindsOf [KBlockParams] n)
  let stmts = blockStatements n
      close = take 1 (reverse (childTokens n))
      closing s = mapM_ (\t -> anchoredAt (tokenPos t) s) close
  if null stmts || not (all isPlain stmts)
    then lead "(" >> chain Result stmts >> closing ")"
    else if isPureBlock n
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

-- The statements of a function, a lambda or a block of its own: no loop and
-- no `try` of the outside is around them.
ownStatements :: EmitEnv -> EmitEnv
ownStatements env = env { envBreak = Nothing, envContinue = Nothing, envAcc = Nothing, envJumpAt = Nothing, envRegion = 0, envProtected = False }

-- The statements of a @do@ block; adjacent definitions form one group.
groups :: [Node] -> [E ()]
groups ss = case ss of
  [] -> []
  (s : rest)
    | isDeclStmt s -> let (g, more) = span isDeclStmt ss in letGroup g : groups more
    | otherwise -> flat (marksOf s) (statement s) : groups rest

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
  KDLet -> letGroup [s]
  _ -> expr s

-- ---------------------------------------------------------------------------
-- Results of actions

-- `e?` is the result of the action `e`.  The actions of the marks of a
-- statement are run before it, in their order, and the statement is written
-- with the names of the results:
--
-- > print(parse(readLine()?)?)        curly'b1 <- readLine; curly'b2 <- parse curly'b1; print curly'b2
--
-- 'hoisting' gives the binds, as items of a `do`, to the walk over the
-- statement, in which the marks are known by their names.  It serves every
-- place that has statements: a block, a branch, the body of a function, a
-- turn of a loop.
hoisting :: [Node] -> ([E ()] -> E a) -> E a
hoisting marks body = do
  names <- mapM (const freshMark) marks
  let table = IM.fromList [(tokIndex t, name) | (m, name) <- zip marks names, t <- take 1 (reverse (childTokens m))]
  local (\env -> env { envMarks = IM.union table (envMarks env) }) $
    body [lead (name <> " <-") >> mapM_ expr (markOperand m) | (m, name) <- zip marks names]

-- > do { binds; e }
withMarks :: [Node] -> E () -> E ()
withMarks marks e
  | null marks = e
  | otherwise = hoisting marks $ \binds -> trail "do {" >> semicolons (binds ++ [e]) >> trail "}"

-- The same as items of the `do` that is being written.
flat :: [Node] -> E () -> E ()
flat marks e
  | null marks = e
  | otherwise = hoisting marks $ \binds -> semicolons (binds ++ [e])

-- The name of a result, where the mark stands.  It is written at the place
-- of the action, so that GHC reports a result of the wrong type there.
markName :: Node -> E ()
markName = markNameWith False

-- In front of the dot of a field the name is in parentheses, and the closing
-- one stands where the mark was: the field keeps its column.
markReceiver :: Node -> E ()
markReceiver = markNameWith True

markNameWith :: Bool -> Node -> E ()
markNameWith receiver n = do
  table <- asks envMarks
  let question = take 1 (reverse (childTokens n))
  case [name | t <- question, Just name <- [IM.lookup (tokIndex t) table]] of
    (name : _) -> do
      let text = if receiver then "(" <> name else name
      case firstToken n of
        Just t -> anchoredAt (tokenPos t) text
        Nothing -> trail text
      mapM_ (if receiver then tokAs ")" else dropTok) question
    -- only in a place where the mark is an error
    [] -> mapM_ dropTok question >> mapM_ expr (childNodes n)

-- `let pat [: type] = e?`: Haskell has no keyword there.
--
-- > let x: T = e?        (x :: T) <- e
-- > let x: T in e        (x :: T) <- e
bindLike :: Node -> E ()
bindLike n = do
  let ann = firstKind [KTypeAnn] n
  forM_ (nodeChildren n) $ \c -> case c of
    CTok t | tokIsKw "let" t -> dropTok t
           | tokIsKw "in" t -> tokAs "<-" t
           | otherwise -> tok t
    CNode m | nodeKind m == KTypeAnn -> pure ()
            | nodeKind m == KModifiers -> dropNode m
            | isPatKind (nodeKind m) -> annotated ann m
            | nodeKind m == KEqRhs -> do
                mapM_ (tokAs "<-") (childTokens m)
                forM_ (childNodes m) $ \q -> mapM_ expr (markOperand q) >> dropTokens q
            | otherwise -> expr m

-- ---------------------------------------------------------------------------
-- Statements that leave, loops and variables

-- The statements after a statement that may leave become a value: control
-- that gets to the end of the statement continues with it, control that
-- leaves does not.  Nothing here knows about a monad, so it works in a
-- function without one.
--
-- > if (c) { return e }          if c then e else <rest>
-- > rest
--
-- > for (let x in xs) {          curly'join <rest> (\k ->
-- >   if (p) { break }             curly'for xs (\x next ->
-- >   body                           if p then k else do { body; next }) k)
-- > }
-- > rest
--
-- The rest is written once; where several paths continue with it, it gets a
-- name (`curly'join`).  A variable is a binding that a later one with the
-- same name replaces, and an argument where paths meet:
--
-- > var s = 0                    case 0 of { !s ->
-- > s = s + 1                      case curly'set s (s + 1) of { !s -> <rest> } }
--
-- The list of a collecting loop is such a variable, with a name of its own;
-- `yield` puts a value in front of it and the end of the loop turns it round:
--
-- > let ys = for (let x in xs) {      case [] of { !acc ->
-- >   if (p) { yield x }                curly'for xs (\x next -> \ !acc ->
-- > }                                     if p then case curly'yield acc x of { !acc -> next acc }
-- >                                            else next acc)
-- >                                       (\ !acc -> curly'collect acc) acc }

-- | What follows a sequence of statements.
data End
  = Result
    -- ^ nothing: the last statement is the value
  | Then Bool Bool Jump
    -- ^ go on there.  Is the code short enough to be written several times?
    -- Is the value of the last statement dropped without a warning?
  | Value Jump Bool (E () -> E ())
    -- ^ go on there with the value of the last statement, given the action
    -- that gives it.  Is the value evaluated first, as the value of the
    -- block of a `try` is?

endLive :: End -> S.Set Text
endLive e = case e of
  Result -> S.empty
  Then _ _ j -> jumpLive j
  Value j _ _ -> jumpLive j

-- The end of the statements is reached.
atEnd :: End -> E ()
atEnd e = chain e []

chain :: End -> [Node] -> E ()
chain end ss = case break (not . isPlain) ss of
  (plain, s : rest) -> after plain (special end s rest)
  (plain, []) -> case end of
    Result | null plain -> pureUnit
           | otherwise -> afterWith (init plain) (marksOf (last plain)) (statement (last plain))
    -- A branch that ends with `throwIO(e)` is followed by the rest of the
    -- block like every other, and GHC would report the result of the call,
    -- which is of any type, as one that is dropped; in the `if` or the
    -- `match` as the source has it, that type is the one of the other
    -- branches.
    Then _ quiet j
      | not (null plain), l <- last plain, isExprKind (nodeKind l), quiet || neverComesBack l ->
          braces (groups (init plain) ++ [flat (marksOf l) (trail "_ <-" >> expr l), jumpCode j])
      | otherwise -> after plain (jumpCode j)
    Value _ strict f
      | null plain -> pureUnit
      | otherwise -> afterWith (init plain) (marksOf (last plain)) (f (if strict then evaluated (last plain) else expr (last plain)))
  where
    after plain = afterWith plain []
    -- the last item with the marks whose actions run before it
    afterWith plain marks e
      | null plain = withMarks marks e
      | all isDeclStmt plain = letGroup plain >> trail "in" >> withMarks marks e
      | otherwise = braces (groups plain ++ [flat marks e])
    braces items = trail "do {" >> semicolons items >> trail "}"

-- A branch of a statement.
branchTo :: End -> Node -> E ()
branchTo e b
  | nodeKind b == KEBlock = dropTokens b >> chain e (blockStatements b)
  | otherwise = chain e [b]

-- A statement that is not plain, with what follows it.  The actions of
-- its marks run before it.
special :: End -> Node -> [Node] -> E ()
special end s rest = withMarks (marksOf s) (special' end s rest)

special' :: End -> Node -> [Node] -> E ()
special' end s rest = case nodeKind s of
  KEReturn -> returning s
  KETry -> withRest end s rest (ends [s] <= 1) (\e -> tryStatement e Nothing s)
  KEVar -> do
    dropTokens s
    target <- asks (if jumpName s == Just "break" then envBreak else envContinue)
    local (\env -> env { envJumpAt = tokenPos <$> firstToken s }) (mapM_ jumpCode target)
  KSVar | Just l <- collected s, effects [l] /= mempty -> valueOf end s rest
  KSVar -> do
    dropTokens s
    forM_ (take 1 (childNodes s)) $ \p ->
      bindVar (mapM_ expr (rightSide s)) (maybe (pattern_ PatArg p) (\a -> annotated (Just a) p) (firstKind [KTypeAnn] s))
  KSYield -> yield end s rest
  KSAssign -> do
    dropTokens s
    needHelper "set"
    forM_ (take 1 (childNodes s)) $ \v ->
      bindVar (trail "curly'set" >> trail (nodeText v) >> mapM_ argument (drop 1 (childNodes s))) (expr v)
  KSLetElse -> do
    let (pat, others) = splitAt 1 (childNodes s)
    dropTokens s
    trail "case"
    forM_ (kindsOf [KEqRhs] s) $ \r -> dropTokens r >> mapM_ expr (childNodes r)
    trail "of {"
    mapM_ (annotated (firstKind [KTypeAnn] s)) pat
    trail "->"
    chain end rest
    trail "; _ ->"
    mapM_ (branchTo Result) [b | b <- others, nodeKind b == KEBlock]
    trail "}"
  KEIf -> withRest end s rest (ends [s] <= 1) $ \e -> case drop 1 (childNodes s) of
    [a, b] -> ifWith s (branchTo e a) (branchTo e b)
    [a] -> ifWith s (branchTo e a) (atEnd e)
    _ -> pure ()
  KEMatch -> withRest end s rest (ends [s] <= 1) (matchWith s . branchTo)
  KEFor -> loop end s rest
  KEWhile -> loop end s rest
  _ -> valueOf end s rest
  where
    bindVar e p = do
      trail "case" >> e >> trail "of {"
      mapM_ (bangBefore . tokenPos) (take 1 (concatMap nodeTokens (take 1 (childNodes s))))
      void p
      trail "->"
      chain end rest
      trail "}"

-- > yield e                 case curly'yield acc (e) of { !acc -> <rest> }
--
-- The helper stands where the `yield` is, so that GHC reports a value of
-- another type than the list has there.
--
-- Where every path from the `yield` leaves the function, nothing reads the
-- new list, and it gets no name.
yield :: End -> Node -> [Node] -> E ()
yield end s rest = do
  acc <- accumulator
  used <- S.member acc <$> liveIn end rest
  needHelper "yield"
  trail "case"
  mapM_ (tokAs "curly'yield") (childTokens s)
  trail acc
  mapM_ argument (childNodes s)
  trail "of {"
  if used then bang >> trail acc else trail "_"
  trail "->"
  chain end rest
  trail "}"

-- The list of the collecting loop whose body is being written.
accumulator :: E Text
accumulator = maybe "curly'acc" id <$> asks envAcc

bang :: E ()
bang = emitPiece (leadPiece "!") { pcPrefix = True, pcGlueNext = True, pcAttach = Trail }

-- The same in front of a name of the source: the column of the name is then
-- that of the source, and no pragma has to stand between the two.
bangBefore :: (Int, Int) -> E ()
bangBefore (line, column)
  | column > 1 = emitPiece (piece "!" (line, column - 1)) { pcPrefix = True, pcGlueNext = True }
  | otherwise = bang

nodeText :: Node -> Text
nodeText = T.concat . map respell . nodeTokens

-- Where control is after the statement @s@.  If only one place continues
-- and no name of the statement gets in the way, the rest is written there.
withRest :: End -> Node -> [Node] -> Bool -> (End -> E ()) -> E ()
withRest end s rest single body
  | null rest, short = body end
  | otherwise = do
      live <- liveIn end rest
      vars <- variablesOf s live
      if single && S.null (S.intersection (boundIn s) (namesIn rest))
        then body (Then False False (Jump (chain end rest) live))
        else joined vars (chain end rest) Nothing (\j _ -> body (Then True False j))
  where short = case end of { Then ok _ _ -> ok; _ -> True }

-- > curly'join (\value vars -> rest) (\k -> body)
joined :: [Text] -> E () -> Maybe (E () -> E ()) -> (Jump -> (E () -> E ()) -> E ()) -> E ()
joined vars rest value body = do
  needHelper "join"
  depth <- asks envDepth
  let k = "curly'k" <> T.pack (show depth)
      arguments = mapM_ trail vars
  trail "curly'join"
  parens $ case value of
    Nothing -> function vars rest
    Just param_ -> param_ rest
  parens $ do
    trail ("\\" <> k <> " ->")
    local (\env -> env { envDepth = depth + 1 }) $
      body (Jump (trail k >> arguments) (S.fromList vars)) (\x -> trail k >> parens x >> arguments)

-- A function of variables: of those a loop passes from one round to the
-- next, or of those the rest of a block takes over from the paths that lead
-- to it.  GHC would find the types of plain parameters in the body and
-- report a variable that is used with another type than it has where the
-- function is applied, which is no place of the source.  `curly'var` gives
-- every parameter the type its variable has outside before the body is
-- looked at, so that a use that does not fit is reported where it stands:
--
-- > \ !a !b -> e          curly'var a (\ !a -> curly'var b (\ !b -> e))
function :: [Text] -> E () -> E ()
function vars e = case vars of
  [] -> e
  (v : more) -> do
    needHelper "var"
    trail "curly'var" >> trail v
    parens (trail "\\" >> bang >> trail v >> trail "->" >> function more e)

-- The variables that what comes after a statement may read.  The list of
-- a collecting loop is read by every round of the loop and by its end; the
-- source has no name for it that could be found in the statements, so it
-- is read wherever a `yield`, a `break` or a `continue` follows, or the end
-- that reads it is reached.
--
-- Statements that leave the function on every path read none of the
-- variables of what would have followed them.
liveIn :: End -> [Node] -> E (S.Set Text)
liveIn end rest = do
  loops <- asks (\env -> foldMap jumpLive (envBreak env) <> foldMap jumpLive (envContinue env))
  acc <- asks envAcc
  let does = effects rest
      reads a = efYields does || efBreaks does || efContinues does || ends rest > 0 && S.member a (endLive end)
      others = S.unions [namesIn rest, endLive end, loops]
  pure (if leavesAfter rest then namesIn rest
        else case acc of
          Just a | not (reads a) -> S.delete a others
          _ -> others)

variablesOf :: Node -> S.Set Text -> E [Text]
variablesOf s live = do
  assigned <- assignedIn s
  pure (S.toList (S.intersection assigned live))

-- The variables a statement gives new values: those it assigns to, and the
-- list of the collecting loop around it if it yields.
assignedIn :: Node -> E (S.Set Text)
assignedIn s = do
  acc <- asks envAcc
  let does = effects [s]
  pure (efAssigns does <> S.fromList [a | efYields does, Just a <- [acc]])

namesIn :: [Node] -> S.Set Text
namesIn ss = S.fromList [tokText t | s <- ss, t <- nodeTokens s, tokKind t `elem` [TkVarId, TkBacktick]]

boundIn :: Node -> S.Set Text
boundIn s = S.fromList (concatMap names (universe s))
  where
    names n = case nodeKind n of
      KPVar -> map tokText (childTokens n)
      KFieldPat -> [tokText t | f <- childNodes n, nodeKind f == KName, t <- childTokens f]
      KDFn -> [tokText t | Just t <- [declName n]]
      _ -> []

-- > let v = match (e) { A(x) -> x; B -> return r }
-- > curly'join (\v -> rest) (\k -> case e of { A x -> k x; B -> r })
--
-- In a `<-` the branches are actions: `do { v <- a; k v }`.  The same for
-- a collecting loop that leaves or assigns, also in a `var`:
--
-- > let ys = for (let x in xs) { if (p) { return r }; yield x }
-- > curly'join (\ys -> rest) (\k -> … curly'for xs (\x next -> …) (\ !acc -> k (curly'collect acc)) acc)
valueOf :: End -> Node -> [Node] -> E ()
valueOf end s rest = do
  live <- liveIn end rest
  depth <- asks envDepth
  let ann = firstKind [KTypeAnn] s
      value = "curly'v" <> T.pack (show depth)
      pat = [p | p <- take 1 (filter (isPatKind . nodeKind) (childNodes s))]
      bind = nodeKind s == KSBind
      lambda_ more = do
        dropTokens s
        mapM_ dropTokens (kindsOf [KEqRhs] s)
        -- the `?` and the parentheses in front of it
        forM_ (bindMark s) $ \m -> do
          dropTokens m
          forM_ (markOperand m) $ \e -> unless (Just e == rightSide s) (dropTokens e)
        mapM_ dropNode (kindsOf [KModifiers] s)
        forM_ pat $ \p -> if bind && not (irrefutable p)
          then trail ("\\" <> value) >> more (annotated ann p >> trail ("<- Curly.pure " <> value))
          else do
            trail "\\"
            when (nodeKind s == KSVar) (mapM_ (bangBefore . tokenPos) (take 1 (nodeTokens p)))
            unless (bind || isVarPat p) (emitPiece (leadPiece "~") { pcPrefix = True, pcGlueNext = True, pcAttach = Trail })
            if isVarPat p || irrefutable p && ann == Nothing && nodeKind p /= KPBang then maybe (pattern_ PatArg p) (const (annotated ann p)) ann
              else parens (annotated ann p)
            more (pure ())
      failing = bind && not (all irrefutable pat)
      continueWith vars
        | failing = needHelper "pure" >> lambda_ (\p -> trail "->" >> function vars (trail "do {" >> void p >> trail ";" >> chain end rest >> trail "}"))
        | otherwise = lambda_ (const (trail "->" >> function vars (chain end rest)))
  vars <- variablesOf s live
  joined vars (pure ()) (Just (const (continueWith vars))) $ \j k -> forM_ (rightSide s) $ \e ->
    let taking = Value j False (if bind then \x -> trail ("do { " <> value <> " <-") >> x >> trail ";" >> k (trail value) >> trail "}" else k)
    in case nodeKind e of
         -- the loop goes on with its list, whether its rounds are actions or not
         KECollect -> collect (Just (jumpLive j, k)) e
         KETry -> tryStatement taking (if bind then Just (value, k) else Nothing) e
         _ -> special' taking e []

irrefutable :: Node -> Bool
irrefutable p = case nodeKind p of
  KPVar -> True
  KPWild -> True
  KPCon -> isUnit p
  k -> k `elem` [KPTuple, KPParen, KPBang] && all irrefutable (childNodes p)

-- `return e`.  Inside a `try` the action `e` runs at that place, and its
-- result leaves through every `try` around it.
--
-- A `return` without a value is `return pure(Unit)`.
returning :: Node -> E ()
returning s = do
  let es = childNodes s
      value action
        | null es = needHelper "pure" >> mapM_ (tokAs "Curly.pure ()") (childTokens s)
        | otherwise = mapM_ action es
  unless (null es) (dropTokens s)
  region <- asks envRegion
  protected <- asks envProtected
  if region == 0 then value expr else do
    needHelper "pure"
    needHelper "fmap"
    trail "Curly.fmap"
    if region == 1 then trail "Curly.pure"
      else parens (trail ("\\curly'r -> " <> T.replicate region "Curly.pure (" <> "curly'r" <> T.replicate region ")"))
    parens (value (if protected then evaluated else expr))

-- The value of an action, evaluated to its outermost constructor before
-- the action is over: an exception in it belongs to the block it is the
-- value of.
evaluated :: Node -> E ()
evaluated e = evaluating (if nodeKind e == KEOpSeq then parens (expr e) else expr e)

evaluating :: E () -> E ()
evaluating e = needHelper "evaluate" >> trail "Curly.evaluate Curly.=<<" >> e

-- `try { … } catch (p: T) { … } finally { … }`, in `IO`.
--
-- > try { a } catch (e: T) { b } finally { c }
-- > curly'try (Curly.fmap Curly.Right (a) `curly'catch` (\(e :: T) -> Curly.Just (b))) `Curly.finally` (c)
--
-- Each clause is a function that says whether it takes an exception, and
-- with what.  A pattern that can fail is looked at there:
--
-- > catch (ErrorCall(m)) { b }
-- > `curly'catch` (\e -> case e of { ErrorCall m | Curly.null [] -> Curly.Just (b); _ -> Curly.Nothing })
--
-- The guard is one that is always true ('alwaysTrue').
--
-- The first clause is the innermost, so it is asked first.  The helper
-- stands where the `try` is and each `curly'catch` where its `catch` is, so
-- that GHC reports a block of another monad and a type that is no exception
-- there.
--
-- A `try` whose value is used as it is and that leaves nowhere is written
-- like that ('tryDirect'); the value of its block is evaluated in the block.
-- Any other `try` is a region: its block and its clauses give, as their
-- result, the action that goes on afterwards, and `Curly.join` runs it when
-- the `try` and its `finally` block are over.
--
-- > for (let p in ps) {                 curly'for ps (\p next ->
-- >   try {                               Curly.join (curly'try (Curly.fmap Curly.Right (do {
-- >     if (skip(p)) { continue }             if skip p then Curly.pure next else do {
-- >     work(p)                                 work p; Curly.pure (do { rest; next }) } })
-- >   } catch (e: T) { return r }           `curly'catch` (\(e :: T) -> Curly.Just (Curly.fmap Curly.pure (r))))
-- >   finally { c }                         `Curly.finally` (c)))
-- >   rest
-- > }
--
-- Inside a region every way out is wrapped once more: a jump is
-- `Curly.pure (jump)`, and `return e` runs `e` and wraps its result
-- ('returning').  A `try` inside the region of another wraps a second time,
-- and each `Curly.join` takes one layer off after its own `finally` block.
--
-- A jump is code that is written when it is taken, and it reads the
-- environment then.  The code a region jumps to belongs to the outside of
-- the `try`: it is written with the jumps and the count of regions that were
-- there when the `try` was entered.
tryStatement :: End -> Maybe (Text, E () -> E ()) -> Node -> E ()
tryStatement end taking t
  | effects [t] == mempty, Result <- end = tryDirect t
  | effects [t] == mempty, Value _ strict f <- end = f (if strict then evaluating (tryDirect t) else tryDirect t)
  | otherwise = do
      outside <- asks id
      needHelper "pure"
      let depth = envDepth outside
          -- written inside the region, for the outside of it
          out code = trail "Curly.pure" >> parens (local (\env -> outside { envDepth = envDepth env, envMarks = envMarks env, envGuards = envGuards env, envJumpAt = envJumpAt env }) code)
          wrap j = Jump (out (jumpCode j)) (jumpLive j)
          value = "curly'v" <> T.pack (show depth)
          bindTo name k x = trail ("do { " <> name <> " <-") >> x >> trail ";" >> out (k (trail name)) >> trail "}"
          inside protected = case end of
            -- the value of a `try` that is a statement is dropped: that of
            -- its block and of each clause, which may be of any type
            Then short _ j -> Then short True (wrap j)
            Value j strict f -> Value j (strict || protected) $ case taking of
              Just (name, k) -> bindTo name k
              Nothing -> bindTo value (\v -> f (trail "Curly.pure" >> v))
            Result -> Value (Jump pureUnit S.empty) protected (\x -> needHelper "fmap" >> trail "Curly.fmap Curly.pure" >> parens x)
          region protected b = local (\env -> env
            { envBreak = wrap <$> envBreak env, envContinue = wrap <$> envContinue env
            , envRegion = envRegion env + 1, envProtected = envProtected env || protected, envDepth = depth + 1 })
            (chain (inside protected) (blockStatements b))
      needHelper "leave"
      mapM_ (\w -> anchoredAt (tokenPos w) "Curly.join") (take 1 (childTokens t))
      parens (tryShape t (region True) (region False))

-- A `try` as the action it is: nothing in it leaves.
tryDirect :: Node -> E ()
tryDirect t = tryShape t (part True) (part False)
  where
    part protected b = local (\env -> env { envDepth = envDepth env + 1 }) $
      chain (Value (Jump pureUnit S.empty) protected id) (blockStatements b)

-- The parts of a `try` in the order of the source, with the code for its
-- block and for the block of a clause.
tryShape :: Node -> (Node -> E ()) -> (Node -> E ()) -> E ()
tryShape t protected handler = do
  depth <- asks envDepth
  let clauses = tryClauses t
      finals = kindsOf [KFinally] t
      inBraces code b = do
        dropTokens b
        mapM_ dropNode (kindsOf [KBlockParams] b)
        parens (code b)
      body = mapM_ (inBraces protected) (tryBlock t)
      at w text = mapM_ (tokAs text) (take 1 (childTokens w)) >> mapM_ dropTok (drop 1 (childTokens w))
      clause (c, b) = do
        let pats = filter (isPatKind . nodeKind) (childNodes c)
            ann = firstKind [KTypeAnn] c
            name = "curly'e" <> T.pack (show depth)
            taken = trail "Curly.Just" >> behindGuard (inBraces handler b)
        at c "`curly'catch`"
        vs <- newTyVars (maybe [] childNodes ann)
        withTyVars vs $ parens $
          if all (\p -> nodeKind p `elem` [KPVar, KPWild]) pats
            then do
              lead "\\"
              mapM_ (\p -> maybe (pattern_ PatArg p) (\a -> annotated (Just a) p) ann) pats
              trail "->"
              taken
            else do
              trail ("\\" <> name <> " -> case " <> name <> " of {")
              mapM_ (annotated ann) pats
              trail "|" >> alwaysTrue >> trail "->" >> taken >> trail "; _ -> Curly.Nothing }"
  -- without clauses the bracket stands where the `try` is: there GHC
  -- reports an action that does not fit the place
  if null clauses then at t "(" >> body >> trail ")" else do
    needHelper "try"
    needHelper "pure"
    needHelper "fmap"
    at t "curly'try"
    parens (trail "Curly.fmap Curly.Right" >> body >> mapM_ clause clauses)
  forM_ (zip finals (True : repeat False)) $ \(f, first) ->
    if not first then dropNode f else do
      needHelper "finally"
      at f "`Curly.finally`"
      forM_ (kindsOf [KEBlock] f) $ \b -> do
        dropTokens b
        let ss = blockStatements b
        parens $ local ownStatements $
          if not (null ss) && all isPlain ss && isExprKind (nodeKind (last ss))
            then trail "do {" >> semicolons (groups ss) >> trail "}"
            else chain (Then True True (Jump pureUnit S.empty)) ss

-- `for` and `while`.  The variables that the body assigns to are arguments
-- of the next round, and of what follows the loop.
loop :: End -> Node -> [Node] -> E ()
loop end0 s rest = do
  vars <- S.toList <$> assignedIn s
  withRest end0 s rest (not (efBreaks (effects (loopStatements s)))) $ \end ->
    loopTo vars (case end of { Then _ _ j -> j; Value j _ f -> Jump (f pureUnit) (jumpLive j); Result -> Jump noValue S.empty }) s
  where
    -- A loop that is the last statement gives nothing.  The unit stands where
    -- the loop ends, and at a `break` where the `break` is: there GHC reports
    -- a function that has to give a value.
    noValue = do
      jump <- asks envJumpAt
      case jump <|> (tokenPos <$> lastToken s) of
        Just at -> needHelper "pure" >> anchoredAt at "Curly.pure" >> anchoredAt at "()"
        Nothing -> pureUnit

loopStatements :: Node -> [Node]
loopStatements s = concat [blockStatements b | b <- drop 1 (childNodes s)]

-- A collecting loop: a loop with one more variable, the list of what was
-- yielded so far, the last value first.  Its name is the loop's own: the
-- rest of a block can be written inside a statement of the body of another
-- loop, where a name that went by depth would be taken for that loop's.
--
-- > for (let x in xs) { yield f(x) }
-- > case [] of { !acc -> curly'for xs (\x next -> \ !acc -> case curly'yield acc (f x) of { !acc -> next acc })
-- >                                  (\ !acc -> curly'collect acc) acc }
--
-- At its end the loop gives the list, in an action if its rounds are
-- actions; or goes on with the list (@to@), as the right side of a `let`
-- that is a part of the statements around it.  The helper stands where the
-- `for` is: there GHC reports a list that is used as something else.
collect :: Maybe (S.Set Text, E () -> E ()) -> Node -> E ()
collect to c = forM_ (take 1 (childNodes c)) $ \s -> do
  number <- fresh
  -- the variables of the statements around it that the loop assigns to
  let outer = efAssigns (effects [c])
      acc = "curly'acc" <> T.pack (show number)
      -- every part of it stands where the `for` is; at a `break` it stands
      -- where the `break` is, which is inside the statement that is being
      -- written (the span of an alternative must not end in front of it)
      here text = do
        jump <- asks envJumpAt
        mapM_ (\t -> anchoredAt (maybe (tokenPos t) id jump) text) (take 1 (childTokens s))
      list = here "curly'collect" >> here acc
      exit = case to of
        Just (live, k) -> Jump (k list) (S.insert acc live)
        Nothing | loopRunsActions c -> Jump (needHelper "pure" >> here "Curly.pure" >> here "(" >> list >> trail ")") (S.singleton acc)
                | otherwise -> Jump list (S.singleton acc)
  needHelper "collect"
  trail "case [] of {" >> bang >> trail acc >> trail "->"
  local (\env -> env { envAcc = Just acc, envJumpAt = Nothing }) $
    loopTo (S.toList (S.insert acc outer)) exit s
  trail "}"

-- A loop that goes on at @exit@ when it ends, with the variables that go
-- from one round to the next.
loopTo :: [Text] -> Jump -> Node -> E ()
loopTo vars exit0 s = do
  dropTok' (take 1 (childTokens s))
  forM_ (take 1 (childNodes s)) $ \c ->
    if nodeKind s == KEFor
      then dropTokens c >> for (childNodes c) True (parens (exitFunction exit0)) exit0
      else while c exit0
  where
    body = loopStatements s
    dropBody = mapM_ dropTokens (drop 1 (childNodes s))
    does = effects body
    arguments = mapM_ trail vars
    continues = ends body > 0 || efContinues does
    dropTok' = mapM_ dropTok
    -- what follows the loop, as a function of all variables of the loop
    exitFunction exit
      | null vars = jumpCode exit
      | otherwise = do
          trail "\\"
          forM_ vars $ \v -> if S.member v (jumpLive exit) then bang >> trail v else trail "_"
          trail "->"
          jumpCode exit

    round_ exit next = do
      dropBody
      local (\env -> env { envBreak = Just exit, envContinue = Just next, envDepth = envDepth env + 1 }) $
        chain (Then True True next) body

    nextName used = do
      depth <- asks envDepth
      pure (if used then "curly'next" <> T.pack (show depth) else "_")

    while c exit = do
      needHelper "while"
      next <- nextName continues
      trail "curly'while"
      parens $ do
        trail ("\\" <> next) >> trail "->"
        let again = round_ exit (Jump (trail next >> arguments) (S.fromList vars))
        function vars $
          if isForever s then dropNode c >> again
            -- the action of a mark in the condition runs in every turn
            else withMarks (concatMap qualifierMarks (take 1 (childNodes c))) (condition c [] again [] (jumpCode exit))
      arguments

    -- one generator after the other; @skip@ goes on with the next element.
    -- The actions of the marks of a condition run when the condition is
    -- reached, for every element; those of the first generator have run
    -- before the loop.
    for quals first skip exit = case quals of
      [] -> round_ exit (Jump skip (S.fromList vars))
      (q : more) -> withMarks (if first then [] else qualifierMarks q) (for' q more first skip exit)
    for' q0 more0 first skip exit = case q0 : more0 of
      (q : more) | nodeKind q == KQBind -> do
        depth <- asks envDepth
        let (pat, source) = splitAt 1 [c | c <- childNodes q, nodeKind c /= KTypeAnn]
            ann = firstKind [KTypeAnn] q
            simple = all irrefutable pat
            element = "curly'x" <> T.pack (show depth)
        next <- nextName (continues || not simple || any (not . isDefinition) more)
        dropTokens q
        needHelper "for"
        trail "curly'for"
        mapM_ argument (reverse source)
        parens $ do
          trail "\\"
          if simple
            then forM_ pat $ \p -> if ann == Nothing then lambdaParams [p] else parens (annotated ann p)
            else trail element
          trail next >> trail "->"
          let again = trail next >> arguments
              inside = local (\env -> env { envDepth = depth + 1 }) (for more False again exit)
          function vars $ if simple then inside else do
            trail ("case " <> element <> " of {")
            matching (mapM_ (annotated ann) pat) inside again
        if first then skip >> arguments else skip
      (q : more)
        | nodeKind q == KQLet, isDefinition q -> qualifier Comprehension q >> trail "in" >> for more False skip exit
        | nodeKind q == KQLet -> do
            let (pat, value) = splitAt 1 [c | c <- childNodes q, nodeKind c /= KTypeAnn]
            dropTokens q
            trail "case" >> mapM_ expr value >> trail "of {"
            matching (mapM_ (annotated (firstKind [KTypeAnn] q)) pat) (for more False skip exit) skip
        | otherwise -> trail "if" >> expr q >> trail "then" >> for more False skip exit >> trail "else" >> skip
    isDefinition q = nodeKind q == KQLet && all isVarPat (filter (isPatKind . nodeKind) (childNodes q))
    matching p yes no =
      p >> trail "|" >> alwaysTrue >> trail "->" >> behindGuard yes >> trail "; _ ->" >> no >> trail "}"

-- A guard that is always true.  GHC does not know, so it does not warn
-- about the alternative that follows if the pattern matches every value.
--
-- > Boom k | Curly.null [] -> … ; _ -> …
--
-- What GHC does know is that a guard held, in the code behind it: there the
-- same guard would be known to hold, and the alternative after it would be
-- reported as redundant.  So the guards that stand behind others are other
-- expressions, one for every depth:
--
-- > Curly.null (Curly.concat [[]])          Curly.null (Curly.concat [[], []])
alwaysTrue :: E ()
alwaysTrue = do
  needHelper "null"
  behind <- asks envGuards
  trail (if behind == 0 then "Curly.null []"
         else "Curly.null (Curly.concat [" <> T.intercalate ", " (replicate behind "[]") <> "])")

-- The code behind such a guard.
behindGuard :: E a -> E a
behindGuard = local (\env -> env { envGuards = envGuards env + 1 })

-- ---------------------------------------------------------------------------
-- Qualifiers

data QualPlace = Condition | Comprehension
  deriving Eq

qualifiers :: QualPlace -> [Node] -> E ()
qualifiers place = sepByTrail "," . map (qualifier place)

-- `let p in e` is a generator.  `let p = e` names a value if `p` is a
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
    , KEList, KEInterp, KERange, KEListComp, KERecordCon, KERecordUpdate, KEField
    , KEQuasiQuote, KESplice, KEQuote, KENameQuote, KEBind ]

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
  KECon -> mapM_ conTok (childTokens n)
  KEOpSeq -> opSeq (nodeChildren n)
  KEInterp -> interpolation n
  KENameQuote -> copyChildren (mapM_ conTok . nodeTokens) n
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
    alternatives ownScope n
  KEBind -> markName n
  KEFor -> loop Result n []
  KEWhile -> loop Result n []
  KECollect -> collect Nothing n
  KETry -> local ownStatements (tryDirect n)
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
--
-- `x |> f(a) |> g` is `g (f a x)`.  The operator of this name that a library
-- may have is written in backticks.
opSeq :: [Child] -> E ()
opSeq cs = case break pipe (reverse cs) of
  (f, CTok t : x) -> do
    dropTok t
    case f of
      [CNode e] -> callee e
      _ -> parens (opSeq (reverse f))
    case x of
      [CNode e] -> argument e
      _ -> parens (opSeq (reverse x))
  _ -> mapM_ part cs
  where
    pipe c = case c of
      CTok t -> tokKind t == TkVarSym && tokText t == "|>"
      _ -> False
    part c = case c of
      -- the clauses of a `try` are written as operators
      CNode e | nodeKind e == KETry -> parens (expr e)
              | otherwise -> expr e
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
  [_, a, b] -> ifWith n (expr a) (expr b)
  [_, a] -> ifWith n (expr a) pureUnit
  _ -> copyChildren expr n

ifWith :: Node -> E () -> E () -> E ()
ifWith n a b = forM_ (take 1 (childNodes n)) $ \c -> condition c (take 1 (childTokens n)) a (drop 1 (childTokens n)) b

-- A condition in parentheses, with the tokens for `if` and `else`.
condition :: Node -> [Token] -> E () -> [Token] -> E () -> E ()
condition c ifs a elses b = case childNodes c of
  [e] | nodeKind e `notElem` [KQLet, KQBind] -> do
    if null ifs then trail "if" else mapM_ tok ifs
    copyChildren expr c
    trail "then"
    a
    if null elses then trail "else" else mapM_ tok elses
    b
  qs -> do
    mapM_ dropTok (ifs ++ elses)
    dropTokens c
    trail "case () of { _ |"
    qualifiers Condition qs
    trail "->"
    a
    trail "; _ ->"
    b
    trail "}"

pureUnit :: E ()
pureUnit = needHelper "pure" >> trail "Curly.pure ()"

-- Lambdas: `x => e`, `(x, y) => e`, `() => e`.
lambda :: Node -> E ()
lambda n = case childNodes n of
  (ps : body) | nodeKind ps == KParamList -> do
    dropTokens ps
    dropTokens n
    if null (childNodes ps) then mapM_ ownScope body else binders (childNodes ps) body
  (p : body) -> dropTokens n >> binders [p] body
  [] -> dropTokens n
  where
    binders ps body = do
      vs <- newTyVars [t | p <- ps, a <- kindsOf [KTypeAnn] p, t <- childNodes a]
      lead "\\"
      lambdaParams ps
      trail "->"
      withTyVars vs (mapM_ ownScope body)

-- The body of a lambda that is an expression: one statement, a scope for
-- the marks in it.
ownScope :: Node -> E ()
ownScope e = case bodyStatement e of
  Just s | not (isPlain s) -> local ownStatements (chain Result [s])
  _ -> withMarks (marksOf e) (expr e)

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
    if nodeKind e == KEBind then markReceiver e
      else if nodeKind e `elem` [KEVar, KEField, KEParen, KETyped] then expr e else parens (expr e)
    tokWith (\p -> p { pcPrefix = False, pcGlue = True, pcGlueNext = True }) dot
    mapM_ (\c -> case c of { CTok t -> nameTok t; CNode m -> emitName m }) rest
  _ -> copyChildren expr n

-- `e<T, U>` is `e @T @U`.  The `@` stands where the `<` or the comma was.
-- It has to touch what follows, so a type directly behind it is reported one
-- column to the right of where it is; inside parentheses the type can have
-- its own column, and where columns are kept it is written `e @(T) @(U)`.
typeApp :: Node -> E ()
typeApp n = forM_ (childNodes n) $ \m ->
  if nodeKind m /= KTypeArgs then (if nodeKind m == KETypeApp then expr m else callee m) else do
    let marks = map Just (filter (not . tokIsSym ">") (childTokens m)) ++ repeat Nothing
    dropTokens m
    columns <- asks envColumns
    forM_ (zip (childNodes m) marks) $ \(ty, mark) -> do
      emitPiece $ case mark of
        Just t -> (piece "@" (tokenPos t)) { pcPrefix = True, pcGlueNext = True }
        Nothing -> (leadPiece "@") { pcPrefix = True, pcGlueNext = True, pcAttach = Trail }
      -- a type in brackets, its own or those of `emitType`, is in its place already
      if not columns || nodeKind ty `notElem` [KTCon, KTVar, KTLit, KTWild]
        then emitType TyArg ty
        else do
          emitPiece (trailPiece "(") { pcGlue = True }
          emitType TyAny ty
          trail ")"

-- > "a ${x} b"                    ("a " Curly.<> x Curly.<> " b")
-- > "n = #{n + 1}"                ("n = " Curly.<> curly'show (n + 1))
--
-- The first text is written even if it is empty, so that the result has the
-- type of a string literal whatever is in it.  The `show` of `#{` stands at
-- the `#`.
--
-- > "#{p.name}"                   ("" Curly.<> (let { curly'sh1 = p.name } in curly'show curly'sh1))
--
-- The type of a field is found by solving a constraint, and GHC would choose
-- how to show the value before it has done so: a string would not be
-- noticed.  The `let` has the type worked out first.
interpolation :: Node -> E ()
interpolation n = do
  needHelper "append"
  when (any (isJust . snd) children) (needHelper "show")
  let texts = haskellStrings (map tokText (childTokens n))
      shownAt at e
        | any ((== KEField) . nodeKind) (universe e) = do
            number <- fresh
            let name = "curly'sh" <> T.pack (show number)
            lead ("(let { " <> name <> " = ")
            expr e
            trail " } in"
            anchoredAt at "curly'show"
            anchoredAt at name
            trail ")"
        | otherwise = anchoredAt at "curly'show" >> argument e
      part (c, shown) (ts, acc) = case c of
        CNode e
          | Just at <- shown -> (ts, shownAt at e : acc)
          | otherwise -> (ts, (if atomic e || nodeKind e == KECall then expr e else parens (expr e)) : acc)
        CTok t -> (drop 1 ts, case ts of
          (s : more) | s == "\"\"" && not (null more) -> dropped t acc
                     | otherwise -> tokAs s t : acc
          [] -> dropped t acc)
      -- an empty text: the token goes with what comes after it
      dropped t acc = case acc of
        (e : es) -> (dropTok t >> e) : es
        [] -> [dropTok t]
      -- walked from the end, with the texts in that order
      items = snd (foldr part (reverse texts, []) children)
  case (items, reverse (childTokens n)) of
    (_ : _, t : _) | take 1 (reverse texts) == ["\"\""], length texts > 1 ->
      parens (sepByTrail "Curly.<>" (init items) >> dropTok t)
    _ -> parens (sepByTrail "Curly.<>" items)

  where
    -- every part with the place of the `#` if a `#{` opens it
    children = zip (nodeChildren n) (Nothing : map opener (nodeChildren n))
    opener c = case c of
      CTok t | "#{" `T.isSuffixOf` tokText t ->
        let end = spanEnd (tokSpan t) in Just (posLine end, posCol end - 2)
      _ -> Nothing

-- `{ ...p, a.b = x, a.c = y }` is `p { a = p.a { b = x, c = y } }`.
--
-- E9: `{ ...e, fs }` is `e { fs }` when `e` is a variable or a field access
-- chain of one, and `(e) { fs }` otherwise.
recordUpdate :: Node -> E ()
recordUpdate n = case childNodes n of
  (src : fs) -> do
    dropTokens n
    depth <- asks envDepth
    let nested = any ((> 1) . length . kindsOf [KName]) fs
        source = "curly'r" <> T.pack (show depth)
    case () of
      _ | simpleSource src -> update (expr src) [(kindsOf [KName] f, f) | f <- fs]
        | nested -> do
            trail "(case" >> expr src >> trail ("of { " <> source <> " ->")
            local (\env -> env { envDepth = depth + 1 }) $ update (trail source) [(kindsOf [KName] f, f) | f <- fs]
            trail "})"
        | otherwise -> parens (expr src) >> update (pure ()) [(kindsOf [KName] f, f) | f <- fs]
  [] -> copyChildren expr n
  where
    -- the fields with what is left of their paths
    update base fs = base >> trail "{" >> sepByTrail "," (map (field_ base) (grouped fs)) >> trail "}"
    field_ base g = case g of
      [([_], f)] -> do
        let inner = length (kindsOf [KName] f) > 1
        if inner
          then do
            mapM_ dropTok (takeWhile (not . tokIsSym "=") (childTokens f))
            mapM_ emitName (take 1 (reverse (kindsOf [KName] f)))
            mapM_ tok (dropWhile (not . tokIsSym "=") (childTokens f))
            mapM_ expr [e | e <- childNodes f, nodeKind e /= KName]
          else recordPart f
      _ -> forM_ (take 1 (concatMap (take 1 . fst) g)) $ \name -> do
        mapM_ (\(ns, _) -> mapM_ dropNode (take 1 ns)) g
        emitName name
        trail "="
        update (base >> emitPiece (leadPiece ".") { pcPrefix = False, pcGlue = True, pcGlueNext = True, pcAttach = Trail } >> emitName name)
               [(drop 1 ns, f) | (ns, f) <- g]
    -- the fields with the same first name, at the place of the first of them
    grouped fs = case fs of
      [] -> []
      (f : more) -> let same = [x | x <- more, first x == first f]
                    in (f : same) : grouped [x | x <- more, first x /= first f]
    first (ns, _) = T.concat (map nameText (take 1 ns))
    simpleSource e = case nodeKind e of
      KEVar -> True
      KEField -> maybe False simpleSource (listToMaybe (childNodes e))
      _ -> False

-- `match (e) { alts }` is `case (e) of { alts }`.
match :: Node -> E ()
match n = matchWith n expr

matchWith :: Node -> (Node -> E ()) -> E ()
matchWith n branch = do
  let toks = childTokens n
      values = [c | c <- childNodes n, nodeKind c /= KAlt]
  dropTokens n
  forM_ (take 1 toks) $ \t -> anchoredAt (tokenPos t) "case"
  parens (sepByTrail "," (map expr values))
  trail "of"
  alternatives branch n

-- The alternatives of a match, in braces; the tokens have been dropped.
alternatives :: (Node -> E ()) -> Node -> E ()
alternatives branch n = do
  trail "{"
  semicolons (concatMap (alternative branch) (kindsOf [KAlt] n))
  mapM_ (\t -> anchoredAt (tokenPos t) "}") (take 1 (reverse (childTokens n)))

-- An alternative with several patterns becomes several with one:
--
-- > A(x), B(x) -> e          A x -> e; B x -> e
alternative :: (Node -> E ()) -> Node -> [E ()]
alternative branch n =
  [ when first (dropTokens n) >> pattern_ PatAny p >> mapM_ right [c | c <- childNodes n, not (isPatKind (nodeKind c))]
  | (p, first) <- zip (filter (isPatKind . nodeKind) (childNodes n)) (True : repeat False) ]
  where
    right c = case nodeKind c of
      KArrowRhs -> copyChildren branch c
      KGuardAlt -> do
        let parts = childNodes c
        dropTokens c
        trail "|"
        qualifiers Condition (init parts)
        trail "->"
        branch (last parts)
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
      KPCon -> mapM_ conTok (childTokens n)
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
