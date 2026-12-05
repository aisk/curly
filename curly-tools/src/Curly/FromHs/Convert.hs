{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- |
-- Module      : Curly.FromHs.Convert
-- Description : A parsed Haskell module to curly source text
--
-- The walk over GHC's syntax tree.  It prints curly directly (no curly
-- syntax tree is built: the tree of curly-core is a lossless token tree and
-- cannot be synthesized without text).
--
-- * A top-level declaration that uses a construct outside the supported
--   subset becomes a raw block @[hs| … |]@ with its source text.
-- * Negation is rewritten from Haskell 2010 to @LexicalNegation@ with the
--   scope analysis of "Curly.FromHs.Fixity"; when a scope cannot be decided
--   the module is abandoned rather than guessed at.
-- * Comments are attached to the nearest following "item" (declaration,
--   statement, alternative, constructor, field, import, export) or, when
--   they follow an item on its line, to the end of that line.
module Curly.FromHs.Convert
  ( ConvertOptions (..)
  , defaultConvertOptions
  , Converted (..)
  , Abandon (..)
  , describeAbandon
  , convertModule
  , convertFragments
  ) where

import Control.Monad
import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.State.Strict
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace, toUpper)
import Data.Data (Data, cast, gmapQ)
import qualified Data.IntMap.Strict as IM
import Data.List (sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import GHC.Data.Bag (bagToList, unitBag)
import qualified GHC.Data.Strict as Strict
import GHC.Data.FastString (unpackFS)
import qualified GHC.Data.EnumSet as ES
import GHC.Hs
import qualified GHC.LanguageExtensions as LE
import GHC.Types.Basic
import GHC.Types.Fixity
import GHC.Types.Name (getOccName)
import GHC.Types.Name.Occurrence (OccName, isSymOcc, occNameString)
import GHC.Types.Name.Reader
import GHC.Types.PkgQual (RawPkgQual (..))
import GHC.Types.SourceText
import GHC.Types.SrcLoc
import GHC.Types.Var (Specificity (..))
import Language.Haskell.Syntax.Basic (FieldLabelString (..))

import Curly.Pragma (extensionSwitches)

import Curly.FromHs.Cpp (Directive, blankDirectives, directiveDepth, looseMinus, mentions)
import Curly.FromHs.Doc
import Curly.FromHs.Fixity
import Curly.FromHs.Parse

-- ---------------------------------------------------------------------------
-- Interface

data ConvertOptions = ConvertOptions
  { coFixities :: FixityDb     -- ^ user-supplied fixities; they take precedence over the built-in table
  } deriving (Eq, Show)

defaultConvertOptions :: ConvertOptions
defaultConvertOptions = ConvertOptions M.empty

data Converted = Converted
  { cvText      :: !Text
  , cvDecls     :: !Int                   -- ^ top-level declarations
  , cvRaw       :: [(Int, Text)]          -- ^ line and reason of each declaration that went into a raw block
  , cvNegScopes :: M.Map (Int, Int) Int   -- ^ position of each Haskell 2010 negation and the number of
                                          --   operators to its right that it negates (for the comparer)
  } deriving (Eq, Show)

-- | Why a module is left as @.hs@.
data Abandon
  = AbNegationFixity (Int, Int) Text Resolution
    -- ^ the scope of a negation depends on this operator, whose fixity is not known, and why
  | AbRawNegation (Int, Int)           -- ^ a declaration that must stay raw contains a negation that
                                       --   @LexicalNegation@ reads differently
  | AbDirective Int                    -- ^ the line of a preprocessor directive that is not between the items of a sequence
  | AbOther Text
  deriving (Eq, Show)

describeAbandon :: Abandon -> Text
describeAbandon a = case a of
  AbNegationFixity (l, c) op why ->
    pos l c <> "the scope of a negation depends on the fixity of `" <> op <> "`, " <> case why of
      Conflicting -> "which well-known modules declare differently, and the imports do not say which one it is"
      Replaced -> "which the module hides from where it is usually defined and takes from elsewhere"
      NotVisible -> "which no import is known to bring into scope"
      _ -> "which is not known"
  AbRawNegation (l, c) ->
    pos l c <> "a declaration that stays raw Haskell has a negation that LexicalNegation reads differently"
  AbDirective l -> "the preprocessor directive at line " <> T.pack (show l) <> " is not between declarations, statements or alternatives"
  AbOther t -> t
  where pos l c = T.pack (show l) <> ":" <> T.pack (show c) <> ": "

data Failure
  = Unsupported Text      -- ^ the enclosing top-level declaration becomes a raw block
  | Abandoned Abandon

data Env = Env
  { envParsed :: Parsed
  , envLexNeg :: !Bool                -- ^ the source is written under LexicalNegation
  , envLocal  :: M.Map Text Fix       -- ^ operators bound by enclosing local scopes
  , envModule :: M.Map Text Fix       -- ^ names bound at the top level of the module
  , envUser   :: FixityDb             -- ^ fixities given by the user: they decide for an imported name
  , envImports :: [ImportView]
  , envName   :: Maybe Text           -- ^ the name of the module
  , envMacros :: [Text]               -- ^ preprocessor macros that do not stand for a single token
  , envInDecl :: !Bool
    -- ^ inside a top-level declaration, which can be kept as raw Haskell
  , envLateImports :: !Bool
    -- ^ a piece of a module with CPP that follows declarations of another
    --   piece: curly takes an import there only as raw Haskell
  }

data St = St
  { stComments :: [Comment]
  , stNeg      :: M.Map (Int, Int) Int
  , stRaw      :: [(Int, Text)]
  , stChunks   :: [(Int, [Text])]
    -- ^ top-level items that are kept as raw Haskell because they are not
    --   Haskell before the preprocessor has run: the first line, the text
  , stDirs     :: [Directive]
    -- ^ the preprocessor directives inside the declarations that are being
    --   converted, in source order: each has to be claimed by the sequence
    --   of items it stands in
  }

type M = ReaderT Env (StateT St (Either Failure))

unsupported :: Text -> M a
unsupported = throwError . Unsupported

abandon :: Abandon -> M a
abandon = throwError . Abandoned

-- | Run an action; if it meets an unsupported construct, undo its effect on
-- the state and return the reason.
attempt :: M a -> M (Either Text a)
attempt m = do
  env <- ask
  st <- get
  case runStateT (runReaderT m env) st of
    Left (Unsupported why) -> pure (Left why)
    Left e -> throwError e
    Right (a, st') -> put st' >> pure (Right a)

convertModule :: ConvertOptions -> Parsed -> Either Abandon Converted
convertModule opts pd = case convertFragments opts [] [(pd, [], [])] of
  Left a -> Left a
  Right (c : _) -> Right c
  Right [] -> Left (AbOther "nothing to convert")

-- | Convert the pieces of one module that were parsed separately (the runs
-- of top-level items between preprocessor directives).  The names the
-- module binds and its imports are those of all pieces together.  A
-- declaration that mentions one of the given macros is kept as raw Haskell.
-- Each piece comes with the directives inside its declarations, and with
-- the top-level items that could not be parsed (their first line and their
-- text); the piece was parsed with the lines of both emptied.
convertFragments :: ConvertOptions -> [Text] -> [(Parsed, [Directive], [(Int, [Text])])] -> Either Abandon [Converted]
convertFragments opts macros pieces = mapM one (zip pieces declsBefore)
  where
    pds = [pd | (pd, _, _) <- pieces]
    declsBefore = scanl (||) False [not (null (hsmodDecls m)) | m <- mods]
    mods = [unLoc (pdModule pd) | pd <- pds]
    implicitPrelude = all (ES.member LE.ImplicitPrelude . pdExtensions) pds
    one ((pd, dirs, chunks), late) =
      let L _ m = pdModule pd
      in case runStateT (runReaderT (moduleDoc m) (env pd) { envLateImports = late }) (St (pdComments pd) M.empty [] chunks dirs) of
           Left (Abandoned a) -> Left a
           Left (Unsupported why) -> Left (AbOther ("unsupported outside a declaration: " <> why))
           Right (doc, st) -> Right Converted
             { cvText = render doc
             , cvDecls = length (hsmodDecls m) + length chunks
             , cvRaw = reverse (stRaw st)
             , cvNegScopes = stNeg st
             }
    env pd = Env
      { envParsed = pd
      , envLexNeg = ES.member LE.LexicalNegation (pdExtensions pd)
      , envLocal = M.empty
      , envModule = M.unions (map moduleFixities mods)
      , envUser = coFixities opts
      , envImports = importViews implicitPrelude (concatMap hsmodImports mods)
      , envName = case [n | Just (L _ n) <- map hsmodName mods] of
          (n : _) -> Just (T.pack (moduleNameString n))
          [] -> Nothing
      , envMacros = macros
      , envLateImports = False
      , envInDecl = False
      }

-- | The imports of a module as the fixity resolution sees them, the
-- implicit import of the Prelude included.
importViews :: Bool -> [LImportDecl GhcPs] -> [ImportView]
importViews implicitPrelude imports =
  [ImportView "Prelude" "Prelude" False ImportAll | implicitPrelude, "Prelude" `notElem` map ivModule explicit] ++ explicit
  where
    explicit =
      [ ImportView name (maybe name (T.pack . moduleNameString . unLoc) (ideclAs i)) (ideclQualified i /= NotQualified) items
      | L _ i <- imports
      , let name = T.pack (moduleNameString (unLoc (ideclName i)))
            items = case ideclImportList i of
              Nothing -> ImportAll
              Just (Exactly, L _ ies) -> ImportOnly (concatMap (names . unLoc) ies) (any (dots . unLoc) ies)
              Just (EverythingBut, L _ ies) -> ImportHiding (concatMap (names . unLoc) ies) ]
    names ie = map rdrOcc (ieNames ie)
    dots ie = case ie of
      IEThingAll{} -> True
      IEThingWith _ _ IEWildcard{} _ -> True
      _ -> False

-- ---------------------------------------------------------------------------
-- Generic queries (no syb in the boot libraries)

everything :: forall r. (forall d. Data d => d -> Maybe [r]) -> (forall d. Data d => d -> [r])
everything f = go
  where
    go :: forall d. Data d => d -> [r]
    go x = case f x of
      Just rs -> rs
      Nothing -> concat (gmapQ go x)

-- | Every unqualified name mentioned anywhere in a term.
mentionedNames :: Data a => a -> S.Set Text
mentionedNames = S.fromList . everything q
  where
    q :: forall d. Data d => d -> Maybe [Text]
    q d = case cast d of
      Just (r :: RdrName) -> Just (case r of
        Unqual occ -> [T.pack (occNameString occ)]
        _ -> [])
      Nothing -> Nothing

-- ---------------------------------------------------------------------------
-- Names

curlyKeywords :: [Text]
curlyKeywords = ["fn", "match", "rec", "mdo", "forall", "pattern"]

rdrOcc :: RdrName -> Text
rdrOcc r = T.pack (occNameString (occOf r))

occOf :: RdrName -> OccName
occOf r = case r of
  Exact n -> getOccName n
  _ -> rdrNameOcc r

isSym :: RdrName -> Bool
isSym = isSymOcc . occOf

rdrText :: RdrName -> M Text
rdrText r = do
  let occ = rdrOcc r
  when (isReserved occ) (unsupported ("the name " <> occ <> " is reserved for the emitter"))
  pure $ case r of
    Qual m _ -> T.pack (moduleNameString m) <> "." <> occ
    Exact _ | occ == "List" -> "[]"   -- the type constructor written @[]@
    _ -> occ
  where
    isReserved o = case T.stripPrefix "__arg" o of
      Just rest -> not (T.null rest) && T.all isDigit rest
      Nothing -> False

needsEscape :: RdrName -> Bool
needsEscape r = case r of
  Unqual _ -> rdrOcc r `elem` curlyKeywords
  _ -> False

-- | An operator symbol where curly expects an operator: @:@ and @::@ are
-- swapped, and a symbol that would start a comment is written in backquotes.
symText :: RdrName -> M Text
symText r = do
  t <- rdrText r
  pure $ if rdrOcc r == ":" then "::"
         else if "//" `T.isPrefixOf` rdrOcc r || "/*" `T.isPrefixOf` rdrOcc r then "`" <> t <> "`"
         else t

-- | A name in infix position.
infixName :: RdrName -> M Doc
infixName r
  | rdrOcc r `elem` ["@", "~", "..", "\\", "=>", "->", "<-", "=", "|"] = unsupported ("operator named " <> rdrOcc r)
  | isSym r = text <$> symText r
  | otherwise = (\t -> text ("`" <> t <> "`")) <$> rdrText r

-- | A name used as an expression.
varExpr :: RdrName -> M Doc
varExpr r
  | isSym r = parenSym <$> symText r
  | needsEscape r = (\t -> text ("(`" <> t <> "`)")) <$> rdrText r
  | otherwise = text <$> rdrText r

-- | An operator in parentheses.  A hash directly after the parenthesis
-- would make the bracket of an unboxed tuple where those are switched on.
parenSym :: Text -> Doc
parenSym t
  | "#" `T.isPrefixOf` t = text ("( " <> t <> " )")
  | otherwise = text ("(" <> t <> ")")

-- | A name in a binding position or any other non-expression name position.
binderName :: RdrName -> M Doc
binderName r
  | isSym r = parenSym <$> symText r
  | needsEscape r = (\t -> text ("`" <> t <> "`")) <$> rdrText r
  | otherwise = text <$> rdrText r

-- | A variable where the grammar wants @vname@: no operators.
plainVar :: Text -> RdrName -> M Doc
plainVar what r
  | isSym r = unsupported ("operator as " <> what)
  | otherwise = binderName r

-- ---------------------------------------------------------------------------
-- Fixities and scopes

toFix :: Fixity -> Fix
toFix (Fixity _ p d) = Fix p (case d of { InfixL -> AssocL; InfixR -> AssocR; InfixN -> AssocN })

fixitySigs :: [LSig GhcPs] -> [(Text, Fix)]
fixitySigs sigs = [(rdrOcc n, toFix f) | L _ (FixSig _ (FixitySig _ ns f)) <- sigs, L _ n <- ns]

-- | The names bound at the top level, with their declared or default fixity.
moduleFixities :: HsModule GhcPs -> M.Map Text Fix
moduleFixities m = M.union (M.fromList declared) (M.fromList [(n, defaultFix) | n <- bound])
  where
    decls = map unLoc (hsmodDecls m)
    declared = fixitySigs ([L l s | L l (SigD _ s) <- hsmodDecls m] ++ concat [tcdSigs c | TyClD _ c@ClassDecl{} <- decls])
    bound = concatMap names decls
    names d = case d of
      ValD _ b -> map rdrOcc (collectHsBindsBinders CollNoDictBinders (unitBag (noLocA b)))
      TyClD _ ClassDecl{ tcdSigs = sigs } -> [rdrOcc n | L _ (ClassOpSig _ _ ns _) <- sigs, L _ n <- ns]
      TyClD _ DataDecl{ tcdDataDefn = defn } -> concatMap conNames (dataCons defn)
      ForD _ fd -> [rdrOcc (unLoc (fd_name fd))]
      _ -> []
    conNames (L _ c) = case c of
      ConDeclH98{ con_name = L _ n, con_args = args } -> rdrOcc n : case args of
        RecCon (L _ fs) -> [rdrOcc (unLoc (foLabel (unLoc f))) | L _ fld <- fs, f <- cd_fld_names fld]
        _ -> []
      ConDeclGADT{ con_names = ns } -> map (rdrOcc . unLoc) (NE.toList ns)
      XConDecl{} -> []

dataCons :: HsDataDefn GhcPs -> [LConDecl GhcPs]
dataCons defn = case dd_cons defn of
  NewTypeCon c -> [c]
  DataTypeCons _ cs -> cs

-- | Bring local binders into scope: they shadow imported operators and have
-- the fixity declared in the same group, or the default one.
withBinders :: [(Text, Fix)] -> [RdrName] -> M a -> M a
withBinders declared names =
  local (\env -> env { envLocal = M.union (M.fromList [(n, fixOf n) | n <- map rdrOcc names]) (envLocal env) })
  where
    fixOf n = fromMaybe defaultFix (lookup n declared)

withPats :: [LPat GhcPs] -> M a -> M a
withPats ps = withBinders [] (concatMap (collectPatBinders CollNoDictBinders) ps)

withLocalBinds :: HsLocalBinds GhcPs -> M a -> M a
withLocalBinds binds = case binds of
  HsValBinds _ (ValBinds _ _ sigs) -> withBinders (fixitySigs sigs) (collectLocalBinders CollNoDictBinders binds)
  _ -> id

lookupFix :: RdrName -> M (Either Resolution Fix)
lookupFix r = do
  env <- ask
  pure $ case r of
    Unqual _ | Just f <- M.lookup (rdrOcc r) (envLocal env) -> Right f
    _ -> topLevelFix env r

-- | The fixity of a name that no local binding shadows: bound by the module
-- itself, given by the user, or imported.
topLevelFix :: Env -> RdrName -> Either Resolution Fix
topLevelFix env r = case r of
  Unqual _ | Just f <- own -> Right f
           | otherwise -> imported Nothing
  Qual q _ | Just (T.pack (moduleNameString q)) == envName env, Just f <- own -> Right f
           | otherwise -> imported (Just (T.pack (moduleNameString q)))
  _ -> imported Nothing
  where
    occ = rdrOcc r
    own = M.lookup occ (envModule env)
    imported q = case M.lookup occ (envUser env) of
      Just f -> Right f
      Nothing -> case resolveFixity (envImports env) q occ of
        Resolved f -> Right f
        other -> Left other

-- ---------------------------------------------------------------------------
-- Comments and items

posOf :: SrcSpan -> (Int, Int)
posOf = fromMaybe (0, 0) . spanStart

-- | The source text of a node.
sourceOf :: SrcSpan -> M Text
sourceOf sp = case (spanStart sp, spanEnd sp) of
  (Just s, Just e) -> do
    pd <- asks envParsed
    pure (sliceSpan pd s e)
  _ -> unsupported "node without a source position"

-- | 'Leftover': a comment from inside an item, written after it.
data CommentPlace = Leading | Trailing | Leftover

-- | Translate comments.  The flag threads "inside a Haddock comment made of
-- line comments" from one line to the next.
commentText :: CommentPlace -> Bool -> Comment -> (Bool, Text)
commentText place inDoc c = case cmKind c of
  LineComment ->
    let (dashes, rest) = T.span (== '-') (cmText c)
        extra = T.drop 2 dashes
        body = if T.null extra then rest else " " <> extra <> rest
        spaced t = case T.uncons t of
          Just (ch, _) | not (isSpace ch) -> " " <> t
          _ -> t
    in if T.null extra && " |" `T.isPrefixOf` rest then (True, "///" <> spaced (T.drop 2 rest))
       else if T.null extra && " ^" `T.isPrefixOf` rest then case place of
         Trailing -> (False, "//^" <> spaced (T.drop 2 rest))
         Leading -> (False, "// ^" <> T.drop 2 rest)
         -- after the item it would document the item
         Leftover -> (False, "//" <> spaced (T.dropWhile (== ' ') (T.drop 2 rest)))
       else if inDoc then (True, "///" <> spaced body)
       else (False, "//" <> spaced body)
  BlockComment
    | "{-#" `T.isPrefixOf` t, "#-}" `T.isSuffixOf` t -> (False, t)
    | otherwise ->
        let inner = escape (T.dropEnd 2 (T.drop 2 t))
        in case T.uncons inner of
             Just ('|', doc) -> (False, "/**" <> guardStart doc <> "*/")
             _ -> (False, "/*" <> guardStart inner <> "*/")
    where
      t = cmText c
      escape = T.replace "*/" "* /" . T.replace "/*" "/ *"
      guardStart x = case T.uncons x of
        Just (ch, _) | ch == '*' || ch == '/' -> " " <> x
        _ -> x

-- | Comments that start before a position, as lines; blank lines of the
-- source between them are kept.
takeLeading :: (Int, Int) -> M [Doc]
takeLeading = takeComments Leading

takeLeftover :: (Int, Int) -> M [Doc]
takeLeftover = takeComments Leftover

takeComments :: CommentPlace -> (Int, Int) -> M [Doc]
takeComments place at = do
  st <- get
  let (before, after) = span (\c -> cmStart c < at) (stComments st)
  put st { stComments = after }
  cpp <- asks (ES.member LE.Cpp . pdExtensions . envParsed)
  pure (go cpp False Nothing before)
  where
    go _ _ _ [] = []
    go cpp inDoc prev (c : cs) =
      let adjacent = maybe False (\p -> fst (cmStart c) == p + 1) prev
          gap = maybe False (\p -> fst (cmStart c) > p + 1) prev
          (inDoc', t) = commentText place (inDoc && adjacent) c
          -- the preprocessor joins a line that ends in a backslash with the
          -- next one: that has to be an empty line, as it is in the source
          joins = cpp && cmKind c == LineComment && "\\" `T.isSuffixOf` cmText c
      in [emptyDoc | gap] ++ commentLine t : [emptyDoc | joins] ++ go cpp (inDoc' && not joins) (Just (fst (cmEnd c))) cs

-- | A comment that follows a position on the same line.
takeTrailing :: (Int, Int) -> M [Text]
takeTrailing at = do
  st <- get
  case stComments st of
    (c : rest) | fst (cmStart c) == fst at, cmStart c >= at -> do
      put st { stComments = rest }
      pure [snd (commentText Trailing False c)]
    _ -> pure []

commentsWithin :: SrcSpan -> M [Comment]
commentsWithin sp = case (spanStart sp, spanEnd sp) of
  (Just s, Just e) -> gets (filter (\c -> cmStart c >= s && cmStart c < e) . stComments)
  _ -> pure []

dropCommentsWithin :: SrcSpan -> M ()
dropCommentsWithin sp = case (spanStart sp, spanEnd sp) of
  (Just s, Just e) -> modify (\st -> st { stComments = filter (\c -> cmStart c < s || cmStart c >= e) (stComments st) })
  _ -> pure ()

-- | An item with the comments before it and the comment at the end of its line.
item :: SrcSpan -> M Doc -> M Doc
item = itemWith id

-- | An item of a sequence that is separated by line breaks.
lineItem :: SrcSpan -> M Doc -> M Doc
lineItem = itemWith guardLineStart

itemWith :: (Doc -> Doc) -> SrcSpan -> M Doc -> M Doc
itemWith f sp act = case (spanStart sp, spanEnd sp) of
  (Just s, Just e) -> do
    lead <- takeLeading s
    d <- act
    trail <- takeTrailing e
    pure (vcat (lead ++ [foldl withTrailingComment (f d) trail]))
  _ -> f <$> act

-- | An item that a @-- ^@ comment can document (a constructor, a field):
-- the comment may also stand on the lines after the item, and may continue
-- over several lines.
docItem :: SrcSpan -> M Doc -> M Doc
docItem sp act = case (spanStart sp, spanEnd sp) of
  (Just s, Just e) -> do
    lead <- takeLeading s
    d <- act
    trail <- takeTrailing e
    pending <- gets stComments
    pd <- asks envParsed
    let ownLine c = T.all isSpace (sliceSpan pd (fst (cmStart c), 1) (cmStart c))
        isCaret c = cmKind c == LineComment && " ^" `T.isPrefixOf` T.dropWhile (== '-') (cmText c)
                    && T.length (T.takeWhile (== '-') (cmText c)) == 2
        isPlain c = cmKind c == LineComment && not (any (`T.isPrefixOf` T.dropWhile (== '-') (cmText c)) [" ^", " |"])
        continuation prevLine cs = case cs of
          (c : rest) | isPlain c, fst (cmStart c) == prevLine + 1 -> c : continuation (prevLine + 1) rest
          _ -> []
        (first, start) = case (trail, pending) of
          -- on the line after the item; a later one belongs to something else
          ([], c : _) | isCaret c, fst (cmStart c) == fst e + 1, ownLine c -> ([c], Just (fst (cmStart c)))
          ([t], _) | "//^" `T.isPrefixOf` t -> ([], Just (fst e))
          _ -> ([], Nothing)
        more = maybe [] (\l -> continuation l (drop (length first) pending)) start
    modify (\st -> st { stComments = drop (length first + length more) (stComments st) })
    let d' = foldl withTrailingComment d (trail ++ [snd (commentText Trailing False c) | c <- first])
    pure (vcat (lead ++ [d'] ++ [commentLine (snd (commentText Leading False c)) | c <- more]))
  _ -> act

-- | A line that starts with a backquoted name continues the previous
-- line, and a @{@ at the start of a line after an expression statement is an
-- error; an explicit @;@ in front avoids both.
guardLineStart :: Doc -> Doc
guardLineStart d = case T.uncons (T.stripStart (firstLine d)) of
  Just (c, _) | c == '`' || (c == '{' && not ("{-#" `T.isPrefixOf` T.stripStart (firstLine d))) -> text "; " <> d
  _ -> d
  where
    firstLine = T.takeWhile (/= '\n') . render

-- | Items one below the other; a blank line of the source between two items
-- is kept as one blank line.  The preprocessor directives between the items
-- are written between them.
itemsV :: [(SrcSpan, M Doc)] -> M [Doc]
itemsV = go 0 Nothing
  where
    go depth prevEnd [] = directivesAfter prevEnd depth
    go depth prevEnd' ((sp, act) : rest) = do
      let prevEnd = fmap fst prevEnd'
      (dirs, depth') <- directivesBefore (isNothing prevEnd) depth sp
      pending <- gets stComments
      let start = posOf sp
          firstLine = case pending of
            (c : _) | cmStart c < start -> fst (cmStart c)
            _ -> fst start
          blank = maybe False (\p -> firstLine > p + 1) prevEnd
      d <- lineItem sp act
      -- comments inside the item that nothing took
      left <- maybe (pure []) takeLeftover (spanEnd sp)
      directivesClaimed sp
      ds <- go depth' (spanEnd sp) rest
      pure (dirs ++ [emptyDoc | blank, null dirs] ++ d : map indent left ++ ds)

-- | A sequence whose items take care of their own comments, with the
-- directives between them.
sequenceWithDirectives :: [(SrcSpan, M Doc)] -> M [Doc]
sequenceWithDirectives = go Nothing 0
  where
    go prevEnd depth [] = directivesAfter prevEnd depth
    go prevEnd depth ((sp, act) : rest) = do
      (dirs, depth') <- directivesBefore (isNothing prevEnd) depth sp
      d <- act
      directivesClaimed sp
      ds <- go (spanEnd sp) depth' rest
      pure (dirs ++ d : ds)

-- | The directives in front of an item of a sequence, each after the
-- comments that precede it.  The number counts the conditionals that the
-- sequence has open.  In front of the first item only the directives after
-- the word that opens the sequence belong to it.
directivesBefore :: Bool -> Int -> SrcSpan -> M ([Doc], Int)
directivesBefore first depth sp = case spanStart sp of
  Nothing -> pure ([], depth)
  Just (line, _) -> go depth
    where
      go d = do
        dirs <- gets stDirs
        ls <- asks (pdLines . envParsed)
        case dirs of
          (x@(l, _) : _) | l < line, not first || opensSequence ls l -> do
            (doc, d') <- takeDirective d x
            (more, d'') <- go d'
            pure (doc ++ more, d'')
          _ -> pure ([], d)

-- | Is the code in front of the line the word that opens a sequence of
-- items?
opensSequence :: IM.IntMap Text -> Int -> Bool
opensSequence ls l = case dropWhile skipped [T.strip (IM.findWithDefault "" k ls) | k <- [l - 1, l - 2 .. 1]] of
  (t : _) -> any (`isWordSuffixOf` code t) ["where", "of", "do", "mdo", "rec", "let", "\\case", "\\cases", "{"]
  [] -> False
  where
    skipped t = passable (IM.fromList [(1, t)]) 1 1
    code t = T.stripEnd (fst (T.breakOn " --" t))
    w `isWordSuffixOf` t = case T.stripSuffix w t of
      Just before -> T.null before || not (isIdChar (T.last before)) || not (isIdChar (T.head w))
      Nothing -> False
    isIdChar c = isAlphaNum c || c == '_' || c == '\''

-- | Do the lines hold nothing but blanks, line comments and directives?
passable :: IM.IntMap Text -> Int -> Int -> Bool
passable ls from to = all ok [T.strip (IM.findWithDefault "" k ls) | k <- [from .. to]]
  where ok t = T.null t || "--" `T.isPrefixOf` t || "#" `T.isPrefixOf` t

-- | After the last item of a sequence: the directives that close the
-- conditionals the sequence has open.  Code between the item and such a
-- directive is in the conditional and not in the sequence.
directivesAfter :: Maybe (Int, Int) -> Int -> M [Doc]
directivesAfter end depth
  | depth <= 0 = pure []
  | otherwise = do
      dirs <- gets stDirs
      ls <- asks (pdLines . envParsed)
      let tailOk (l, c) = let t = T.strip (T.drop (c - 1) (IM.findWithDefault "" l ls)) in T.null t || "--" `T.isPrefixOf` t
          reaches l = maybe True (\e -> tailOk e && passable ls (fst e + 1) (l - 1)) end
      case dirs of
        (x@(l, _) : _) | directiveDepth x /= Just 1, reaches l -> do
          (doc, d') <- takeDirective depth x
          more <- directivesAfter Nothing d'
          pure (doc ++ more)
        (x : _) -> misplaced (fst x)
        [] -> abandon (AbOther "a preprocessor conditional is not closed where it was opened")

-- | A directive where curly has no place for one: the declaration around
-- it is kept as raw Haskell, and outside a declaration the module is not
-- converted.
misplaced :: Int -> M a
misplaced l = do
  inDecl <- asks envInDecl
  if inDecl
    then unsupported "preprocessor directive that is not between declarations, statements or alternatives"
    else abandon (AbDirective l)

takeDirective :: Int -> Directive -> M ([Doc], Int)
takeDirective depth x@(l, ls) = do
  depth' <- case directiveDepth x of
    Just k | depth + k >= 0 -> pure (depth + k)
    Nothing | depth > 0 -> pure depth
    _ -> misplaced l
  cs <- takeLeading (l, 1)
  modify (\st -> st { stDirs = drop 1 (stDirs st) })
  pure (cs ++ [verbatimLines (map (T.dropWhileEnd (== '\r')) ls)], depth')

-- | After an item: a directive inside it that no sequence has taken stands
-- where curly has no place for one.
directivesClaimed :: SrcSpan -> M ()
directivesClaimed sp = case spanEnd sp of
  Nothing -> pure ()
  Just (line, _) -> do
    dirs <- gets stDirs
    case dirs of
      ((l, _) : _) | l <= line -> misplaced l
      _ -> pure ()

-- ---------------------------------------------------------------------------
-- Module

-- The switches curly's parser refuses in a file header, read the way it
-- reads them: LANGUAGE names and the -X flags of OPTIONS_GHC.
checkHeaderPragmas :: M ()
checkHeaderPragmas = do
  cs <- gets stComments
  forM_ cs $ \c -> case cmKind c of
    BlockComment | "{-#" `T.isPrefixOf` cmText c ->
      forM_ (extensionSwitches (cmText c)) $ \(e, on) -> do
        when (not on && e == "LexicalNegation") (abandon (AbOther "the file says NoLexicalNegation"))
    _ -> pure ()

moduleDoc :: HsModule GhcPs -> M Doc
moduleDoc m = do
  checkHeaderPragmas
  hdr <- case hsmodName m of
    Nothing -> pure []
    Just (L l name) -> do
      macro <- maybe (pure False) (usesMacro . getLocA) (hsmodExports m)
      when macro (abandon (AbOther "the export list uses a preprocessor macro that is not a single token"))
      d <- item (locA l) (pure emptyDoc)   -- the comments and pragmas of the file header
      w <- case hsmodDeprecMessage (hsmodExt m) of
        Nothing -> pure emptyDoc
        Just lw -> do
          dropCommentsWithin (getLocA lw)
          (text " " <>) . text <$> sourceOf (getLocA lw)
      e <- case hsmodExports m of
        Nothing -> pure emptyDoc
        Just (L _ ies) -> (text " " <>) <$> entityList ies
      pure [d <> text ("module " <> T.pack (moduleNameString name)) <> w <> e]
  -- a directive in the module header
  let firstItem = minimum ((maxBound, maxBound) : map posOf ([locA l | L l _ <- hsmodImports m] ++ [locA l | L l _ <- hsmodDecls m]))
  inHeader <- gets (takeWhile ((< fst firstItem) . fst) . stDirs)
  case inHeader of
    ((l, _) : _) | not (null hdr) -> abandon (AbDirective l)
    _ -> pure ()
  -- an item that was not parsed is written as a declaration
  let headerEnd = maximum (0 : [fst e | Just e <- [spanEnd . getLocA =<< hsmodName m, spanEnd . getLocA =<< hsmodExports m]])
      lastImport = maximum (0 : [fst e | L l _ <- hsmodImports m, Just e <- [spanEnd (locA l)]])
  early <- gets (filter ((<= max headerEnd lastImport) . fst) . stChunks)
  unless (null early) (abandon (AbOther "a part of the module header or of the imports is not Haskell before the preprocessor has run"))
  imps <- itemsV [(locA l, importItem (locA l) i) | L l i <- hsmodImports m]
  decls <- topDecls (hsmodDecls m)
  unclaimed <- gets stDirs
  case unclaimed of
    ((l, _) : _) -> abandon (AbDirective l)
    [] -> pure ()
  rest <- takeLeading (maxBound, maxBound)
  let sections = filter (not . null) [hdr, imps, decls, rest]
  pure (vcat (concat (punctuateBlank sections)))
  where
    punctuateBlank (a : b : more) = (a ++ [emptyDoc]) : punctuateBlank (b : more)
    punctuateBlank xs = xs

importItem :: SrcSpan -> ImportDecl GhcPs -> M Doc
importItem sp i = do
  macro <- usesMacro sp
  when macro (abandon (AbOther "an import uses a preprocessor macro that is not a single token"))
  late <- asks envLateImports
  if late then rawDecl sp "import after the declarations of another branch of a preprocessor conditional" i
  -- in curly `import M as N` is a qualified import
  else if ideclQualified i == NotQualified && isJust (ideclAs i)
    then rawDecl sp "unqualified import with an alias" i
    else importDoc i

-- | Does the source text of a node mention a macro that is not a single token?
usesMacro :: SrcSpan -> M Bool
usesMacro sp = do
  env <- ask
  pure $ case (envMacros env, spanStart sp, spanEnd sp) of
    -- a directive is for the preprocessor in any case
    (ms@(_ : _), Just s, Just e) -> mentions ms (blankDirectives (sliceSpan (envParsed env) s e))
    _ -> False

-- | An export or import list: on one line when short, else one entry per line.
entityList :: [LIE GhcPs] -> M Doc
entityList ies = do
  ds <- forM ies (\(L l ie) -> item (locA l) (ieDoc ie))
  pure $ if all isSingleLine ds && not (any hasComment ds) && sum (map width ds) + 2 * length ds <= 80
    then text "(" <> commaSep ds <> text ")"
    else vcat [text "(", indent (vcat (map (<> text ",") ds)), text ")"]

ieDoc :: IE GhcPs -> M Doc
ieDoc ie = case ie of
  IEVar _ (L _ n) -> wrapped n
  IEThingAbs _ (L _ n) -> wrapped n
  IEThingAll _ (L _ n) -> (<> text "(..)") <$> wrapped n
  IEThingWith _ (L _ n) wc subs -> do
    hd <- wrapped n
    ss <- mapM (wrapped . unLoc) subs
    let ss' = case wc of
          NoIEWildcard -> ss
          IEWildcard i -> take i ss ++ [text ".."] ++ drop i ss
    pure (hd <> text "(" <> commaSep ss' <> text ")")
  IEModuleContents _ (L _ mn) -> pure (text ("module " <> T.pack (moduleNameString mn)))
  _ -> abandon (AbOther "Haddock section in an export list")
  where
    wrapped :: IEWrappedName GhcPs -> M Doc
    wrapped w = case w of
      IEName _ (L _ r) -> binderName r
      IEPattern _ (L _ r) -> (text "pattern " <>) <$> binderName r
      IEType _ (L _ r) -> (text "type " <>) <$> binderName r

importDoc :: ImportDecl GhcPs -> M Doc
importDoc i = do
  lst <- case ideclImportList i of
    Nothing -> pure emptyDoc
    Just (interp, L _ ies) -> do
      d <- entityList ies
      pure (text (case interp of { Exactly -> " "; EverythingBut -> " hiding " }) <> d)
  pkg <- case ideclPkgQual i of
    NoRawPkgQual -> pure []
    RawPkgQual sl -> case sl_st sl of
      SourceText s -> pure [T.pack s]
      NoSourceText -> pure [T.pack (show (unpackFS (sl_fs sl)))]
  let ws = ["import"]
        ++ ["{-# SOURCE #-}" | ideclSource i == IsBoot]
        ++ ["safe" | ideclSafe i]
        -- the alias alone says `qualified` when there is no list
        ++ ["qualified" | ideclQualified i /= NotQualified, isNothing (ideclAs i) || isJust (ideclImportList i)]
        ++ pkg
        ++ [T.pack (moduleNameString (unLoc (ideclName i)))]
        ++ concat [["as", T.pack (moduleNameString a)] | Just (L _ a) <- [ideclAs i]]
  pure (text (T.unwords ws) <> lst)

-- ---------------------------------------------------------------------------
-- Top-level declarations

topDecls :: [LHsDecl GhcPs] -> M [Doc]
topDecls = itemsV' . group
  where
    -- a signature directly followed by the binding of the same single name
    group (d1@(L l1 (SigD _ sig)) : d2@(L l2 (ValD _ bind)) : rest)
      | Just _ <- inlineCandidate sig bind =
          (combineSrcSpans (locA l1) (locA l2), Left (d1, d2, sig, bind)) : group rest
    group (d : rest) = (getLocA d, Right d) : group rest
    group [] = []
    itemsV' gs = fmap concat (goItems Nothing gs)
    goItems _ [] = (: []) <$> chunksBefore maxBound
    goItems prevEnd ((sp, g) : rest) = do
      chunks <- chunksBefore (fst (posOf sp))
      between <- gets (any (\(l, _) -> maybe False ((l <=) . fst) (spanEnd sp)) . stChunks)
      pending <- gets stComments
      let start = posOf sp
          firstLine = case pending of
            (c : _) | cmStart c < start -> fst (cmStart c)
            _ -> fst start
          blank = maybe False (\p -> firstLine > p + 1) prevEnd
      macro <- usesMacro sp
      ds <- case g of
        Right d -> (: []) <$> topDecl d
        Left (d1, d2, sig, bind) -> do
          r <- if macro || between then pure (Left "") else attempt (local (\e -> e { envInDecl = True }) (lineItem sp (inlineFn (getLocA d1) sig bind) <* directivesClaimed sp))
          case r of
            Right d -> pure [d]
            Left _ -> do
              a <- topDecl d1
              mid <- chunksBefore (fst (posOf (getLocA d2)))
              b <- topDecl d2
              pure (a : mid ++ [b])
      left <- maybe (pure []) takeLeftover (spanEnd sp)
      directivesClaimed sp
      more <- goItems (fmap fst (spanEnd sp)) rest
      pure (chunks : ([emptyDoc | blank] ++ ds ++ map indent left) : more)

-- | The unparsed top-level items in front of a line, as raw blocks, each
-- after the comments in front of it.
chunksBefore :: Int -> M [Doc]
chunksBefore line = do
  chunks <- gets stChunks
  case chunks of
    ((l, ls) : more) | l < line -> do
      lexNeg <- asks envLexNeg
      unless lexNeg $ forM_ (looseMinus ls) $ \i -> abandon (AbRawNegation (l + i, 1))
      let body = T.unlines ls
          (open, close) = if "|]" `T.isInfixOf` body then ("[hs:RAW|", "|RAW]") else ("[hs|", "|]")
      when ("|RAW]" `T.isInfixOf` body) (abandon (AbOther "raw declaration contains |RAW]"))
      cs <- takeLeading (l, 1)
      modify (\st -> st { stChunks = more, stRaw = (l, "not Haskell before the preprocessor has run") : stRaw st })
      rest <- chunksBefore line
      pure (cs ++ [emptyDoc, verbatimLines ([open] ++ map (T.dropWhileEnd (== '\r')) ls ++ [close]), emptyDoc] ++ rest)
    _ -> pure []

topDecl :: LHsDecl GhcPs -> M Doc
topDecl ld@(L l _) = do
  macro <- usesMacro sp
  r <- if macro
    then pure (Left "use of a preprocessor macro that is not a single token")
    else attempt (local (\e -> e { envInDecl = True }) (lineItem sp (declDoc ld) <* directivesClaimed sp))
  case r of
    Right doc -> pure doc
    Left why -> lineItem sp (rawDecl sp why ld)
  where
    sp = locA l

rawDecl :: Data a => SrcSpan -> Text -> a -> M Doc
rawDecl sp why node = do
  lexNeg <- asks envLexNeg
  unless lexNeg (checkRawNegation node)
  (s, e) <- case (spanStart sp, spanEnd sp) of
    (Just s, Just e) -> pure (s, e)
    _ -> abandon (AbOther "declaration without a source position")
  pd <- asks envParsed
  -- the directives inside the declaration are part of its text, and so are
  -- the ones after it that close the conditionals it opens
  dirs <- gets stDirs
  let (inside, after) = span ((<= fst e) . fst) dirs
      closing d xs = case xs of
        (x : more) | d > 0, Just k <- directiveDepth x, k <= 0 -> x : closing (d + k) more
                   | d > 0, Nothing <- directiveDepth x -> x : closing d more
        _ -> []
      opened = sum [k | x <- inside, Just k <- [directiveDepth x]]
      closers' = closing opened after
      end = case reverse closers' of
        ((l, dls) : _) -> Just (l + length dls - 1)
        [] -> Nothing
  modify (\st -> st { stDirs = drop (length inside + length closers') dirs })
  let -- GHC's span of a declaration written with explicit braces can stop
      -- short of the closing brace
      closers = T.takeWhile (\c -> c == '}' || c == ' ' || c == ';') (sliceSpan pd e (fst e, maxBound))
      extra = T.length (T.dropWhileEnd (/= '}') closers)
      body = T.replicate (snd s - 1) " " <> case end of
        Nothing -> sliceSpan pd s (fst e, snd e + extra)
        Just l -> sliceSpan pd s (l, maxBound)
      ls = T.lines body
      (open, close) = if "|]" `T.isInfixOf` body then ("[hs:RAW|", "|RAW]") else ("[hs|", "|]")
  when ("|RAW]" `T.isInfixOf` body) (abandon (AbOther "raw declaration contains |RAW]"))
  dropCommentsWithin sp
  forM_ end $ \l -> modify (\st -> st { stComments = filter (\c -> cmStart c < s || fst (cmStart c) > l) (stComments st) })
  modify (\st -> st { stRaw = (fst s, why) : stRaw st })
  pure (verbatimLines ([open] ++ ls ++ [close]))

-- | A raw block is compiled under @LexicalNegation@.  Its text is
-- not rewritten, so every negation in it has to mean the same under both
-- readings: a literal with the minus sign attached, not followed by an
-- operator that Haskell 2010 would pull under the negation; and no binary
-- minus written like a prefix one (@a -b@).
checkRawNegation :: Data a => a -> M ()
checkRawNegation node = do
  env <- ask
  let fixOf :: LHsExpr GhcPs -> Maybe Fix
      fixOf (L _ (HsVar _ (L _ r))) = either (const Nothing) Just (topLevelFix env r)
      fixOf _ = Nothing
      bad :: forall d. Data d => d -> [(Int, Int)]
      bad = everything q
      q :: forall d. Data d => d -> Maybe [(Int, Int)]
      q d
        | Just (e :: LHsExpr GhcPs) <- cast d = case unLoc e of
            OpApp{} -> Just (chain e)
            NegApp _ inner _ -> Just ([posOf (getLocA e) | not (tightLit e inner)] ++ concat (gmapQ bad (unLoc inner)))
            _ -> Nothing
        | Just (p :: LPat GhcPs) <- cast d = case unLoc p of
            NPat _ lit (Just _) _ -> Just [posOf (getLocA p) | not (tight (getLocA p) (getLocA lit))]
            _ -> Nothing
        | otherwise = Nothing
      tight :: SrcSpan -> SrcSpan -> Bool
      tight outer inner = case (spanStart outer, spanStart inner) of
        (Just (l1, c1), Just (l2, c2)) -> l1 == l2 && c2 == c1 + 1
        _ -> False
      tightLit :: LHsExpr GhcPs -> LHsExpr GhcPs -> Bool
      tightLit e inner = case unLoc inner of
        HsOverLit{} -> tight (getLocA e) (getLocA inner)
        _ -> False
      chain :: LHsExpr GhcPs -> [(Int, Int)]
      chain e =
        let (first, rest) = flattenOps e
            operands = first : map snd rest
            ops = map fst rest
            follow = map Just ops ++ [Nothing]
            operand :: (LHsExpr GhcPs, Maybe (LHsExpr GhcPs)) -> [(Int, Int)]
            operand (o, next) = case unLoc o of
              NegApp _ inner _ ->
                let scopeOk = case next of
                      Nothing -> True
                      Just op -> case fixOf op of
                        Just (Fix p _) -> p <= 6
                        Nothing -> False
                in [posOf (getLocA o) | not (tightLit o inner && scopeOk)]
              _ -> bad (unLoc o)
            minus :: (LHsExpr GhcPs, LHsExpr GhcPs, LHsExpr GhcPs) -> [(Int, Int)]
            minus (l, op, r) = case unLoc op of
              HsVar _ (L _ n) | rdrOcc n == "-" ->
                [posOf (getLocA op) | spanEnd (getLocA op) == spanStart (getLocA r), spanEnd (getLocA l) /= spanStart (getLocA op)]
              _ -> []
        in concatMap operand (zip operands follow) ++ concatMap minus (zip3 operands ops (drop 1 operands))
  case bad node of
    (p : _) -> abandon (AbRawNegation p)
    [] -> pure ()

declDoc :: LHsDecl GhcPs -> M Doc
declDoc (L l d) = case d of
  ValD _ b -> bindDoc b
  SigD _ s -> sigItem (L l s)
  TyClD _ t -> tyClDoc t
  InstD _ (ClsInstD _ i) -> instDoc i
  InstD _ (TyFamInstD _ i) -> tyFamInstDoc "type instance " i
  InstD _ (DataFamInstD _ i) -> dataFamInstDoc "instance " i
  DerivD _ dd -> derivDeclDoc dd
  KindSigD _ (StandaloneKindSig _ (L _ name) k) -> do
    n <- binderName name
    kd <- sigType k
    pure (text "type " <> n <> text " : " <> kd)
  DefD _ (DefaultDecl _ ts) -> do
    ds <- mapM (ty tTop) ts
    pure (text "default (" <> commaSep ds <> text ")")
  ForD _ f -> foreignDoc (locA l) f
  -- names and strings only: the same in curly
  WarningD{} -> text <$> sourceOf (locA l)
  AnnD _ (HsAnnotation _ prov e) -> annDoc prov e
  RuleD _ (HsRules _ rules) -> rulesDoc rules
  SpliceD _ (SpliceDecl _ (L _ s) _) -> case s of
    HsQuasiQuote{} -> spliceDoc (locA l) s
    -- with or without its `$` in the source: curly wants it written
    HsUntypedSpliceExpr _ e -> do
      -- GHC's parser reads any expression at the top level as a splice
      exts <- asks (pdExtensions . envParsed)
      unless (ES.member LE.TemplateHaskell exts) (unsupported "declaration splice in a module without TemplateHaskell")
      (text "$" <>) <$> spliceBody e
  DocD{} -> unsupported "documentation declaration"
  RoleAnnotD _ (RoleAnnotDecl _ (L _ name) roles) -> do
    n <- binderName name
    rs <- mapM (sourceOf . getLocA) roles
    pure (hsep (text "type role" : n : map text rs))

-- | @{-# ANN target expression #-}@; the expression is an operand.
annDoc :: AnnProvenance GhcPs -> LHsExpr GhcPs -> M Doc
annDoc prov e = do
  target <- case prov of
    ValueAnnProvenance (L _ n) -> binderName n
    TypeAnnProvenance (L _ n) -> (text "type " <>) <$> binderName n
    ModuleAnnProvenance -> pure (text "module")
  d <- expr nPost e
  pure (text "{-# ANN " <> target <+> d <> text " #-}")

-- | A @RULES@ pragma: one rule on the line of the pragma, several one a line.
rulesDoc :: [LRuleDecl GhcPs] -> M Doc
rulesDoc rules = do
  rs <- mapM (ruleDoc . unLoc) rules
  pure $ case rs of
    [r] | isSingleLine r -> text "{-# RULES " <> r <> text " #-}"
    _ -> vcat ([text "{-# RULES"] ++ rs ++ [text "  #-}"])

ruleDoc :: RuleDecl GhcPs -> M Doc
ruleDoc (HsRule (_, src) (L _ name) act tyvs tmvs lhs rhs) = do
  let nm = case src of
        SourceText s -> T.pack s
        NoSourceText -> T.pack (show (unpackFS name))
      num n = T.pack (show n)
  phase <- case act of
    AlwaysActive -> pure []
    ActiveBefore _ n -> pure [text ("[~" <> num n <> "]")]
    ActiveAfter _ n -> pure [text ("[" <> num n <> "]")]
    NeverActive -> unsupported "rule that is never active"
    FinalActive -> unsupported "rule that is active in the final phase only"
  tys <- case tyvs of
    Nothing -> pure []
    Just bs -> do
      bds <- mapM (forallBinder . unLoc) bs
      pure [text "forall " <> hsep bds <> text "."]
  tms <- if null tmvs && null tys then pure [] else do
    bds <- forM tmvs $ \(L _ b) -> case b of
      RuleBndr _ (L _ v) -> plainVar "rule variable" v
      RuleBndrSig _ (L _ v) (HsPS _ t) -> do
        vd <- plainVar "rule variable" v
        td <- ty tTop t
        pure (text "(" <> vd <> text " : " <> td <> text ")")
    pure [text "forall " <> hsep bds <> text "."]
  let bound = [v | L _ b <- tmvs, v <- case b of { RuleBndr _ (L _ v) -> [v]; RuleBndrSig _ (L _ v) _ -> [v] }]
  withBinders [] bound $ do
    l <- expr nSeq lhs
    r <- expr nSeq rhs
    pure (hsep ([text nm] ++ phase ++ tys ++ tms ++ [l, text "=", r]))

-- | @instance deriving [strategy] head@
derivDeclDoc :: DerivDecl GhcPs -> M Doc
derivDeclDoc (DerivDecl _ (HsWC _ t) strat ov) = do
  s <- case fmap unLoc strat of
    Nothing -> pure emptyDoc
    Just StockStrategy{} -> pure (text "stock ")
    Just AnyclassStrategy{} -> pure (text "anyclass ")
    Just NewtypeStrategy{} -> pure (text "newtype ")
    Just (ViaStrategy (XViaStrategyPs _ (L _ (HsSig _ HsOuterImplicit{} v)))) -> do
      vd <- ty tApp v
      pure (text "via " <> vd <> text " ")
    Just ViaStrategy{} -> unsupported "deriving via a quantified type"
  prag <- overlapDoc ov
  td <- sigType t
  pure (text "instance deriving " <> s <> prag <> td)

-- | A foreign declaration: everything in front of the name is kept as
-- written (calling convention, safety, entity).
foreignDoc :: SrcSpan -> ForeignDecl GhcPs -> M Doc
foreignDoc sp f = do
  let L nl name = fd_name f
  (s, n) <- case (spanStart sp, spanStart (locA nl)) of
    (Just s, Just n) -> pure (s, n)
    _ -> unsupported "node without a source position"
  pd <- asks envParsed
  let before = T.strip (sliceSpan pd s n)
      (ws, rest) = T.breakOn "\"" (T.strip (fromMaybe before (T.stripSuffix "(" before)))
      -- the entity string, and what follows it: nothing, or a comment
      (str, after) = case T.uncons rest of
        Just ('"', body) -> let (lit, more) = stringEnd body in ("\"" <> lit, more)
        _ -> ("", rest)
      stringEnd t = case T.break (\c -> c == '"' || c == '\\') t of
        (a, b) -> case T.uncons b of
          Just ('"', more) -> (a <> "\"", more)
          Just ('\\', more) -> let (x, y) = stringEnd (T.drop 1 more) in (a <> "\\" <> T.take 1 more <> x, y)
          _ -> (a, "")
      wordsOk = not (null (T.words ws)) && all (T.all (\c -> isAlpha c || c == '_')) (T.words ws)
      afterOk = all (\l -> T.null l || "--" `T.isPrefixOf` l) (map T.strip (T.lines after))
      spec = T.unwords (T.words ws ++ [str | not (T.null str)])
  unless (wordsOk && afterOk && not (T.any (== '\n') str)) (unsupported "foreign declaration form")
  nd <- binderName name
  td <- sigType (fd_sig_ty f)
  pure (text spec <+> nd <> text " : " <> td)

-- ---------------------------------------------------------------------------
-- Bindings and signatures

data DeclItem = DBind (LHsBind GhcPs) | DSig (LSig GhcPs) | DOther SrcSpan (M Doc)

declItemSpan :: DeclItem -> SrcSpan
declItemSpan i = case i of
  DBind b -> getLocA b
  DSig s -> getLocA s
  DOther sp _ -> sp

-- | The members of a binding group in source order, a signature merged into
-- the binding that follows it when the inline form applies.
declGroup :: [LHsBind GhcPs] -> [LSig GhcPs] -> M [Doc]
declGroup = declGroupWith []

-- | With further members (the type and data declarations of a class or
-- instance body), each given with its span.
declGroupWith :: [(SrcSpan, M Doc)] -> [LHsBind GhcPs] -> [LSig GhcPs] -> M [Doc]
declGroupWith others binds sigs =
  itemsV (go (sortOn (posOf . declItemSpan) (map DBind binds ++ map DSig sigs ++ map (uncurry DOther) others)))
  where
    go (DOther sp act : rest) = (sp, act) : go rest
    go (DSig ls@(L _ sig) : DBind lb@(L _ bind) : rest)
      | Just _ <- inlineCandidate sig bind =
          ( combineSrcSpans (getLocA ls) (getLocA lb)
          , do r <- attempt (inlineFn (getLocA ls) sig bind)
               case r of
                 Right d -> pure d
                 Left _ -> do
                   a <- lineItem (getLocA ls) (sigItem ls)
                   b <- lineItem (getLocA lb) (bindDoc bind)
                   pure (vcat [a, b])
          ) : go rest
    go (DSig ls : rest) = (getLocA ls, sigItem ls) : go rest
    -- the clauses of a function are items of their own: a directive can
    -- stand between them
    go (DBind (L _ FunBind{ fun_matches = MG _ (L _ ms@(_ : _ : _)) }) : rest) =
      [(locA l, clauseDoc Nothing m) | L l m <- ms] ++ go rest
    go (DBind (L l b) : rest) = (locA l, bindDoc b) : go rest
    go [] = []

localDecls :: HsLocalBinds GhcPs -> M [Doc]
localDecls binds = case binds of
  EmptyLocalBinds _ -> pure []
  HsValBinds _ (ValBinds _ bs sigs) -> declGroup (bagToList bs) sigs
  HsValBinds _ XValBindsLR{} -> unsupported "renamed bindings"
  HsIPBinds{} -> unsupported "implicit parameter binding"

whereDoc :: HsLocalBinds GhcPs -> M [Doc]
whereDoc binds = case binds of
  EmptyLocalBinds _ -> pure []
  _ -> do
    ds <- localDecls binds
    pure [indent (text "where " <> braces False ds)]

sigDoc :: Sig GhcPs -> M Doc
sigDoc s = case s of
  TypeSig _ names (HsWC _ t) -> typeSig names t
  ClassOpSig _ False names t -> typeSig names t
  ClassOpSig _ True names t -> (text "default " <>) <$> typeSig names t
  FixSig _ (FixitySig _ names (Fixity src _ dir)) -> do
    ns <- mapM (infixName . unLoc) names
    let kw = case dir of { InfixL -> "infixl"; InfixR -> "infixr"; InfixN -> "infix" }
        prec = case src of { SourceText p -> [text (T.pack p)]; NoSourceText -> [] }
    pure (hsep ([text kw] ++ prec ++ [commaSep ns]))
  InlineSig{} -> verbatim
  MinimalSig{} -> verbatim
  SCCFunSig{} -> verbatim
  SpecSig{} -> verbatim
  SpecInstSig{} -> verbatim
  PatSynSig _ names t -> do
    ns <- mapM (binderName . unLoc) names
    td <- sigType t
    pure (text "pattern " <> commaSep ns <> text " : " <> td)
  CompleteMatchSig _ _ Nothing -> verbatim
  CompleteMatchSig{} -> unsupported "COMPLETE pragma with a result type"
  where
    typeSig names t = do
      ns <- mapM (binderName . unLoc) names
      documented <- commentsWithin (getLocA t)
      case t of
        -- arguments with `-- ^` comments: one argument a line, each with its comment
        L _ (HsSig _ HsOuterImplicit{} body)
          | not (null documented), parts@(_ : _ : _) <- arrowParts body -> do
              ds <- mapM (\part -> docItem (getLocA part) (ty tOp part)) parts
              case ds of
                (d : rest) -> pure (vcat ((commaSep ns <> text " : " <> d) : map (\r -> indent (text "-> " <> r)) rest))
                [] -> unsupported "signature without a type"
        _ -> do
          td <- sigType t
          pure (commaSep ns <> text " : " <> td)
    arrowParts t = case unLoc t of
      HsFunTy _ (HsUnrestrictedArrow _) a r -> a : arrowParts r
      _ -> [t]
    verbatim = unsupported "pragma signature outside a located context"

-- | Pragmas are written as they are in the source.
sigItem :: LSig GhcPs -> M Doc
sigItem (L l s) = case s of
  InlineSig{} -> text <$> sourceOf (locA l)
  MinimalSig{} -> text <$> sourceOf (locA l)
  SCCFunSig{} -> text <$> sourceOf (locA l)
  CompleteMatchSig _ _ Nothing -> text <$> sourceOf (locA l)
  CompleteMatchSig _ (L _ names) (Just (L _ t)) -> do
    ns <- mapM (binderName . unLoc) names
    td <- binderName t
    pure (text "{-# COMPLETE " <> commaSep ns <> text " : " <> td <> text " #-}")
  -- the words in front of the types are kept, the types are translated
  SpecSig _ _ ts _ -> do
    src <- sourceOf (locA l)
    let (hd, rest) = T.breakOn "::" src
    when (T.null rest) (unsupported "SPECIALIZE pragma layout")
    ds <- mapM sigType ts
    pure (text (T.unwords (T.words hd)) <> text " : " <> commaSep ds <> text " #-}")
  SpecInstSig _ t -> do
    src <- sourceOf (locA l)
    let (hd, rest) = T.breakOn "instance" src
    when (T.null rest) (unsupported "SPECIALIZE instance pragma layout")
    d <- sigType t
    pure (text (T.unwords (T.words hd)) <> text " instance " <> d <> text " #-}")
  _ -> sigDoc s

bindDoc :: HsBind GhcPs -> M Doc
bindDoc b = case b of
  FunBind{ fun_matches = MG _ (L _ ms) } -> vcat <$> itemsV [(locA l, clauseDoc Nothing m) | L l m <- ms]
  PatBind{ pat_lhs = p, pat_rhs = rhs } -> do
    pd <- pat pTop p
    rhsDoc RhsLet (text "let " <> pd) rhs
  PatSynBind _ ps -> patSynDoc ps
  _ -> unsupported "binding form"

-- | A pattern synonym.  The infix form of the head is written in prefix
-- form: @pattern x :> y = …@ is @pattern (:>)(x, y) = …@.
patSynDoc :: PatSynBind GhcPs GhcPs -> M Doc
patSynDoc (PSB _ (L _ name) args def dir) = do
  n <- binderName name
  let params vs = do
        ds <- mapM (plainVar "parameter of a pattern synonym" . unLoc) vs
        pure (n <> if null ds then emptyDoc else text "(" <> commaSep ds <> text ")")
  hd <- case args of
    PrefixCon _ vs -> params vs
    InfixCon a b -> params [a, b]
    RecCon fs -> do
      ds <- forM fs $ \(RecordPatSynField fo (L _ v)) -> do
        let field = unLoc (foLabel fo)
        when (rdrOcc field /= rdrOcc v) (unsupported "record pattern synonym whose field and variable differ")
        plainVar "field name" field
      pure (n <+> text "{ " <> commaSep ds <> text " }")
  d <- pat pTop def
  case dir of
    ImplicitBidirectional -> pure (text "pattern " <> hd <> text " = " <> d)
    Unidirectional -> pure (text "pattern " <> hd <> text " <- " <> d)
    ExplicitBidirectional (MG _ (L _ ms)) -> do
      cs <- itemsV [(locA l, builderClause m) | L l m <- ms]
      pure ((text "pattern " <> hd <> text " <- " <> d <> text " where") <+> braces False cs)
  where
    -- the builder is always a `fn`, also without parameters
    builderClause m@(Match _ ctxt pats rhs) = case (ctxt, pats) of
      (FunRhs{ mc_fun = L _ f }, []) -> do
        fd <- binderName f
        rhsDoc RhsFn (text "fn " <> fd <> text "()") rhs
      _ -> clauseDoc Nothing m

data Annot = Annot
  { anTyVars :: Maybe [Doc]
  , anParams :: [Doc]       -- ^ one type per parameter
  , anResult :: Doc
  , anCtx    :: [Doc]
  }

-- | One clause of a function, or a variable binding.
clauseDoc :: Maybe Annot -> Match GhcPs (LHsExpr GhcPs) -> M Doc
clauseDoc ann (Match _ ctxt pats rhs) = case ctxt of
  FunRhs{ mc_fun = L _ name, mc_strictness = strict } -> withPats pats $ do
    ps <- mapM fnParam pats
    let annotated = zipWith (\p t -> p <> text ": " <> t) ps (maybe [] anParams ann)
        generics = case ann >>= anTyVars of
          Just tvs -> text "<" <> commaSep tvs <> text ">"
          Nothing -> emptyDoc
        result = case ann of
          Just a -> text ": " <> anResult a <> (if null (anCtx a) then emptyDoc else text " where " <> commaSep (anCtx a))
          Nothing -> emptyDoc
        fnHead n = text "fn " <> n <> generics <> text "(" <> commaSep (if isJust ann then annotated else ps) <> text ")" <> result
    case (pats, strict) of
      ([], SrcStrict) -> do
        when (isJust ann) (unsupported "annotated strict binding")
        n <- plainVar "strict binding" name
        rhsDoc RhsLet (text "let !" <> n) rhs
      ([], _)
        | isBlockBody rhs || isSym name || maybe False needsFn ann -> do
            n <- binderName name
            rhsDoc RhsFn (fnHead n) rhs
        | otherwise -> do
            n <- binderName name
            let ty = maybe emptyDoc (\a -> text ": " <> anResult a) ann
            rhsDoc RhsLet (text "let " <> n <> ty) rhs
      _ -> do
        n <- binderName name
        rhsDoc RhsFn (fnHead n) rhs
  _ -> unsupported "match context"
  where
    needsFn a = isJust (anTyVars a) || not (null (anCtx a))
    isBlockBody (GRHSs _ [L _ (GRHS _ [] e)] _) = isJust (asDo e)
    isBlockBody _ = False

-- | A parameter of @fn@: a pattern; the parentheses Haskell needs around it
-- are the emitter's business.
fnParam :: LPat GhcPs -> M Doc
fnParam p = case unLoc p of
  ParPat _ _ inner _ | not (selfParenthesized inner) -> pat pTop inner
  _ -> pat pTop p
  where
    selfParenthesized q = case unLoc q of
      SigPat{} -> True
      ViewPat{} -> True
      _ -> False

-- | Can this signature and this binding be written as one annotated @fn@?
-- The signature must name exactly the bound variable, the binding
-- must have one clause, and the type must have an arrow for each parameter.
inlineCandidate :: Sig GhcPs -> HsBind GhcPs -> Maybe (HsSigType GhcPs, Match GhcPs (LHsExpr GhcPs))
inlineCandidate sig bind = case (sig, bind) of
  (TypeSig _ [L _ n] (HsWC _ (L _ t)), FunBind{ fun_id = L _ f, fun_matches = MG _ (L _ [L _ m]) })
    | n == f, Just _ <- splitSig t (length (m_pats m)) -> Just (t, m)
  _ -> Nothing

data SplitSig = SplitSig
  { ssTyVars :: Maybe [LHsTyVarBndr Specificity GhcPs]
  , ssCtx    :: [LHsType GhcPs]
  , ssArgs   :: [LHsType GhcPs]
  , ssResult :: LHsType GhcPs
  }

splitSig :: HsSigType GhcPs -> Int -> Maybe SplitSig
splitSig (HsSig _ bndrs body) n = do
  tvs <- case bndrs of
    HsOuterImplicit{} -> Just Nothing
    HsOuterExplicit{ hso_bndrs = bs }
      | not (null bs), all specified bs -> Just (Just bs)
      | otherwise -> Nothing
  let (ctx, body') = case unLoc body of
        HsQualTy _ (L _ cs) b -> (Just cs, b)
        _ -> (Nothing, body)
  case ctx of
    Just [] -> Nothing
    _ -> Just ()
  (args, res) <- arrows n body'
  -- a `let` cannot carry a binding table or constraints
  pure (SplitSig tvs (fromMaybe [] ctx) args res)
  where
    specified (L _ b) = case b of
      UserTyVar _ SpecifiedSpec _ -> True
      KindedTyVar _ SpecifiedSpec _ _ -> True
      _ -> False
    arrows 0 t = Just ([], t)
    arrows k t = case unLoc t of
      HsFunTy _ (HsUnrestrictedArrow _) a r -> do
        (as, res) <- arrows (k - 1 :: Int) r
        Just (a : as, res)
      _ -> Nothing

inlineFn :: SrcSpan -> Sig GhcPs -> HsBind GhcPs -> M Doc
inlineFn sigSpan sig bind = case inlineCandidate sig bind of
  Nothing -> unsupported "not an inline candidate"
  Just (t, m) -> do
    -- `-- ^` comments on the arguments stay where Haddock reads them: in a signature
    documented <- commentsWithin sigSpan
    unless (null documented) (unsupported "signature with documented arguments")
    ss <- maybe (unsupported "signature shape") pure (splitSig t (length (m_pats m)))
    tvs <- traverse (mapM (headBinder . unLoc)) (ssTyVars ss)
    args <- mapM (ty tTop . stripParTy) (ssArgs ss)
    res <- ty tTop (ssResult ss)
    ctx <- mapM (ty tOp) (ssCtx ss)
    let plain = null (m_pats m) && not (clauseIsBlock m)
    if plain && (isJust tvs || not (null ctx))
      then unsupported "annotated value with a binding table or constraints"
      else clauseDoc (Just (Annot tvs args res ctx)) m
  where
    clauseIsBlock (Match _ _ _ (GRHSs _ [L _ (GRHS _ [] e)] _)) = isJust (asDo e)
    clauseIsBlock _ = False

data RhsStyle = RhsFn | RhsLet | RhsAlt

-- | A right-hand side appended to a head: @= e@, a block body, or guards,
-- and the @where@ clause.
rhsDoc :: RhsStyle -> Doc -> GRHSs GhcPs (LHsExpr GhcPs) -> M Doc
rhsDoc style hd (GRHSs _ grhss binds) = withLocalBinds binds $ do
  body <- case grhss of
    [L _ (GRHS _ [] e)]
      | RhsFn <- style, Just stmts <- asDo e -> (hd <+>) <$> blockDoc stmts
      | otherwise -> do
          d <- expr nSeq e
          pure (hd <+> text sep <+> d)
    _ -> do
      gs <- forM grhss $ \(L l (GRHS _ quals e)) -> item (locA l) $ qualsThen quals $ \qs -> do
        d <- expr nSeq e
        pure (text "| " <> commaSep qs <+> text sep <+> d)
      pure (vcat (hd : map indent gs))
  wh <- whereDoc binds
  pure (vcat (body : wh))
  where
    sep = case style of { RhsAlt -> "->"; _ -> "=" }

-- | Guard qualifiers, each in the scope of the ones before it.
qualsThen :: [GuardLStmt GhcPs] -> ([Doc] -> M a) -> M a
qualsThen quals k = go quals []
  where
    go [] acc = k (reverse acc)
    go (L _ q : rest) acc = case q of
      BodyStmt _ e _ _ -> do
        d <- expr nSeq e
        go rest (d : acc)
      BindStmt _ p e -> do
        d <- bindQual p e
        withPats [p] (go rest (d : acc))
      LetStmt _ binds -> do
        d <- letQual binds
        withLocalBinds binds (go rest (d : acc))
      _ -> unsupported "qualifier form"

bindQual :: LPat GhcPs -> LHsExpr GhcPs -> M Doc
bindQual p e = do
  pd <- pat pTop p
  ed <- expr nSeq e
  pure (text "let " <> pd <> text " <- " <> ed)

-- | @let p = e@ as a qualifier: one simple binding.
letQual :: HsLocalBinds GhcPs -> M Doc
letQual binds = case binds of
  HsValBinds _ (ValBinds _ bs []) | [L _ b] <- bagToList bs -> withLocalBinds binds $ case b of
    FunBind{ fun_id = L _ n, fun_matches = MG _ (L _ [L _ (Match _ FunRhs{ mc_strictness = NoSrcStrict } [] (GRHSs _ [L _ (GRHS _ [] e)] (EmptyLocalBinds _)))]) } -> do
      nd <- plainVar "qualifier binder" n
      ed <- expr nSeq e
      pure (text "let " <> nd <> text " = " <> ed)
    PatBind{ pat_lhs = p, pat_rhs = GRHSs _ [L _ (GRHS _ [] e)] (EmptyLocalBinds _) } -> do
      pd <- pat pTop p
      ed <- expr nSeq e
      pure (text "let " <> pd <> text " = " <> ed)
    _ -> unsupported "let qualifier that is not a simple binding"
  _ -> unsupported "let qualifier with several bindings or signatures"

-- ---------------------------------------------------------------------------
-- Type and class declarations

tyClDoc :: TyClDecl GhcPs -> M Doc
tyClDoc t = case t of
  FamDecl{ tcdFam = f } -> famDeclDoc True f
  SynDecl{ tcdLName = L _ name, tcdTyVars = tvs, tcdFixity = fx, tcdRhs = rhs } -> do
    hd <- typeHead name tvs fx
    r <- ty tTop rhs
    pure (text "type " <> hd <> text " = " <> r)
  DataDecl{ tcdLName = L _ name, tcdTyVars = tvs, tcdFixity = fx, tcdDataDefn = defn } -> dataDoc name tvs fx defn
  ClassDecl{} -> classDoc t

typeHead :: RdrName -> LHsQTyVars GhcPs -> LexicalFixity -> M Doc
typeHead name (HsQTvs _ tvs) fx = case (fx, tvs) of
  (Infix, [a, b]) -> do
    ad <- infixBinder (unLoc a)
    bd <- infixBinder (unLoc b)
    op <- tyOpName NotPromoted name
    pure (ad <+> op <+> bd)
  (Infix, _) -> unsupported "infix declaration head with more than two parameters"
  (Prefix, _) -> do
    n <- binderName name
    bs <- mapM (headBinder . unLoc) tvs
    pure (n <> if null bs then emptyDoc else text "<" <> commaSep bs <> text ">")
  where
    infixBinder b = case b of
      UserTyVar _ _ (L _ v) -> plainVar "type variable" v
      KindedTyVar _ _ (L _ v) k -> do
        vd <- plainVar "type variable" v
        kd <- ty tTop k
        pure (text "(" <> vd <> text " : " <> kd <> text ")")

-- | A binder of a declaration head or of a binding table: @a@ or @a: k@.
headBinder :: HsTyVarBndr flag GhcPs -> M Doc
headBinder b = case b of
  UserTyVar _ _ (L _ v) -> plainVar "type variable" v
  KindedTyVar _ _ (L _ v) k -> do
    vd <- plainVar "type variable" v
    kd <- ty tTop k
    pure (vd <> text ": " <> kd)

dataDoc :: RdrName -> LHsQTyVars GhcPs -> LexicalFixity -> HsDataDefn GhcPs -> M Doc
dataDoc name tvs fx defn = do
  hd <- typeHead name tvs fx
  dataDefnDoc "" (if fx == Prefix then Just name else Nothing) hd defn

-- | The definition of a data type or of a data instance.  @inst@ is put
-- behind the keyword (@"instance "@); with a name, the record shorthand
-- applies to a single record constructor of that name.
dataDefnDoc :: Text -> Maybe RdrName -> Doc -> HsDataDefn GhcPs -> M Doc
dataDefnDoc inst shorthand hd defn = do
  when (isJust (dd_ctxt defn)) (unsupported "datatype context")
  when (isJust (dd_cType defn)) (unsupported "CTYPE pragma")
  let (kw, cons) = case dd_cons defn of
        NewTypeCon c -> ("newtype ", [c])
        DataTypeCons False cs -> ("data ", cs)
        DataTypeCons True cs -> ("type data ", cs)
      isGadt c = case unLoc c of { ConDeclGADT{} -> True; _ -> False }
  when (kw == "type data ") (unsupported "type data declaration")
  kind <- case dd_kindSig defn of
    Nothing -> pure emptyDoc
    Just k -> (text " : " <>) <$> ty tTop k
  let start = text (kw <> inst) <> hd <> kind
  body <- case cons of
    [] -> pure start
    _ | all isGadt cons -> do
          cs <- sequenceWithDirectives [(locA l, docItem (locA l) (gadtConDoc c)) | L l c <- cons]
          pure ((start <> text " where") <+> braces False cs)
      | isJust (dd_kindSig defn) -> unsupported "kind signature on a declaration with ordinary constructors"
    [L l (ConDeclH98 _ (L _ cn) False [] Nothing (RecCon (L _ fields)) _)]
      | Just cn == shorthand, not (null fields)
      , kw == "data " || length (concatMap (cd_fld_names . unLoc) fields) == 1 -> do
          fs <- item (locA l) (fieldsDoc fields)
          pure (start <+> fs)
    _ -> do
      cs <- forM cons (\(L l c) -> docItem (locA l) (conDoc c))
      pure $ if all isSingleLine cs && not (any hasComment cs) && width start + sum (map width cs) + 3 * length cs <= 90
        then start <> text " = " <> hcat (punctuate (text " | ") cs)
        else vcat (start : [indent (text (if i == (0 :: Int) then "= " else "| ") <> c) | (i, c) <- zip [0 ..] cs])
  derivs <- mapM (\(L l c) -> item (locA l) (derivingDoc c)) (dd_derivs defn)
  pure (vcat (body : map indent derivs))

-- | A constructor signature of a GADT-style declaration:
-- @A, B : forall a. Show\<a> => a -> !Int -> T\<a>@.
gadtConDoc :: ConDecl GhcPs -> M Doc
gadtConDoc c = case c of
  ConDeclGADT{ con_names = names, con_bndrs = L _ bndrs, con_mb_cxt = cxt, con_g_args = args, con_res_ty = res } -> do
    ns <- mapM (binderName . unLoc) (foldr (:) [] names)
    fa <- case bndrs of
      HsOuterImplicit{} -> pure emptyDoc
      HsOuterExplicit{ hso_bndrs = bs } -> do
        bds <- mapM (forallBinder . unLoc) bs
        pure (text "forall " <> hsep bds <> text ". ")
    cx <- case cxt of
      Nothing -> pure emptyDoc
      Just (L _ cs) -> (<> text " => ") <$> conContext cs
    r <- ty tOp res
    body <- case args of
      PrefixConGADT fields -> do
        fs <- forM fields $ \(HsScaled arrow t) -> do
          f <- fieldType tOp t
          a <- arrowDoc arrow
          pure (f <> a)
        pure (hcat (fs ++ [r]))
      RecConGADT (L _ fields) _ -> do
        fs <- fieldsDoc fields
        pure (fs <+> text "->" <+> r)
    pure (commaSep ns <> text " : " <> fa <> cx <> body)
  ConDeclH98{} -> unsupported "ordinary constructor among GADT constructors"

-- ---------------------------------------------------------------------------
-- Type and data families

-- | A family declaration.  In a class body the keyword @family@ is left out.
famDeclDoc :: Bool -> FamilyDecl GhcPs -> M Doc
famDeclDoc top (FamilyDecl _ info _ (L _ name) tvs fx (L _ res) inj) = do
  hd <- typeHead name tvs fx
  let kw = case info of
        DataFamily -> if top then "data family " else "data "
        _ -> if top then "type family " else "type "
  r <- case (res, inj) of
    (NoSig _, Nothing) -> pure emptyDoc
    (KindSig _ k, Nothing) -> (text " : " <>) <$> ty tTop k
    (TyVarSig _ (L _ b), Just (L _ (InjectivityAnn _ (L _ from) tos))) -> do
      bd <- forallBinder b
      f <- plainVar "type variable" from
      ts <- mapM (plainVar "type variable" . unLoc) tos
      pure (text " = " <> bd <> text " | " <> f <> text " -> " <> hsep ts)
    _ -> unsupported "named result of a type family without an injectivity annotation"
  let start = text kw <> hd <> r
  case info of
    ClosedTypeFamily (Just eqns) -> do
      ds <- itemsV [(locA l, famEqnDoc "" e) | L l e <- eqns]
      pure ((start <> text " where") <+> braces False ds)
    ClosedTypeFamily Nothing -> pure (start <> text " where {}")
    _ -> pure start

-- | The left-hand side of a family instance: explicit binders and the head.
famHead :: FamEqn GhcPs rhs -> M (Doc, Doc)
famHead eq = do
  let L _ name = feqn_tycon eq
  fa <- case feqn_bndrs eq of
    HsOuterImplicit{} -> pure emptyDoc
    HsOuterExplicit{ hso_bndrs = bs } -> do
      bds <- mapM (forallBinder . unLoc) bs
      pure (text "forall " <> hsep bds <> text ". ")
  let args = concat [case a of { HsValArg t -> [Right t]; HsTypeArg _ k -> [Left k]; HsArgPar{} -> [] } | a <- feqn_pats eq]
  hd <- case (feqn_fixity eq, args) of
    (Infix, [Right a, Right b]) -> do
      ad <- ty tApp a
      bd <- ty tApp b
      op <- tyOpName NotPromoted name
      pure (ad <+> op <+> bd)
    (Infix, _) -> unsupported "infix family instance head with more than two arguments"
    (Prefix, _) -> do
      n <- binderName name
      tyApplied n args
  pure (fa, hd)

famEqnDoc :: Text -> TyFamInstEqn GhcPs -> M Doc
famEqnDoc kw eq = do
  (fa, hd) <- famHead eq
  r <- ty tTop (feqn_rhs eq)
  pure (text kw <> fa <> hd <> text " = " <> r)

-- | @kw@ is @"type instance "@ at the top level and @"type "@ in a class or
-- instance body.
tyFamInstDoc :: Text -> TyFamInstDecl GhcPs -> M Doc
tyFamInstDoc kw (TyFamInstDecl _ eq) = famEqnDoc kw eq

dataFamInstDoc :: Text -> DataFamInstDecl GhcPs -> M Doc
dataFamInstDoc inst (DataFamInstDecl eq) = do
  (fa, hd) <- famHead eq
  unless (isEmptyDoc fa) (unsupported "data instance with explicit binders")
  dataDefnDoc inst Nothing hd (feqn_rhs eq)

conDoc :: ConDecl GhcPs -> M Doc
conDoc c = case c of
  ConDeclGADT{} -> unsupported "GADT constructor"
  ConDeclH98{ con_name = L _ name, con_forall = hasForall, con_ex_tvs = tvs, con_mb_cxt = cxt, con_args = args } -> do
    fa <- if hasForall
      then do
        bs <- mapM (forallBinder . unLoc) tvs
        pure (text "forall " <> hsep bs <> text ". ")
      else pure emptyDoc
    cx <- case cxt of
      Nothing -> pure emptyDoc
      Just (L _ cs) -> (<> text " => ") <$> conContext cs
    body <- case args of
      PrefixCon _ fields -> do
        when (isSym name) (unsupported "operator constructor in prefix form")
        n <- binderName name
        fs <- mapM (\(HsScaled _ t) -> fieldType tTop t) fields
        pure (n <> if null fs then emptyDoc else text "(" <> commaSep fs <> text ")")
      RecCon (L _ fields) -> do
        when (isSym name) (unsupported "operator constructor with record syntax")
        n <- binderName name
        fs <- fieldsDoc fields
        pure (n <+> fs)
      InfixCon (HsScaled _ a) (HsScaled _ b) -> do
        ad <- fieldType tApp a
        bd <- fieldType tApp b
        op <- infixName name
        pure (ad <+> op <+> bd)
    pure (fa <> cx <> body)

-- | The context of a constructor: one type application, or a tuple.
conContext :: [LHsType GhcPs] -> M Doc
conContext cs = case cs of
  [c] | simple c -> ty tApp c
  _ -> do
    ds <- mapM (ty tTop) cs
    pure (text "(" <> commaSep ds <> text ")")
  where
    simple c = case unLoc c of
      HsTyVar{} -> True
      HsAppTy{} -> True
      _ -> False

fieldsDoc :: [LConDeclField GhcPs] -> M Doc
fieldsDoc fields = do
  fs <- forM fields $ \(L l (ConDeclField _ names t _)) -> docItem (locA l) $ do
    ns <- mapM (\(L _ fo) -> plainVar "field name" (unLoc (foLabel fo))) names
    td <- fieldType tTop t
    pure (commaSep ns <> text ": " <> td)
  pure $ if all isSingleLine fs && not (any hasComment fs) && sum (map width fs) + 2 * length fs <= 70
    then text "{ " <> commaSep fs <> text " }"
    else vcat [text "{", indent (vcat (map (`appendToCode` ",") fs)), text "}"]

-- | A constructor field: strictness and unpack marks in front of a type.
fieldType :: Int -> LHsType GhcPs -> M Doc
fieldType lvl t = case unLoc t of
  HsBangTy _ (HsSrcBang src unpk str) inner -> do
    let prag = case (unpk, src) of
          (NoSrcUnpack, _) -> emptyDoc
          (_, SourceText s) -> text (T.pack s <> " #-} ")
          (SrcUnpack, NoSourceText) -> text "{-# UNPACK #-} "
          (SrcNoUnpack, NoSourceText) -> text "{-# NOUNPACK #-} "
        mark = case str of { SrcStrict -> "!"; SrcLazy -> "~"; NoSrcStrict -> "" }
    d <- if lvl == tTop then ty tTop (stripParTy inner) else ty lvl inner
    pure (prag <> text mark <> d)
  HsDocTy _ inner _ -> fieldType lvl inner
  _ -> ty lvl (if lvl == tTop then stripParTy t else t)

derivingDoc :: HsDerivingClause GhcPs -> M Doc
derivingDoc (HsDerivingClause _ strat (L _ tys)) = do
  ts <- case tys of
    DctSingle _ t -> sigType t
    DctMulti _ ts -> do
      ds <- mapM sigType ts
      pure (text "(" <> commaSep ds <> text ")")
  case fmap unLoc strat of
    Nothing -> pure (text "deriving " <> ts)
    Just StockStrategy{} -> pure (text "deriving stock " <> ts)
    Just AnyclassStrategy{} -> pure (text "deriving anyclass " <> ts)
    Just NewtypeStrategy{} -> pure (text "deriving newtype " <> ts)
    Just (ViaStrategy (XViaStrategyPs _ (L _ (HsSig _ HsOuterImplicit{} v)))) -> do
      vd <- ty tApp v
      pure (text "deriving " <> ts <> text " via " <> vd)
    Just ViaStrategy{} -> unsupported "deriving via a quantified type"

classDoc :: TyClDecl GhcPs -> M Doc
classDoc ClassDecl{ tcdCtxt = cxt, tcdLName = L _ name, tcdTyVars = tvs, tcdFixity = fx, tcdFDs = fds
                  , tcdSigs = sigs, tcdMeths = meths, tcdATs = ats, tcdATDefs = atdefs } = do
  hd <- typeHead name tvs fx
  cx <- case cxt of
    Nothing -> pure emptyDoc
    Just (L _ cs) -> (<> text " => ") <$> contextDoc cs
  deps <- forM fds $ \(L _ (FunDep _ from to)) -> do
    fs <- mapM (plainVar "type variable" . unLoc) from
    ts <- mapM (plainVar "type variable" . unLoc) to
    pure (hsep (fs ++ [text "->"] ++ ts))
  let fd = if null deps then emptyDoc else text " | " <> commaSep deps
      families = [(locA l, famDeclDoc False f) | L l f <- ats]
      defaults = [(locA l, tyFamInstDoc "type " d) | L l d <- atdefs]
  members <- declGroupWith (families ++ defaults) (bagToList meths) sigs
  pure ((text "class " <> cx <> hd <> fd) <+> braces False members)
classDoc _ = unsupported "not a class"

instDoc :: ClsInstDecl GhcPs -> M Doc
instDoc ClsInstDecl{ cid_poly_ty = t, cid_binds = binds, cid_sigs = sigs, cid_tyfam_insts = tfs
                   , cid_datafam_insts = dfs, cid_overlap_mode = ov } = do
  prag <- overlapDoc ov
  td <- sigType t
  let types = [(locA l, tyFamInstDoc "type " i) | L l i <- tfs]
      datas = [(locA l, dataFamInstDoc "" i) | L l i <- dfs]
  members <- declGroupWith (types ++ datas) (bagToList binds) sigs
  pure (text "instance " <> prag <> td <+> braces False members)

-- | An overlap pragma, as written, with a space behind it.
overlapDoc :: Maybe (XRec GhcPs OverlapMode) -> M Doc
overlapDoc ov = case ov of
  Nothing -> pure emptyDoc
  Just (L _ mode) -> case mode of
    NoOverlap (SourceText s) -> pure (text (T.pack s <> " #-} "))
    Overlappable (SourceText s) -> pure (text (T.pack s <> " #-} "))
    Overlapping (SourceText s) -> pure (text (T.pack s <> " #-} "))
    Overlaps (SourceText s) -> pure (text (T.pack s <> " #-} "))
    Incoherent (SourceText s) -> pure (text (T.pack s <> " #-} "))
    _ -> unsupported "overlap pragma without source text"

-- ---------------------------------------------------------------------------
-- Types

tAtom, tApp, tOp, tTop :: Int
tAtom = 0
tApp = 1
tOp = 2
tTop = 3

stripParTy :: LHsType GhcPs -> LHsType GhcPs
stripParTy t = case unLoc t of
  HsParTy _ inner | not (isKindSig inner) -> stripParTy inner
  _ -> t
  where
    isKindSig i = case unLoc i of { HsKindSig{} -> True; _ -> False }

ty :: Int -> LHsType GhcPs -> M Doc
ty lvl t = do
  (n, d) <- tyN t
  pure (if n <= lvl then d else text "(" <> d <> text ")")

sigType :: LHsSigType GhcPs -> M Doc
sigType (L _ (HsSig _ bndrs body)) = case bndrs of
  HsOuterImplicit{} -> ty tTop body
  HsOuterExplicit{ hso_bndrs = bs } -> do
    bds <- mapM (forallBinder . unLoc) bs
    b <- ty tTop body
    pure (text "forall " <> hsep bds <> text ". " <> b)

class BinderFlag flag where
  isInferred :: flag -> Bool
instance BinderFlag () where
  isInferred _ = False
instance BinderFlag Specificity where
  isInferred s = case s of { InferredSpec -> True; SpecifiedSpec -> False }

forallBinder :: BinderFlag flag => HsTyVarBndr flag GhcPs -> M Doc
forallBinder b = case b of
  UserTyVar _ f (L _ v) -> do
    vd <- plainVar "type variable" v
    pure (if isInferred f then text "{" <> vd <> text "}" else vd)
  KindedTyVar _ f (L _ v) k -> do
    when (isInferred f) (unsupported "inferred binder with a kind")
    vd <- plainVar "type variable" v
    kd <- ty tTop k
    pure (text "(" <> vd <> text " : " <> kd <> text ")")

contextDoc :: [LHsType GhcPs] -> M Doc
contextDoc cs = case cs of
  [c] -> ty tOp c
  _ -> do
    ds <- mapM (ty tTop) cs
    pure (text "(" <> commaSep ds <> text ")")

-- | A type name as an operand.
tyName :: PromotionFlag -> RdrName -> M Doc
tyName prom r = do
  d <- binderName r
  case prom of
    NotPromoted -> pure d
    IsPromoted -> pure (text "'" <> d)

tyOpName :: PromotionFlag -> RdrName -> M Doc
tyOpName prom r = do
  d <- if rdrOcc r == "~" then pure (text "~") else infixName r
  pure (case prom of { IsPromoted -> text "'" <> d; NotPromoted -> d })

tyN :: LHsType GhcPs -> M (Int, Doc)
tyN lt@(L _ t) = case t of
  HsForAllTy _ tele body -> do
    b <- ty tTop body
    case tele of
      HsForAllInvis _ bs -> do
        bds <- mapM (forallBinder . unLoc) bs
        pure (tTop, text "forall " <> hsep bds <> text ". " <> b)
      HsForAllVis _ bs -> do
        bds <- mapM (forallBinder . unLoc) bs
        pure (tTop, text "forall " <> hsep bds <> text " -> " <> b)
  HsQualTy _ (L _ cs) body -> do
    c <- contextDoc cs
    b <- ty tTop body
    pure (tTop, c <> text " => " <> b)
  HsTyVar _ prom (L _ r) -> (,) tAtom <$> tyName prom r
  HsAppTy{} -> applied
  HsAppKindTy{} -> applied
  HsFunTy _ arrow a b -> do
    ad <- ty tOp a
    ar <- arrowDoc arrow
    bd <- ty tTop b
    pure (tTop, ad <> ar <> bd)
  HsListTy _ e -> do
    d <- ty tTop e
    pure (tAtom, text "[" <> d <> text "]")
  HsTupleTy _ HsBoxedOrConstraintTuple ts -> do
    ds <- mapM (ty tTop) ts
    pure (tAtom, text "(" <> commaSep ds <> text ")")
  HsTupleTy _ HsUnboxedTuple ts -> do
    ds <- mapM (ty tTop) ts
    pure (tAtom, unboxed (commaSep ds))
  HsSumTy _ ts -> do
    ds <- mapM (ty tTop) ts
    pure (tAtom, unboxed (hcat (punctuate (text " | ") ds)))
  HsOpTy _ prom a (L _ op) b -> do
    ad <- ty tApp a
    o <- tyOpName prom op
    -- GHC nests type operators to the right: the right operand continues the flat sequence
    bd <- case unLoc b of
      HsOpTy{} -> snd <$> tyN b
      _ -> ty tApp b
    pure (tOp, ad <+> o <+> bd)
  HsParTy _ inner -> case unLoc inner of
    HsKindSig{} -> tyN inner
    HsIParamTy{} -> tyN inner
    _ -> do
      d <- ty tTop inner
      pure (tAtom, text "(" <> d <> text ")")
  HsKindSig _ a k -> do
    ad <- ty tTop a
    kd <- ty tTop k
    pure (tAtom, text "(" <> ad <> text " : " <> kd <> text ")")
  HsExplicitListTy _ prom ts -> do
    ds <- mapM (ty tTop) ts
    pure (tAtom, text (case prom of { IsPromoted -> "'["; NotPromoted -> "[" }) <> tickGap ds <> commaSep ds <> text "]")
  HsExplicitTupleTy _ ts -> do
    ds <- mapM (ty tTop) ts
    pure (tAtom, text "'(" <> tickGap ds <> commaSep ds <> text ")")
  HsTyLit _ lit -> case lit of
    HsNumTy (SourceText s) _ -> pure (tAtom, text (T.pack s))
    HsNumTy NoSourceText n -> pure (tAtom, text (T.pack (show n)))
    HsStrTy (SourceText s) _ -> pure (tAtom, text (T.pack s))
    HsStrTy NoSourceText s -> pure (tAtom, text (T.pack (show (unpackFS s))))
    HsCharTy (SourceText s) _ -> pure (tAtom, text (T.pack s))
    HsCharTy NoSourceText c -> pure (tAtom, text (T.pack (show c)))
  HsWildCardTy _ -> pure (tAtom, text "_")
  HsDocTy _ inner _ -> tyN inner
  HsStarTy{} -> unsupported "the kind *"
  HsBangTy{} -> unsupported "strictness mark outside a constructor field"
  HsRecTy{} -> unsupported "record type outside a constructor"
  HsIParamTy _ (L _ (HsIPName n)) t' -> do
    d <- ty tTop t'
    pure (tAtom, text ("(?" <> T.pack (unpackFS n) <> " : ") <> d <> text ")")
  HsSpliceTy _ s -> (,) tAtom <$> spliceDoc (getLocA lt) s
  XHsType{} -> unsupported "type form"
  where
    applied = do
      let (hd, args) = collect lt []
      h <- ty tAtom hd
      (,) tApp <$> tyApplied h args
    -- `'['A` would start with the character literal '['
    tickGap ds = case ds of
      (d : _) | "'" `T.isPrefixOf` render d -> text " "
      _ -> emptyDoc
    collect (L _ (HsAppTy _ f a)) acc = collect f (Right a : acc)
    collect (L _ (HsAppKindTy _ f k)) acc = collect f (Left k : acc)
    collect f acc = (f, acc)

-- | A type applied to arguments: a kind argument is @\@k@, a run of type
-- arguments one bracket.
tyApplied :: Doc -> [Either (LHsKind GhcPs) (LHsType GhcPs)] -> M Doc
tyApplied h args = case args of
  [] -> pure h
  Left k : rest -> do
    kd <- ty tAtom k
    tyApplied (h <> text "@" <> kd) rest
  _ -> do
    let (run, rest) = span (either (const False) (const True)) args
    as <- mapM tyArg [t | Right t <- run]
    -- `<$` would be read as an operator
    let open = case as of
          (d : _) | "$" `T.isPrefixOf` render d -> "< "
          _ -> "<"
    tyApplied (h <> text open <> commaSep as <> text ">") rest

-- | The arrow of a function type, with its multiplicity.
arrowDoc :: HsArrow GhcPs -> M Doc
arrowDoc a = case a of
  HsUnrestrictedArrow _ -> pure (text " -> ")
  HsLinearArrow _ -> pure (text " %1 -> ")
  HsExplicitMult _ m _ -> do
    d <- ty tAtom m
    pure (text " %" <> d <> text " -> ")

-- | The brackets of an unboxed tuple or sum.
unboxed :: Doc -> Doc
unboxed d
  | isEmptyDoc d = text "(# #)"
  | otherwise = text "(# " <> d <> text " #)"

-- | One alternative of an unboxed sum: its position and the number of alternatives.
sumAlt :: Int -> Int -> Doc -> Doc
sumAlt alt arity d =
  unboxed (text (T.replicate (alt - 1) "| ") <> d <> text (T.replicate (arity - alt) " |"))

-- | A splice: @$name@, @$(expression)@, or a quasi-quote, which is copied
-- from the source as it stands.
spliceDoc :: SrcSpan -> HsUntypedSplice GhcPs -> M Doc
spliceDoc sp s = case s of
  HsUntypedSpliceExpr _ e -> (text "$" <>) <$> spliceBody e
  HsQuasiQuote{} -> do
    t <- sourceOf sp
    unless ("[" `T.isPrefixOf` t && "|]" `T.isSuffixOf` t) (unsupported "quasi-quote whose text is not found in the source")
    pure (text t)

spliceBody :: LHsExpr GhcPs -> M Doc
spliceBody e = case unLoc e of
  HsVar _ (L _ r) | not (isSym r), not (needsEscape r) -> text <$> rdrText r
  HsPar _ _ inner _ -> paren inner
  _ -> paren e
  where
    paren x = do
      d <- expr nSeq x
      pure (text "(" <> d <> text ")")

-- | A literal; a primitive one is copied from the source with its hashes.
litAt :: SrcSpan -> HsLit GhcPs -> M Doc
litAt sp l = case l of
  HsChar{} -> litDoc l
  HsString{} -> litDoc l
  _ -> do
    t <- sourceOf sp
    when (T.any isSpace t || not ("#" `T.isSuffixOf` t)) (unsupported "primitive literal")
    pure (text t)

-- | An argument inside angle brackets: a whole type; an operator type gets
-- parentheses because a @>@ inside would close the bracket.
tyArg :: LHsType GhcPs -> M Doc
tyArg a = case unLoc inner of
  HsKindSig _ t k -> do
    td <- ty tTop t
    kd <- ty tTop k
    pure (td <> text ": " <> kd)
  _ -> do
    (n, d) <- tyN inner
    pure (if n == tOp then text "(" <> d <> text ")" else d)
  where
    inner = strip a
    strip x = case unLoc x of
      HsParTy _ i -> strip i
      _ -> x

-- ---------------------------------------------------------------------------
-- Patterns

pAtom, pCon, pTop :: Int
pAtom = 0
pCon = 1
pTop = 2

pat :: Int -> LPat GhcPs -> M Doc
pat lvl p = do
  (n, d) <- patN p
  pure (if n <= lvl then d else text "(" <> d <> text ")")

litDoc :: HsLit GhcPs -> M Doc
litDoc l = case l of
  HsChar (SourceText s) _ -> pure (text (T.pack s))
  HsString (SourceText s) _ -> pure (text (T.pack s))
  HsChar NoSourceText c -> pure (text (T.pack (show c)))
  HsString NoSourceText s -> pure (text (T.pack (show (unpackFS s))))
  _ -> unsupported "primitive literal"

overLitDoc :: HsOverLit GhcPs -> M Doc
overLitDoc (OverLit _ v) = do
  let s = case v of
        HsIntegral (IL (SourceText t) _ _) -> t
        HsIntegral (IL NoSourceText _ n) -> show n
        HsFractional (FL (SourceText t) _ _ _ _) -> t
        HsFractional fl -> show (rationalFromFractionalLit fl)
        HsIsString (SourceText t) _ -> t
        HsIsString NoSourceText fs -> show (unpackFS fs)
  when ('#' `elem` s && take 1 s /= "\"") (unsupported "primitive literal")
  pure (text (T.pack s))

patN :: LPat GhcPs -> M (Int, Doc)
patN (L lp p) = case p of
  WildPat _ -> pure (pAtom, text "_")
  VarPat _ (L _ r) -> (,) pAtom <$> plainVar "pattern variable" r
  LazyPat _ q -> do
    d <- pat pAtom q
    pure (pAtom, text "~" <> d)
  BangPat _ q -> do
    d <- pat pAtom q
    pure (pAtom, text "!" <> d)
  AsPat _ (L _ r) _ q -> do
    n <- plainVar "pattern variable" r
    d <- pat pCon q
    pure (pAtom, n <> text "@" <> d)
  ParPat _ _ q _ -> case unLoc q of
    SigPat{} -> patN q
    ViewPat{} -> patN q
    _ -> do
      d <- pat pTop q
      pure (pAtom, text "(" <> d <> text ")")
  ListPat _ ps -> do
    ds <- mapM (pat pTop) ps
    pure (pAtom, text "[" <> commaSep ds <> text "]")
  TuplePat _ ps Boxed -> do
    ds <- mapM (pat pTop) ps
    pure (pAtom, text "(" <> commaSep ds <> text ")")
  TuplePat _ ps Unboxed -> do
    ds <- mapM (pat pTop) ps
    pure (pAtom, unboxed (commaSep ds))
  ConPat _ (L _ con) details -> case details of
    PrefixCon tyArgs args -> do
      when (isSym con) (unsupported "operator constructor in prefix form in a pattern")
      c0 <- binderName con
      tas <- forM tyArgs $ \(HsConPatTyArg _ (HsPS _ t)) -> (text "@" <>) <$> ty tAtom t
      let c = c0 <> hcat tas
      ds <- mapM (pat pTop . stripParPat) args
      -- with type arguments the parentheses are written also when they are empty
      pure $ if null ds && null tas then (pAtom, c) else (pCon, c <> text "(" <> commaSep ds <> text ")")
    RecCon (HsRecFields flds dd) -> do
      when (isSym con) (unsupported "operator constructor with record syntax")
      c <- binderName con
      fs <- forM flds $ \(L _ (HsFieldBind _ (L _ fo) rhs pun)) -> do
        n <- fieldName (unLoc (foLabel fo))
        if pun then pure n else do
          d <- pat pTop rhs
          pure (n <> text " = " <> d)
      pure (pCon, c <> text " " <> recBraces fs (isJust dd))
    InfixCon a b -> do
      -- GHC nests a chain of infix constructors to the left
      ad <- case unLoc a of
        ConPat _ _ InfixCon{} -> snd <$> patN a
        _ -> pat pCon a
      o <- infixName con
      bd <- pat pCon b
      pure (pTop, ad <+> o <+> bd)
  ViewPat _ e q -> do
    ed <- expr nSeq e
    d <- pat pTop q
    pure (pAtom, text "(" <> ed <> text " -> " <> d <> text ")")
  SigPat _ q (HsPS _ t) -> do
    d <- pat pTop q
    td <- ty tTop t
    pure (pAtom, text "(" <> d <> text " : " <> td <> text ")")
  LitPat _ l -> do
    d <- litAt (locA lp) l
    pure (if isNegativeDoc d then pCon else pAtom, d)
  NPat _ (L _ l) neg _ -> do
    d <- overLitDoc l
    pure $ case neg of
      Nothing -> (if isNegativeDoc d then pCon else pAtom, d)
      Just _ -> (pCon, text "-" <> d)
  NPlusKPat{} -> unsupported "n+k pattern"
  SumPat _ q alt arity -> do
    d <- pat pTop q
    pure (pAtom, sumAlt alt arity d)
  SplicePat _ s -> (,) pAtom <$> spliceDoc (locA lp) s

isNegativeDoc :: Doc -> Bool
isNegativeDoc d = "-" `T.isPrefixOf` render d

stripParPat :: LPat GhcPs -> LPat GhcPs
stripParPat p = case unLoc p of
  ParPat _ _ q _ | not (self q) -> stripParPat q
  _ -> p
  where
    self q = case unLoc q of
      SigPat{} -> True
      ViewPat{} -> True
      _ -> False

fieldName :: RdrName -> M Doc
fieldName r
  | isSym r = unsupported "operator as field name"
  | needsEscape r = (\t -> text ("`" <> t <> "`")) <$> rdrText r
  | otherwise = text <$> rdrText r

recBraces :: [Doc] -> Bool -> Doc
recBraces fs dotdot = case fs ++ [text ".." | dotdot] of
  [] -> text "{}"
  xs -> text "{ " <> commaSep xs <> text " }"

-- ---------------------------------------------------------------------------
-- Expressions

-- Natural levels, from tightest to loosest (primary, postfix, closed, open, expr).
nPrim, nPost, nPostFinal, nNeg, nOpen, nSeq :: Int
nPrim = 0
nPost = 1
nPostFinal = 2     -- record construction, call with a trailing block: no further suffix
nNeg = 3
nOpen = 4          -- lambda, if: extends as far to the right as possible
nSeq = 5

expr :: Int -> LHsExpr GhcPs -> M Doc
expr lvl e = do
  (n, d) <- exprN e
  pure (if n <= lvl then d else text "(" <> d <> text ")")

asDo :: LHsExpr GhcPs -> Maybe [ExprLStmt GhcPs]
asDo e = case unLoc e of
  HsDo _ (DoExpr Nothing) (L _ stmts) -> Just stmts
  _ -> Nothing

flattenOps :: LHsExpr GhcPs -> (LHsExpr GhcPs, [(LHsExpr GhcPs, LHsExpr GhcPs)])
flattenOps e = case unLoc e of
  OpApp _ l op r -> let (first, rest) = flattenOps l in (first, rest ++ [(op, r)])
  _ -> (e, [])

opDoc :: LHsExpr GhcPs -> M Doc
opDoc op = case unLoc op of
  HsVar _ (L _ r) -> infixName r
  _ -> unsupported "operator that is not a name"

opFix :: LHsExpr GhcPs -> M (Either Resolution Fix)
opFix op = case unLoc op of
  HsVar _ (L _ r) -> lookupFix r
  _ -> pure (Left NotKnown)

opNameText :: LHsExpr GhcPs -> Text
opNameText op = case unLoc op of
  HsVar _ (L _ r) -> rdrOcc r
  _ -> "?"

data Seg
  = SegOperand (LHsExpr GhcPs)
  | SegNeg (LHsExpr GhcPs) [(LHsExpr GhcPs, LHsExpr GhcPs)]
  | SegOp (LHsExpr GhcPs)

-- | An operator sequence, with the scope of each Haskell 2010 negation made
-- explicit.
chainN :: LHsExpr GhcPs -> [(LHsExpr GhcPs, LHsExpr GhcPs)] -> M (Int, Doc)
chainN first rest = do
  lexNeg <- asks envLexNeg
  segs <- build lexNeg first rest
  case segs of
    [SegOperand e] -> exprN' e
    [s] -> (,) nNeg <$> seg nNeg s
    _ -> do
      let n = length segs
      ds <- forM (zip [1 ..] segs) (\(i, s) -> seg (if i == n then nOpen else nNeg) s)
      pure (nSeq, hsep ds)
  where
    build lexNeg e ops = case unLoc e of
      -- `-1#` written tightly is one literal to GHC, not a negation
      NegApp _ (L _ (HsLit _ l)) _ | primitive l -> unsupported "negation of a primitive literal"
      NegApp _ inner _
        | lexNeg -> (SegNeg inner [] :) <$> continue lexNeg ops
        | otherwise -> do
            fixes <- mapM (opFix . fst) ops
            case negationScope (map (either (const Nothing) Just) fixes) of
              NegUnknown j -> do
                let op = fst (ops !! j)
                    why = either id (const NotKnown) (fixes !! j)
                abandon (AbNegationFixity (posOf (getLocA op)) (opNameText op) why)
              NegScope k -> do
                modify (\st -> st { stNeg = M.insert (posOf (getLocA e)) k (stNeg st) })
                let (inside, after) = splitAt k ops
                (SegNeg inner inside :) <$> continue lexNeg after
      _ -> (SegOperand e :) <$> continue lexNeg ops
    continue _ [] = pure []
    continue lexNeg ((op, e) : more) = (SegOp op :) <$> build lexNeg e more
    primitive l = case l of
      HsChar{} -> False
      HsString{} -> False
      _ -> True
    seg lvl s = case s of
      SegOperand e -> expr lvl e
      SegOp op -> opDoc op
      SegNeg inner [] -> do
        d <- expr nPostFinal inner
        pure (text "-" <> (if isNegativeDoc d then text "(" <> d <> text ")" else d))
      SegNeg inner inside -> do
        (_, d) <- chainN inner inside
        pure (text "-(" <> d <> text ")")

exprN :: LHsExpr GhcPs -> M (Int, Doc)
exprN e = case unLoc e of
  OpApp{} -> uncurry chainN (flattenOps e)
  NegApp{} -> chainN e []
  _ -> exprN' e

-- | Everything except operator sequences and negation.
exprN' :: LHsExpr GhcPs -> M (Int, Doc)
exprN' le@(L _ e) = case e of
  HsVar _ (L _ r) -> (,) nPrim <$> varExpr r
  HsUnboundVar _ r -> (,) nPrim . text <$> rdrText r
  HsOverLit _ l -> do
    d <- overLitDoc l
    pure (if isNegativeDoc d then nNeg else nPrim, d)
  HsLit _ l -> do
    d <- litAt (getLocA le) l
    pure (if isNegativeDoc d then nNeg else nPrim, d)
  HsLam _ (MG _ (L _ [L _ (Match _ _ pats (GRHSs _ [L _ (GRHS _ [] body)] (EmptyLocalBinds _)))])) ->
    withPats pats $ do
      params <- case pats of
        [L _ (VarPat _ (L _ r))] | not (needsEscape r), not (isSym r) -> text <$> rdrText r
        [L _ (WildPat _)] -> pure (text "_")
        _ -> do
          ps <- mapM lamParam pats
          pure (text "(" <> commaSep ps <> text ")")
      b <- expr nSeq body
      pure (nOpen, params <> text " => " <> b)
  HsLam{} -> unsupported "lambda form"
  HsLamCase _ LamCase (MG _ (L _ alts)) -> do
    as <- itemsV [(locA l, altDoc False m) | L l m <- alts]
    pure (nPrim, text "match " <> braces False as)
  HsLamCase _ LamCases (MG _ (L _ alts)) -> do
    as <- itemsV [(locA l, altDoc True m) | L l m <- alts]
    pure (nPrim, text "fn " <> braces False as)
  HsApp{} -> appN le
  HsAppType{} -> appN le
  HsPar _ _ inner _ -> case unLoc inner of
    ExprWithTySig{} -> exprN inner
    SectionL{} -> exprN inner
    SectionR{} -> exprN inner
    _ -> do
      d <- expr nSeq inner
      pure (nPrim, text "(" <> d <> text ")")
  SectionL _ x op -> do
    (_, xd) <- uncurry chainN (flattenOps x)
    o <- opDoc op
    -- `#)` would close an unboxed tuple
    pure (nPrim, text "(" <> xd <+> o <> text (if T.strip (render o) == "#" then " )" else ")"))
  SectionR _ op x -> do
    o <- opDoc op
    xd <- expr nSeq x
    pure (nPrim, text (if "#" `T.isPrefixOf` render o then "( " else "(") <> o <+> xd <> text ")")
  ExplicitTuple _ args Boxed -> do
    ds <- forM args $ \a -> case a of
      Present _ x -> expr nSeq x
      Missing _ -> pure emptyDoc
    pure (nPrim, listed "(" ")" ds)
  ExplicitTuple _ args Unboxed -> do
    ds <- forM args $ \a -> case a of
      Present _ x -> expr nSeq x
      Missing _ -> pure emptyDoc
    pure (nPrim, unboxed (commaSep ds))
  ExplicitSum _ alt arity x -> do
    d <- expr nSeq x
    pure (nPrim, sumAlt alt arity d)
  ExplicitList _ xs -> do
    ds <- mapM (expr nSeq) xs
    pure (nPrim, listed "[" "]" ds)
  HsCase _ scrut (MG _ (L _ alts)) -> do
    s <- expr nSeq scrut
    as <- itemsV [(locA l, altDoc False m) | L l m <- alts]
    pure (nPrim, text "match (" <> s <> text ") " <> braces False as)
  HsIf _ c a b -> do
    cd <- expr nSeq c
    ad <- expr nNeg a
    bd <- expr nSeq b
    pure (nOpen, text "if (" <> cd <> text ") " <> ad <> text " else " <> bd)
  HsMultiIf _ grhss -> do
    gs <- forM grhss $ \(L l (GRHS _ quals x)) -> item (locA l) $ qualsThen quals $ \qs -> do
      d <- expr nSeq x
      pure (text "| " <> commaSep qs <> text " -> " <> d)
    pure (nPrim, text "if " <> vcat [text "{", indent (vcat gs), text "}"])
  HsLet{} -> do
    d <- blockOf (letChain le)
    pure (nPrim, d)
  HsDo _ _ (L _ []) -> unsupported "empty do block"
  HsDo _ flavour (L _ stmts) -> case flavour of
    DoExpr Nothing -> (,) nPrim <$> blockDoc stmts
    DoExpr (Just m) -> do
      d <- blockDoc stmts
      pure (nPrim, text (T.pack (moduleNameString m) <> ".do ") <> d)
    MDoExpr Nothing -> do
      d <- blockDoc stmts
      pure (nPrim, text "mdo " <> d)
    MDoExpr (Just _) -> unsupported "qualified mdo"
    ListComp -> comprehension stmts
    MonadComp -> comprehension stmts
    GhciStmtCtxt -> unsupported "GHCi statement"
  RecordCon _ (L _ con) (HsRecFields flds dd) -> do
    when (isSym con) (unsupported "operator constructor with record syntax")
    c <- text <$> rdrText con
    fs <- forM flds $ \(L _ (HsFieldBind _ (L _ fo) rhs pun)) -> do
      n <- fieldName (unLoc (foLabel fo))
      if pun then pure n else do
        d <- expr nSeq rhs
        pure (n <> text " = " <> d)
    pure (nPostFinal, c <> text " " <> recBraces fs (isJust dd))
  RecordUpd _ target (Left flds) -> do
    let target' = stripPar target
    case unLoc target' of
      HsVar _ (L _ r) | not (isSym r), startsUpper (rdrOcc r) -> unsupported "record update of a bare constructor"
      _ -> pure ()
    when (null flds) (unsupported "record update without fields")
    td <- expr nSeq target'
    fs <- forM flds $ \(L _ (HsFieldBind _ (L _ lhs) rhs pun)) -> do
      n <- fieldName (case lhs of
        Unambiguous _ (L _ r) -> r
        Ambiguous _ (L _ r) -> r)
      if pun then pure n else do
        d <- expr nSeq rhs
        pure (n <> text " = " <> d)
    pure (nPrim, text "{ ..." <> td <> text ", " <> commaSep fs <> text " }")
  RecordUpd{} -> unsupported "OverloadedRecordUpdate"
  HsGetField _ x (L _ (DotFieldOcc _ (L _ (FieldLabelString f)))) -> do
    xd0 <- expr nPost x
    -- a dot directly after a hash is refused under MagicHash
    let xd = if "#" `T.isSuffixOf` T.strip (render xd0) then text "(" <> xd0 <> text ")" else xd0
    pure (nPost, xd <> text "." <> text (T.pack (unpackFS f)))
  HsProjection _ flds -> do
    let names = [T.pack (unpackFS f) | L _ (DotFieldOcc _ (L _ (FieldLabelString f))) <- NE.toList flds]
    pure (nPrim, text ("(" <> T.concat (map ("." <>) names) <> ")"))
  ExprWithTySig _ x (HsWC _ t) -> do
    (n, xd0) <- exprN x
    let xd = if n == nOpen then text "(" <> xd0 <> text ")" else xd0
    td <- sigType t
    pure (nPrim, text "(" <> xd <> text " : " <> td <> text ")")
  ArithSeq _ _ info -> do
    d <- case info of
      From a -> (<> text " ..") <$> expr nSeq a
      FromThen a b -> do
        ad <- expr nSeq a
        bd <- expr nSeq b
        pure (ad <> text ", " <> bd <> text " ..")
      FromTo a b -> do
        ad <- expr nSeq a
        bd <- expr nSeq b
        pure (ad <> text " .. " <> bd)
      FromThenTo a b c -> do
        ad <- expr nSeq a
        bd <- expr nSeq b
        cd <- expr nSeq c
        pure (ad <> text ", " <> bd <> text " .. " <> cd)
    pure (nPrim, text "[" <> d <> text "]")
  OpApp{} -> exprN le
  NegApp{} -> exprN le
  HsOverLabel{} -> do
    t <- sourceOf (getLocA le)
    let name = T.drop 1 t
    unless ("#" `T.isPrefixOf` t && not (T.null name) && T.all (\c -> isAlphaNum c || c == '_' || c == '\'') name)
      (unsupported "overloaded label that is not an identifier")
    -- `(#` is the bracket of an unboxed tuple, whatever follows it: the
    -- label keeps a blank in front of it
    exts <- asks (pdExtensions . envParsed)
    let unboxedOn = ES.member LE.UnboxedTuples exts || ES.member LE.UnboxedSums exts
    pure (nPrim, text (if unboxedOn then " " <> t else t))
  HsIPVar _ (HsIPName n) -> pure (nPrim, text ("?" <> T.pack (unpackFS n)))
  HsRecSel{} -> unsupported "record selector node"
  HsTypedBracket _ x -> do
    d <- expr nSeq x
    pure (nPrim, text "[|| " <> d <> text " ||]")
  HsUntypedBracket _ q -> case q of
    ExpBr _ x -> do
      d <- expr nSeq x
      pure (nPrim, text "[| " <> d <> text " |]")
    PatBr _ p -> do
      d <- pat pTop p
      pure (nPrim, text "[p| " <> d <> text " |]")
    TypBr _ t -> do
      d <- ty tTop t
      pure (nPrim, text "[t| " <> d <> text " |]")
    DecBrL _ ds -> do
      items <- topDecls ds
      pure (nPrim, if null items then text "[d| |]" else vcat [text "[d|", indent (vcat items), indent (text "|]")])
    DecBrG{} -> unsupported "renamed declaration quotation"
    VarBr _ isValue (L _ r) -> do
      case r of
        Exact _ -> unsupported "name quote of built-in syntax"
        _ -> pure ()
      n <- binderName r
      pure (nPrim, text (if isValue then "'" else "''") <> n)
  HsTypedSplice _ x -> do
    d <- spliceBody x
    pure (nPrim, text "$$" <> d)
  HsUntypedSplice _ s -> (,) nPrim <$> spliceDoc (getLocA le) s
  HsProc{} -> unsupported "arrow notation"
  HsStatic{} -> unsupported "static pointer"
  HsPragE _ (HsPragSCC _ lit) e -> do
    d <- expr nPrim e
    let name = case sl_st lit of
          SourceText t -> T.pack t
          -- written without quotes
          NoSourceText -> T.pack (unpackFS (sl_fs lit))
    -- in parentheses: what the pragma covers does not depend on what follows
    pure (nPrim, text "({-# SCC " <> text name <> text " #-} " <> d <> text ")")
  where
    startsUpper t = case T.uncons t of
      Just (c, _) -> isAlpha c && c == toUpper c && not (c == '_')
      Nothing -> False

stripPar :: LHsExpr GhcPs -> LHsExpr GhcPs
stripPar x = case unLoc x of
  HsPar _ _ inner _ -> stripPar inner
  _ -> x

-- | A parameter of a lambda: @x@, a pattern, or @x: T@ for a pattern signature.
lamParam :: LPat GhcPs -> M Doc
lamParam p = case unLoc (strip p) of
  SigPat _ q (HsPS _ t) -> do
    d <- pat pTop q
    td <- ty tTop t
    pure (d <> text ": " <> td)
  _ -> fnParam p
  where
    strip q = case unLoc q of
      ParPat _ _ inner _ -> strip inner
      _ -> q

-- | Application: the arguments in one list, type applications as @\@T@, and
-- a final @do@ argument as a trailing block.
appN :: LHsExpr GhcPs -> M (Int, Doc)
appN e = do
  let (hd, sufs) = collect e []
  h <- expr nPrim hd
  let groups = groupSufs sufs
      headIsCon = case unLoc hd of
        HsVar _ (L _ r) -> not (isSym r) && isUpperName (rdrOcc r)
        _ -> False
  go h headIsCon True groups
  where
    collect x acc = case unLoc x of
      HsApp _ f a -> collect f (Right a : acc)
      HsAppType _ f _ (HsWC _ t) -> collect f (Left t : acc)
      _ -> (x, acc)
    groupSufs [] = []
    groupSufs (Left t : rest) = Left t : groupSufs rest
    groupSufs xs@(Right _ : _) =
      let (as, rest) = span isRight xs in Right [a | Right a <- as] : groupSufs rest
    isRight x = case x of { Right _ -> True; Left _ -> False }
    isUpperName t = case T.uncons t of
      Just (c, _) -> isAlpha c && c == toUpper c
      Nothing -> False
    go acc _ _ [] = pure (nPost, acc)
    go acc headIsCon _ (Left t : rest) = do
      td <- ty tAtom t
      go (acc <> text "@" <> td) headIsCon False rest
    go acc headIsCon bare [Right args]
      | Just stmts <- asDo (stripPar (last args)), not (headIsCon && bare && length args == 1) = do
          as <- mapM argDoc (init args)
          b <- blockDoc stmts
          let call = if null as then acc else acc <> text "(" <> commaSep as <> text ")"
          pure (nPostFinal, call <+> b)
    go acc headIsCon _ (Right args : rest) = do
      as <- mapM argDoc args
      go (acc <> listed "(" ")" as) headIsCon False rest

-- | An argument: the parentheses of the source are dropped (the emitter
-- writes the ones Haskell needs).  A bare @_@ would be a placeholder.
argDoc :: LHsExpr GhcPs -> M Doc
argDoc a = do
  let inner = stripPar a
  case unLoc inner of
    -- a bare `_` would be a placeholder; in parentheses it is the hole
    HsUnboundVar _ r | rdrOcc r == "_" -> pure (text "(_)")
    _ -> expr nSeq inner

altDoc :: Bool -> Match GhcPs (LHsExpr GhcPs) -> M Doc
altDoc cases (Match _ _ pats rhs) = withPats pats $ do
  hd <- if cases
    then do
      ps <- mapM fnParam pats
      pure (text "(" <> commaSep ps <> text ")")
    else case pats of
      [p] -> pat pTop p
      _ -> unsupported "alternative with several patterns"
  rhsDoc RhsAlt hd rhs

comprehension :: [ExprLStmt GhcPs] -> M (Int, Doc)
comprehension stmts = case reverse stmts of
  (L _ (LastStmt _ body _ _) : revQuals) -> case reverse revQuals of
    [L _ (ParStmt _ blocks _ _)] -> do
      -- every branch binds for the body; branches do not see each other
      let branchStmts = [ss | ParStmtBlock _ ss _ _ <- blocks]
      branches <- forM branchStmts (\ss -> qualsThen ss (pure . commaSep))
      b <- withBinders [] (concatMap (collectLStmtsBinders CollNoDictBinders) branchStmts) (expr nSeq body)
      pure (nPrim, text "[" <> b <> hcat [text " | " <> q | q <- branches] <> text "]")
    quals -> qualsThen quals $ \qs -> do
      b <- expr nSeq body
      pure (nPrim, text "[" <> b <> text " | " <> commaSep qs <> text "]")
  _ -> unsupported "comprehension form"

-- ---------------------------------------------------------------------------
-- Blocks

data BStmt
  = BLet SrcSpan (HsLocalBinds GhcPs)
  | BBind SrcSpan (LPat GhcPs) (LHsExpr GhcPs)
  | BExpr SrcSpan (LHsExpr GhcPs)
  | BRec SrcSpan [ExprLStmt GhcPs]

blockDoc :: [ExprLStmt GhcPs] -> M Doc
blockDoc stmts = do
  bs <- concat <$> mapM toB (zip [1 ..] stmts)
  blockOf bs
  where
    n = length stmts
    toB (i, L l s) = case s of
      LetStmt _ binds -> pure [BLet (locA l) binds]
      BindStmt _ p e -> pure [BBind (locA l) p e]
      BodyStmt _ e _ _
        | i == n -> pure (tailOf (locA l) e)
        | otherwise -> pure [BExpr (locA l) e]
      LastStmt _ e _ _ -> pure (tailOf (locA l) e)
      RecStmt{ recS_stmts = L _ ss } -> pure [BRec (locA l) ss]
      _ -> unsupported "statement form"
    -- `do { …; let ds in e }` continues the block
    tailOf sp e = case unLoc e of
      HsLet{} -> letChain e
      _ -> [BExpr sp e]

-- | @let ds in e@ as block statements; nested @let@s and a @do@ body continue the block.
letChain :: LHsExpr GhcPs -> [BStmt]
letChain e = case unLoc e of
  HsLet _ _ binds tkIn body ->
    let sp = case (getLocA e, getLoc tkIn) of
          (RealSrcSpan r _, TokenLoc (EpaSpan i _)) ->
            RealSrcSpan (mkRealSrcSpan (realSrcSpanStart r) (realSrcSpanStart i)) Strict.Nothing
          (whole, _) -> whole
        rest = case unLoc body of
          HsLet{} -> letChain body
          HsDo _ (DoExpr Nothing) (L _ stmts) | Just bs <- mapM simple (zip [1 ..] stmts) -> concat bs
            where
              k = length stmts
              simple (i, L l s) = case s of
                LetStmt _ b -> Just [BLet (locA l) b]
                BindStmt _ p x -> Just [BBind (locA l) p x]
                BodyStmt _ x _ _ | i == k, HsLet{} <- unLoc x -> Just (letChain x)
                                 | otherwise -> Just [BExpr (locA l) x]
                LastStmt _ x _ _ -> Just [BExpr (locA l) x]
                _ -> Nothing
          _ -> [BExpr (getLocA body) body]
    in case binds of
         EmptyLocalBinds _ -> rest
         _ -> BLet sp binds : rest
  _ -> [BExpr (getLocA e) e]

-- | The statements of a block.  curly merges adjacent declaration statements
-- into one recursive group; where that would change the meaning (a
-- later group rebinds a name the earlier ones bind or mention), the rest of
-- the block goes into a nested block.
blockOf :: [BStmt] -> M Doc
blockOf bs = braces True <$> stmts Nothing 0 S.empty bs
  where
    spanOf s = case s of
      BLet sp _ -> sp
      BBind sp _ _ -> sp
      BExpr sp _ -> sp
      BRec sp _ -> sp
    -- the directives between the statements; the number counts the
    -- conditionals that are open
    stmts prevEnd depth _ [] = directivesAfter prevEnd depth
    stmts prevEnd depth run (s : rest) = do
      (dirs, depth') <- directivesBefore (isNothing prevEnd) depth (spanOf s)
      ds <- stmt depth' (if null dirs then run else S.empty) s rest
      pure (dirs ++ ds)
    done s = directivesClaimed (spanOf s)
    stmt depth run s rest = case s of
      -- an implicit parameter: a statement of its own, in scope after it
      BLet sp (HsIPBinds _ (IPBinds _ bindings)) -> case bindings of
        [L _ (IPBind _ (L _ (HsIPName n)) e)] -> do
          d <- lineItem sp ((text ("let ?" <> T.pack (unpackFS n) <> " = ") <>) <$> expr nSeq e)
          done s
          ds <- stmts (spanEnd (spanOf s)) depth S.empty rest
          pure (d : ds)
        _ -> unsupported "several implicit parameters bound at once"
      BLet sp binds -> do
        let bound = S.fromList (map rdrOcc (collectLocalBinders CollNoDictBinders binds))
            mentioned = mentionedNames binds
        if not (S.null run) && not (S.null (S.intersection bound run))
          then do
            when (depth > 0) (abandon (AbOther "a block inside a preprocessor conditional rebinds a name of the block"))
            inner <- blockOf (s : rest)
            pure [text "; " <> inner]
          else withLocalBinds binds $ do
            -- curly ends a group of declarations at a directive: bindings
            -- on its two sides do not see each other
            inside <- gets (map fst . takeWhile (\(l, _) -> maybe False ((l <=) . fst) (spanEnd sp)) . stDirs)
            when (not (null inside) && not (independent inside binds))
              (unsupported "a let group divided by a preprocessor directive, with bindings that depend on each other")
            d <- lineItem sp (vcat <$> localDecls binds)
            done s
            ds <- stmts (spanEnd (spanOf s)) depth (S.unions [run, bound, mentioned]) rest
            pure (d : ds)
      BBind sp p e -> do
        d <- lineItem sp (bindQual p e)
        done s
        ds <- withPats [p] (stmts (spanEnd (spanOf s)) depth S.empty rest)
        pure (d : ds)
      BExpr sp e -> do
        d <- lineItem sp (expr nSeq e)
        done s
        ds <- stmts (spanEnd (spanOf s)) depth S.empty rest
        pure (d : ds)
      -- the names of a `rec` are in scope in all of it and after it
      BRec sp ss -> withBinders [] (concatMap (collectLStmtBinders CollNoDictBinders) ss) $ do
        inner <- forM ss $ \(L l st) -> case st of
          LetStmt _ binds@HsValBinds{} -> pure (BLet (locA l) binds)
          BindStmt _ p e -> pure (BBind (locA l) p e)
          BodyStmt _ e _ _ -> pure (BExpr (locA l) e)
          _ -> unsupported "statement form in a rec block"
        d <- lineItem sp ((text "rec " <>) . braces True <$> recStmts S.empty inner)
        done s
        ds <- stmts (spanEnd (spanOf s)) depth S.empty rest
        pure (d : ds)
    -- the lines of the directives in the group; none may stand between the
    -- clauses of one function
    independent :: [Int] -> HsLocalBinds GhcPs -> Bool
    independent dirLines binds = case binds of
      HsValBinds _ (ValBinds _ bs sigs) ->
        let each = [(S.fromList (map rdrOcc (collectHsBindsBinders CollNoDictBinders (unitBag b))), mentionedNames b) | b <- bagToList bs]
            allBound = S.unions (map fst each)
            whole b = case (spanStart (getLocA b), spanEnd (getLocA b)) of
              (Just st, Just e) -> not (any (\l -> l > fst st && l <= fst e) dirLines)
              _ -> False
        in null sigs && all whole (bagToList bs)
           && and [S.null (S.intersection used (S.difference allBound own)) | (own, used) <- each]
      _ -> False
    recStmts _ [] = pure []
    recStmts run (s : rest) = case s of
      BLet sp binds -> do
        let bound = S.fromList (map rdrOcc (collectLocalBinders CollNoDictBinders binds))
        -- two adjacent lets are one group in curly: the same name twice cannot be written
        unless (S.null (S.intersection bound run)) (unsupported "rec block that binds a name twice")
        d <- withLocalBinds binds (lineItem sp (vcat <$> localDecls binds))
        (d :) <$> recStmts (S.union run bound) rest
      BBind sp p e -> do
        d <- lineItem sp (bindQual p e)
        (d :) <$> recStmts S.empty rest
      BExpr sp e -> do
        d <- lineItem sp (expr nSeq e)
        (d :) <$> recStmts S.empty rest
      BRec{} -> unsupported "nested rec block"

