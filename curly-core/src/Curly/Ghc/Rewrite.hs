-- |
-- Module      : Curly.Ghc.Rewrite
-- Description : GHC's messages in curly's terms
--
-- GHC reports an error at the right place in the @.curly@ file, but its
-- message quotes Haskell: @Couldn't match expected type ‘Map k [v]’ with
-- actual type ‘Maybe (a -> b)’@.  This module rewrites the /types/ in such
-- a message into curly notation, @‘Map\<k, [v]>’@ and @‘Maybe\<a -> b>’@,
-- and leaves everything else as GHC wrote it.
--
-- It is conservative in two ways.
--
-- /Which fragments are types/ is decided from the words around them, never
-- from the fragment: @f x y@ is an expression as well as a type.  A
-- fragment is taken for a type
--
-- * in quotation marks, when the words in front of it end in @type@ or
--   @kind@ (@expected type ‘T’@, @actual type ‘T’@, @of type ‘T’@), in
--   @No instance for@, @Could not deduce@, @instance for@,
--   @instances for@, @instance of@, @constraint@ or @standing for@ (the
--   words can be the end of the line in front), or when it follows a quoted
--   type and the word @with@ (@Couldn't match type ‘A’ with ‘B’@);
-- * in parentheses after @No instance for@ and @Could not deduce@, as
--   older compilers write the constraint, and in @add (C a) to the context
--   of@;
-- * as the rest of a line that starts with one of the labels @Expected:@,
--   @Actual:@, @with:@, @Couldn't match type:@, @Couldn't match expected
--   type:@, @with actual type:@ (and the same with @kind@), @from the
--   context:@ or @or from:@;
-- * after the @::@ of a line @name :: type@, in a list of bindings (after
--   a line that ends in @include@, as in @Relevant bindings include@ and
--   @Valid hole fits include@, in @the type signature for:@, in @Top-level
--   binding with no type signature:@ or in @When matching types@) and after
--   @Found hole:@, @Variable not in scope:@, @Data constructor not in
--   scope:@, @Top-level binding with no type signature:@ and @In the type
--   signature:@.  The @::@ becomes curly's @:@ there.
--
-- The names the translation of loops, @return@ and assignments adds do not
-- appear: an item of the context (@In the expression: ...@) or a binding
-- that mentions one is left out, and a use of one is called what it is in
-- curly, a @for@ loop for example.  The same is done for the other
-- constructs the translation writes: a @case@ that is no @match@ of the
-- source, the @else pure ()@ of an @if@ without @else@, the @_ <-@ of a
-- statement in a loop, the qualifier of the modules it imports.  Whether
-- the source has a @match@, a guard or a @let _ <-@ at the place of the
-- diagnostic is read from its syntax tree ('rewriteMessageAt'); without
-- the source only what needs none is done.  The first line of a message is
-- never left out.
--
-- The operator @\/=@ on its own in quotation marks becomes curly's @!=@.
-- The patterns that a warning about an incomplete match lists are written
-- in curly notation, and the item that lists them speaks of a @match@
-- ('missingPatterns').
-- Everything else is left alone, and that includes every expression
-- (@In the expression: f x y@, @namely ‘length h’@): reading an expression
-- needs the fixities of its operators, which the message does not have.
-- A type that GHC broke over several lines is left alone as well.
--
-- /Whether a fragment was understood/ is not left to the code that
-- rewrites it.  The curly text is given to curly's own parser and emitter
-- as the type of a @let@, and the Haskell that comes out must be the
-- fragment again, token for token.  If it is not, or if curly rejects the
-- text, the fragment stays as it was ('curlyType').  So a rewritten
-- fragment is always a spelling of the same type that curly translates
-- back to what GHC printed; what this module does not understand (an
-- unboxed tuple, redundant parentheses) is shown in Haskell notation.  Two
-- liberties are taken: the kind @*@ is written @Type@ and checked as that,
-- and the tick of a promoted constructor is dropped, because curly has none.
module Curly.Ghc.Rewrite
  ( rewriteMessage
  , rewriteMessageLines
  , rewriteMessageAt
  , rewriteMessageLinesAt
  , curlyType
  , curlyPattern
  ) where

import Control.Applicative ((<|>))
import Data.Char (isAlphaNum, isSpace)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Emit
import Curly.Ghc.Site
import Curly.HsLex
import Curly.Parser (ParseResult (..))
import Curly.Token

-- | A message of GHC with its types in curly notation; lines are separated
-- by line feeds.
rewriteMessage :: Text -> Text
rewriteMessage = T.intercalate "\n" . rewriteMessageLines . T.splitOn "\n"

-- | The same for the lines of a message, which may be indented and may
-- start with the header line of the diagnostic (@file:line:col: error:@).
-- The indentation of every line stays as it is.
rewriteMessageLines :: [Text] -> [Text]
rewriteMessageLines = rewriteTypes . missingPatterns . withoutTranslation Nothing

-- | 'rewriteMessage' for a diagnostic at a line and a column of a source.
-- With the source, more of what a message quotes from the translation is
-- recognised: see 'Place'.
rewriteMessageAt :: ParseResult -> (Int, Int) -> Text -> Text
rewriteMessageAt parsed at = T.intercalate "\n" . rewriteMessageLinesAt parsed at . T.splitOn "\n"

rewriteMessageLinesAt :: ParseResult -> (Int, Int) -> [Text] -> [Text]
rewriteMessageLinesAt parsed at = rewriteTypes . missingPatterns . withoutTranslation (Just (placeAt parsed at))

-- ---------------------------------------------------------------------------
-- What a message shows of the translation

-- | What the source has at the position of a diagnostic, as far as it
-- tells the Haskell that stands for something the user wrote (the @case@ of
-- a @match@) from the Haskell the translation adds (the @case@ of a @var@,
-- of a @let ... else@, of a condition with @let@).
data Place = Place
  { placeArms     :: [[Text]]
    -- ^ the names in each pattern of the arms of a @match@ around it
  , placeGuard    :: Bool   -- ^ in a guard of such an arm
  , placeWildBind :: Bool   -- ^ in a statement @let _ <- e@
  , placeBareIf   :: Bool
    -- ^ its declaration has an @if@ without @else@, and no @else pure(())@
    -- that someone wrote
  , placeAdded    :: Bool
    -- ^ the source has no token there: the diagnostic is about something
    -- the translation added behind the tokens of the line
  , placeTry      :: Bool   -- ^ in a @try@ with clauses or @finally@
  , placeLoopEnd  :: Bool
    -- ^ at the @}@ of a loop that is a statement or at a @break@ in it: the
    -- diagnostic is about the nothing that the loop gives, which the
    -- translation writes there
  }

placeAt :: ParseResult -> (Int, Int) -> Place
placeAt parsed at = Place
  { placeArms = [patternNames p | n <- path, nodeKind n == KAlt, p <- childNodes n, isPatKind (nodeKind p)]
  , placeGuard = fmap nodeKind (find ((`elem` [KGuardAlt, KECond, KQuals]) . nodeKind) path) == Just KGuardAlt
  , placeWildBind = or [True | n <- path, nodeKind n == KSBind, (p : _) <- [childNodes n], nodeKind p == KPWild]
  , placeBareIf = case drop 1 (reverse path) of
      (declaration : _) ->
        let ifs = [n | n <- subtree declaration, nodeKind n == KEIf]
            elseOf n = [e | (CTok t, CNode e) <- zip (nodeChildren n) (drop 1 (nodeChildren n)), tokIsKw "else" t]
        in any (null . elseOf) ifs && not (any (any ((== "pure(())") . T.concat . map tokText . nodeTokens) . elseOf) ifs)
      [] -> False
  , placeAdded = isNothing (siteAt parsed at)
  , placeTry = any ((== KETry) . nodeKind) path
  , placeLoopEnd = isJust (siteAt parsed at >>= loopEndAt path)
  }
  where
    path = maybe [] (pathTo (parseTree parsed)) (siteAt parsed at <|> siteBefore parsed at)
    subtree n = n : concatMap subtree (childNodes n)
    patternNames p =
      [ unqualifiedName (T.filter (/= '`') (tokText t))
      | t <- nodeTokens p, tokKind t `elem` [TkVarId, TkConId, TkQVarId, TkQConId, TkBacktick] ]

-- | @M.x@ without the @M.@.
unqualifiedName :: Text -> Text
unqualifiedName = T.takeWhileEnd (/= '.')

-- | A message without what belongs to the translation and not to the
-- source.
--
-- * An item of the context (@In the expression: ...@) is left out if it
--   quotes a name of the translation, a @case@ that no @match@ stands
--   behind (the value of a @match@ is in parentheses, that of the others is
--   not), an alternative or a guard of such a @case@, the @else pure ()@
--   of an @if@ without @else@, the @pure ()@ at the end of a loop, or what
--   stands around the blocks of a @try@.  The last five need the source.
-- * A binding with such a name is left out of a list of bindings, and a
--   suggestion to use a name that only the translation can see out of a
--   list of suggestions.
-- * A use of a helper is called what it is in the source, @_ <- e@ for a
--   statement in a loop is @e@, and the selector GHC names for a field is
--   the field.
withoutTranslation :: Maybe Place -> [Text] -> [Text]
withoutTranslation place ls
  | any (\l -> T.any (== '\ESC') l || "{" `T.isPrefixOf` l) ls = ls
  -- the context goes first: an item of it can end with a line that starts
  -- with a name of the translation, as an entry of a list of suggestions does
  | otherwise = map named (withoutSuggestions (items False ls))
  where
    -- Lines with what belongs to each: the lines behind it that are
    -- indented further.  The flag: the item in front, which had the
    -- bullet, is gone.
    items _ [] = []
    items bulletLost (l : rest)
      | isHeaderLine l || T.null (T.strip l) = l : items False rest
      | otherwise =
          let (inner, others) = span (\x -> not (T.null (T.strip x)) && column x > column l) rest
              (lead, content) = splitLead l
              bullet = T.any (not . isSpace) lead
              lost = bullet || bulletLost
              shown | bulletLost && not bullet = T.dropEnd 2 lead <> "• " <> content
                    | otherwise = l
              gone = items lost others
              (shown', inner') = statement shown inner
          in if "In " `T.isPrefixOf` content && quotesTranslation content inner || "curly'" `T.isPrefixOf` content || "Curly'Shown" `T.isInfixOf` content then gone
             else if any (`T.isSuffixOf` T.stripEnd content) listHeaders
               then case items False inner of
                 [] | not (null inner) -> gone
                 inner'' -> shown : inner'' ++ items False others
             else shown' : inner' ++ items False others
    column l = T.length (fst (splitLead l))

    -- an item of the context that quotes the translation
    quotesTranslation content inner =
      let whole = T.unwords (map T.strip (content : inner))
          code = [t | t <- hsLex defaultHsLexOptions whole, not (hsIsTrivia t)]
          label what = ("In " <> what) `T.isPrefixOf` content
      in "curly'" `T.isInfixOf` whole
           || any (`T.isInfixOf` whole) ["Curly.evaluate", "Curly.finally", "Curly.join"]
           || generatedCase code
           || case place of
                Nothing -> False
                Just p ->
                  label "a case alternative:" && not (notMatchedLabel `T.isInfixOf` whole)
                      && alternativeNames (drop 5 code) `notElem` placeArms p
                    || label "a stmt of a pattern guard for" && not (placeGuard p)
                    -- what stands around the block of a `try` and the block of a clause
                    || placeTry p && any label
                         [ "the second argument of ‘(=<<)’", "the second argument of ‘fmap’", "the first argument of ‘Just’"
                         , "the expression: Just ", "the expression: fmap Right " ]
                    || placeBareIf p && (unitElse code || placeAdded p && unitOnly code)
                    || placeLoopEnd p && unitOnly code

    -- `case` without a value in parentheses: not that of a `match`
    generatedCase = \case
      (c : rest@(next : _))
        -- the words of GHC: `In a case alternative`
        | is "case" c, hsKind c == HsKeyword, not (is "alternative" next) -> not (matchValue rest) || generatedCase rest
      (_ : rest) -> generatedCase rest
      [] -> False
    matchValue = \case
      (open : rest@(next : _)) | is "(" open, not (is ")" next) -> case closing (1 :: Int) rest of
        (t : _) -> is "of" t
        [] -> False
      _ -> False
    closing depth = \case
      (t : rest)
        | is "(" t -> closing (depth + 1) rest
        | is ")" t -> if depth == 1 then rest else closing (depth - 1) rest
        | otherwise -> closing depth rest
      [] -> []

    -- the names of the pattern of `pat -> e` and of `pat | guard -> e`
    alternativeNames code =
      [ unqualifiedName (hsText t)
      | t <- takeWhile (\t -> not (hsKind t == HsReservedOp && hsText t `elem` ["->", "|"])) code
      , hsKind t `elem` [HsVarId, HsConId] ]

    unitElse = \case
      (e : p : open : close : _) | is "else" e, hsText p `elem` ["pure", "Curly.pure"], is "(" open, is ")" close -> True
      (_ : rest) -> unitElse rest
      [] -> False

    -- `In the expression: pure ()` and `In the first argument of ‘pure’,
    -- namely ‘()’`: the `else` of an `if` that has none
    unitOnly code = case reverse (filter ((/= HsError) . hsKind) code) of
      (close : open : p : _) -> is ")" close && is "(" open && hsText p `elem` ["pure", "Curly.pure", "namely"]
      _ -> False

    -- a statement of a loop body is written `_ <- e`
    statement shown inner
      | Just p <- place, not (placeWildBind p) = case (T.breakOn doLabel shown, inner) of
          ((before, after), _)
            | Just e <- T.stripPrefix (doLabel <> " _ <- ") after -> (before <> doLabel <> " " <> e, inner)
          ((_, after), first : more)
            | after == doLabel, (space, text) <- T.span isSpace first, Just e <- T.stripPrefix "_ <- " text ->
                (shown, (space <> e) : more)
          _ -> (shown, inner)
      | otherwise = (shown, inner)
    doLabel = "In a stmt of a 'do' block:"

    -- ‘curly'b3’: the name of a result that was taken with `?`
    results t = case T.breakOn "‘curly'b" t of
      (before, after)
        | T.null after -> t
        | (digits, more) <- T.span (`elem` ['0' .. '9']) (T.drop 8 after), not (T.null digits), Just rest <- T.stripPrefix "’" more ->
            fromMaybe before (T.stripSuffix "a use of " before) <> "the result of a `?`" <> results rest
        | otherwise -> before <> T.take 8 after <> results (T.drop 8 after)
    named l = selectors (unqualified (results (foldl (\t (name, what) -> T.replace ("‘" <> name <> "’") what (T.replace ("a use of ‘" <> name <> "’") what t)) l
      [ ("curly'for", "a `for` loop"), ("curly'while", "a `while` loop")
      , ("curly'set", "an assignment"), ("curly'join", "the rest of the block"), ("curly'var", "a variable")
      , ("curly'yield", "a `yield`"), ("curly'collect", "the list of a loop")
      , ("curly'show", "a `#{…}` insertion"), ("curly'shown", "a `#{…}` insertion")
      , ("curly'try", "a `try`"), ("curly'catch", "a `catch` clause") ])))
    unqualified t = case T.breakOn "Curly." t of
      (before, after)
        | T.null after -> t
        | maybe True (\(_, c) -> not (isAlphaNum c || c `elem` ("_'./" :: String))) (T.unsnoc before) -> before <> unqualified (T.drop 6 after)
        | otherwise -> before <> "Curly." <> unqualified (T.drop 6 after)
    -- ‘M.$sel:zip:City’, as GHC 9.6 and 9.8 name a field of a record
    -- update, is ‘zip’
    selectors t = case T.breakOn "$sel:" t of
      (before, after)
        | T.null after -> t
        | (name, more) <- T.break (== ':') (T.drop 5 after), not (T.null name) ->
            T.dropWhileEnd (\c -> isAlphaNum c || c `elem` ("_'." :: String)) before <> name
              <> selectors (T.dropWhile (\c -> isAlphaNum c || c `elem` ("_':" :: String)) more)
        | otherwise -> t

-- | A list of suggestions (@Suggested fix: Perhaps use ...@) without the
-- names that are in scope for the translation only: those of its helpers,
-- and those of the modules it imports under the name @Curly@.
withoutSuggestions :: [Text] -> [Text]
withoutSuggestions ls
  | any internal ls = tidy (filter (not . internal) ls)
  | otherwise = ls
  where
    -- ‘Curly.for_’ (imported from Data.Foldable),
    internal l =
      let text = T.stripStart l
          entry = fromMaybe text (listToMaybe [r | p <- ["Suggested fix: Perhaps use ", "Perhaps use ", "Perhaps you meant "], Just r <- [T.stripPrefix p text]])
      in any (`T.isPrefixOf` entry) ["‘Curly.", "‘curly'", "‘Curly'", "`Curly.", "`curly'", "`Curly'"]
    -- a heading without entries goes, and so does the comma of an entry
    -- that is the last one now
    tidy = \case
      (l : rest)
        | any (`T.isSuffixOf` T.stripEnd l) ["Suggested fix:", "Perhaps use one of these:", "Suggested fixes:"]
        , not (deeper l rest) -> tidy rest
        | "," `T.isSuffixOf` T.stripEnd l, "‘" `T.isPrefixOf` T.stripStart l, not (sameLevel l rest) ->
            T.dropEnd 1 (T.stripEnd l) : tidy rest
        | otherwise -> l : tidy rest
      [] -> []
    indentOf = T.length . T.takeWhile isSpace
    deeper l = \case
      (n : _) -> not (T.null (T.strip n)) && indentOf n > indentOf l
      [] -> False
    sameLevel l = \case
      (n : _) -> not (T.null (T.strip n)) && indentOf n == indentOf l
      [] -> False

-- ---------------------------------------------------------------------------
-- The patterns a match does not cover

-- | What GHC writes in front of the patterns that a @match@, a @let@ or
-- the parameters of a function leave out (@-Wincomplete-patterns@).
notMatchedLabel :: Text
notMatchedLabel = "not matched:"

-- | The warning about patterns that are not matched, in curly's terms: the
-- item is one about a @match@ where GHC speaks of a @case@ alternative,
-- and the patterns are in curly notation, @Circle(_)@ and @[_, ..._]@ for
-- @Circle _@ and @(_:_)@.  They stand behind the label on its line, or one
-- on a line below it; the patterns of the parameters of a function are
-- several on a line, @Nothing _@, and are separated by commas here.
--
-- As with the types, a pattern is rewritten only if curly translates the
-- result back to the tokens GHC printed, parentheses aside ('curlyPattern');
-- if one of the patterns of a message is not, all of them stay as they are.
missingPatterns :: [Text] -> [Text]
missingPatterns ls
  | any (\l -> T.any (== '\ESC') l || "{" `T.isPrefixOf` l) ls = ls
  | not (any listsPatterns ls) = ls
  | otherwise = go (map relabel ls)
  where
    listsPatterns l = case T.breakOn notMatchedLabel l of
      (before, after) -> not (T.null after) && "Patterns " `T.isInfixOf` before

    relabel l = foldl (\t old -> T.replace old "In a `match`:" t) l ["In a case alternative:", "In a \\case alternative:"]

    go [] = []
    go (l : rest)
      | listsPatterns l =
          let (before, after) = T.breakOn notMatchedLabel l
              inline = T.strip (T.drop (T.length notMatchedLabel) after)
              arity = max 1 (length (fragments (snd (T.breakOn "Patterns " before))))
              (below, others) = span (\x -> not (T.null (T.strip x)) && indentOf x > indentOf l) rest
          in if not (T.null inline)
               then maybe l (\p -> before <> notMatchedLabel <> " " <> p) (patternLine arity inline) : go rest
               else case mapM (\x -> (T.takeWhile isSpace x <>) <$> patternLine arity (T.strip x)) below of
                 Just below' -> l : below' ++ go others
                 Nothing -> l : below ++ go others
      | otherwise = l : go rest
    indentOf = T.length . T.takeWhile isSpace
    fragments t = case nextFragment t of
      Just (_, _, inner, _, more) -> inner : fragments more
      Nothing -> []

    -- `p`, `p where p is not one of {0, 1}`, and `...` for more of them
    patternLine arity t
      | t == "..." = Just t
      | otherwise =
          let (pat, suffix) = T.breakOn " where " t
              tokens = [x | x <- hsLex defaultHsLexOptions pat, not (hsIsTrivia x)]
          in if arity == 1
               then (<> suffix) <$> curlyPattern pat
               else case groups tokens of
                 gs | length gs == arity, not (applied tokens) ->
                        (<> suffix) . T.intercalate ", " <$> mapM (curlyPattern . T.unwords . map hsText) gs
                 _ -> Nothing

-- | A name directly in front of an opening parenthesis: curly's notation
-- for an application, which GHC never prints in a pattern.
applied :: Tokens -> Bool
applied ts = or [ hsEndOffset a == hsOffset b | (a, b) <- zip ts (drop 1 ts), hsKind a `elem` [HsVarId, HsConId], is "(" b ]

-- | A pattern, as GHC prints the ones that are not matched, in curly
-- notation, if this module reads it and curly translates the result back
-- to the same tokens, parentheses aside.  Text that is in curly notation
-- already is not read.
curlyPattern :: Text -> Maybe Text
curlyPattern fragment
  | any (\t -> hsKind t `elem` [HsError, HsPragma, HsLineComment, HsBlockComment, HsQuasiQuote, HsCppLine]) tokens = Nothing
  | null tokens || applied tokens = Nothing
  | otherwise = do
      curly <- patternText tokens
      back <- translatedPattern curly
      if bare back == bare (map hsText tokens) then Just curly else Nothing
  where
    tokens = [t | t <- hsLex defaultHsLexOptions fragment, not (hsIsTrivia t)]
    bare = filter (`notElem` ["(", ")"])

-- | The Haskell tokens curly makes of a pattern: the pattern is the one of
-- the only branch of a @match@.
translatedPattern :: Text -> Maybe [Text]
translatedPattern curly =
  case emitSource (defaultEmitOptions "pattern") { eoPositions = PositionsHeader } ("let t = match { " <> curly <> " -> () }\n") of
    (_, Just r) -> case [hsText t | t <- hsLex defaultHsLexOptions (erText r), hsKind t /= HsPragma, not (hsIsTrivia t)] of
      ("{" : "t" : "=" : "\\" : "case" : "{" : rest) | (pat@(_ : _), "->" : "(" : ")" : "}" : _) <- break (== "->") rest -> Just pat
      _ -> Nothing
    _ -> Nothing

-- | A pattern: an application of a constructor, constructors that are
-- operators between their operands, or the elements of a list in front of
-- its rest, @x:y:_@.
patternText :: Tokens -> Maybe Text
patternText ts = case operands ts of
  ([one], []) -> applicationText one
  (parts@(_ : _ : _), ops)
    | all (is ":") ops -> do
        elements <- mapM applicationText (init parts)
        case last parts of
          [open, close] | is "[" open, is "]" close -> pure ("[" <> T.intercalate ", " elements <> "]")
          [rest] | is "_" rest || hsKind rest == HsVarId -> pure ("[" <> T.intercalate ", " elements <> ", ..." <> hsText rest <> "]")
          _ -> Nothing
  ([left, right], [op]) | hsKind op == HsConSym -> do
    l <- operandOf left
    r <- operandOf right
    pure (l <> " " <> hsText op <> " " <> r)
  _ -> Nothing
  where
    -- an operand that has an operator inside keeps its parentheses
    operandOf g = case g of
      (open : rest@(_ : _)) | is "(" open, is ")" (last rest), (_ : _ : _, _) <- operands (init rest), [_] <- commaParts (init rest) ->
        (\p -> "(" <> p <> ")") <$> patternText (init rest)
      _ -> applicationText g

    applicationText g = case groups g of
      [atom] -> patternAtom atom
      ([c] : arguments) | hsKind c == HsConId -> do
        as <- mapM patternAtom arguments
        pure (hsText c <> "(" <> T.intercalate ", " as <> ")")
      _ -> Nothing

    -- the operands and the operators between them, outside of brackets
    operands = go (0 :: Int) []
      where
        go _ acc [] = ([reverse acc], [])
        go depth acc (t : rest)
          | depth == 0, hsKind t == HsConSym || is ":" t = let (ps, os) = go depth [] rest in (reverse acc : ps, t : os)
          | hsText t `elem` ["(", "["] = go (depth + 1) (t : acc) rest
          | hsText t `elem` [")", "]"] = go (depth - 1) (t : acc) rest
          | otherwise = go depth (t : acc) rest

-- | A pattern that stands as an argument: a name, a literal, or something
-- in brackets.  The parentheses Haskell needs around an application are
-- not written between the parentheses of curly's.
patternAtom :: Tokens -> Maybe Text
patternAtom g = case g of
  [t] | hsKind t `elem` [HsVarId, HsConId, HsInteger, HsFloat, HsChar, HsString] -> Just (hsText t)
      | is "_" t -> Just "_"
  [minus, n] | is "-" minus, hsKind n `elem` [HsInteger, HsFloat] -> Just ("-" <> hsText n)
  (open : rest@(_ : _))
    | is "(" open, is ")" (last rest) -> case init rest of
        [] -> Just "()"
        inner -> case commaParts inner of
          [_] -> if isNegative inner then patternAtom inner else patternText inner
          parts -> (\ps -> "(" <> T.intercalate ", " ps <> ")") <$> mapM patternText parts
    | is "[" open, is "]" (last rest) -> case init rest of
        [] -> Just "[]"
        inner -> (\ps -> "[" <> T.intercalate ", " ps <> "]") <$> mapM patternText (commaParts inner)
  _ -> Nothing
  where
    isNegative = \case
      [minus, _] -> is "-" minus
      _ -> False

rewriteTypes :: [Text] -> [Text]
rewriteTypes ls = go "" Nothing (zip ls (drop 1 (map Just ls) ++ [Nothing]))
  where
    -- before: the text of the line in front, for a fragment in quotation
    -- marks that GHC moved to a line of its own
    go _ _ [] = []
    go before list ((l, next) : rest)
      -- colours, and diagnostics written as JSON, are not looked into
      | T.any (== '\ESC') l || "{" `T.isPrefixOf` l = l : go "" list rest
      | otherwise =
          let (prefix, content) = splitLead l
              indent = if isHeaderLine l then 0 else T.length (T.takeWhile isSpace l)
              -- a list of bindings ends where the indentation goes back
              list' = case list of
                Just h | indent <= h, not (T.null (T.strip l)) -> Nothing
                other -> other
              continued = continues indent next
              content' = fromMaybe (quoted before content) $ listToMaybe
                [ r | Just r <- [signatureLine (list' /= Nothing) continued content, labelLine (T.length prefix) next content] ]
              opens = any (`T.isSuffixOf` T.stripEnd content) listHeaders
          in (prefix <> content') : go content (if opens then Just indent else list') rest

    -- the type after `name ::` goes on in the next line
    continues indent = \case
      Just n | not (T.null (T.strip n)) ->
        let lead = T.length (T.takeWhile isSpace n)
            text = T.stripStart n
        in lead > indent && not (any (`T.isPrefixOf` text) ["(", "with ", "at "])
      _ -> False

listHeaders :: [Text]
listHeaders =
  [ "include", "the type signature for:", "In the type signature:"
  , "Top-level binding with no type signature:", "When matching types", "When matching kinds" ]

isHeaderLine :: Text -> Bool
isHeaderLine l = not (T.null l) && not (isSpace (T.head l)) && any (`T.isInfixOf` l) [": error:", ": warning:"]

-- | What is in front of the text of a line: the indentation and a bullet,
-- or the position, the severity and the tags of a header line.
splitLead :: Text -> (Text, Text)
splitLead l
  | isHeaderLine l =
      let marker = fromMaybe ": error:" (find (`T.isInfixOf` l) [": error:", ": warning:"])
          (before, after) = T.breakOn marker l
          (tagged, content) = tags (T.drop (T.length marker) after)
      in (before <> marker <> tagged, content)
  | otherwise =
      let (space, rest) = T.span isSpace l
      in case find (`T.isPrefixOf` rest) ["• ", "* "] of
           Just bullet -> (space <> bullet, T.drop (T.length bullet) rest)
           Nothing -> (space, rest)
  where
    -- [GHC-83865] [-Wunused-imports]
    tags t =
      let (space, rest) = T.span isSpace t
      in case T.uncons rest of
           Just ('[', _) | (tag, more) <- T.breakOn "]" rest, not (T.null more), not (T.any isSpace tag) ->
             let (ts, content) = tags (T.drop 1 more) in (space <> tag <> "]" <> ts, content)
           _ -> (space, rest)

-- ---------------------------------------------------------------------------
-- The three places of a type

-- | @[lead-in: ]name :: type[ (bound at ...)]@.  Without a lead-in the line
-- has to be in a list of bindings.
signatureLine :: Bool -> Bool -> Text -> Maybe Text
signatureLine inList continued content
  | continued = Nothing
  | otherwise = do
      let (leadIn, rest) = case find (`T.isPrefixOf` content) signatureLeadIns of
            Just p -> (p, T.drop (T.length p) content)
            Nothing -> ("", content)
      if T.null leadIn && not inList then Nothing else Just ()
      (name, afterName) <- binder rest
      afterColons <- T.stripPrefix " :: " afterName
      let (ty, suffix) = splitSuffix afterColons
      ty' <- curlyType ty
      pure (leadIn <> name <> " : " <> ty' <> suffix)
  where
    -- x, M.x', _, _hole, (+++), (M.!)
    binder t = case T.uncons t of
      Just ('(', _) ->
        let (op, more) = T.breakOn ")" t
        in if T.null more || T.any isSpace op || T.length op < 2 then Nothing else Just (op <> ")", T.drop 1 more)
      _ ->
        let (name, more) = T.span (\c -> isAlphaNum c || c `elem` ("_'.#" :: String)) t
        in if T.null name then Nothing else Just (name, more)
    splitSuffix t =
      case [ T.breakOn s t | s <- [" (bound at ", " (imported from ", " (defined at "], s `T.isInfixOf` t ] of
        (split : _) -> split
        [] -> (T.stripEnd t, T.takeWhileEnd isSpace t)

signatureLeadIns :: [Text]
signatureLeadIns =
  [ "Found hole: ", "Variable not in scope: ", "Data constructor not in scope: "
  , "Top-level binding with no type signature: ", "In the type signature: " ]

-- | @label: type@ to the end of the line.  The type must not go on in the
-- next line, which it does when that line starts at or behind the column
-- of the type.
labelLine :: Int -> Maybe Text -> Text -> Maybe Text
labelLine column next content = do
  label <- find (\lbl -> (lbl <> ": ") `T.isPrefixOf` content) typeLabels
  let (gap, ty) = T.span isSpace (T.drop (T.length label + 1) content)
      start = column + T.length label + 1 + T.length gap
      goesOn = case next of
        Just n | not (T.null (T.strip n)) -> T.length (T.takeWhile isSpace n) >= start
        _ -> False
  if goesOn || T.null ty then Nothing else Just ()
  ty' <- curlyType (T.stripEnd ty)
  pure (label <> ":" <> gap <> ty' <> T.takeWhileEnd isSpace ty)

typeLabels :: [Text]
typeLabels =
  [ "Expected", "Actual", "with", "from the context", "or from"
  , "Couldn't match type", "Couldn't match expected type", "with actual type"
  , "Couldn't match kind", "Couldn't match expected kind", "with actual kind"
  , "Expected kind", "Actual kind" ]

-- | The fragments in quotation marks, and the constraint in parentheses of
-- older compilers.  The first argument is the line in front: the words
-- that say what a fragment is can end there, as in
--
-- > Can't make a derived instance of
-- >   ‘Num Age’ with the stock strategy:
quoted :: Text -> Text -> Text
quoted before = go False carried
  where
    carried | any (`T.isSuffixOf` (before <> " ")) typeLeadIns = T.stripEnd before <> " "
            | otherwise = ""
    bare seen = bareAt (T.drop (T.length carried) seen)

    -- afterType: the fragment before this text was a type; seen: the text
    -- of the line up to here, for the words in front of a fragment
    go afterType seen t = case nextFragment t of
      Nothing -> bare seen t
      Just (before, open, inner, close, rest) ->
        let lead = seen <> before
            isType = any (`T.isSuffixOf` lead) typeLeadIns || (afterType && before == " with ")
              -- Patterns of type ‘Maybe Int’, ‘[Int]’ not matched
              || (afterType && before == ", " && "Patterns of type " `T.isInfixOf` seen)
            inner' | inner == "/=" = "!="
                   | otherwise = if isType then fromMaybe inner (curlyType inner) else inner
        in bare seen before <> open <> inner' <> close <> go isType (lead <> open <> inner <> close) rest

    -- No instance for (Num String) arising from ...
    bareAt seen t = case [ (p, r, after) | (p, after) <- bareLeadIns
                                       , let (b, r) = T.breakOn p t, not (T.null r), T.null (T.strip (seen <> b)) ] of
      ((p, r, after) : _)
        | Just (group, rest) <- parenthesised (T.drop (T.length p) r)
        , T.null rest || after `T.isPrefixOf` rest
        , Just group' <- curlyType group ->
            T.take (T.length t - T.length r) t <> p <> group' <> rest
      _ -> t

    parenthesised t = case T.uncons t of
      Just ('(', _) -> closing (0 :: Int) 0 t
      _ -> Nothing
    closing depth n t = case T.uncons (T.drop n t) of
      Nothing -> Nothing
      Just (c, _)
        | c == '(' -> closing (depth + 1) (n + 1) t
        | c == ')' -> if depth == 1 then Just (T.splitAt (n + 1) t) else closing (depth - 1) (n + 1) t
        | otherwise -> closing depth (n + 1) t

-- | What stands in front of a constraint in parentheses, at the start of a
-- line, and what follows it unless the line ends there.
bareLeadIns :: [(Text, Text)]
bareLeadIns = [("No instance for ", " "), ("Could not deduce ", " "), ("add ", " to the context of")]

typeLeadIns :: [Text]
typeLeadIns =
  [ "type ", "kind ", "No instance for ", "Could not deduce ", "instance for ", "instances for "
  , "instance of ", "constraint ", "standing for " ]

-- | The first fragment in quotation marks that ends on this line: the text
-- before it, the opening mark, the fragment, the closing mark, the rest.
-- GHC writes @‘x’@, and @`x'@ where the terminal is not known to show
-- the former.
nextFragment :: Text -> Maybe (Text, Text, Text, Text, Text)
nextFragment t =
  let (before, from) = T.break (\c -> c == '‘' || c == '`') t
  in case T.uncons from of
       Nothing -> Nothing
       Just ('‘', body) ->
         let (inner, rest) = T.break (== '’') body
         in if T.null rest || T.any (== '‘') inner then Nothing
            else Just (before, "‘", inner, "’", T.drop 1 rest)
       Just (_, body) -> case asciiEnd 0 body of
         Just n -> Just (before, "`", T.take n body, "'", T.drop (n + 1) body)
         -- a backtick that opens nothing: look behind it
         Nothing -> do
           (b, o, i, c, r) <- nextFragment body
           pure (before <> "`" <> b, o, i, c, r)
  where
    -- the closing mark is the first ' that no name goes on behind (a
    -- promoted constructor has one in front: 'True)
    asciiEnd n body = case T.uncons (T.drop n body) of
      Nothing -> Nothing
      Just ('`', _) -> Nothing
      Just ('\'', after)
        | maybe True (\(c, _) -> not (isAlphaNum c || c `elem` ("_'[(:" :: String))) (T.uncons after) -> Just n
      _ -> asciiEnd (n + 1) body

-- ---------------------------------------------------------------------------
-- One type

-- | A Haskell type in curly notation, if this module reads it as a type
-- and curly translates the result back to the same tokens.  The result can
-- be the text it was given: @Int -> Int@ is the same in both.
curlyType :: Text -> Maybe Text
curlyType fragment
  | T.any (\c -> c == '\n' || c == '\r') fragment = Nothing
  | any (\t -> hsKind t `elem` [HsError, HsPragma, HsLineComment, HsBlockComment, HsQuasiQuote, HsCppLine]) tokens = Nothing
  | otherwise = case tokens of
      [] -> Nothing
      [t] | hsKind t `elem` [HsVarId, HsConId] -> Just (if hsText t == T.strip fragment then fragment else hsText t)
      _ -> do
        curly <- typeText tokens
        back <- translated curly
        if singleParens back == singleParens (map hsText tokens)
          then Just (if squeeze curly == squeeze fragment then fragment else curly)
          else Nothing
  where
    tokens = untick (starKinds (hsLex defaultHsLexOptions fragment))
    squeeze = T.filter (not . isSpace)

-- | The kind @*@ is curly's @Type@ (a @*@ after an angle bracket would not
-- even be a token of its own).  It is the kind and not a type operator
-- where it stands as an operand: nothing that could be an operand of it on
-- either side.  The token is renamed before the type is read, so the check
-- of 'curlyType' expects @Type@ in its place and nothing else changes.
starKinds :: [HsToken] -> [HsToken]
starKinds = go True
  where
    go _ [] = []
    go operandExpected (t : rest)
      | is "*" t, operandExpected, maybe True (opens . hsText) (listToMaybe rest) =
          t { hsKind = HsConId, hsText = "Type" } : go False rest
      | otherwise = t : go (hsText t `elem` ["(", "[", ",", "->", "=>", "::"]) rest
    opens x = x `elem` [")", "]", ",", "->", "=>"]

-- | Without the tick of a promoted constructor.
untick :: [HsToken] -> [HsToken]
untick = \case
  (tick : c : rest) | hsKind tick == HsTick, hsKind c == HsConId -> c : untick rest
  (t : rest) -> t : untick rest
  [] -> []

-- | With one pair of parentheses where there are two: the parameter
-- @((a, b))@ of a function type is written that way in curly, and the
-- translation keeps it.
singleParens :: [Text] -> [Text]
singleParens = \case
  ("(" : rest@("(" : _)) | (inner, ")" : after) <- splitAt (groupLength rest) rest -> singleParens (inner ++ after)
  (t : rest) -> t : singleParens rest
  [] -> []
  where
    groupLength ts = 1 + length (takeWhile (> (0 :: Int)) (drop 1 (scanl depth 0 ts)))
    depth n t
      | t == "(" = n + 1
      | t == ")" = n - 1
      | otherwise = n

-- | The Haskell tokens curly makes of a type: the type is the signature of
-- a @let@ in a one-line module, in a list
-- because the type of a @let@ itself cannot have constraints.
translated :: Text -> Maybe [Text]
translated curly =
  case emitSource (defaultEmitOptions "type") { eoPositions = PositionsHeader } ("let t: [" <> curly <> "] = t\n") of
    (_, Just r) -> case [hsText t | t <- hsLex defaultHsLexOptions (erText r), hsKind t /= HsPragma, not (hsIsTrivia t)] of
      ("{" : "t" : "::" : sig) | ("[" : rest) <- ownForall sig, (ty@(_ : _), ";" : "t" : "=" : _) <- break (== ";") rest -> Just (init ty)
      _ -> Nothing
    _ -> Nothing
  where
    -- the type variables of the type, which the emitter binds in front of it
    ownForall ts = case ts of
      ("forall" : rest) -> drop 1 (dropWhile (/= ".") rest)
      _ -> ts

-- A small reader of Haskell types over the tokens of "Curly.HsLex".  It
-- only has to be right about what it accepts as far as the check in
-- 'curlyType' cannot tell: that check compares tokens, so what matters
-- here is which token sequences are applications.

type Tokens = [HsToken]

is :: Text -> HsToken -> Bool
is s t = hsText t == s

-- | A whole type: a @forall@, a context, a function or operands with
-- operators between them.  The arrows of a function are collected into one
-- parameter list, as curly writes it: @(A, B) -> C@.
typeText :: Tokens -> Maybe Text
typeText ts
  | (t : rest) <- ts, is "forall" t = do
      let (binders, body) = break (is ".") rest
      bs <- mapM binderText (groups binders)
      if null bs || null body then Nothing else Just ()
      inner <- typeText (drop 1 body)
      pure ("forall<" <> T.intercalate ", " bs <> "> " <> inner)
  | Just (context, body) <- breakTop (is "=>") ts, maybe True ((> length context) . length . fst) (breakTop (is "->") ts) =
      (\c b -> c <> " => " <> b) <$> infixText context <*> typeText body
  | (params@(_ : _), result) <- arrows ts = do
      ps <- mapM argumentText (if length params == 1 then [] else params)
      p1 <- infixText (concat (take 1 params))
      r <- typeText result
      pure ((if length params > 1 then "(" <> T.intercalate ", " ps <> ")"
             else if isTuple (concat params) then "(" <> p1 <> ")" else p1) <> " -> " <> r)
  | otherwise = infixText ts
  where
    binderText = \case
      [t] | hsKind t == HsVarId -> Just (hsText t)
      (open : rest) | is "(" open, not (null rest), Just ([v], kind) <- breakTop (is "::") (init rest) ->
        ((hsText v <> ": ") <>) <$> typeText kind
      _ -> Nothing
    arrows us
      | (t : _) <- us, is "forall" t = ([], us)
      | Just (p, rest) <- breakTop (is "->") us, maybe True (const False) (breakTop (is "=>") p) =
          let (ps, r) = arrows rest in (p : ps, r)
      | otherwise = ([], us)
    -- `()` or `(a, b)`
    isTuple g = case groups g of
      [open : rest@(_ : _)] | is "(" open -> null (init rest) || length (commaParts (init rest)) > 1
      _ -> False

-- | Operands with operators between them.
infixText :: Tokens -> Maybe Text
infixText ts = do
  (operand, rest) <- operandText ts
  case rest of
    [] -> pure operand
    _ -> do
      (op, rest') <- operatorText rest
      more <- infixText rest'
      pure (operand <> " " <> op <> " " <> more)

-- | An operator between two operands.
operatorText :: Tokens -> Maybe (Text, Tokens)
operatorText = \case
  (t : rest) | is "~" t || hsKind t `elem` [HsVarSym, HsConSym] && not (is "!" t) -> Just (hsText t, rest)
  _ -> Nothing

-- | An application: a head and its arguments.
operandText :: Tokens -> Maybe (Text, Tokens)
operandText ts = do
  let (operand, rest) = spanOperand ts
  (hd, args) <- case groups operand of
    (h : as) -> Just (h, as)
    [] -> Nothing
  if any (any (is "@")) args then Nothing else Just ()
  hd' <- atomText hd
  args' <- mapM argumentText args
  pure (hd' <> (if null args' then "" else "<" <> T.intercalate ", " args' <> ">"), rest)

-- | The tokens up to the next operator of this level.
spanOperand :: Tokens -> (Tokens, Tokens)
spanOperand = go (0 :: Int)
  where
    go _ [] = ([], [])
    go depth (t : rest)
      | depth == 0, endsOperand t rest = ([], t : rest)
      | hsText t `elem` ["(", "["] = keep (depth + 1)
      | hsText t `elem` [")", "]"] = keep (depth - 1)
      | otherwise = keep depth
      where keep d = let (a, b) = go d rest in (t : a, b)
    endsOperand t rest
      | hsKind t == HsReservedOp = hsText t `elem` ["->", "=>", "~", "::", "."]
      | hsKind t `elem` [HsVarSym, HsConSym] = True
      | hsKind t == HsTick, (c : _) <- rest = is ":" c
      | hsKind t == HsSpecial = is "`" t
      | hsKind t == HsKeyword = not (is "_" t)
      | otherwise = False

-- | Split juxtaposed atoms: a name, a literal, a bracketed group, each
-- with the tick or the @\@@ in front of it.
groups :: Tokens -> [Tokens]
groups [] = []
groups (t : rest)
  | hsKind t == HsTick || is "@" t = case groups rest of
      (g : gs) -> (t : g) : gs
      [] -> [[t]]
  | hsText t `elem` ["(", "["] =
      let (inside, after) = matching (1 :: Int) rest in (t : inside) : groups after
  | otherwise = [t] : groups rest
  where
    matching _ [] = ([], [])
    matching depth (x : xs)
      | hsText x `elem` ["(", "["] = keep (depth + 1)
      | hsText x `elem` [")", "]"] = if depth == 1 then ([x], xs) else keep (depth - 1)
      | otherwise = keep depth
      where keep d = let (a, b) = matching d xs in (x : a, b)

-- | An argument of an application, or one of several parameters.  The
-- parentheses Haskell needs around an argument that is itself an
-- application, a function or a qualified type are not written between angle
-- brackets and commas.
argumentText :: Tokens -> Maybe Text
argumentText g = case g of
  (open : rest@(_ : _))
    | is "(" open, is ")" (last rest)
    , let inner = init rest
    , [_] <- commaParts inner
    , length (groups inner) > 1
    , not (any (is "::") (topLevel inner)) -> typeText inner
  _ -> typeText g

-- | One atom, as it stands when it is not an argument.
atomText :: Tokens -> Maybe Text
atomText g = case g of
  [t] | hsKind t `elem` [HsVarId, HsConId, HsInteger, HsString, HsChar] -> Just (hsText t)
      | is "_" t -> Just "_"
  (tick : rest@(_ : _)) | hsKind tick == HsTick -> ("'" <>) <$> atomText rest
  (open : rest@(_ : _))
    | is "(" open, is ")" (last rest) -> parens (init rest)
    | is "[" open, is "]" (last rest) -> do
        items <- mapM typeText (if null (init rest) then [] else commaParts (init rest))
        pure ("[" <> T.intercalate ", " items <> "]")
  _ -> Nothing
  where
    parens inner
      | null inner = Just "()"
      -- (->), (,), (,,), (:+:), (~)
      | all (\t -> is "," t) inner = Just ("(" <> T.concat (map hsText inner) <> ")")
      | [t] <- inner, hsKind t `elem` [HsVarSym, HsConSym, HsReservedOp], hsText t `notElem` ["::", "."] =
          Just ("(" <> hsText t <> ")")
      | Just (lhs, kind) <- breakTop (is "::") inner = do
          l <- typeText lhs
          k <- typeText kind
          pure ("(" <> l <> " : " <> k <> ")")
      | otherwise = do
          items <- mapM typeText (commaParts inner)
          pure ("(" <> T.intercalate ", " items <> ")")

-- | Split at the first token outside brackets that the predicate holds for.
breakTop :: (HsToken -> Bool) -> Tokens -> Maybe (Tokens, Tokens)
breakTop p = go (0 :: Int) []
  where
    go _ _ [] = Nothing
    go depth acc (t : rest)
      | depth == 0, p t = Just (reverse acc, rest)
      | hsText t `elem` ["(", "["] = go (depth + 1) (t : acc) rest
      | hsText t `elem` [")", "]"] = go (depth - 1) (t : acc) rest
      | otherwise = go depth (t : acc) rest

-- | The tokens that are not inside brackets.
topLevel :: Tokens -> Tokens
topLevel = go (0 :: Int)
  where
    go _ [] = []
    go depth (t : rest)
      | hsText t `elem` ["(", "["] = go (depth + 1) rest
      | hsText t `elem` [")", "]"] = go (depth - 1) rest
      | depth == 0 = t : go depth rest
      | otherwise = go depth rest

-- | Split at the commas that are not inside brackets.
commaParts :: Tokens -> [Tokens]
commaParts = go (0 :: Int) []
  where
    go _ acc [] = [reverse acc]
    go depth acc (t : rest)
      | depth == 0, is "," t = reverse acc : go depth [] rest
      | hsText t `elem` ["(", "["] = go (depth + 1) (t : acc) rest
      | hsText t `elem` [")", "]"] = go (depth - 1) (t : acc) rest
      | otherwise = go depth (t : acc) rest
