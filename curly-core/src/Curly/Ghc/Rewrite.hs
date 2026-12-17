-- |
-- Module      : Curly.Ghc.Rewrite
-- Description : The types in GHC's messages, in curly notation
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
--   @instances for@, @constraint@ or @standing for@, or when it follows a
--   quoted type and the word @with@ (@Couldn't match type ‘A’ with ‘B’@);
-- * in parentheses after @No instance for@ and @Could not deduce@, as
--   older compilers write the constraint, and in @add (C a) to the context
--   of@;
-- * as the rest of a line that starts with one of the labels @Expected:@,
--   @Actual:@, @with:@, @Couldn't match type:@, @Couldn't match expected
--   type:@, @with actual type:@ (and the same with @kind@), @from the
--   context:@ or @or from:@;
-- * after the @::@ of a line @name :: type@, in a list of bindings (after
--   a line that ends in @include@, as in @Relevant bindings include@ and
--   @Valid hole fits include@, or in @the type signature for:@) and after
--   @Found hole:@, @Variable not in scope:@, @Data constructor not in
--   scope:@, @Top-level binding with no type signature:@ and @In the type
--   signature:@.  The @::@ becomes curly's @:@ there.
--
-- The names the translation of loops, @return@ and assignments adds do not
-- appear: an item of the context (@In the expression: ...@) or a binding
-- that mentions one is left out, and a use of one is called what it is in
-- curly, a @for@ loop for example.
--
-- The operator @\/=@ on its own in quotation marks becomes curly's @!=@.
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
  , curlyType
  ) where

import Data.Char (isAlphaNum, isSpace)
import Data.List (find)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Emit
import Curly.HsLex

-- | A message of GHC with its types in curly notation; lines are separated
-- by line feeds.
rewriteMessage :: Text -> Text
rewriteMessage = T.intercalate "\n" . rewriteMessageLines . T.splitOn "\n"

-- | The same for the lines of a message, which may be indented and may
-- start with the header line of the diagnostic (@file:line:col: error:@).
-- The indentation of every line stays as it is.
rewriteMessageLines :: [Text] -> [Text]
rewriteMessageLines = rewriteTypes . withoutHelpers

-- | A message without the names of the translation.
withoutHelpers :: [Text] -> [Text]
withoutHelpers ls
  | any (\l -> T.any (== '\ESC') l || "{" `T.isPrefixOf` l) ls || not (any (\l -> any (`T.isInfixOf` l) ["curly'", "Curly."]) ls) = ls
  | otherwise = map named (items False ls)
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
              helper = any (T.isInfixOf "curly'")
              lost = bullet || bulletLost
              shown | bulletLost && not bullet = T.dropEnd 2 lead <> "• " <> content
                    | otherwise = l
              gone = items lost others
          in if "In " `T.isPrefixOf` content && helper (l : inner) || "curly'" `T.isPrefixOf` content then gone
             else if any (`T.isSuffixOf` T.stripEnd content) listHeaders
               then case items False inner of
                 [] | not (null inner) -> gone
                 inner' -> shown : inner' ++ items False others
             else shown : inner ++ items False others
    column l = T.length (fst (splitLead l))

    named l = unqualified (foldl (\t (name, what) -> T.replace ("‘" <> name <> "’") what (T.replace ("a use of ‘" <> name <> "’") what t)) l
      [ ("curly'for", "a `for` loop"), ("curly'while", "a `while` loop")
      , ("curly'set", "an assignment"), ("curly'join", "the rest of the block") ])
    unqualified t = case T.breakOn "Curly." t of
      (before, after)
        | T.null after -> t
        | maybe True (\(_, c) -> not (isAlphaNum c || c `elem` ("_'./" :: String))) (T.unsnoc before) -> before <> unqualified (T.drop 6 after)
        | otherwise -> before <> "Curly." <> unqualified (T.drop 6 after)

rewriteTypes :: [Text] -> [Text]
rewriteTypes ls = go Nothing (zip ls (drop 1 (map Just ls) ++ [Nothing]))
  where
    go _ [] = []
    go list ((l, next) : rest)
      -- colours, and diagnostics written as JSON, are not looked into
      | T.any (== '\ESC') l || "{" `T.isPrefixOf` l = l : go list rest
      | otherwise =
          let (prefix, content) = splitLead l
              indent = if isHeaderLine l then 0 else T.length (T.takeWhile isSpace l)
              -- a list of bindings ends where the indentation goes back
              list' = case list of
                Just h | indent <= h, not (T.null (T.strip l)) -> Nothing
                other -> other
              continued = continues indent next
              content' = fromMaybe (quoted content) $ listToMaybe
                [ r | Just r <- [signatureLine (list' /= Nothing) continued content, labelLine (T.length prefix) next content] ]
              opens = any (`T.isSuffixOf` T.stripEnd content) listHeaders
          in (prefix <> content') : go (if opens then Just indent else list') rest

    -- the type after `name ::` goes on in the next line
    continues indent = \case
      Just n | not (T.null (T.strip n)) ->
        let lead = T.length (T.takeWhile isSpace n)
            text = T.stripStart n
        in lead > indent && not (any (`T.isPrefixOf` text) ["(", "with ", "at "])
      _ -> False

listHeaders :: [Text]
listHeaders = ["include", "the type signature for:", "In the type signature:"]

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
-- older compilers.
quoted :: Text -> Text
quoted = go False ""
  where
    -- afterType: the fragment before this text was a type; seen: the text
    -- of the line up to here, for the words in front of a fragment
    go afterType seen t = case nextFragment t of
      Nothing -> bare seen t
      Just (before, open, inner, close, rest) ->
        let lead = seen <> before
            isType = any (`T.isSuffixOf` lead) typeLeadIns || (afterType && before == " with ")
            inner' | inner == "/=" = "!="
                   | otherwise = if isType then fromMaybe inner (curlyType inner) else inner
        in bare seen before <> open <> inner' <> close <> go isType (lead <> open <> inner <> close) rest

    -- No instance for (Num String) arising from ...
    bare seen t = case [ (p, r, after) | (p, after) <- bareLeadIns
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
  , "constraint ", "standing for " ]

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
