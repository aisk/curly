-- |
-- Module      : Curly.ToHs.Pretty
-- Description : The emitter's output as Haskell with layout
--
-- What curly-core's emitter writes is made for GHC: it has position pragmas,
-- every block has braces and semicolons, and the blanks keep the tokens in
-- the columns of the curly source.  This module rewrites that text for
-- readers, token by token ("Curly.HsLex"), without parsing it:
--
-- * the position pragmas go;
-- * the braces and semicolons of a block behind @where@, @of@, @do@, @let@
--   and @\\case@ become layout: every item starts a line at the indentation
--   of its block;
-- * the line breaks inside an item are kept, as continuation lines, except
--   in what a variable, a loop or a statement that leaves is translated to:
--   there the lines of the source statements mean nothing, and the breaks
--   are put where the parts of the translation begin ('step');
-- * a conditional that is not short has @then@ and @else@ on lines of their
--   own;
-- * the functions the translation adds at the end of the module stand under
--   a heading ('helperHeading'), and get a comment (one for those of loops
--   and variables, one for @#{e}@, one for @try@) and an empty line each;
-- * the blanks between two tokens are one or none, by the kind of the
--   tokens; around an operator they are as the emitter wrote them, because
--   they can decide what the operator means.
--
-- An empty block keeps its braces.  The body of a module without a header
-- is a block like the others.
--
-- The result is not checked here.  The caller parses it and compares the
-- tree with the one of the emitter's output ("Curly.ToHs").
module Curly.ToHs.Pretty
  ( prettyLayout
  , helperHeading
  , faithful
  , readerLexOptions
  ) where

import Data.Array (Array, bounds, listArray, (!))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as B

import Curly.HsLex
import Curly.Lexer (isSymChar)

-- | How to lex a text of the emitter: quotes and quasi-quotes are only read as
-- such when its header has the extensions for them.
readerLexOptions :: Text -> HsLexOptions
readerLexOptions hs = defaultHsLexOptions { hsQuasiQuotes = named "QuasiQuotes", hsThQuotes = named "TemplateHaskell" }
  where
    header = T.unwords (map hsText (takeWhile (\t -> hsKind t == HsPragma || hsIsTrivia t) (hsLex defaultHsLexOptions hs)))
    named e = e `elem` T.split (\c -> c == ',' || c == ' ') header

-- | The tokens that are written: everything but the position pragmas and
-- the line directives that stand for them in a file with preprocessor lines.
tokensOf :: HsLexOptions -> Text -> [HsToken]
tokensOf opts src = [t | t <- hsLex opts src, hsPositionPragma t == Nothing, hsLineDirective t == Nothing]

-- | The physical line a token ends on.
endLine :: HsToken -> Int
endLine t = hsPhysLine t + T.count "\n" (hsText t)

isSpecial :: Text -> HsToken -> Bool
isSpecial s t = hsKind t == HsSpecial && hsText t == s

-- ---------------------------------------------------------------------------
-- Tokens at their columns

-- | The text without position pragmas, every token on its line and, where
-- that is possible, in its column: the columns are the ones the pragmas
-- gave, so the layout of raw Haskell stays what it was.  A token whose
-- column is taken already (behind a semicolon the emitter added) starts a
-- line of its own.
faithful :: HsLexOptions -> Text -> Text
faithful opts src = fromMaybe "" (place (-1) 0 0 (tokensOf opts src))

-- | Write tokens at their columns moved by a number of columns.  The first
-- one is written where the caller stands, which is the column given for
-- it; it is the only token that may lose its place relative to the others.
-- 'Nothing' if a later line would start at or left of the limit.
place :: Int -> Int -> Int -> [HsToken] -> Maybe Text
place _ _ _ [] = Just ""
place limit start shift (t0 : rest) = finish <$> go (B.fromText (hsText t0)) t0 (after start t0) rest
  where
    finish = TL.toStrict . B.toLazyText
    column t = hsCol t - 1 + shift
    -- the column behind a token that is written at a column
    after c t = case T.splitOn "\n" (hsText t) of
      [one] -> Just (c + T.length one)
      _ -> Nothing     -- behind a token of several lines the columns are not known
    go out _ _ [] = Just out
    go out prev cur (t : ts)
      | hsPhysLine t > endLine prev =
          if column t <= limit then Nothing
          else go (out <> B.fromText (T.replicate (min 2 (hsPhysLine t - endLine prev)) "\n") <> pad (column t) <> text) t (after (column t) t) ts
      | otherwise = case cur of
          Just c
            | column t >= c -> go (out <> pad (column t - c) <> text) t (after (column t) t) ts
            | column t <= limit -> Nothing
            | otherwise -> go (out <> "\n" <> pad (column t) <> text) t (after (column t) t) ts
          Nothing -> go (out <> (if hsEndOffset prev == hsOffset t then "" else " ") <> text) t Nothing ts
      where text = B.fromText (hsText t)
    pad n = B.fromText (T.replicate n " ")

-- ---------------------------------------------------------------------------
-- The structure of the braces

data Structure = Structure
  { sToks    :: Array Int HsToken
  , sMatch   :: IM.IntMap Int     -- ^ brace to its partner
  , sLayout  :: IM.IntMap Text    -- ^ opening brace of a block that becomes layout: its keyword
  , sItemEnd :: IM.IntMap Int     -- ^ first token of an item of such a block: its last token
  , sKeep    :: IM.IntMap ()      -- ^ first token of an item that is written as it is
  , sNextItem :: IM.IntMap Int    -- ^ first token of an item: first token of the next item of the block
  , sPrevItem :: IM.IntMap Int    -- ^ and of the one before it
  , sBranch  :: IM.IntMap ()      -- ^ the @then@ and the @else@ of a conditional that is not written on one line
  }

isComment :: HsToken -> Bool
isComment = hsIsComment

-- The token before and after an index that is not a comment.
prevCode, nextCode :: Array Int HsToken -> Int -> Maybe Int
prevCode toks i
  | i <= lo = Nothing
  | isComment (toks ! (i - 1)) = prevCode toks (i - 1)
  | otherwise = Just (i - 1)
  where (lo, _) = bounds toks
nextCode toks i
  | i >= hi = Nothing
  | isComment (toks ! (i + 1)) = nextCode toks (i + 1)
  | otherwise = Just (i + 1)
  where (_, hi) = bounds toks

-- Does the keyword at an index open a block (GHC's layout keywords, and the
-- @if@ of a multi-way if, which is the one that a brace or a bar follows)?
opensBlock :: Array Int HsToken -> Int -> Bool
opensBlock toks i =
  hsLayoutKeyword (fmap (toks !) (prevCode toks i)) t
    || (hsKind t == HsKeyword && hsText t == "if" && maybe False (\j -> isSpecial "{" (toks ! j) || isBar (toks ! j)) (nextCode toks i))
  where t = toks ! i

isBar :: HsToken -> Bool
isBar t = hsKind t == HsReservedOp && hsText t == "|"

structure :: [HsToken] -> Maybe Structure
structure list
  | any ((`elem` [HsCppLine, HsError]) . hsKind) list = Nothing
  | otherwise = do
      match <- braces [] IM.empty [(i, t) | (i, t) <- zip [0 ..] list, isSpecial "{" t || isSpecial "}" t]
      let layout = IM.fromList $
            [ (i, hsText (toks ! k))
            | (i, t) <- zip [0 ..] list, isSpecial "{" t
            , Just k <- [prevCode toks i], opensBlock toks k
            , Just c <- [IM.lookup i match], nextCode toks i /= Just c ]
            -- the body of a module without a header
            ++ [ (i, "module") | (i, t) <- take 1 (dropWhile ((== HsPragma) . hsKind . snd) code), isSpecial "{" t
               , Just c <- [IM.lookup i match], nextCode toks i /= Just c ]
          code = [(i, t) | (i, t) <- zip [0 ..] list, not (isComment t)]
          items = concat [itemsOf match layout o | o <- IM.keys layout]
          implicit = [ k | (k, t) <- zip [0 ..] list, not (isComment t), opensBlock toks k
                     , maybe True (\j -> not (isSpecial "{" (toks ! j))) (nextCode toks k) ]
          -- the innermost item around a keyword that opens a block without a brace
          keep = IM.fromList
            [ (s, ())
            | k <- implicit
            , Just (s, _) <- [innermost [(s, e) | (s, e) <- map fst items, s <= k, k <= e]] ]
          next = IM.fromList [(s, n) | ((s, _), Just n) <- items]
          -- a conditional with a block in it, or a long one: `if`, `then`, `else`
          branches = IM.fromList
            [ (k, ())
            | (a, b, c) <- conditionals [] code
            , any (\k -> IM.member k layout) [a .. c] || hsOffset (toks ! c) - hsOffset (toks ! a) > 72
                || chained (nextCode toks c) || chained (prevCode toks a)
            , k <- [b, c] ]
      pure (Structure toks match layout (IM.fromList (map fst items)) keep next (IM.fromList [(n, p) | (p, n) <- IM.toList next]) branches)
  where
    toks = listArray (0, length list - 1) list
    braces stack m [] = if null stack then Just m else Nothing
    braces stack m ((i, t) : rest)
      | isSpecial "{" t = braces (i : stack) m rest
      | otherwise = case stack of
          (o : more) -> braces more (IM.insert o i (IM.insert i o m)) rest
          [] -> Nothing
    -- `if`, `then` and `else` nest; the `if` of a multi-way if has neither
    conditionals stack = \case
      [] -> []
      ((i, t) : rest)
        | hsKind t /= HsKeyword -> conditionals stack rest
        | hsText t == "if", not (opensBlock toks i) -> conditionals ((i, Nothing) : stack) rest
        | hsText t == "then", ((a, Nothing) : more) <- stack -> conditionals ((a, Just i) : more) rest
        | hsText t == "else", ((a, Just b) : more) <- stack -> (a, b, i) : conditionals more rest
        | otherwise -> conditionals stack rest
    -- `else if`: the conditionals of such a chain are written alike
    chained = maybe False (\k -> hsKind (toks ! k) == HsKeyword && hsText (toks ! k) `elem` ["if", "else"] && not (opensBlock toks k))
    innermost [] = Nothing
    innermost ranges = Just (foldr1 (\a b -> if fst a >= fst b then a else b) ranges)

    -- The items of a block: (first token, last token) and the first token of
    -- the next item.  Comments in front of an item do not belong to it.
    itemsOf match layout o =
      let c = match IM.! o
          guards = IM.lookup o layout == Just "if"
          -- the separators of the block itself: not inside brackets, not inside inner braces
          seps = separators guards (o + 1) (0 :: Int)
          separators g i depth
            | i >= c = []
            | isSpecial "{" t = separators g (match IM.! i + 1) depth
            | isOpen t = separators g (i + 1) (depth + 1)
            | isClose t = separators g (i + 1) (max 0 (depth - 1))
            | isSpecial ";" t = (i, True) : separators g (i + 1) depth
            | g, depth == 0, isBar t, Just i /= firstCode = (i, False) : separators g (i + 1) depth
            | otherwise = separators g (i + 1) depth
            where t = toks ! i
          firstCode = nextCode toks o
          -- a semicolon is dropped, a bar belongs to the item it starts
          starts = o + 1 : [if dropped then i + 1 else i | (i, dropped) <- seps]
          ends = [i - 1 | (i, _) <- seps] ++ [c - 1]
          ranges = [ (s', e') | (s, e) <- zip starts ends
                   , let s' = skipComments s e, let e' = backComments s' e, s' <= e' ]
          skipComments s e | s <= e, isComment (toks ! s) = skipComments (s + 1) e
                           | otherwise = s
          backComments s e | e > s, isComment (toks ! e) = backComments s (e - 1)
                           | otherwise = e
      in zip ranges (map (Just . fst) (drop 1 ranges) ++ [Nothing])

isOpen, isClose :: HsToken -> Bool
isOpen t = hsKind t == HsSpecial && (hsText t `elem` ["(", "[", "{", "(#"] || ("[" `T.isPrefixOf` hsText t && "|" `T.isSuffixOf` hsText t))
isClose t = hsKind t == HsSpecial && (hsText t `elem` [")", "]", "}", "#)"] || ("|" `T.isPrefixOf` hsText t && "]" `T.isSuffixOf` hsText t))

-- ---------------------------------------------------------------------------
-- Blanks

-- Tokens whose meaning can depend on the blanks around them: operators (a
-- prefix, tight or loose occurrence), the tick of Template Haskell and of
-- promoted names, backquotes, and the brackets that are spelt with symbols.
sensitive :: HsToken -> Bool
sensitive t = case hsKind t of
  HsVarSym -> True
  HsConSym -> True
  HsTick -> True
  HsReservedOp -> hsText t `elem` ["@", "~", "\\", "-", "!", ".", "*"]
  HsSpecial -> hsText t `notElem` ["(", ")", "[", "]", "{", "}", ",", ";"]
  _ -> False

-- | Is there a blank between two tokens of a line?  The flag says whether
-- the emitter wrote one.
blank :: Bool -> HsToken -> HsToken -> Bool
blank was a b
  | sensitive a || sensitive b = was
  | isSpecial "," b = if symbolEnd a then was else False
  | isSpecial ")" b || isSpecial "]" b || isSpecial "}" b = if symbolEnd a then was else False
  | isSpecial "(" a || isSpecial "[" a || isSpecial "{" a = if symbolStart b then was else False
  | otherwise = True
  where
    symbolEnd t = maybe False (isSymChar . snd) (T.unsnoc (hsText t)) && hsKind t /= HsSpecial && not (literal t)
    symbolStart t = maybe False (isSymChar . fst) (T.uncons (hsText t)) && hsKind t /= HsSpecial && not (literal t)
    literal t = hsKind t `elem` [HsString, HsChar, HsInteger, HsFloat]

-- ---------------------------------------------------------------------------
-- Layout

-- | The line and the title that divide the functions the translation adds
-- from the module.  The playground looks for this text to fold them.
helperHeading :: Text
helperHeading = T.intercalate "\n"
  [ "-- ---------------------------------------------------------------------------"
  , "-- Helper functions" ]

-- | The comment in front of the functions that the translation of loops,
-- @return@ and assignments adds to a module.
-- A module with a loop whose value is used has a paragraph about its list.
helperNote :: Bool -> Text
helperNote collects = T.intercalate "\n" $
  [ "-- What `for`, `while`, `var`, assignments and statements that leave are"
  , "-- translated to.  A variable is a new binding of the same name every time"
  , "-- it is assigned to; what follows a statement that can leave is a function"
  , "-- (curly'k...), and so is the next round of a loop (curly'next...)." ]
  ++ [ l | collects, l <-
       [ "--"
       , "-- The list of a loop whose value is used (curly'acc...) is such a variable:"
       , "-- `yield` puts a value in front of it, and the end of the loop turns the"
       , "-- list round." ] ]

-- | The comment in front of the function that a @#{e}@ in a string is
-- translated to, and of its class.
showNote :: Text
showNote = T.intercalate "\n"
  [ "-- What `#{e}` in a string is translated to: `show`, with a string of the"
  , "-- type of its place for a result.  The class has an instance for every"
  , "-- type, which does nothing; the instances for strings and characters"
  , "-- cannot be used, and the compiler reports a `#{e}` with one of them." ]

-- | The comment in front of the functions that a @try@ is translated to.
tryNote :: Text
tryNote = T.intercalate "\n"
  [ "-- What `try` with `catch` clauses is translated to.  The block gives"
  , "-- `Right` with its value; a clause looks at an exception of its type and"
  , "-- gives `Left` with what to do about it, which runs when the clauses are"
  , "-- left, so that an exception in a clause is not caught by another one."
  , "-- Where a `return`, `break` or `continue` can leave the `try`, the value"
  , "-- is itself an action, the rest of the function, and runs behind the"
  , "-- `try` (join)." ]

data Frame = Frame
  { fIndent :: !Int    -- ^ the column of the items of the block
  , fDepth  :: !Int    -- ^ brackets that are open in the current item
  , fFirst  :: !Text   -- ^ the first token of the current item
  , fClose  :: !Int    -- ^ the closing brace of the block
  , fAfter  :: !Bool   -- ^ the item around the block goes on behind it
  }

data Pending
  = NewItem        -- ^ the next token starts an item of the innermost block
  | Inline         -- ^ the first item of a @let@: on the line of the keyword
  | Behind         -- ^ the next token follows a block inside its item
  | Running
  deriving Eq

data St = St
  { stOut     :: !B.Builder
  , stCol     :: !Int
  , stLine    :: !Int         -- ^ the indentation of the current line
  , stStack   :: [Frame]
  , stPending :: !Pending
  , stPrev    :: !Int         -- ^ the last token seen, written or not; -1 at the start
  , stWritten :: !Bool        -- ^ something was written
  , stBreak   :: !Bool        -- ^ a comment ended the line
  , stSkip    :: !Int         -- ^ tokens up to here are written already
  , stHelpers :: !Bool        -- ^ the heading of the functions the translation adds was written
  , stFailed  :: !Bool
  }

-- | The text with layout in place of braces and semicolons, or 'Nothing'
-- for a text this module does not rewrite: one with preprocessor lines,
-- with characters the lexer does not know, or with braces that do not
-- match.
prettyLayout :: HsLexOptions -> Text -> Maybe Text
prettyLayout opts src = do
  s <- structure list
  let st0 = St mempty 0 0 [Frame 0 0 "" (-1) False] NewItem (-1) False False (-1) False False
      st = foldl' (step s) st0 [0 .. length list - 1]
  if stFailed st then Nothing else Just (TL.toStrict (B.toLazyText (stOut st <> (if stWritten st then "\n" else ""))))
  where list = tokensOf opts src

step :: Structure -> St -> Int -> St
step s st i
  | stFailed st || i <= stSkip st = st
  | isComment t = comment
  | Just kw <- IM.lookup i (sLayout s) = open kw
  | (f : rest@(_ : _)) <- stStack st, fClose f == i =
      st { stStack = rest, stPending = if fAfter f then Behind else stPending st, stPrev = i }
  | isSpecial ";" t, top : rest <- stStack st, fDepth top == 0 =
      st { stStack = top { fDepth = 0 } : rest, stPending = NewItem, stPrev = i }
  | IM.member i (sKeep s) = kept
  | otherwise = token
  where
    toks = sToks s
    t = toks ! i
    top0 = case stStack st of
      (f : _) -> f
      [] -> Frame 0 0 "" (-1) False
    base = fIndent top0
    prev = if stPrev st < 0 then Nothing else Just (toks ! stPrev st)
    -- lines between the end of the last token and this one
    gapLines = maybe 0 (\p -> hsPhysLine t - endLine p) prev
    wasBlank = maybe False (\p -> hsEndOffset p /= hsOffset t) prev
    -- no empty line at the start of a block, except behind the module header
    afterOpening = maybe False (\p -> isSpecial "{" p && IM.member (stPrev st) (sLayout s)) prev && base > 0
    atBase = length (stStack st) == 1

    write text st' = st'
      { stOut = stOut st' <> B.fromText text
      , stCol = case T.splitOn "\n" text of
          [one] -> stCol st' + T.length one
          rows -> T.length (last rows)
      , stWritten = True }
    newline blankLine ind st'
      | not (stWritten st') = st' { stLine = ind, stCol = ind, stOut = stOut st' <> B.fromText (T.replicate ind " ") }
      | otherwise = st' { stOut = stOut st' <> B.fromText ((if blankLine then "\n\n" else "\n") <> T.replicate ind " ")
                        , stCol = ind, stLine = ind }
    continuation depth = base + 2 + 2 * depth

    -- A comment: behind the code of its line, or on a line of its own at the
    -- indentation of what follows.  The line ends behind it.
    comment
      | gapLines == 0, stWritten st =
          (write (" " <> T.stripEnd (hsText t)) st) { stBreak = True, stPrev = i }
      | otherwise =
          let ind = case stPending st of
                NewItem -> base
                Inline -> stCol st + 1
                _ -> continuation (fDepth top0)
          in (write (T.stripEnd (hsText t)) (newline (gapLines >= 2 && not afterOpening) ind st)) { stBreak = True, stPrev = i }

    -- The brace of a block: nothing is written, the items get their column.
    open kw =
      let c = sMatch s IM.! i
          after = case nextCode toks c of
            Nothing -> False
            Just j -> not (isSpecial ";" (toks ! j)) && not (isSpecial "}" (toks ! j) && closesLayout j)
          closesLayout j = maybe False (`IM.member` sLayout s) (IM.lookup j (sMatch s))
          outermost = length (stStack st) == 1 && (fFirst top0 == "module" || kw == "module" && prevCode toks i == fmap fst lastPragma)
          lastPragma = case takeWhile ((== HsPragma) . hsKind . snd) [(k, toks ! k) | k <- [0 .. i - 1], not (isComment (toks ! k))] of
            [] -> Nothing
            ps -> Just (last ps)
          inline = T.takeWhileEnd (/= '.') kw == "let" && not (stBreak st)
          ind | outermost = 0
              | inline = stCol st + 1
              | otherwise = max (stLine st + 2) (if after then base + 4 else base + 2)
      in st { stStack = Frame ind 0 "" c after : stStack st
            , stPending = if inline then Inline else NewItem, stPrev = i }

    -- An item with layout of its own: its tokens in their columns.
    kept =
      let e = sItemEnd s IM.! i
          st1 = case stPending st of
            Inline | not (stBreak st) -> write " " st
            NewItem -> newline (blankBefore i) base st
            _ -> newline False base st
          own = [toks ! k | k <- [i .. e]]
          -- the columns of the later lines stay right of the block's column
          later = [hsCol u - 1 | (p, u) <- zip own (drop 1 own), hsPhysLine u > endLine p]
          shift = maximum ((stCol st1 - (hsCol t - 1)) : [base + 1 - c | c <- later])
      in case place base (stCol st1) shift own of
           Nothing -> st { stFailed = True }
           Just text -> (write text st1) { stPending = Running, stPrev = e, stSkip = e, stBreak = False
                                         , stStack = setFirst (hsText t) (stStack st1) }

    setFirst name (f : rest) = f { fFirst = name } : rest
    setFirst _ [] = []

    -- Is there an empty line in front of an item?  A signature that the
    -- emitter moved up to the end of the line before it takes the empty
    -- line of its definition.
    blankBefore k
      | afterOpening = False
      -- the imports the translation adds stand with the others, and an
      -- empty line follows the imports
      | base == 0, Just p <- IM.lookup k (sPrevItem s), isImport p =
          if isImport k then gapLines >= 2 && not (addedImport p) else True
      | Just n <- IM.lookup k (sNextItem s), gapLines == 0, sameName k n, noComment (fromMaybe k (IM.lookup k (sItemEnd s))) n = gapOf n >= 2
      | Just p <- IM.lookup k (sPrevItem s)
      , gapOf p == 0, sameName p k, noComment (fromMaybe p (IM.lookup p (sItemEnd s))) k = False
      | otherwise = gapLines >= 2
    isImport k = hsKind (toks ! k) == HsKeyword && hsText (toks ! k) == "import"
    addedImport k = maybe False (\e -> hsText (toks ! e) == "Curly") (IM.lookup k (sItemEnd s))
    gapOf k = if k <= 0 then 0 else hsPhysLine (toks ! k) - endLine (toks ! (k - 1))
    sameName a b = names a == names b
    names k = take (if isSpecial "(" (toks ! k) then 3 else 1) [hsText (toks ! j) | j <- [k .. snd (bounds toks)]]
    noComment a b = not (any (isComment . (toks !)) [a + 1 .. b - 1])

    token =
      let closing = isClose t
          depth0 = fDepth top0
          depth = if closing then max 0 (depth0 - 1) else depth0
          -- the guards of a multi-way if are its items
          guardStart = stPending st == Running && depth0 == 0 && isBar t
            && (IM.lookup (fClose top0) (sMatch s) >>= \o -> IM.lookup o (sLayout s)) == Just "if"
          -- in front of the module header every pragma has its line
          pragmaBefore = atBase && depth0 == 0 && "{-#" `T.isPrefixOf` fFirst top0
            && maybe False (\p -> hsKind p == HsPragma && "#-}" `T.isSuffixOf` hsText p) prev
          -- the `where` of a binding stands on a line of its own
          ownWhere = hsKind t == HsKeyword && hsText t == "where" && stPending st == Running
            && maybe False (`IM.member` sLayout s) (nextCode toks i)
            && fFirst top0 `notElem` ["module", "class", "instance", "data", "newtype", "type", "pattern", ""]
          st1 = case stPending st of
            NewItem
              | helperSignature, hsText t == "curly'show" ->
                  newline False base (write showNote (newline True base headed))
              | helperSignature, hsText t == "curly'try" ->
                  newline False base (write tryNote (newline True base headed))
              | helperSignature, not (afterHelper i) ->
                  newline False base (write (helperNote collects) (newline True base headed))
              | helperSignature -> newline True base headed
              | otherwise -> newline (blankBefore i) base st
            Inline | stBreak st -> newline False base st
                   | otherwise -> write " " st
            Behind
              | isSpecial ")" t || isSpecial "]" t, not (stBreak st) -> st
              | otherwise -> newline False (continuation depth) st
            Running
              | pragmaBefore -> newline (gapLines >= 2) base st
              | guardStart -> newline False base st
              | ownWhere -> newline False (base + 2) st
              | stBreak st || (gapLines > 0 && not joined) || continuationArgument || IM.member i (sBranch s) -> newline False (continuation depth) st
              | maybe False (\p -> blank wasBlank p t) (previousWritten i) -> write " " st
              | otherwise -> st
          -- Where the translation of a variable or a loop is spread over
          -- the lines of the statements it was made from, the line goes
          -- on: behind `case`, `if`, `then` and `else`, behind the variable
          -- of an assignment, and behind the arrow of a strict variable.
          joined = case stPrev st of
            j | j < 1 -> False
              | any (`isKeyword` (toks ! j)) ["case", "if", "then", "else"] -> True
              | hsText (toks ! (j - 1)) == "curly'set" -> True
              | j >= 2, isArrow (toks ! j), hsKind (toks ! (j - 1)) == HsVarId, hsText (toks ! (j - 2)) == "!" -> True
              | otherwise -> False
          -- The function that stands for the rest of a block or for a
          -- round of a loop, and the arguments behind it, start a line.
          continuationArgument = isSpecial "(" t && i + 1 <= snd (bounds toks) && hsText (toks ! (i + 1)) == "\\"
            && (maybe False (isSpecial ")") prev || any helperName (takeWhile (not . isArrow) [toks ! k | k <- [i + 2 .. snd (bounds toks)]]))
          helperName u = hsKind u == HsVarId && any (`T.isPrefixOf` hsText u) ["curly'k", "curly'next"]
          isArrow u = hsKind u == HsReservedOp && hsText u == "->"
          collects = any (\k -> hsText (toks ! k) == "curly'collect") [lo .. hi] where (lo, hi) = bounds toks
          isKeyword w u = hsKind u == HsKeyword && hsText u == w
          -- the signature of a function the translation adds, at the end of the module
          helperSignature = base == 0 && hsKind t == HsVarId && "curly'" `T.isPrefixOf` hsText t
            && maybe False (\j -> hsText (toks ! j) == "::") (nextCode toks i)
          headed
            | stHelpers st = st
            | otherwise = (write helperHeading (newline True base st)) { stHelpers = True }
          afterHelper k = maybe False (\p -> hsKind (toks ! p) == HsPragma && "curly'" `T.isInfixOf` hsText (toks ! p)) (prevCode toks k >>= prevCode toks)
          first = stPending st `elem` [NewItem, Inline] || pragmaBefore
          stack = case stStack st1 of
            (f : rest) -> f { fDepth = if isOpen t then depth0 + 1 else depth
                            , fFirst = if first then hsText t else fFirst f } : rest
            [] -> []
      in (write (hsText t) st1) { stStack = stack, stPending = Running, stPrev = i, stBreak = False }

    -- the token in front of this one on the line, if it was written
    previousWritten k
      | k > 0, not (isComment (toks ! (k - 1))), not (IM.member (k - 1) (sLayout s)), not (closesBlock (k - 1)) = Just (toks ! (k - 1))
      | otherwise = Nothing
    closesBlock j = isSpecial "}" (toks ! j) && maybe False (`IM.member` sLayout s) (IM.lookup j (sMatch s))
