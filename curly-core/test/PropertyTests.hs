-- |
-- Property tests.
--
-- * Whitespace around operators: the occurrence class the lexer assigns to a
--   whitespace-sensitive symbol is the one the rule predicts from the blanks on
--   its two sides; and however the blanks are chosen, a file that parses is
--   emitted without a violation of the invariants (E3, E4 in particular).
-- * Widening existing whitespace changes neither the classes nor the
--   Haskell that is emitted.
-- * Line breaks: an oracle written from the rules N1–N3 (docs/language.md)
--   predicts where automatic semicolons go, on random token sequences and
--   on line breaks inserted into real programs; where it predicts none, the
--   syntax tree must not change.
module PropertyTests (propertyTests) where

import Data.Array (elems)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.QuickCheck

import Curly.Check
import Curly.Cst
import Curly.Diagnostic
import Curly.Emit
import Curly.Format
import Curly.HsLex
import Curly.Lexer
import Curly.Parser
import Curly.Position
import Curly.Token
import FormatTests (formatLaws)

propertyTests :: [(FilePath, Text)] -> TestTree
propertyTests programs = testGroup "properties"
  [ testProperty "the occurrence class follows from the blanks around the symbol" $
      withNumTests 2000 prop_occurrence
  , testProperty "E3/E4: any spacing of operators that parses is emitted without a violation" $
      withNumTests 2000 prop_spacingEmits
  , testProperty "widening whitespace does not change the emitted Haskell" $
      withNumTests 80 (prop_widening programs)
  , testProperty "automatic semicolons in random token sequences are where N1–N3 put them" $
      withNumTests 3000 prop_semicolonsRandom
  , testProperty "a line break inserted into a program adds a semicolon exactly where N1–N3 say" $
      withNumTests 400 (prop_lineBreak programs)
  , testGroup "formatter"
      [ testProperty "the laws hold for any spacing of operators" $
          withNumTests 1500 (\sp -> lawful 100 (render sp))
      , testProperty "the laws hold for random token sequences" $
          withNumTests 3000 (\(Soup ts) -> lawful 100 (T.concat [(if br then "\n" else " ") <> t | (t, br) <- ts] <> "\n"))
      , testProperty "the laws hold for programs at any width" $
          withNumTests 40 $ forAllBlind (elements programs) $ \(name, src) ->
            forAll (chooseInt (1, 120)) $ \w -> counterexample name (lawful w src)
      , testProperty "the laws hold for programs with blanks added" $
          withNumTests 40 $ forAllBlind (elements programs) $ \(name, src) ->
            forAllBlind (sublistOf (blankGaps src)) $ \gaps ->
              counterexample (name ++ ", blanks added at offsets " ++ show (map fst gaps)) $
                lawful 100 (insertAll (zip (map fst gaps) (repeat "  ")) src)
      , testProperty "the laws hold for programs with line breaks added" $
          withNumTests 60 $ forAllBlind (elements programs) $ \(name, src) ->
            forAllBlind (sublistOf (blankGaps src)) $ \gaps0 ->
            forAll (chooseInt (0, 12)) $ \n ->
              let gaps = take n gaps0
              in counterexample (name ++ ", line breaks added at offsets " ++ show (map fst gaps)) $
                   lawful 100 (insertAll (zip (map fst gaps) (repeat "\n")) src)
      ]
  ]
  where
    lawful w src = case formatLaws defaultFormatOptions { fmtWidth = w } src of
      Nothing -> property True
      Just why -> counterexample (T.unpack src ++ "\n" ++ why) False

tokensOf :: Text -> [Token]
tokensOf = elems . lexTokens . lexSource

-- ---------------------------------------------------------------------------
-- Operators and blanks

-- An operator sequence: operands with a sensitive symbol between each two,
-- and the blanks (present or not) on both sides of every symbol.
data Spacing = Spacing [Text] [(Bool, Text, Bool)]
  deriving Show

instance Arbitrary Spacing where
  arbitrary = do
    n <- chooseInt (1, 4)
    operands <- vectorOf (n + 1) (elements ["a", "(b)", "f(c)", "x'", "[d]", "\"s\""])
    ops <- vectorOf n ((,,) <$> arbitrary <*> elements ["-", "!", "~", "@", "$", "%", "."] <*> arbitrary)
    pure (Spacing operands ops)
  shrink (Spacing (o : os) (_ : ps)) = [Spacing (o : drop 1 os) ps]
  shrink _ = []

render :: Spacing -> Text
render (Spacing operands ops) =
  "let v = " <> T.concat (zipWith (<>) operands (map op ops ++ [""])) <> "\n"
  where op (before, s, behind) = (if before then " " else "") <> s <> (if behind then " " else "")

-- prefix = blank before and none after; tight = none on either side;
-- everything else is loose.
predicted :: (Bool, Text, Bool) -> Occurrence
predicted (before, _, behind)
  | before && not behind = OccPrefix
  | not before && not behind = OccTight
  | otherwise = OccLoose

prop_occurrence :: Spacing -> Property
prop_occurrence sp@(Spacing _ ops) =
  let src = render sp
      actual = [tokOcc t | t <- drop 3 (tokensOf src), tokOcc t /= OccNone]
  in counterexample (T.unpack src) (actual === map predicted ops)

prop_spacingEmits :: Spacing -> Property
prop_spacingEmits sp =
  let src = render sp
  in case emitSource (defaultEmitOptions "p.curly") src of
       (_, Nothing) -> label "rejected by the parser" (property True)
       (_, Just r) ->
         let vs = checkOutput (CheckOptions "p.curly" PositionsFull) src (erText r)
         in label "emitted" (counterexample (T.unpack (src <> erText r <> T.unlines (map (renderViolation "p") vs))) (null vs))

-- ---------------------------------------------------------------------------
-- Widening whitespace

-- The tokens GHC's parser sees, without position pragmas and comments.
haskellTokens :: Text -> [Text]
haskellTokens out = [hsText t | t <- hsLex defaultHsLexOptions out, not (hsIsTrivia t)]

-- Offsets of the runs of blanks between two tokens of one line.
blankGaps :: Text -> [(Int, Int)]
blankGaps src =
  [ (a, b)
  | (s, t) <- zip toks (drop 1 toks)
  , tokKind t /= TkEOF, not (tokAuto s), not (tokAuto t)
  , let a = posOffset (spanEnd (tokSpan s)), let b = posOffset (spanStart (tokSpan t))
  , b > a, T.all (== ' ') (T.take (b - a) (T.drop a src)) ]
  where toks = filter (not . tokAuto) (tokensOf src)

prop_widening :: [(FilePath, Text)] -> Property
prop_widening programs =
  forAllBlind (elements programs) $ \(name, src) ->
  forAllBlind (sublistOf (blankGaps src)) $ \gaps ->
  forAllBlind (vectorOf (length gaps) (chooseInt (1, 3))) $ \extra ->
    let widened = insertAll (zip (map fst gaps) (map (`T.replicate` " ") extra)) src
        emitTokens s = fmap (haskellTokens . erText) (snd (emitSource (defaultEmitOptions (T.pack name)) s))
        vs = case snd (emitSource (defaultEmitOptions (T.pack name)) widened) of
          Just r -> checkOutput (CheckOptions (T.pack name) PositionsFull) widened (erText r)
          Nothing -> []
    in counterexample (name ++ ", blanks added at offsets " ++ show (map fst gaps)) $
         conjoin [ emitTokens widened === emitTokens src
                 , counterexample (show vs) (null vs) ]

-- Insert texts at offsets of the original string.
insertAll :: [(Int, Text)] -> Text -> Text
insertAll edits src = go 0 edits
  where
    go at [] = T.drop at src
    go at ((o, t) : rest) = T.take (o - at) (T.drop at src) <> t <> go o rest

-- ---------------------------------------------------------------------------
-- N1–N3, written down again independently of the lexer

-- 'Rules' is the opening of a RULES pragma, whose rules are separated like
-- statements; 'Content' that of any other pragma with curly content.
data Bracket = Round | Square | Curly | Angle | Rules | Content deriving (Eq, Show)

-- N2: can the token end a statement?  @condParen@: it is the parenthesis
-- that closes `if (` or `match (`; @inFixity@: it is on the line of a fixity
-- declaration; @afterDot@: it directly follows a field access dot.
endsStatement :: Bool -> Bool -> Bool -> Token -> Bool
endsStatement condParen inFixity afterDot t = case tokKind t of
  k | isIdentKind k || isLiteralKind k -> True
  TkUnderscore -> True
  TkCloseParen -> not condParen
  TkCloseBracket -> True
  TkCloseBrace -> True
  TkCloseAngle -> True
  TkPragma -> True
  TkPragmaClose -> True
  TkRawHs -> True
  TkQuasiQuote -> True
  TkLabel -> True
  TkImplicitParam -> True
  TkThClose -> True
  TkCloseUnboxed -> True
  TkBacktick -> afterDot || inFixity
  k | isSymbolKind k -> inFixity
  _ -> False

-- N3: does the token continue the statement of the line before?
-- @prefix@: it is a prefix occurrence (a blank before it, none after).
continues :: Bool -> Token -> Bool
continues prefix t = case tokKind t of
  k | isSymbolKind k -> not (prefix && tokText t `elem` ["-", "!", "~", "@", "$", "$$", "?", "#"])
  TkComma -> True
  TkBacktick -> True
  TkSemi -> True
  TkSpread -> True
  TkKeyword -> tokText t `elem` ["else", "where", "deriving"]
  k -> k `elem` [TkCloseParen, TkCloseBracket, TkCloseBrace, TkCloseAngle, TkPragmaClose, TkThClose, TkCloseUnboxed]

-- What the oracle needs to know about the place in front of every token.
data Place = Place
  { plInner     :: Maybe Bracket   -- innermost open bracket
  , plAngle     :: Bool            -- some open bracket is an angle bracket
  , plPrevEnds  :: Bool            -- N2 for the token before
  , plFixity    :: Bool            -- on the line of a fixity declaration
  }

-- Walk the real tokens (no automatic semicolons) of a source.
places :: [Token] -> [(Token, Place)]
places = go [] False False Nothing
  where
    -- stack: (bracket, opened by `if (` / `match (`); fixity: on a fixity line
    go _ _ _ _ [] = []
    go stack fixity prevEnds prev (t : rest) =
      let newLine = maybe False (\p -> posLine (spanEnd (tokSpan p)) /= posLine (spanStart (tokSpan t))) prev
          fixity' = (fixity && not newLine && tokKind t /= TkSemi)
                    || (tokKind t == TkKeyword && tokText t `elem` ["infix", "infixl", "infixr"])
          here = Place (fmap fst (safeHead stack)) (any ((== Angle) . fst) stack) prevEnds fixity'
          cond = maybe False (\p -> tokKind p == TkKeyword && tokText p `elem` ["if", "match"]) prev
          (stack', condParen) = case tokKind t of
            TkOpenParen -> ((Round, cond) : stack, False)
            TkOpenBracket -> ((Square, False) : stack, False)
            TkOpenBrace -> ((Curly, False) : stack, False)
            TkOpenUnboxed -> ((Round, False) : stack, False)
            -- the declarations of a quotation are separated like those of a block
            TkThOpen -> ((if tokText t == "[d|" then Curly else Square, False) : stack, False)
            TkTightLt -> ((Angle, False) : stack, False)
            TkPragmaOpen -> ((if pragmaName t == "RULES" then Rules else Content, False) : stack, False)
            -- the end of a pragma closes whatever is still open inside it
            TkPragmaClose -> (drop 1 (dropWhile ((`notElem` [Rules, Content]) . fst) stack), False)
            k | k `elem` [TkCloseParen, TkCloseBracket, TkCloseBrace, TkCloseAngle, TkThClose, TkCloseUnboxed] ->
                  (drop 1 stack, maybe False snd (safeHead stack))
            _ -> (stack, False)
          afterDot = maybe False (\p -> tokText p == "." && tokOcc p == OccTight) prev
          ends = endsStatement condParen fixity' afterDot t
      in (t, here) : go stack' fixity' ends (Just t) rest
    safeHead xs = case xs of { (x : _) -> Just x; [] -> Nothing }

-- | Would a line break in front of this token produce a semicolon?
semicolonBefore :: Place -> Token -> Bool
semicolonBefore pl t =
  plInner pl `elem` [Nothing, Just Curly, Just Rules] && plPrevEnds pl
  && not (continues (not (tokWsAfter t) && tokKind t /= TkEOF) t)

-- Random token sequences: brackets are balanced, everything else is noise.
newtype Soup = Soup [(Text, Bool)]   -- token text, line break before it
  deriving Show

instance Arbitrary Soup where
  arbitrary = sized $ \n -> do
    k <- chooseInt (2, 6 + n `div` 4)
    toks <- soup k
    breaks <- vectorOf (length toks) (frequency [(2, pure False), (1, pure True)])
    pure (Soup (zip toks (False : drop 1 breaks)))
    where
      soup :: Int -> Gen [Text]
      soup k | k <= 0 = pure []
      soup k = do
        piece <- frequency
          [ (8, (: []) <$> elements ["a", "B", "1", "\"s\"", "_", "+", "=", ",", "->", "|", "`op`", "let", "else", "where", "-x", "- y", ";"])
          , (2, bracket "(" ")" (k `div` 2))
          , (2, bracket "[" "]" (k `div` 2))
          , (2, bracket "{" "}" (k `div` 2))
          ]
        (piece ++) <$> soup (k - 1)
      bracket open close k = do
        inner <- soup k
        pure ([open] ++ inner ++ [close])
  shrink (Soup ts) = [Soup (take i ts ++ drop (i + 1) ts) | i <- [0 .. length ts - 1], balanced (take i ts ++ drop (i + 1) ts)]
    where balanced xs = let texts = map fst xs in all (\(o, c) -> count o texts == count c texts) [("(", ")"), ("[", "]"), ("{", "}")]
          count x = length . filter (== x)

prop_semicolonsRandom :: Soup -> Property
prop_semicolonsRandom (Soup ts) =
  let src = T.concat [(if br then "\n" else " ") <> t | (t, br) <- ts] <> "\n"
      toks = tokensOf src
      real = filter (not . tokAuto) toks
      expected = concat
        [ [";A" | newLine prev t, tokKind t /= TkEOF, semicolonBefore pl t] ++ [tokText t]
        | ((t, pl), prev) <- zip (places real) (Nothing : map Just real), tokKind t /= TkEOF ]
      newLine prev t = maybe False (\p -> posLine (spanEnd (tokSpan p)) /= posLine (spanStart (tokSpan t))) prev
      actual = [if tokAuto t then ";A" else tokText t | t <- toks, tokKind t /= TkEOF, not (atEnd t)]
      -- the semicolon the lexer may put in front of the end of input is not predicted
      atEnd t = tokAuto t && all ((== TkEOF) . tokKind) (dropWhile ((<= tokIndex t) . tokIndex) toks)
  in counterexample (T.unpack src) (actual === expected)

-- A line break in place of the blanks in front of a token of a real program.
prop_lineBreak :: [(FilePath, Text)] -> Property
prop_lineBreak programs =
  forAllBlind (elements programs) $ \(name, src) ->
  let real = filter (not . tokAuto) (tokensOf src)
      gaps = [ (a, b, t, pl)
             | ((t, pl), s) <- zip (drop 1 (places real)) real
             , tokKind t /= TkEOF
             , let a = posOffset (spanEnd (tokSpan s)), let b = posOffset (spanStart (tokSpan t))
             , b > a, T.all (== ' ') (T.take (b - a) (T.drop a src))
             -- inside angle brackets a line break may close them (N1), and on a
             -- fixity line it ends the special status of the operators (N2):
             -- both change semicolons elsewhere, which the oracle does not model
             , not (plAngle pl), not (plFixity pl) ]
  in not (null gaps) ==>
     forAllBlind (elements gaps) $ \(a, b, t, pl) ->
       let broken = T.take a src <> "\n" <> T.replicate (max 1 (b - a)) " " <> T.drop b src
           autos s = length (filter tokAuto (tokensOf s))
           tree s = dumpNode defaultDumpOptions (parseTree (parseModule s))
           expectSemi = semicolonBefore pl t
           -- an opening bracket or a dot at the start of a line is read differently
           -- by the parser although no semicolon is inserted
           neutral = tokKind t `notElem` [TkOpenParen, TkOpenBracket, TkOpenBrace, TkOpenUnboxed, TkThOpen] && tokText t /= "."
           here = name ++ ":" ++ show (posLine (spanStart (tokSpan t))) ++ ":" ++ show (posCol (spanStart (tokSpan t)))
       in label (if expectSemi then "semicolon predicted" else "no semicolon predicted") $
          counterexample here $
            if expectSemi
              then autos broken === autos src + 1
              else conjoin
                [ autos broken === autos src
                , counterexample "the syntax tree changed" (not neutral || tree broken == tree src)
                , counterexample "new diagnostics" (not neutral || map diagRule (parseDiagnostics (parseModule broken)) == map diagRule (parseDiagnostics (parseModule src)))
                ]
