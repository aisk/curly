-- |
-- Tests of "Curly.Ghc.Rewrite": the types in GHC's messages in curly
-- notation.
--
-- * Single types, with what they become and with what has to stay.
-- * Single lines and messages: which fragments are taken for types.
-- * Single messages at a place of a source: what belongs to the
--   translation of a loop, a @var@, a @let ... else@ and an @if@ without
--   @else@, and what looks like it and is the user's.
-- * The output captured from GHC 9.4.8, 9.6.6 and 9.12.4
--   (@test/data/ghc/out@), rewritten the way @curly diag@ does it, with the
--   source: a golden file lists every line that changes, there is one
--   golden file for every output with messages that lose lines, no line
--   that is left shows the translation, the header line and the first line
--   of every message stay, and rewriting changes nothing when it is applied
--   twice.
-- * Properties: a message without a type in one of the known places comes
--   back as it is; and a random type, printed as GHC prints types, becomes
--   the curly text an independent printer makes of it, which curly's parser
--   and emitter turn back into the same Haskell tokens.
module RewriteTests (rewriteTests) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isSpace)
import Data.List (sort)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (listDirectory)
import System.FilePath ((</>))
import Test.Tasty
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import Curly.Emit
import Curly.Ghc.Output
import Curly.Ghc.Rewrite
import Curly.HsLex
import Curly.Parser

import GhcTests (loadSources)

outDir :: FilePath
outDir = "test/data/ghc/out"

rewriteTests :: IO TestTree
rewriteTests = do
  names <- sort <$> listDirectory outDir
  captured <- mapM (\f -> (,) f . TE.decodeUtf8 <$> BS.readFile (outDir </> f)) names
  sources <- loadSources
  let messages = messagesIn sources
  pure $ testGroup "GHC messages in curly notation"
    [ testGroup "one type" (map typeCase typeCases)
    , testGroup "what is not understood stays" (map untouched untouchedTypes)
    , testGroup "one pattern" (map patternCase patternCases)
    , testGroup "a pattern that is not understood stays" [testCase (T.unpack hs) (curlyPattern hs @?= Nothing) | hs <- untouchedPatterns]
    , testGroup "one message" (map messageCase messageCases)
    , testGroup "one message at a place of a source" placedCases
    , testGroup "captured output"
        [ goldenVsString "the lines that change (golden)" "test/golden/ghc-rewrite/changed-lines.txt"
            (pure (BL.fromStrict (TE.encodeUtf8 (changedLines messages captured))))
        , testGroup "messages that lose lines (golden)"
            [ goldenVsString name ("test/golden/ghc-rewrite/" ++ name)
                (pure (BL.fromStrict (TE.encodeUtf8 (T.unlines (concat [rewritten ++ [""] | (_, before, rewritten) <- messages text, length before /= length rewritten])))))
            | (name, text) <- captured, any (\(_, before, rewritten) -> length before /= length rewritten) (messages text) ]
        , testCase "a message keeps its lines and their indentation, or loses lines" $
            mapM_ (\(name, text) -> mapM_ (\(_, before, rewritten) ->
                      if length before == length rewritten
                        then assertEqual name (map (T.takeWhile isSpace) before) (map (T.takeWhile isSpace) rewritten)
                        else assertBool name (length rewritten < length before))
                    (messages text)) captured
        , testCase "the header line and the first line of the message stay" $
            mapM_ (\(name, text) -> mapM_ (\(_, before, rewritten) -> do
                      assertEqual name (map position (take 1 before)) (map position (take 1 rewritten))
                      assertEqual name (map (take 2 . T.words) (take 1 (drop 1 before))) (map (take 2 . T.words) (take 1 (drop 1 rewritten))))
                    (messages text)) captured
        , testCase "rewriting twice is rewriting once" $
            mapM_ (\(name, text) -> mapM_ (\(d, _, rewritten) -> do
                      let twice = rewriteFor sources d rewritten
                      assertEqual name (length rewritten) (length twice)
                      -- a function of several parameters in curly notation,
                      -- `(a, b) -> c`, reads as a function of a tuple
                      if any (T.isInfixOf ") ->") rewritten then pure () else assertEqual name rewritten twice)
                    (messages text)) captured
        , testCase "no message shows the translation" $
            mapM_ (\(name, text) -> mapM_ (\(_, _, rewritten) -> mapM_ (\l ->
                      assertBool (name ++ ": " ++ T.unpack l) (not (showsTranslation l))) rewritten)
                    (messages text)) captured
        , testCase "the messages GHC wrote show it: the test above tests something" $ do
            let raw = [l | (_, text) <- captured, (_, before, _) <- messages text, l <- before, showsTranslation l]
            assertBool (show (length raw)) (length raw > 500)
        , testCase "a warning about an incomplete match keeps the patterns, in curly notation, for all three compilers" $ do
            let patterns v = [ map T.strip (drop 1 rewritten) | (name, text) <- captured, name == "Missing." <> v <> ".txt"
                             , (d, _, rewritten) <- messages text, "incomplete-patterns" `elem` ghcFlags d ]
            take 3 (patterns "9.6.6") @?=
              [ ["Pattern match(es) are non-exhaustive", "In a `match`:", "Patterns of type ‘Shape’ not matched:", "Dot", "Tri(_, _, _)"]
              , ["Pattern match(es) are non-exhaustive", "In a `match`:", "Patterns of type ‘Shape’ not matched:", "Dot", "Rect(_, _)", "Tri(_, _, _)"]
              , ["Pattern match(es) are non-exhaustive", "In a `match`:", "Patterns of type ‘(Shape, Maybe<Int>)’ not matched:"
                , "(Rect(_, _), _)", "(Tri(_, _, _), _)", "(Dot, Nothing)", "(Circle(_), Just(_))"] ]
            length (patterns "9.6.6") @?= 16
            assertBool "all of them name what is missing" (all (any ("not matched:" `T.isInfixOf`)) (patterns "9.6.6"))
            assertBool "none speaks of a case" (not (any (any ("case" `T.isInfixOf`)) (patterns "9.6.6")))
            assertBool "none is in Haskell notation"
              (not (any (any (\l -> any (`T.isInfixOf` l) ["(_:", "Just _", "Rect _", "Circle _", "Tri _", "Left _", "Neg ("])) (patterns "9.6.6")))
            patterns "9.4.8" @?= patterns "9.6.6"
            patterns "9.12.4" @?= patterns "9.6.6"
        , testCase "the three compilers' messages about a type mismatch come out alike" $ do
            let line v = [ T.strip l | (name, text) <- captured, name == "Types." <> v <> ".txt"
                         , (_, _, rewritten) <- messages text, l <- rewritten, "with actual type:" `T.isInfixOf` l ]
            line "9.6.6" @?= ["with actual type: Maybe<a -> b>", "with actual type: (a, Either<a0, a>, a)"]
            line "9.4.8" @?= line "9.6.6"
            line "9.12.4" @?= line "9.6.6"
        , testCase "the constraint of older compilers, in parentheses, and of newer ones, in quotation marks" $ do
            let line v = [ T.strip l | (name, text) <- captured, name == "Constraints." <> v <> ".txt"
                         , (_, _, rewritten) <- messages text, l <- rewritten, "Num" `T.isInfixOf` l ]
            line "9.4.8" @?= ["• Could not deduce (Num<Maybe<[v]>>) arising from a use of ‘+’"]
            line "9.6.6" @?= ["• Could not deduce ‘Num<Maybe<[v]>>’ arising from a use of ‘+’"]
            line "9.12.4" @?= line "9.6.6"
        ]
    , testGroup "properties"
        [ testProperty "a message without a type in a known place comes back as it is" $
            withNumTests 2000 $ \(Plain ls) -> rewriteMessageLines ls === ls
        , testProperty "a line of arbitrary text without quotation marks and colons comes back as it is" $
            withNumTests 2000 $ \s ->
              let l = T.pack (filter (`notElem` ("‘’`':\n\r\ESC" :: String)) s)
              in rewriteMessageLines [l] === [l]
        , testProperty "a random type becomes the curly text of an independent printer" $
            withNumTests 3000 $ \ty -> curlyType (haskell ty) === Just (curly ty)
        , testProperty "curly translates the rewritten type back to the Haskell tokens" $
            withNumTests 1500 $ \ty -> case curlyType (haskell ty) of
              Nothing -> counterexample "not rewritten" False
              Just c -> counterexample (T.unpack c) (fmap plain (translate c) === Just (plain (tokens (haskell ty))))
        , testProperty "a random type in a message: the words around it stay" $
            withNumTests 1000 $ \ty ->
              rewriteMessage ("    • Couldn't match expected type ‘" <> haskell ty <> "’ with actual type ‘Int’")
                === "    • Couldn't match expected type ‘" <> curly ty <> "’ with actual type ‘Int’"
        ]
    ]

-- | The file, the line and the column of a header line.
position :: Text -> [Text]
position = take 3 . T.splitOn ":"

-- | The lines of a message as `curly diag` rewrites them: with the source
-- of the diagnostic if there is one.
rewriteFor :: M.Map FilePath ParseResult -> GhcDiagnostic -> [Text] -> [Text]
rewriteFor sources d = case M.lookup (ghcFile d) sources of
  Just parsed -> rewriteMessageLinesAt parsed (ghcStart d)
  Nothing -> rewriteMessageLines

-- | The diagnostics of GHC in an output: the lines of each message before
-- and after rewriting.
messagesIn :: M.Map FilePath ParseResult -> Text -> [(GhcDiagnostic, [Text], [Text])]
messagesIn sources text =
  [ (d, message, rewriteFor sources d message)
  | ChunkDiagnostic d message _ <- buildOutputChunks text, ghcRule d == Nothing, not ("{" `T.isPrefixOf` T.concat (take 1 message)) ]

changedLines :: (Text -> [(GhcDiagnostic, [Text], [Text])]) -> [(FilePath, Text)] -> Text
changedLines messages captured = T.unlines $ concat
  [ ("==== " <> T.pack name) : concat [["  - " <> T.strip b, "  + " <> T.strip a] | (b, a) <- changes]
  | (name, text) <- captured
  , let changes = [(b, a) | (_, before, rewritten) <- messages text, length before == length rewritten, (b, a) <- zip before rewritten, a /= b]
  , not (null changes) ]

-- | A line that shows something the translation wrote and the source does
-- not have: a helper or a name qualified with @Curly@, the selector GHC
-- makes for a field, a @case@ that is not that of a @match@ (the value of
-- a @match@ is in parentheses), the alternative of a @var@, the statement
-- of a loop body, the @else@ of an @if@ without one.
showsTranslation :: Text -> Bool
showsTranslation l = any (`T.isInfixOf` l) ["curly'", "Curly.", "$sel:", "case () of", "_ <- ", "else pure ()", "In a case alternative: !"]
  || any generatedCase (drop 1 (T.splitOn "case " l))
  where generatedCase rest = " of" `T.isInfixOf` rest && not (any (`T.isPrefixOf` rest) ["(", "alternative"])

-- ---------------------------------------------------------------------------

typeCase :: (Text, Text) -> TestTree
typeCase (hs, expected) = testCase (T.unpack hs) $ do
  curlyType hs @?= Just expected
  -- and curly reads the result as the type GHC printed
  if T.any (== '*') hs then pure () else fmap plain (translate expected) @?= Just (plain (tokens hs))

-- | Without the ticks of promotion, which curly does not write, and with one
-- pair of parentheses around a parameter that is a tuple.
plain :: [Text] -> [Text]
plain = single . filter (/= "'")
  where
    single ts = case ts of
      ("(" : rest@("(" : _)) | (inner, ")" : others) <- splitAt (end rest) rest -> single (inner ++ others)
      (t : rest) -> t : single rest
      [] -> []
    end ts = 1 + length (takeWhile (> (0 :: Int)) (drop 1 (scanl depth 0 ts)))
    depth n t = case t of { "(" -> n + 1; ")" -> n - 1; _ -> n }

typeCases :: [(Text, Text)]
typeCases =
  [ ("Int", "Int")
  , ("a", "a")
  , ("Int -> Int", "Int -> Int")
  , ("Map k [v]", "Map<k, [v]>")
  , ("Maybe (a -> b)", "Maybe<a -> b>")
  , ("Either String (Maybe Int)", "Either<String, Maybe<Int>>")
  , ("IO ()", "IO<Unit>")
  , ("[Maybe a]", "[Maybe<a>]")
  , ("(a, Either String a)", "(a, Either<String, a>)")
  , ("m a -> (a -> m b) -> m b", "(m<a>, a -> m<b>) -> m<b>")
  , ("forall a. a -> a", "forall<a> a -> a")
  , ("forall a b. (Integral a, Num b) => a -> b", "forall<a, b> (Integral<a>, Num<b>) => a -> b")
  , ("forall (f :: Type -> Type) a. f a -> f a", "forall<f: Type -> Type, a> f<a> -> f<a>")
  , ("(forall s. ST s a) -> a", "(forall<s> ST<s, a>) -> a")
  , ("Show a => a -> String", "Show<a> => a -> String")
  , ("(a ~ b) => a -> b", "(a ~ b) => a -> b")
  , ("Num (Maybe [v])", "Num<Maybe<[v]>>")
  , ("(Show a)", "(Show<a>)")
  , ("Data.Map.Internal.Map k v", "Data.Map.Internal.Map<k, v>")
  , ("GHC.Records.HasField \"age\" P Int", "GHC.Records.HasField<\"age\", P, Int>")
  , ("(->) r a", "(->)<r, a>")
  , ("(,) a b", "(,)<a, b>")
  , ("[] a", "[]<a>")
  , ("Proxy 'True", "Proxy<True>")
  , ("Vec ('S n) a", "Vec<S<n>, a>")
  , ("HList '[Int, Bool]", "HList<'[Int, Bool]>")
  , ("f :+: g", "f :+: g")
  , ("Sum f g a -> Either (f a) (g a)", "Sum<f, g, a> -> Either<f<a>, g<a>>")
  , ("T (a :: Type)", "T<(a : Type)>")
  , ("* -> *", "Type -> Type")
  , ("*", "Type")
  , ("forall (f :: * -> *) a. a -> f (Maybe a)", "forall<f: Type -> Type, a> a -> f<Maybe<a>>")
  , ("t0 -> P", "t0 -> P")
  , ("Maybe (Int)", "Maybe<(Int)>")
  , ("a %1 -> b", "a %1 -> b")
  , ("a -> forall b. b -> Maybe b", "a -> forall<b> b -> Maybe<b>")
  , ("a -> b -> c", "(a, b) -> c")
  , ("(a, b) -> c", "((a, b)) -> c")
  , ("() -> c", "Unit -> c")
  , ("a -> (b, c) -> d", "(a, (b, c)) -> d")
  ]

untouched :: Text -> TestTree
untouched hs = testCase (T.unpack hs) (curlyType hs @?= Nothing)

-- What GHC can print in the place of a type and curly has no certain
-- spelling for.
untouchedTypes :: [Text]
untouchedTypes =
  [ ""
  , "(# Int, Bool #)"
  , "forall {k} (a :: k). Proxy a"
  , "Int -> {- a comment -} Int"
  , "x + 1 = 2"
  , "\\ x -> x"
  , "Maybe a\n  -> b"
  , "T a;"
  , "?x::Int"
  ]

patternCase :: (Text, Text) -> TestTree
patternCase (hs, expected) = testCase (T.unpack hs) (curlyPattern hs @?= Just expected)

-- The patterns GHC lists in a warning about an incomplete match.
patternCases :: [(Text, Text)]
patternCases =
  [ ("Dot", "Dot")
  , ("_", "_")
  , ("p", "p")
  , ("[]", "[]")
  , ("Circle _", "Circle(_)")
  , ("Rect _ _", "Rect(_, _)")
  , ("M.Just _", "M.Just(_)")
  , ("Just (Just Dot)", "Just(Just(Dot))")
  , ("Just (Just (Rect _ _))", "Just(Just(Rect(_, _)))")
  , ("(Dot, Nothing)", "(Dot, Nothing)")
  , ("((Circle _), (Just _))", "(Circle(_), Just(_))")
  , ("(_:_)", "[_, ..._]")
  , ("(_:_:_)", "[_, _, ..._]")
  , ("[(Just _)]", "[Just(_)]")
  , ("(Nothing:_)", "[Nothing, ..._]")
  , ("((Just _):(Just _):_)", "[Just(_), Just(_), ..._]")
  , ("[_, _]", "[_, _]")
  , ("('a', ('x':_:_), _)", "('a', ['x', _, ..._], _)")
  , ("_ :+: _", "_ :+: _")
  , ("Neg (_ :+: _)", "Neg(_ :+: _)")
  , ("(_ :+: _) :+: _", "(_ :+: _) :+: _")
  , ("Left (-1)", "Left(-1)")
  , ("()", "Unit")
  , ("\"x\"", "\"x\"")
  ]

-- What is no pattern of that list, or is in curly notation already.
untouchedPatterns :: [Text]
untouchedPatterns =
  [ ""
  , "..."
  , "Circle(_)"
  , "Just(Just(Dot))"
  , "[_, ..._]"
  , "x -> y"
  , "!x"
  , "(# _, _ #)"
  , "a :+: b :*: c"
  , "Just _ where"
  ]

messageCase :: (String, [Text], [Text]) -> TestTree
messageCase (name, before, rewritten) = testCase name (rewriteMessageLines before @?= rewritten)

same :: String -> [Text] -> (String, [Text], [Text])
same name ls = (name, ls, ls)

messageCases :: [(String, [Text], [Text])]
messageCases =
  [ ( "the patterns a `match` leaves out, one below the other"
    , [ "t.curly:5:29: warning: [GHC-62161] [-Wincomplete-patterns]"
      , "    Pattern match(es) are non-exhaustive"
      , "    In a case alternative:"
      , "        Patterns of type ‘Maybe Shape’ not matched:"
      , "            Nothing"
      , "            Just (Rect _ _)"
      , "            Just (Tri _ _ _)"
      , "            ..." ]
    , [ "t.curly:5:29: warning: [GHC-62161] [-Wincomplete-patterns]"
      , "    Pattern match(es) are non-exhaustive"
      , "    In a `match`:"
      , "        Patterns of type ‘Maybe<Shape>’ not matched:"
      , "            Nothing"
      , "            Just(Rect(_, _))"
      , "            Just(Tri(_, _, _))"
      , "            ..." ] )
  , ( "one pattern, on the line of the label"
    , [ "t.curly:5:29: warning: [-Wincomplete-patterns]"
      , "    Pattern match(es) are non-exhaustive"
      , "    In a case alternative: Patterns of type ‘Shape’ not matched: Circle _" ]
    , [ "t.curly:5:29: warning: [-Wincomplete-patterns]"
      , "    Pattern match(es) are non-exhaustive"
      , "    In a `match`: Patterns of type ‘Shape’ not matched: Circle(_)" ] )
  , ( "one pattern, on the line below the label; a `match` without a value"
    , [ "    Pattern match(es) are non-exhaustive"
      , "    In a \\case alternative:"
      , "        Patterns of type ‘Either Int Bool’ not matched: Right False" ]
    , [ "    Pattern match(es) are non-exhaustive"
      , "    In a `match`:"
      , "        Patterns of type ‘Either<Int, Bool>’ not matched: Right(False)" ] )
  , ( "values that are left out, with what they are not"
    , [ "    Pattern match(es) are non-exhaustive"
      , "    In a case alternative:"
      , "        Patterns of type ‘(Char, String)’ not matched:"
      , "            (p, _) where p is not one of {'a'}"
      , "            ('a', (p:_)) where p is not one of {'x'}"
      , "    In a case alternative:"
      , "        Patterns of type ‘Int’ not matched: p where p is not one of {0, 1}" ]
    , [ "    Pattern match(es) are non-exhaustive"
      , "    In a `match`:"
      , "        Patterns of type ‘(Char, String)’ not matched:"
      , "            (p, _) where p is not one of {'a'}"
      , "            ('a', [p, ..._]) where p is not one of {'x'}"
      , "    In a `match`:"
      , "        Patterns of type ‘Int’ not matched: p where p is not one of {0, 1}" ] )
  , ( "the parameters of a function: several patterns on a line"
    , [ "    Pattern match(es) are non-exhaustive"
      , "    In an equation for ‘param’:"
      , "        Patterns of type ‘Maybe Int’, ‘Maybe Int’, ‘[Int]’ not matched:"
      , "            Nothing _ _"
      , "            (Just _) Nothing (_:_:_)" ]
    , [ "    Pattern match(es) are non-exhaustive"
      , "    In an equation for ‘param’:"
      , "        Patterns of type ‘Maybe<Int>’, ‘Maybe<Int>’, ‘[Int]’ not matched:"
      , "            Nothing, _, _"
      , "            Just(_), Nothing, [_, _, ..._]" ] )
  , ( "a `let` and a lambda keep their labels"
    , [ "    Pattern match(es) are non-exhaustive"
      , "    In a pattern binding: Patterns of type ‘[Int]’ not matched: []"
      , "    In a lambda abstraction:"
      , "        Patterns of type ‘Maybe a’ not matched: Nothing" ]
    , [ "    Pattern match(es) are non-exhaustive"
      , "    In a pattern binding: Patterns of type ‘[Int]’ not matched: []"
      , "    In a lambda abstraction:"
      , "        Patterns of type ‘Maybe<a>’ not matched: Nothing" ] )
  , ( "a list of patterns with one that is not understood stays as it is"
    , [ "    Pattern match(es) are non-exhaustive"
      , "    In a case alternative:"
      , "        Patterns of type ‘T’ not matched:"
      , "            A _"
      , "            (# _, _ #)" ]
    , [ "    Pattern match(es) are non-exhaustive"
      , "    In a `match`:"
      , "        Patterns of type ‘T’ not matched:"
      , "            A _"
      , "            (# _, _ #)" ] )
  , same "patterns in curly notation are not read again"
      [ "    Pattern match(es) are non-exhaustive"
      , "    In a `match`:"
      , "        Patterns of type ‘Maybe<Shape>’ not matched:"
      , "            Just(Rect(_, _))"
      , "            [_, ..._]" ]
  , same "a case alternative of another message is not a `match` by that alone"
      [ "    • Couldn't match expected type ‘Int’ with actual type ‘Bool’"
      , "    • In a case alternative: Just x -> x" ]
  ] ++
  [ ( "context that shows the translation of a loop"
    , [ "t.curly:16:25: error: [GHC-83865]"
      , "    • Couldn't match expected type ‘Maybe Int’ with actual type ‘Int’"
      , "    • In the expression: x"
      , "      In the expression: if (x > 3) then x else curly'next1"
      , "      In the second argument of ‘curly'for’, namely"
      , "        ‘(\\ x curly'next1 -> if (x > 3) then x else curly'next1)’"
      , "    • Relevant bindings include"
      , "        curly'next1 :: Maybe Int (bound at t.curly:15:3)"
      , "        x :: Maybe Int (bound at t.curly:15:12)" ]
    , [ "t.curly:16:25: error: [GHC-83865]"
      , "    • Couldn't match expected type ‘Maybe<Int>’ with actual type ‘Int’"
      , "    • In the expression: x"
      , "    • Relevant bindings include"
      , "        x : Maybe<Int> (bound at t.curly:15:12)" ] )
  , ( "the bullet goes to the next item"
    , ["    • Wrong", "    • In the expression: curly'next1", "      In an equation for ‘f’: f = 1"]
    , ["    • Wrong", "    • In an equation for ‘f’: f = 1"] )
  , ( "a list of nothing but names of the translation"
    , ["    • Wrong", "    • Relevant bindings include", "        curly'k1 :: Int (bound at t.curly:1:1)"]
    , ["    • Wrong"] )
  , ( "a use of a loop"
    , ["    • No instance for ‘Foldable Maybe1’ arising from a use of ‘curly'for’"]
    , ["    • No instance for ‘Foldable<Maybe1>’ arising from a `for` loop"] )
  , ( "a `yield` and the list of a loop"
    , [ "    • Couldn't match type ‘[Char]’ with ‘Int’"
      , "      Expected: Int"
      , "        Actual: String"
      , "    • In the second argument of ‘curly'yield’, namely ‘(show x)’"
      , "      In the expression: curly'yield curly'acc1 (show x)"
      , "      In the expression:"
      , "        case curly'yield curly'acc1 (show x) of"
      , "          !curly'acc1 -> curly'next1 curly'acc1" ]
    , [ "    • Couldn't match type ‘[Char]’ with ‘Int’"
      , "      Expected: Int"
      , "        Actual: String" ] )
  , ( "the list of a loop where something else is expected"
    , [ "    • Couldn't match expected type ‘Int’ with actual type ‘[Int]’"
      , "    • In the expression: curly'collect curly'acc3"
      , "      In the third argument of ‘curly'for’, namely"
      , "        ‘(\\ !curly'acc3 -> curly'collect curly'acc3)’"
      , "    • Relevant bindings include"
      , "        curly'acc3 :: [Int] (bound at t.curly:18:36)" ]
    , [ "    • Couldn't match expected type ‘Int’ with actual type ‘[Int]’" ] )
  , ( "a use of a `yield` and of the list"
    , [ "    • No instance for ‘Show (Int -> Int)’ arising from a use of ‘curly'yield’"
      , "    • Ambiguous type variable ‘a0’ arising from a use of ‘curly'collect’" ]
    , [ "    • No instance for ‘Show<Int -> Int>’ arising from a `yield`"
      , "    • Ambiguous type variable ‘a0’ arising from the list of a loop" ] )
  , ( "the statement that takes the result of a `?`"
    , [ "    • Couldn't match type ‘[]’ with ‘IO’"
      , "      Expected: IO Int"
      , "        Actual: [Int]"
      , "    • In a stmt of a 'do' block: curly'b1 <- xs"
      , "      In the expression:"
      , "        do curly'b1 <- xs"
      , "           print (length curly'b1 + 1)" ]
    , [ "    • Couldn't match type ‘[]’ with ‘IO’"
      , "      Expected: IO<Int>"
      , "        Actual: [Int]" ] )
  , ( "a use of the result of a `?`"
    , [ "    • No instance for ‘Show (Int -> Int)’ arising from a use of ‘curly'b12’"
      , "    • Ambiguous type variable ‘a0’ prevents the constraint ‘(Show a0)’ from being solved; probable fix: annotate ‘curly'b3’" ]
    , [ "    • No instance for ‘Show<Int -> Int>’ arising from the result of a `?`"
      , "    • Ambiguous type variable ‘a0’ prevents the constraint ‘(Show<a0>)’ from being solved; probable fix: annotate the result of a `?`" ] )
  , ( "a qualified name of the translation"
    , ["    • No instance for ‘Semigroup Int’ arising from a use of ‘Curly.<>’"]
    , ["    • No instance for ‘Semigroup<Int>’ arising from a use of ‘<>’"] )
  , ( "a `case` that is not that of a `match`: its value is not in parentheses"
    , [ "    • Couldn't match expected type ‘Int’ with actual type ‘[Char]’"
      , "    • In the expression: a ++ \"x\""
      , "      In the expression:"
      , "        case m of"
      , "          Just a -> a ++ \"x\""
      , "          _ -> 0"
      , "      In an equation for ‘f’: f m = (case () of _ | Just n <- m -> n)" ]
    , [ "    • Couldn't match expected type ‘Int’ with actual type ‘[Char]’"
      , "    • In the expression: a ++ \"x\"" ] )
  , same "the `case` of a `match` stays, also with a tuple, and so does `\\case`"
      [ "    • In the expression: a"
      , "      In the expression:"
      , "        case (shape) of"
      , "          Circle a -> a"
      , "      In the expression: case (m, e) of (Just n, _) -> n"
      , "      In a \\case alternative: Just x -> x"
      , "      In a case alternative: Just x -> x" ]
  , ( "a suggestion of a name that only the translation has in scope"
    , [ "    Variable not in scope: for1 :: Int"
      , "    Suggested fix:"
      , "      Perhaps use ‘Curly.for_’ (imported from Data.Foldable)" ]
    , [ "    Variable not in scope: for1 : Int" ] )
  , ( "one suggestion among others"
    , [ "    Suggested fix:"
      , "      Perhaps use one of these:"
      , "        ‘foldr’ (imported from Prelude),"
      , "        ‘Curly.foldr'’ (imported from Data.Foldable),"
      , "        ‘foldr1’ (imported from Prelude)" ]
    , [ "    Suggested fix:"
      , "      Perhaps use one of these:"
      , "        ‘foldr’ (imported from Prelude),"
      , "        ‘foldr1’ (imported from Prelude)" ] )
  , ( "the last suggestion: the one before it loses its comma"
    , [ "    Suggested fix:"
      , "      Perhaps use one of these:"
      , "        ‘foldr’ (imported from Prelude),"
      , "        ‘Curly.foldr'’ (imported from Data.Foldable)"
      , "    Suggested fix: Perhaps use ‘curly'next1’ (line 3)" ]
    , [ "    Suggested fix:"
      , "      Perhaps use one of these:"
      , "        ‘foldr’ (imported from Prelude)" ] )
  , same "suggestions of other names"
      [ "    Suggested fix: Perhaps use ‘total’ (line 5)"
      , "    Suggested fix:"
      , "      Perhaps use one of these:"
      , "        ‘Token’ (line 8), data constructor ‘Token’ (line 8)" ]
  , ( "an instance of a type that is in scope for the translation"
    , ["        instance (Applicative f, Monoid a) => Monoid (Curly.Ap f a)"]
    , ["        instance (Applicative f, Monoid a) => Monoid (Ap f a)"] )
  , ( "the selector of a field"
    , [ "    • In a record update at field ‘Update.$sel:zip:City’,"
      , "      with type constructor ‘City’" ]
    , [ "    • In a record update at field ‘zip’,"
      , "      with type constructor ‘City’" ] )
  , ( "expected type and actual type"
    , ["    • Couldn't match expected type ‘Map k [v]’ with actual type ‘Maybe (a -> b)’"]
    , ["    • Couldn't match expected type ‘Map<k, [v]>’ with actual type ‘Maybe<a -> b>’"] )
  , ( "Couldn't match type ... with ..."
    , ["    • Couldn't match type ‘[Char]’ with ‘Maybe Int’"]
    , ["    • Couldn't match type ‘[Char]’ with ‘Maybe<Int>’"] )
  , ( "the quotation marks of a terminal that is not UTF-8"
    , ["    * Couldn't match expected type `String' with actual type `IO String'"]
    , ["    * Couldn't match expected type `String' with actual type `IO<String>'"] )
  , ( "a promoted constructor between those quotation marks"
    , ["    * Couldn't match type `Proxy 'True' with `Proxy 'False'"]
    , ["    * Couldn't match type `Proxy<True>' with `Proxy<False>'"] )
  , ( "the labels of the long form"
    , [ "    • Couldn't match type: IO String"
      , "                     with: [Char]"
      , "      Expected: String"
      , "        Actual: IO String" ]
    , [ "    • Couldn't match type: IO<String>"
      , "                     with: [Char]"
      , "      Expected: String"
      , "        Actual: IO<String>" ] )
  , ( "on the header line"
    , ["src/A.curly:3:1: error: [GHC-83865] Couldn't match expected type ‘Maybe Int’ with actual type ‘Int’"]
    , ["src/A.curly:3:1: error: [GHC-83865] Couldn't match expected type ‘Maybe<Int>’ with actual type ‘Int’"] )
  , ( "a list of bindings"
    , [ "    • Relevant bindings include"
      , "        m :: Map String [a] (bound at src/T.curly:7:34)"
      , "        apply :: Maybe (a -> b) -> Map String [a] -> [b]"
      , "          (bound at src/T.curly:7:4)"
      , "      Valid hole fits include"
      , "        negate :: forall a. Num a => a -> a"
      , "          with negate @Int"
      , "          (imported from ‘Prelude’ at src/T.curly:1:8-11" ]
    , [ "    • Relevant bindings include"
      , "        m : Map<String, [a]> (bound at src/T.curly:7:34)"
      , "        apply : (Maybe<a -> b>, Map<String, [a]>) -> [b]"
      , "          (bound at src/T.curly:7:4)"
      , "      Valid hole fits include"
      , "        negate : forall<a> Num<a> => a -> a"
      , "          with negate @Int"
      , "          (imported from ‘Prelude’ at src/T.curly:1:8-11" ] )
  , ( "holes, names that are not in scope, missing signatures"
    , [ "    • Found hole: _ :: Maybe Int"
      , "    Variable not in scope: (+++) :: [a] -> Maybe a -> t"
      , "    Top-level binding with no type signature: helper :: Maybe p -> p" ]
    , [ "    • Found hole: _ : Maybe<Int>"
      , "    Variable not in scope: (+++) : ([a], Maybe<a>) -> t"
      , "    Top-level binding with no type signature: helper : Maybe<p> -> p" ] )
  , ( "a missing signature that GHC wrote on a line of its own"
    , [ "src/T.curly:5:4: warning: [GHC-38417] [-Wmissing-signatures]"
      , "    Top-level binding with no type signature:"
      , "      orZero :: Maybe Int -> Int"
      , "   |" ]
    , [ "src/T.curly:5:4: warning: [GHC-38417] [-Wmissing-signatures]"
      , "    Top-level binding with no type signature:"
      , "      orZero : Maybe<Int> -> Int"
      , "   |" ] )
  , ( "the kinds of the types that do not match"
    , [ "    • Couldn't match kind ‘k’ with ‘Type’"
      , "      When matching types"
      , "        t1 :: Type -> Type"
      , "        t :: k -> Type"
      , "      Expected: t1 a1"
      , "        Actual: t a" ]
    , [ "    • Couldn't match kind ‘k’ with ‘Type’"
      , "      When matching types"
      , "        t1 : Type -> Type"
      , "        t : k -> Type"
      , "      Expected: t1<a1>"
      , "        Actual: t<a>" ] )
  , ( "a quoted type on the line after the words that say it is one; other quoted text there stays"
    , [ "    • Can't make a derived instance of"
      , "        ‘Num Age’ with the stock strategy:"
      , "        ‘Num’ is not a stock derivable class (Eq, Show, etc.)"
      , "    • In the first argument of ‘f’, namely"
      , "        ‘(g x y)’" ]
    , [ "    • Can't make a derived instance of"
      , "        ‘Num<Age>’ with the stock strategy:"
      , "        ‘Num’ is not a stock derivable class (Eq, Show, etc.)"
      , "    • In the first argument of ‘f’, namely"
      , "        ‘(g x y)’" ] )
  , ( "the signature a type variable is bound by"
    , [ "      ‘a’ is a rigid type variable bound by"
      , "        the type signature for:"
      , "          wrap :: forall a. a -> Maybe (Maybe a)"
      , "        at src/T.curly:11:4-45" ]
    , [ "      ‘a’ is a rigid type variable bound by"
      , "        the type signature for:"
      , "          wrap : forall<a> a -> Maybe<Maybe<a>>"
      , "        at src/T.curly:11:4-45" ] )
  , ( "constraints"
    , [ "    • No instance for ‘Show (Maybe a)’ arising from a use of ‘show’"
      , "    • No instance for (Show (Maybe a)) arising from a use of ‘show’"
      , "      from the context: Ord k"
      , "        add (Show a) to the context of" ]
    , [ "    • No instance for ‘Show<Maybe<a>>’ arising from a use of ‘show’"
      , "    • No instance for (Show<Maybe<a>>) arising from a use of ‘show’"
      , "      from the context: Ord<k>"
      , "        add (Show<a>) to the context of" ] )
  , ( "kinds"
    , ["      Expected a type, but ‘Show’ has kind ‘* -> Constraint’"]
    , ["      Expected a type, but ‘Show’ has kind ‘Type -> Constraint’"] )
  , same "expressions are left alone"
      [ "    • In the first argument of ‘map’, namely ‘(f x)’"
      , "      In the expression: map (f x) (g y z)"
      , "      In an equation for ‘h’: h x = Just (f x) :: Maybe Int"
      , "    • Probable cause: ‘bump’ is applied to too few arguments"
      , "      In the expression: x :: Maybe Int" ]
  , same "an expression with a type annotation on a line of its own, outside a list of bindings"
      [ "      In the expression:"
      , "        result :: Maybe Int" ]
  , same "a type that goes on in the next line"
      [ "        pick :: Map Int (Bool, [String])"
      , "                -> Either String (Maybe Int) -> Int"
      , "          (bound at src/Types.curly:13:4)"
      , "      Expected: Map Int"
      , "                  (Maybe a)"
      , "    • No instance for ‘GHC.Internal.Records.HasField"
      , "                         \"length\" [Int] Int’" ]
  , ( "a list of bindings ends where the indentation goes back"
    , [ "    • Relevant bindings include"
      , "        x :: Maybe a (bound at src/T.curly:1:1)"
      , "    • In the expression:"
      , "        y :: Maybe a" ]
    , [ "    • Relevant bindings include"
      , "        x : Maybe<a> (bound at src/T.curly:1:1)"
      , "    • In the expression:"
      , "        y :: Maybe a" ] )
  , same "names in quotation marks"
      [ "    Not in scope: type constructor or class ‘Strin’"
      , "    The import of ‘Data.List’ is redundant"
      , "    Defined but not used: ‘helper’" ]
  , same "colours and JSON are not looked into"
      [ "    \ESC[1m• Couldn't match expected type ‘Maybe Int’\ESC[0m"
      , "{\"message\":[\"Couldn't match expected type ‘Maybe Int’\"]}" ]
  , ( "what is not understood stays, next to what is"
    , ["    • Couldn't match expected type ‘(# Int, Bool #)’ with actual type ‘Maybe Int’"]
    , ["    • Couldn't match expected type ‘(# Int, Bool #)’ with actual type ‘Maybe<Int>’"] )
  ]

-- ---------------------------------------------------------------------------
-- With the source

-- | A message about a position of a source, and what is left of it.
placed :: String -> Text -> (Int, Int) -> [Text] -> [Text] -> TestTree
placed name source at before rewritten =
  testCase name (rewriteMessageLinesAt (parseModule source) at before @?= rewritten)

placedCases :: [TestTree]
placedCases =
  [ placed "the alternative of a `var`"
      "fn f(n: Int): Int {\n  var x = 0\n  x = \"s\"\n  x + n\n}\n" (4, 3)
      [ "    • Couldn't match type ‘[Char]’ with ‘Int’"
      , "    • In the first argument of ‘(+)’, namely ‘x’"
      , "      In the expression: x + n"
      , "      In a case alternative: !x -> x + n" ]
      [ "    • Couldn't match type ‘[Char]’ with ‘Int’"
      , "    • In the first argument of ‘(+)’, namely ‘x’"
      , "      In the expression: x + n" ]
  , placed "the patterns a `match` of the source leaves out stay, in its notation"
      "data Shape { Dot, Circle(Double) }\nfn area(s: Shape): Double = match (s) {\n  Circle(r) -> r\n}\n" (2, 29)
      [ "t.curly:2:29: warning: [GHC-62161] [-Wincomplete-patterns]"
      , "    Pattern match(es) are non-exhaustive"
      , "    In a case alternative: Patterns of type ‘Shape’ not matched: Dot" ]
      [ "t.curly:2:29: warning: [GHC-62161] [-Wincomplete-patterns]"
      , "    Pattern match(es) are non-exhaustive"
      , "    In a `match`: Patterns of type ‘Shape’ not matched: Dot" ]
  , placed "and those of a `match` in a loop, over several lines"
      "fn f(xs: [Maybe<Int>]): IO<Unit> {\n  for (let x <- xs) {\n    match (x) {\n      Nothing -> print(0)\n    }\n  }\n}\n" (3, 5)
      [ "    Pattern match(es) are non-exhaustive", "    In a case alternative:", "        Patterns of type ‘Maybe Int’ not matched: Just _" ]
      [ "    Pattern match(es) are non-exhaustive", "    In a `match`:", "        Patterns of type ‘Maybe<Int>’ not matched: Just(_)" ]
  , placed "the alternatives of a `let ... else`"
      "fn f(m: Maybe<Int>): Int {\n  let Just(a) = m else { return \"none\" }\n  a ++ \"x\"\n}\n" (3, 3)
      [ "    • Wrong", "    • In the expression: a ++ \"x\"", "      In a case alternative: Just a -> a ++ \"x\"" ]
      [ "    • Wrong", "    • In the expression: a ++ \"x\"" ]
  , placed "the alternative of an arm of a `match` stays"
      "fn f(m: Maybe<Int>): Int = match (m) {\n  Just(a), Other(a) -> a ++ \"x\"\n  _ -> 0\n}\n" (2, 24)
      [ "    • Wrong", "    • In the expression: a ++ \"x\"", "      In a case alternative: Other a -> a ++ \"x\"" ]
      [ "    • Wrong", "    • In the expression: a ++ \"x\"", "      In a case alternative: Other a -> a ++ \"x\"" ]
  , placed "in an arm, an alternative with other names is not the arm's"
      "fn f(m: Maybe<Int>, k: Maybe<Int>): Int = match (m) {\n  Just(a) -> {\n    let Just(b) = k else { return 0 }\n    b ++ a\n  }\n  _ -> 0\n}\n" (4, 5)
      [ "    • Wrong", "    • In a case alternative: Just b -> b ++ a", "      In a case alternative: Just a -> case k of Just b -> b ++ a" ]
      [ "    • Wrong" ]
  , placed "a condition with `let` of an `if`, and the guard of an arm"
      "fn f(m: Maybe<Int>): IO<Unit> {\n  if (let Just(n) = m, n) { print(n) }\n  pure(Unit)\n}\nfn g(m: Maybe<Int>): Int = match (m) {\n  Just(n) | n -> 1\n  _ -> 0\n}\n" (2, 24)
      [ "    • Wrong", "    • In the expression: n"
      , "      In a stmt of a pattern guard for", "                     a case alternative:", "        n"
      , "      In a case alternative: _ | Just n <- m, n -> do print n" ]
      [ "    • Wrong", "    • In the expression: n" ]
  , placed "the guard of an arm stays"
      "fn g(m: Maybe<Int>): Int = match (m) {\n  Just(n) | n -> 1\n  _ -> 0\n}\n" (2, 13)
      [ "    • Wrong", "    • In the expression: n"
      , "      In a stmt of a pattern guard for", "                     a case alternative:", "        n"
      , "      In a case alternative: Just n | n -> 1" ]
      [ "    • Wrong", "    • In the expression: n"
      , "      In a stmt of a pattern guard for", "                     a case alternative:", "        n"
      , "      In a case alternative: Just n | n -> 1" ]
  , placed "a statement of a loop body"
      "fn f(xs: [Int]): IO<Unit> {\n  for (let x <- xs) {\n    show(x)\n    print(x)\n  }\n}\n" (3, 5)
      [ "    • Wrong", "    • In a stmt of a 'do' block: _ <- show x" ]
      [ "    • Wrong", "    • In a stmt of a 'do' block: show x" ]
  , placed "a statement that drops a result is the user's"
      "fn f(x: Int): IO<Unit> {\n  let _ = show(x)?\n  print(x)\n}\n" (2, 12)
      [ "    • Wrong", "    • In a stmt of a 'do' block: _ <- show x" ]
      [ "    • Wrong", "    • In a stmt of a 'do' block: _ <- show x" ]
  , placed "the `else` of an `if` without one"
      "fn f(x: Int): IO<Unit> {\n  if (x) { putStrLn(\"positive\") }\n  pure(Unit)\n}\n" (2, 7)
      [ "    • Wrong", "    • In the expression: x"
      , "      In a stmt of a 'do' block:", "        if (x) then do putStrLn \"positive\" else pure ()"
      , "      In the expression:", "        do if (x) then do putStrLn \"positive\" else pure ()", "           pure ()" ]
      [ "    • Wrong", "    • In the expression: x" ]
  , placed "an `else` that someone wrote"
      "fn f(x: Int): IO<Unit> {\n  if (x) { putStrLn(\"positive\") } else pure(Unit)\n}\n" (2, 7)
      [ "    • Wrong", "    • In the expression: x", "      In the expression: if (x) then do putStrLn \"positive\" else pure ()" ]
      [ "    • Wrong", "    • In the expression: x", "      In the expression: if (x) then do putStrLn \"positive\" else pure ()" ]
  , placed "a diagnostic about that `else` itself, behind the tokens of the line"
      "fn f(x: Int): IO<Unit> {\n  if (x > 0) { getLine }\n  putStrLn(\"done\")\n}\n" (2, 44)
      [ "t.curly:2:44: error: [GHC-83865]", "    • Couldn't match type ‘()’ with ‘[Char]’"
      , "    • In the first argument of ‘pure’, namely ‘()’", "      In the expression: pure ()"
      , "      In a stmt of a 'do' block: if (x > 0) then do getLine else pure ()" ]
      [ "t.curly:2:44: error: [GHC-83865]", "    • Couldn't match type ‘Unit’ with ‘[Char]’" ]
  , placed "`pure(Unit)` that someone wrote"
      "fn f(c: Bool): IO<Int> {\n  if (c) { return pure(Unit) }\n  pure(1)\n}\n" (2, 19)
      [ "    • Wrong", "    • In the expression: pure ()" ]
      [ "    • Wrong", "    • In the expression: pure ()" ]
  ]

-- ---------------------------------------------------------------------------
-- Random types

data Ty
  = Con Text               -- ^ @Int@, @M.Map@
  | Var Text
  | App Ty [Ty]            -- ^ a constructor or a variable applied
  | Arrow Ty Ty
  | List Ty
  | Tuple [Ty]             -- ^ none or two and more
  | Forall [Text] Ty
  | Qual [Ty] Ty           -- ^ constraints: applications
  deriving (Eq, Show)

instance Arbitrary Ty where
  arbitrary = sized (gen . min 5)
    where
      gen :: Int -> Gen Ty
      gen n
        | n <= 0 = atom
        | otherwise = frequency
            [ (3, atom)
            , (4, App <$> hd <*> listOf1' (gen (n - 1)))
            , (3, Arrow <$> gen (n - 1) <*> gen (n - 1))
            , (2, List <$> gen (n - 1))
            , (2, Tuple <$> ((:) <$> gen (n - 1) <*> listOf1' (gen (n - 1))))
            , (1, pure (Tuple []))
            , (1, Forall <$> listOf1' var <*> gen (n - 1))
            , (1, Qual <$> listOf1' (App <$> (Con <$> elements ["Show", "Eq", "Ord", "Monad"]) <*> ((: []) <$> gen (n `div` 2))) <*> gen (n - 1))
            ]
      atom = oneof [Con <$> con, Var <$> var]
      hd = oneof [Con <$> con, Var <$> elements ["f", "m", "t"]]
      con = elements ["Int", "Bool", "String", "Maybe", "Either", "Map", "IO", "M.Map", "Data.Text.Text", "T'"]
      var = elements ["a", "b", "k", "v", "a0", "x'"]
      listOf1' g = do
        k <- chooseInt (1, 3)
        vectorOf k g
  shrink = \case
    App h as -> h : as ++ [App h as' | as' <- shrinkList (const []) as, not (null as')]
    Arrow a b -> [a, b]
    List a -> [a]
    Tuple as -> as
    Forall _ t -> [t]
    Qual _ t -> [t]
    _ -> []

-- | As GHC prints a type on one line.
haskell :: Ty -> Text
haskell = go 0
  where
    -- 0: anywhere; 1: left of an arrow; 2: argument
    go :: Int -> Ty -> Text
    go p = \case
      Con c -> c
      Var v -> v
      App h as -> paren (p >= 2) (T.unwords (go 2 h : map (go 2) as))
      Arrow a b -> paren (p >= 1) (go 1 a <> " -> " <> go 0 b)
      List a -> "[" <> go 0 a <> "]"
      Tuple as -> "(" <> T.intercalate ", " (map (go 0) as) <> ")"
      Forall vs t -> paren (p >= 1) ("forall " <> T.unwords vs <> ". " <> go 0 t)
      Qual cs t -> paren (p >= 1) (context cs <> " => " <> go 0 t)
    context [c] = go 1 c
    context cs = "(" <> T.intercalate ", " (map (go 0) cs) <> ")"
    paren b t = if b then "(" <> t <> ")" else t

-- | The same type as docs/language.md writes it.
curly :: Ty -> Text
curly = go False
  where
    -- operand: left of an arrow
    go operand = \case
      Con c -> c
      Var v -> v
      App h as -> go True h <> "<" <> T.intercalate ", " (map (go False) as) <> ">"
      Arrow a b -> paren operand (params (parts a b) <> " -> " <> result (end b))
      List a -> "[" <> go False a <> "]"
      Tuple [] -> "Unit"
      Tuple as -> "(" <> T.intercalate ", " (map (go False) as) <> ")"
      Forall vs t -> paren operand ("forall<" <> T.intercalate ", " vs <> "> " <> go False t)
      Qual cs t -> paren operand (context cs <> " => " <> go False t)
    -- `a -> b -> c` is a function of two parameters
    parts a b = a : case b of { Arrow a' b' -> parts a' b'; _ -> [] }
    end = \case { Arrow _ b -> end b; t -> t }
    params = \case
      [t@(Tuple (_ : _))] -> "(" <> go False t <> ")"
      [t] -> go True t
      ts -> "(" <> T.intercalate ", " (map (go False) ts) <> ")"
    result t = go False t
    context [c] = go True c
    context cs = "(" <> T.intercalate ", " (map (go False) cs) <> ")"
    paren b t = if b then "(" <> t <> ")" else t

tokens :: Text -> [Text]
tokens = map hsText . hsLex defaultHsLexOptions

-- | What curly's parser and emitter make of a type, as Haskell tokens.
translate :: Text -> Maybe [Text]
translate c = case emitSource (defaultEmitOptions "T.curly") ("let sig: [" <> c <> "] = x\n") of
  (_, Just r) -> case filter (not . T.null) (T.splitOn "sig ::" (withoutPragmas (erText r))) of
    [_, ty] -> Just (generated (tokens (T.takeWhile (/= ';') ty)))
    _ -> Nothing
  _ -> Nothing
  where
    -- the brackets, and in front of them the type variables the emitter binds
    generated ts = case ts of
      ("[" : rest@(_ : _)) -> init rest
      ("forall" : rest) -> generated (drop 1 (dropWhile (/= ".") rest))
      _ -> ts
    withoutPragmas t = case T.breakOn "{-#" t of
      (before, rest)
        | T.null rest -> before
        | otherwise -> before <> " " <> withoutPragmas (T.drop 3 (snd (T.breakOn "#-}" rest)))

-- ---------------------------------------------------------------------------
-- Messages without a type in a known place

newtype Plain = Plain [Text]
  deriving Show

instance Arbitrary Plain where
  arbitrary = Plain <$> listOf line
    where
      line = do
        indent <- elements ["", "    ", "      ", "        "]
        bullet <- elements ["", "", "• "]
        body <- oneof
          [ ("In the expression: " <>) <$> expression
          , (\e -> "In the first argument of ‘f’, namely ‘" <> e <> "’") <$> expression
          , (\e -> "In an equation for ‘go’: go x = " <> e) <$> expression
          , (\e -> "In the second argument of ‘(+)’, namely ‘" <> e <> "’") <$> expression
          , (\e -> "In a stmt of a 'do' block: " <> e) <$> expression
          , pure "Probable cause: ‘bump’ is applied to too few arguments"
          , pure "The function ‘p’ is applied to one value argument,"
          , (\e -> "arising from a use of ‘" <> e <> "’") <$> expression
          , (\e -> "Perhaps you meant ‘" <> e <> "’ (imported from Prelude)") <$> expression
          , T.unwords <$> listOf word
          ]
        pure (indent <> bullet <> body)
      expression = T.unwords <$> listOf1 (elements
        [ "f", "x", "y", "Just", "(g x)", "map", "(Map.insert k v m)", "+", "1", "\"s\"", "xs.length", "$", "<>"
        , ":: Maybe Int", "[x, y]", "(x, Just y)", "Left", "@Int", "do", "\\ k ->" ])
      word = elements
        [ "the", "function", "is", "applied", "to", "argument", "but", "has", "none", "match", "pattern", "of"
        , "Maybe", "Int", "(f x)", "redundant", "import", "with", "expected", "actual", "instance" ]
