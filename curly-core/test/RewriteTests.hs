-- |
-- Tests of "Curly.Ghc.Rewrite": the types in GHC's messages in curly
-- notation.
--
-- * Single types, with what they become and with what has to stay.
-- * Single lines and messages: which fragments are taken for types.
-- * The output captured from GHC 9.4.8, 9.6.6 and 9.12.4
--   (@test/data/ghc/out@): a golden file lists every line that changes,
--   and rewriting keeps the lines and their indentation and changes
--   nothing when it is applied twice.
-- * Properties: a message without a type in one of the known places comes
--   back as it is; and a random type, printed as GHC prints types, becomes
--   the curly text an independent printer makes of it, which curly's parser
--   and emitter turn back into the same Haskell tokens.
module RewriteTests (rewriteTests) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isSpace)
import Data.List (sort)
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

outDir :: FilePath
outDir = "test/data/ghc/out"

rewriteTests :: IO TestTree
rewriteTests = do
  names <- sort <$> listDirectory outDir
  captured <- mapM (\f -> (,) f . TE.decodeUtf8 <$> BS.readFile (outDir </> f)) names
  pure $ testGroup "GHC messages in curly notation"
    [ testGroup "one type" (map typeCase typeCases)
    , testGroup "what is not understood stays" (map untouched untouchedTypes)
    , testGroup "one message" (map messageCase messageCases)
    , testGroup "captured output"
        [ goldenVsString "the lines that change (golden)" "test/golden/ghc-rewrite/changed-lines.txt"
            (pure (BL.fromStrict (TE.encodeUtf8 (changedLines captured))))
        , testCase "every captured output has its lines and their indentation after rewriting" $
            mapM_ (\(name, text) -> mapM_ (\(before, rewritten) -> do
                      assertEqual name (length before) (length rewritten)
                      assertEqual name (map (T.takeWhile isSpace) before) (map (T.takeWhile isSpace) rewritten))
                    (messages text)) captured
        , testCase "rewriting twice is rewriting once" $
            mapM_ (\(name, text) -> mapM_ (\(_, rewritten) -> assertEqual name rewritten (rewriteMessageLines rewritten))
                    (messages text)) captured
        , testCase "the three compilers' messages about a type mismatch come out alike" $ do
            let line v = [ T.strip l | (name, text) <- captured, name == "Types." <> v <> ".txt"
                         , (_, rewritten) <- messages text, l <- rewritten, "with actual type:" `T.isInfixOf` l ]
            line "9.6.6" @?= ["with actual type: Maybe<a -> b>", "with actual type: (a, Either<a0, a>, a)"]
            line "9.4.8" @?= line "9.6.6"
            line "9.12.4" @?= line "9.6.6"
        , testCase "the constraint of older compilers, in parentheses, and of newer ones, in quotation marks" $ do
            let line v = [ T.strip l | (name, text) <- captured, name == "Constraints." <> v <> ".txt"
                         , (_, rewritten) <- messages text, l <- rewritten, "Num" `T.isInfixOf` l ]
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

-- | The diagnostics of GHC in an output: the lines of each message before
-- and after rewriting.
messages :: Text -> [([Text], [Text])]
messages text =
  [ (message, rewriteMessageLines message)
  | ChunkDiagnostic d message _ <- buildOutputChunks text, ghcRule d == Nothing, not ("{" `T.isPrefixOf` T.concat (take 1 message)) ]

changedLines :: [(FilePath, Text)] -> Text
changedLines captured = T.unlines $ concat
  [ ("==== " <> T.pack name) : concat [["  - " <> T.strip b, "  + " <> T.strip a] | (b, a) <- changes]
  | (name, text) <- captured
  , let changes = [(b, a) | (before, rewritten) <- messages text, (b, a) <- zip before rewritten, a /= b]
  , not (null changes) ]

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
  , ("IO ()", "IO<()>")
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
  , ("() -> c", "(()) -> c")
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

messageCase :: (String, [Text], [Text]) -> TestTree
messageCase (name, before, rewritten) = testCase name (rewriteMessageLines before @?= rewritten)

same :: String -> [Text] -> (String, [Text], [Text])
same name ls = (name, ls, ls)

messageCases :: [(String, [Text], [Text])]
messageCases =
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
  , ( "a qualified name of the translation"
    , ["    • No instance for ‘Semigroup Int’ arising from a use of ‘Curly.<>’"]
    , ["    • No instance for ‘Semigroup<Int>’ arising from a use of ‘<>’"] )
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
      Tuple as -> "(" <> T.intercalate ", " (map (go False) as) <> ")"
      Forall vs t -> paren operand ("forall<" <> T.intercalate ", " vs <> "> " <> go False t)
      Qual cs t -> paren operand (context cs <> " => " <> go False t)
    -- `a -> b -> c` is a function of two parameters
    parts a b = a : case b of { Arrow a' b' -> parts a' b'; _ -> [] }
    end = \case { Arrow _ b -> end b; t -> t }
    params = \case
      [t@(Tuple _)] -> "(" <> go False t <> ")"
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
