-- |
-- Grammar tests.
--
-- * The cases of @test/data/grammar-cases.txt@: one line of source each,
--   with whether it has to parse.
-- * Shape tests: the typed view ("Curly.Syntax") of small inputs.
module ParserTests (parserTests, grammarCaseTests) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Diagnostic
import Curly.Parser
import Curly.Syntax
import TestUtil

-- | One test per line of the grammar case file.
grammarCaseTests :: Text -> TestTree
grammarCaseTests file = testGroup "grammar cases"
  [ testCase (show n ++ ": " ++ T.unpack (T.unwords [expect, cat, body])) (check expect cat body)
  | (n, l) <- zip [1 :: Int ..] (T.lines file)
  , let (code, _) = T.breakOn " // " l
  , (expect : cat : rest) <- [T.words code]
  , expect `elem` ["ok", "no", "un"]
  , let body = T.strip (T.drop (T.length expect + 1 + T.length cat + 1) (T.stripEnd code))
  , not (null rest)
  ]
  where
    wrap cat body = case cat of
      "E" -> "let v = " <> body <> "\n"
      "T" -> "v : " <> body <> "\n"
      "P" -> "let " <> body <> " = v\n"
      _ -> body <> "\n"
    check expect cat body = do
      let src = wrap cat body
          errs = parseErrors src
          shown = T.unpack (renderDiagnostics "case" src errs)
      assertLossless src
      case expect of
        "ok" -> assertBool ("unexpected errors:\n" ++ shown) (null errs)
        "no" -> do
          assertBool "expected a syntax error, got none" (not (null errs))
          assertBool ("rejected only as unsupported:\n" ++ shown)
            (not (all (("unsupported/" `T.isPrefixOf`) . diagRule) errs))
        _ -> assertBool ("expected only unsupported/... errors:\n" ++ shown)
               (not (null errs) && all (("unsupported/" `T.isPrefixOf`) . diagRule) errs)

decls :: Text -> [Decl]
decls = moduleDecls . moduleView . parseTree . parseModule

parserTests :: TestTree
parserTests = testGroup "typed view"
  [ testCase "module header, imports, items in order" $ do
      let m = moduleView (parseTree (parseModule
                "{-# LANGUAGE GADTs #-}\nmodule A.B (f, T(..), module C) \nimport qualified Data.Map as M\nimport D hiding (x)\nlet f = 1\n"))
      length (modFilePragmas m) @?= 1
      fmap (fmap nameText . mhName) (modHeader m) @?= Just (Just "A.B")
      fmap (fmap length . mhExports) (modHeader m) @?= Just (Just 3)
      [ (fmap nameText (impModule i), impQualified i, fmap nameText (impAs i), impHiding i) | i <- moduleImports m ]
        @?= [(Just "Data.Map", True, Just "M", False), (Just "D", False, Nothing, True)]
      length (moduleDecls m) @?= 1
  , testCase "fn with inline annotations keeps its sugar" $
      case decls "fn f<a>(x: a, n: Int): [a] where Show<a> = replicate(n, x)\n" of
        [DFn _ fn] -> do
          fmap nameText (fnName fn) @?= Just "f"
          fmap length (fnGenerics fn) @?= Just 1
          length (fnParams fn) @?= 2
          all (\p -> case paramType p of Just _ -> True; Nothing -> False) (fnParams fn) @?= True
          length (fnConstraints fn) @?= 1
          case rhsBody (fnRhs fn) of
            RhsExpr (ECall _ (EVar _ _) [ArgExpr _, ArgExpr _]) -> pure ()
            other -> assertFailure ("unexpected body: " ++ show other)
        other -> assertFailure ("unexpected declarations: " ++ show other)
  , testCase "operator sequences stay flat" $
      case decls "let v = a + b * -c `f` d\n" of
        [DLet _ _ _ (Rhs (RhsExpr (EOpSeq _ items)) Nothing)] -> do
          length [() | Operand _ <- items] @?= 4
          length [() | Operator _ <- items] @?= 3
          case items of
            [_, _, _, _, Operand (ENeg _ (EVar _ _)), _, _] -> pure ()
            _ -> assertFailure ("unexpected items: " ++ show items)
        other -> assertFailure ("unexpected declarations: " ++ show other)
  , testCase "placeholders and trailing blocks are kept" $
      case decls "let v = when(c) { f(_, 1) }\n" of
        [DLet _ _ _ (Rhs (RhsExpr (ETrailing _ (ECall _ _ [ArgExpr _]) (EBlock _ [SExpr (ECall _ _ args)]))) _)] ->
          case args of
            [ArgPlaceholder _, ArgExpr _] -> pure ()
            _ -> assertFailure ("unexpected arguments: " ++ show args)
        other -> assertFailure ("unexpected declarations: " ++ show other)
  , testCase "block statements in source order" $
      case decls "fn main() {\n  let x <- get()\n  let y = x\n  fn g(z) = z\n  put(g(y))\n}\n" of
        [DFn _ fn] -> case rhsBody (fnRhs fn) of
          RhsBlock (EBlock _ [SBind _ _ _ _, SDecl (DLet {}), SDecl (DFn {}), SExpr _]) -> pure ()
          other -> assertFailure ("unexpected body: " ++ show other)
        other -> assertFailure ("unexpected declarations: " ++ show other)
  , testCase "escaped names keep their spelling" $
      case decls "let `type` = 1\n" of
        [DLet _ (PVar _ n) _ _] -> (nameText n, nameEscaped n) @?= ("type", True)
        other -> assertFailure ("unexpected declarations: " ++ show other)
  , testCase "data declarations: constructors, records, shorthand, deriving" $
      case decls "data T<a> = A | B(a, !Int) | C { x, y: a } deriving (Eq, Show)\ndata P { name: String, age: Int } deriving stock Eq\n" of
        [DData _ d1, DData _ d2] -> do
          case dataBody d1 of
            DataConstrs [c1, c2, c3] -> do
              case conBody c1 of ConPrefix n [] -> nameText n @?= "A"; b -> assertFailure (show b)
              case conBody c2 of
                ConPrefix n [_, Field _ (Just _) _] -> nameText n @?= "B"
                b -> assertFailure (show b)
              case conBody c3 of
                ConRecord n [fd] -> (nameText n, map nameText (fdNames fd)) @?= ("C", ["x", "y"])
                b -> assertFailure (show b)
            b -> assertFailure (show b)
          map (length . derClasses) (dataDeriving d1) @?= [2]
          case dataBody d2 of
            DataShorthand _ fs -> map (map nameText . fdNames) fs @?= [["name"], ["age"]]
            b -> assertFailure (show b)
          case dataDeriving d2 of
            [Deriving _ (Just _) [_] Nothing] -> pure ()
            b -> assertFailure (show b)
        other -> assertFailure ("unexpected declarations: " ++ show other)
  , testCase "class and instance" $
      case decls "class Eq<a> => Container<f> {\n  empty : f<a>\n  fn size(x) = 0\n}\ninstance Show<a> => Show<Box<a>> {\n  fn show(b) = \"box\"\n}\n" of
        [DClass _ c, DInstance _ i] -> do
          fmap length (classBody c) @?= Just 2
          case (classContext c, instContext i) of
            (Just _, Just _) -> pure ()
            _ -> assertFailure "contexts expected"
          fmap length (instBody i) @?= Just 1
        other -> assertFailure ("unexpected declarations: " ++ show other)
  , testCase "match alternatives with guards and where" $
      case decls "let v = match (e) {\n  Just(x) | x > 0 -> x\n          | let y <- f(x) -> y\n  _ -> z where { let z = 0 }\n}\n" of
        [DLet _ _ _ (Rhs (RhsExpr (EMatch _ _ [a1, a2])) _)] -> do
          case altRhs a1 of
            AltGuards [Guard _ [QExpr _] _, Guard _ [QBind {}] _] -> pure ()
            other -> assertFailure (show other)
          case (altRhs a2, altWhere a2) of
            (AltArrow _, Just [_]) -> pure ()
            other -> assertFailure (show other)
        other -> assertFailure ("unexpected declarations: " ++ show other)
  , testCase "types: application, functions, contexts, forall" $
      case decls "f : forall a. (Show<a>, Eq<a>) => Map<String, [a]> -> Maybe<a>\n" of
        [DSig _ [n] (TForall _ [b] False (TQual _ (TTuple _ [_, _]) (TFun _ (TApp _ (TCon _ _) [_, _]) (TApp {}))))] ->
          (nameText n, nameText (tvName b)) @?= ("f", "a")
        other -> assertFailure ("unexpected declarations: " ++ show other)
  , testCase "the view is total on erroneous input" $ do
      let ds = decls "let x = \nfn (\ndata T = | \nlet y = f(1\n"
      assertBool "forcing the view must not fail" (length (show ds) > 0)
  , testCase "out-of-scope declarations become DUnsupported" $
      case decls "type family F<a>\nlet x = 1\n" of
        [DUnsupported _, DLet {}] -> pure ()
        other -> assertFailure ("unexpected declarations: " ++ show other)
  ]
