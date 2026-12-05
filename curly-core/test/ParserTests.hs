-- |
-- Grammar tests.
--
-- * The cases of @test/data/grammar-cases.txt@: one line of source each,
--   with whether it has to parse, and with which extensions switched on.
-- * Shape tests: the typed view ("Curly.Syntax") of small inputs.
module ParserTests (parserTests, grammarCaseTests) where

import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Cst (nodeSource)
import Curly.Diagnostic
import Curly.Parser
import Curly.Syntax
import Curly.Token (tokText)
import TestUtil

-- | One test per line of the grammar case file.
grammarCaseTests :: Text -> TestTree
grammarCaseTests file = testGroup "grammar cases"
  [ testCase (show n ++ ": " ++ T.unpack (T.unwords [expectation, cat, body])) (check exts expect cat body)
  | (n, l) <- zip [1 :: Int ..] (T.lines file)
  , let (code, _) = T.breakOn " // " l
  , (expectation : cat : rest) <- [T.words code]
  , (expect : exts) <- [T.splitOn "+" expectation]
  , expect `elem` ["ok", "no"]
  , let body = T.strip (T.drop (T.length expectation + 1 + T.length cat + 1) (T.stripEnd code))
  , not (null rest)
  ]
  where
    wrap cat body = case cat of
      "E" -> "let v = " <> body <> "\n"
      "T" -> "v : " <> body <> "\n"
      "P" -> "let " <> body <> " = v\n"
      _ -> body <> "\n"
    check exts expect cat body = do
      let src = wrap cat body
          parsed = parseModuleWith exts src
          errs = filter isError (parseDiagnostics parsed)
          shown = T.unpack (renderDiagnostics "case" src errs)
      assertLossless src
      assertBool "concatenating the leaves of the tree does not give back the source" (nodeSource (parseTree parsed) == src)
      case expect of
        "ok" -> assertBool ("unexpected errors:\n" ++ shown) (null errs)
        _ -> assertBool "expected a syntax error, got none" (not (null errs))

decls :: Text -> [Decl]
decls = moduleDecls . moduleView . parseTree . parseModule

parserTests :: TestTree
parserTests = testGroup "typed view"
  [ testCase "an operator signature on the line after an import or the module header" $ do
      parseRules "import M\n(<+>) : Int -> Int -> Int\nfn (<+>)(a, b) = a\n" @?= []
      parseRules "import M\n(<+>), (<->) : Int -> Int -> Int\n" @?= []
      parseRules "module M\n(<+>) : Int -> Int -> Int\n" @?= []
      length (decls "import M\n(<+>), (<->) : Int -> Int -> Int\n") @?= 1
      -- an entity list on a line of its own is still refused
      parseRules "import M\n((<+>), f)\n" @?= ["syntax/newline-before-context-keyword"]
      parseRules "module M\n(f, g)\n" @?= ["syntax/newline-before-context-keyword"]
  , testCase "module header, imports, items in order" $ do
      let m = moduleView (parseTree (parseModule
                "{-# LANGUAGE GADTs #-}\nmodule A.B (f, T(..), module C) \nimport qualified Data.Map as M\nimport D hiding (x)\nimport Data.Set as S\nimport qualified E as F (y)\nlet f = 1\n"))
      length (modFilePragmas m) @?= 1
      fmap (fmap nameText . mhName) (modHeader m) @?= Just (Just "A.B")
      fmap (fmap length . mhExports) (modHeader m) @?= Just (Just 3)
      [ (fmap nameText (impModule i), impQualified i, fmap nameText (impAs i), impHiding i) | i <- moduleImports m ]
        @?= [ (Just "Data.Map", True, Just "M", False), (Just "D", False, Nothing, True)
            -- an alias without a list makes the import qualified
            , (Just "Data.Set", True, Just "S", False), (Just "E", True, Just "F", False) ]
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
  , testCase "GADT-style declarations and kind signatures" $
      case decls "data T<a> : Type where {\n  A, B : forall b. Show<b> => b -> !Int -> T<a>\n  C : { x, y: a } -> T<a>\n} deriving (Show)\ntype K : Type -> Type\nnewtype N where { MkN : Int -> N }\n" of
        [DData _ d, DKindSig _ (TCon {}) (TFun {}), DNewtype _ n] -> do
          assertBool "kind" (isJust (dataKind d))
          case dataBody d of
            DataGadt _ [c1, c2] -> do
              (map nameText (gcNames c1), map (nameText . tvName) (gcForall c1), isJust (gcContext c1)) @?= (["A", "B"], ["b"], True)
              case gcBody c1 of
                GadtPrefix [Field _ Nothing _, Field _ (Just _) _] (TApp {}) -> pure ()
                b -> assertFailure (show b)
              case gcBody c2 of
                GadtRecord [fd] (TApp {}) -> map nameText (fdNames fd) @?= ["x", "y"]
                b -> assertFailure (show b)
            b -> assertFailure (show b)
          length (dataDeriving d) @?= 1
          case dataBody n of
            DataGadt _ [c] -> map nameText (gcNames c) @?= ["MkN"]
            b -> assertFailure (show b)
        other -> assertFailure ("unexpected declarations: " ++ show other)
  , testCase "families, instances and role annotations" $
      case decls "type family F<a> : Type where {\n  forall b. F<[b]> = b\n  F<a> = a\n}\ntype family G<a> = r | r -> a\ndata family D<a> : Type\ntype instance F<Int> = Bool\ndata instance D<Int> = DI(Int)\nnewtype instance D<Bool> = DB(Bool)\ntype role T nominal _\n" of
        [DTypeFamily _ f, DTypeFamily _ g, DDataFamily _ _ (Just _), DTypeInstance _ e, DDataInstance _ False di, DDataInstance _ True _, DRole _ (TCon {}) roles] -> do
          case famEquations f of
            Just [e1, e2] -> (map (nameText . tvName) (eqnForall e1), length (eqnForall e2)) @?= (["b"], 0)
            other -> assertFailure (show other)
          assertBool "kind" (isJust (famKind f))
          case famInjectivity g of
            Just (Injectivity _ (Just r) (Just dep)) ->
              (nameText (tvName r), map nameText (fdepFrom dep), map nameText (fdepTo dep)) @?= ("r", ["r"], ["a"])
            other -> assertFailure (show other)
          assertBool "open family" (isNothing (famEquations g))
          case (eqnLhs e, eqnRhs e) of
            (TApp {}, TCon {}) -> pure ()
            other -> assertFailure (show other)
          case dataBody di of
            DataConstrs [_] -> pure ()
            b -> assertFailure (show b)
          map tokText roles @?= ["nominal", "_"]
        other -> assertFailure ("unexpected declarations: " ++ show other)
  , testCase "class bodies, standalone deriving" $
      case decls "class C<a, b> | a -> b, b c -> a {\n  type F<a>\n  type F<a> = Int\n  data D<a>\n  default m : a\n}\ninstance C<Int, Bool> {\n  type F<Int> = Bool\n  data D<Int> = DI\n}\ninstance deriving stock forall a. Eq<a> => Eq<T<a>>\ninstance deriving via Sum<Int> {-# OVERLAPPING #-} Monoid<S>\n" of
        [DClass _ c, DInstance _ i, DDeriving _ d1, DDeriving _ d2] -> do
          [(map nameText (fdepFrom d), map nameText (fdepTo d)) | d <- classFunDeps c] @?= [(["a"], ["b"]), (["b", "c"], ["a"])]
          case classBody c of
            Just [DTypeFamily {}, DTypeInstance {}, DDataFamily {}, DDefaultSig _ [m] _] -> nameText m @?= "m"
            other -> assertFailure (show other)
          case instBody i of
            Just [DTypeInstance {}, DDataInstance {}] -> pure ()
            other -> assertFailure (show other)
          case d1 of
            StandaloneDeriving (Just s) Nothing Nothing [b] (Just _) (TApp {}) -> (tokText s, nameText (tvName b)) @?= ("stock", "a")
            other -> assertFailure (show other)
          case d2 of
            StandaloneDeriving Nothing (Just (TApp {})) (Just _) [] Nothing (TApp {}) -> pure ()
            other -> assertFailure (show other)
        other -> assertFailure ("unexpected declarations: " ++ show other)
  , testCase "pattern synonyms, foreign and default declarations" $
      case decls "pattern P(x, y) = (x, y)\npattern Q { a } <- Just(a)\npattern R(n) <- n where {\n  fn R(n) = n\n}\npattern P, Q : Int -> T\nforeign import ccall unsafe \"sin\" c_sin : Double -> Double\nforeign export ccall f : Int\ndefault (Integer, Double)\n" of
        [DPatSyn _ p, DPatSyn _ q, DPatSyn _ r, DPatSynSig _ ns _, DForeign _ fi, DForeign _ fe, DDefault _ [_, _]] -> do
          case (psName p, psArgs p, psDir p) of
            (Just n, PatSynPrefix [x, y], PatSynBidirectional) -> map nameText [n, x, y] @?= ["P", "x", "y"]
            other -> assertFailure (show other)
          case (psArgs q, psDir q) of
            (PatSynRecord [a], PatSynUnidirectional) -> nameText a @?= "a"
            other -> assertFailure (show other)
          case psDir r of
            PatSynExplicit [DFn {}] -> pure ()
            other -> assertFailure (show other)
          map nameText ns @?= ["P", "Q"]
          (forExport fi, map tokText (forSpec fi), fmap nameText (forName fi)) @?= (False, ["ccall", "unsafe", "\"sin\""], Just "c_sin")
          (forExport fe, map tokText (forSpec fe), fmap nameText (forName fe)) @?= (True, ["ccall"], Just "f")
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
  ]
