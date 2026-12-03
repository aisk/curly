-- |
-- Negative end-to-end cases: one error is planted in
-- a program that compiles, and GHC must report it at the line and column of
-- the curly token that is wrong.
module Negative
  ( Negative (..)
  , negativeCases
  , plant
  , firstErrorPosition
  ) where

import Data.Char (isDigit)
import Data.List (isPrefixOf, tails)
import Data.Text (Text)
import qualified Data.Text as T

data Negative = Negative
  { negName    :: String
  , negWhat    :: String
  , negProgram :: String   -- ^ @Example@ or the name of a test program
  , negOld     :: Text     -- ^ must occur exactly once
  , negNew     :: Text
  , negOffset  :: Int      -- ^ offset of the offending token inside 'negNew'
  }

negativeCases :: [Negative]
negativeCases =
  [ Negative "n01" "type mismatch in an instance method" "Example"
      "fn pretty(Var(x)) = x" "fn pretty(Var(x)) = True" 20
  , Negative "n02" "undefined name inside a trailing block" "Example"
      "  applyOp(op, x, y)\n}" "  applyOpp(op, x, y)\n}" 2
  , Negative "n03" "type misspelt in an inline parameter annotation" "Example"
      "fn runExpr(env: Env, e: Expr)" "fn runExpr(env: Env, e: Expx)" 24
  , Negative "n04" "type constructor misspelt in an inline return annotation of a generic function" "Example"
      "m: Eval<a>): Eval<a> {" "m: Eval<a>): Evla<a> {" 13
  , Negative "n05" "missing constraint (where clause removed)" "Example"
      "String where Pretty<a> = prettyList(xs)" "String = prettyList(xs)" 9
  , Negative "n06" "class misspelt in a where constraint" "Example"
      "where Pretty<a> =" "where Prety<a> =" 6
  , Negative "n07" "wrong field in a record construction" "Example"
      "Stats { steps = 0, maxDepth = 0 }" "Stats { steps = 0, maxDepht = 0 }" 19
  , Negative "n08" "wrong field in a field access" "Example"
      "| st.steps > 1" "| st.stepz > 1" 2
  , Negative "n09" "wrong field in a spread update" "Example"
      "{ ...s, steps = s.steps + 1 }" "{ ...s, stepz = s.steps + 1 }" 8
  , Negative "n10" "type mismatch on an argument after a rewritten call" "Example"
      "\"total steps: \" ++ show(total)" "\"total steps: \" ++ total" 19
  , Negative "n11" "constructor misspelt in a match pattern" "Example"
      "    Right((a, s1)) -> Right((f(a), s1))" "    Rihgt((a, s1)) -> Right((f(a), s1))" 4
  , Negative "n12" "type mismatch on a whole call" "Example"
      "Nothing -> throwE(Unbound(x))" "Nothing -> Unbound(x)" 11
  , Negative "n13" "wrong argument of a call with a placeholder" "Example"
      "map(runExpr(M.empty, _), examples)" "map(runExpr(True, _), examples)" 12
  , Negative "n14" "wrong argument of a curried call" "Expressions"
      "  add3(1)(2)(3),\n" "  add3(1)(\"2\")(3),\n" 10
  , Negative "n15" "undefined name in a lambda with two parameters" "Expressions"
      "((x, y) => x * y)(2, 3)" "((x, y) => x * yy)(2, 3)" 15
  , Negative "n16" "type mismatch in a let group of a block" "Statements"
      "  let b = n * 2\n" "  let b = n * True\n" 14
  , Negative "n17" "wrong field in an update of a call result" "Types"
      "{ ...older(p), x = p.x + dx, y = p.y }" "{ ...older(p), x = p.x + dx, z = p.y }" 29
  , Negative "n18" "type variable misspelt in the middle of a function head over several lines" "Layout"
      "  second: [b],\n" "  second: [bb],\n" 11
  , Negative "n19" "class misspelt in a constraint on a later line of a function head" "Layout"
      "        Eq<b> {" "        Eqq<b> {" 8
  , Negative "n20" "type mismatch inside a raw declaration block" "Raw"
      "twice n = n * 2 " "twice n = n * True " 14
  , Negative "n21" "type mismatch in an instance clause" "Types"
      "fn describe(Unit) = \"unit\"" "fn describe(Unit) = 'u'" 20
  , Negative "n22" "type mismatch on a line with tabs" "Layout"
      "\tlet z\t=\ty * 2\n" "\tlet z\t=\ty * True\n" 13
  , Negative "n23" "type mismatch after characters outside the BMP" "Layout"
      "++ \"\20013\25991\"" "++ 'c'" 3
  , Negative "n24" "undefined name in a guard qualifier" "Expressions"
      "| let half = n `div` 2, half > 10 = half" "| let half = n `div` 2, hafl > 10 = half" 24
  , Negative "n25" "type misspelt in the annotation of a bind statement" "Statements"
      "let n: Int <- pure(41)" "let n: Itn <- pure(41)" 7
  , Negative "n26" "type misspelt in a field of a GADT constructor" "Gadts"
      "  BoolE : Bool -> Expr<Bool>" "  BoolE : Boool -> Expr<Bool>" 10
  , Negative "n27" "type misspelt in a record field of a GADT constructor" "Gadts"
      "right: Expr<b> }" "right: Exp<b> }" 7
  , Negative "n28" "promoted constructor misspelt in the result of a GADT constructor" "Gadts"
      "  VNil  : Vec<'Z, a>" "  VNil  : Vec<'Y, a>" 14
  , Negative "n29" "kind misspelt in the kind signature of a data declaration" "Gadts"
      "data Vec : Nat -> Type -> Type where {" "data Vec : Nat -> Typ -> Type where {" 18
  , Negative "n30" "kind misspelt in a standalone kind signature" "Gadts"
      "type Tagged : Type -> Type -> Type" "type Tagged : Typ -> Type -> Type" 14
  , Negative "n31" "class misspelt in the context of an existential constructor" "Gadts"
      "forall a. Show<a> => a -> Showable" "forall a. Shw<a> => a -> Showable" 10
  , Negative "n32" "class misspelt in a standalone deriving declaration" "Gadts"
      "instance deriving Show<Expr<a>>" "instance deriving Shw<Expr<a>>" 18
  , Negative "n33" "type variable misspelt in an equation of a closed family" "Families"
      "  If<'False, _, e> = e" "  If<'False, _, e> = f" 21
  , Negative "n34" "type misspelt in a type instance" "Families"
      "type instance Wrapped<Bool> = [Bool]" "type instance Wrapped<Bool> = [Boool]" 31
  , Negative "n35" "type misspelt in a constructor of a data instance" "Families"
      "= VBool(Integer, Int)" "= VBool(Integr, Int)" 8
  , Negative "n36" "type misspelt in a GADT constructor of a data instance" "Families"
      "  VInt : [Int] -> Vec<Int>" "  VInt : [Itn] -> Vec<Int>" 10
  , Negative "n37" "type variable misspelt in an associated type instance" "Families"
      "  type Item<[a]> = a" "  type Item<[a]> = b" 19
  , Negative "n38" "kind misspelt in an associated type declaration" "Families"
      "  type Item<f> : Type\n" "  type Item<f> : Typ\n" 17
  , Negative "n39" "kind misspelt in a data family declaration" "Families"
      "data family Table<k> : Type -> Type" "data family Table<k> : Type -> Typ" 31
  , Negative "n40" "type constructor misspelt in a role annotation" "Families"
      "type role Both representational phantom" "type role Bth representational phantom" 10
  , Negative "n41" "type misspelt in a kinded binder of a type family" "Families"
      "type family Count<xs: [Type]> : Nat" "type family Count<xs: [Typ]> : Nat" 23
  , Negative "n42" "type variable misspelt in a functional dependency (reported at the start of the dependency)" "Classes"
      "class Convert<a, b> | a -> b {" "class Convert<a, b> | a -> c {" 22
  , Negative "n43" "class misspelt in a default signature" "Classes"
      "default describe : Show<a> => a -> String" "default describe : Shw<a> => a -> String" 19
  , Negative "n44" "type misspelt in an instance signature" "Classes"
      "  convert : Bool -> Int " "  convert : Bool -> Itn " 20
  , Negative "n45" "class misspelt in a standalone deriving declaration with a strategy" "Classes"
      "instance deriving stock Eq<Color>" "instance deriving stock Eqq<Color>" 24
  , Negative "n46" "type misspelt in a standalone deriving declaration with the newtype strategy" "Classes"
      "instance deriving newtype Num<Age>" "instance deriving newtype Num<Agee>" 30
  , Negative "n47" "type misspelt after via in a standalone deriving declaration" "Classes"
      "instance deriving via (Sum<Int>) Monoid<Score>" "instance deriving via (Summ<Int>) Monoid<Score>" 23
  , Negative "n48" "class misspelt in the context of a standalone deriving declaration" "Classes"
      "instance deriving Eq<a> => Eq<Box<a>>" "instance deriving Eqq<a> => Eq<Box<a>>" 18
  , Negative "n49" "class misspelt in a quantified constraint" "Classes"
      "forall b. Show<b> => Show<f<b>>) => Show<Rose<f, a>>" "forall b. Shw<b> => Show<f<b>>) => Show<Rose<f, a>>" 10
  , Negative "n50" "constructor misspelt on the right of a bidirectional pattern synonym" "PatternSynonyms"
      "pattern Shown(x) = MkShowy(x)" "pattern Shown(x) = MkShowyy(x)" 19
  , Negative "n51" "undefined name in the builder of a pattern synonym" "PatternSynonyms"
      "  fn Pos(n) = abs(n)" "  fn Pos(n) = abs(m)" 18
  , Negative "n52" "type misspelt in a pattern synonym signature" "PatternSynonyms"
      "pattern Pos : Int -> Int" "pattern Pos : Itn -> Int" 14
  , Negative "n53" "undefined function in the view pattern of a pattern synonym" "PatternSynonyms"
      "pattern Small(n) <- (small -> Just(n))" "pattern Small(n) <- (smal -> Just(n))" 21
  , Negative "n54" "type misspelt in the signature of a record pattern synonym" "PatternSynonyms"
      "pattern Point : Int -> Int -> (Int, Int)" "pattern Point : Int -> Itn -> (Int, Int)" 23
  , Negative "n55" "class misspelt in the provided context of a pattern synonym signature" "PatternSynonyms"
      "pattern Shown : () => Show<a> => a -> Showy" "pattern Shown : () => Shw<a> => a -> Showy" 22
  , Negative "n56" "pattern synonym misspelt in an import list (reported at its `pattern`)" "PatternSynonyms"
      "pattern Empty, pattern (:<|)" "pattern Emtpy, pattern (:<|)" 0
  , Negative "n57" "type misspelt in a foreign import" "Foreign"
      "c_sin : CDouble -> CDouble" "c_sin : CDoubl -> CDouble" 8
  , Negative "n58" "undefined name in a foreign export" "Foreign"
      "foreign export ccall hsAdd :" "foreign export ccall hsAd :" 21
  , Negative "n59" "type misspelt in a default declaration" "Foreign"
      "default (Int, Double)" "default (Itn, Double)" 9
  , Negative "n60" "type variable misspelt in an equation with a promoted tuple" "Foreign"
      "  Fst<'(x, _)> = x" "  Fst<'(x, _)> = y" 17
  , Negative "n61" "type misspelt in a visible kind application" "Foreign"
      "Tag@(Type -> Type)<Maybe>" "Tag@(Type -> Typ)<Maybe>" 13
  , Negative "n62" "type mismatch inside an unboxed tuple" "MagicHash"
      "(# a +# b, a *# b #)" "(# a +# b, a *# True #)" 16
  , Negative "n63" "undefined name next to labels" "Labels"
      "[#a, #b, #c']" "[#a, #b, cc]" 9
  , Negative "n64" "type misspelt in an implicit-parameter constraint" "ImplicitParams"
      "where (?greeting : String) =" "where (?greeting : Strin) =" 19
  , Negative "n65" "type variable misspelt after a linear arrow" "LinearTypes"
      "(f: a %1 -> b, x: a)" "(f: a %1 -> bb, x: a)" 12
  , Negative "n66" "undefined name after a quasi-quote over two lines" "QuasiQuotes"
      "  _ -> answer\n" "  _ -> answr\n" 7
  , Negative "n67" "undefined name inside a typed quotation bracket" "TemplateHaskell"
      "$$([|| 40 + 2 ||])" "$$([|| 40 + twoo ||])" 12
  , Negative "n68" "type mismatch in the argument of a splice" "TemplateHaskell"
      "= $(power(3))(x)" "= $(power(True))(x)" 10
  , Negative "n69" "undefined name in a name quote" "TemplateHaskell"
      "$(describe('cube))" "$(describe('cub))" 11
  , Negative "n70" "undefined name after a preprocessor conditional in a block" "Cpp"
      "  putStrLn(describe((1 : Int)))" "  putStrLn(describ((1 : Int)))" 11
  , Negative "n71" "type mismatch in a branch of a preprocessor conditional in a class body" "Cpp"
      "  fn describe(_) = \"big\"" "  fn describe(_) = True" 19
  , Negative "n72" "type misspelt under a wildcard in a partial signature" "Signatures"
      "isJust : Maybe<_> -> Bool" "isJust : Mabye<_> -> Bool" 9
  , Negative "n73" "class misspelt in the context of a higher-rank parameter" "Signatures"
      "k: forall a. Show<a> => a -> String" "k: forall a. Shw<a> => a -> String" 13
  , Negative "n74" "type variable misspelt in an equality constraint" "Signatures"
      "where a ~ b, Eq<a> = x == y" "where a ~ c, Eq<a> = x == y" 10
  , Negative "n75" "type misspelt in a type application" "Signatures"
      "read@Int(\"42\")" "read@Itn(\"42\")" 5
  , Negative "n76" "type misspelt in a type application of a constructor pattern" "Signatures"
      "Just@Int(n) -> n" "Just@Itn(n) -> n" 5
  , Negative "n77" "type misspelt in the annotation of a local let" "Signatures"
      "let n: Int = 3" "let n: Itn = 3" 7
  , Negative "n78" "type misspelt in the signature of an operator of a where clause" "Operators"
      "(|+|) : Int -> Int -> Int" "(|+|) : Itn -> Int -> Int" 8
  , Negative "n79" "undefined function in a backtick section" "Operators"
      "(`div` 2)(9)" "(`dvi` 2)(9)" 1
  , Negative "n80" "undefined name after a tuple section" "Operators"
      "(1, 'c',)(True)" "(1, 'c',)(Tru)" 10
  , Negative "n81" "undefined name in an enumeration" "Operators"
      "[x, y ..  y + 2]" "[x, y ..  z + 2]" 10
  , Negative "n82" "type operator misspelt in a parameter annotation" "Operators"
      "fn f1(x: Int :+: Bool)" "fn f1(x: Int :+ Bool)" 13
  , Negative "n83" "undefined operator outside ASCII" "Operators"
      "数) ⊕ x₁" "数) ⊗ x₁" 3
  , Negative "n84" "undefined name in a guard of a multi-way if" "Control"
      "  | n < 0 -> \"neg\"" "  | m < 0 -> \"neg\"" 4
  , Negative "n85" "undefined function in a view pattern" "Control"
      "(sum -> s) | s > 10" "(summ -> s) | s > 10" 1
  , Negative "n86" "type misspelt in a pattern signature" "Control"
      "fn ps((x : Int): Int" "fn ps((x : Itn): Int" 11
  , Negative "n87" "undefined name in a recursive block" "Control"
      "take(3, xs)))" "take(3, ys)))" 8
  , Negative "n88" "undefined function in a qualified block" "Control"
      "let x <- M.ret(1)" "let x <- M.rte(1)" 9
  , Negative "n89" "undefined name after a pragma in front of an expression" "Control"
      "{-# SCC \"f_body\" #-} x + 1" "{-# SCC \"f_body\" #-} y + 1" 21
  , Negative "n90" "undefined name at the end of an applicative block" "ApplicativeDo"
      "pure(x + y + z)" "pure(x + y + w)" 13
  , Negative "n91" "constructor misspelt in front of a string pattern" "Overloaded"
      "Name(\"abc\") -> True" "Nmae(\"abc\") -> True" 0
  , Negative "n92" "undefined name in a rebound conditional" "Rebindable"
      "if (c) 1 else 2" "if (d) 1 else 2" 4
  , Negative "n93" "class misspelt in a deriving clause with a strategy" "Records"
      "deriving anyclass (Named)\n  deriving stock Generic" "deriving anyclass (Namd)\n  deriving stock Generic" 19
  , Negative "n94" "type misspelt behind a strictness mark" "Records"
      "data S = S(!Int, ~Int" "data S = S(!Itn, ~Int" 12
  , Negative "n95" "undefined name after a chain of field selections" "Records"
      "show(a.inner.n)\n" "show(b.inner.n)\n" 5
  , Negative "n96" "module misspelt in a safe import (reported at the import)" "Imports"
      "import safe qualified Data.Ord as O" "import safe qualified Data.Odr as O" 0
  , Negative "n97" "undefined name in an import list of a package import" "Imports"
      "import \"base\" Data.List (sortOn)" "import \"base\" Data.List (sortOnn)" 25
  , Negative "n98" "undefined function after strings with gaps" "Literals"
      "  print(dbls())" "  print(dbsl())" 8
  , Negative "n99" "undefined name after a signature with documented arguments" "Haddock"
      "fn f(x, _) = x" "fn f(x, _) = y" 13
  , Negative "n100" "undefined name after raw blocks in type position" "RawPositions"
      "|] = Just(x)" "|] = Just(y)" 10
  ]

-- | The mutated program and the expected @(line, column)@.  Columns count
-- code points, a tab going to the next multiple of eight plus one, as both
-- curly and GHC count them.
plant :: Negative -> Text -> Either String (Text, (Int, Int))
plant c src
  | T.count (negOld c) src /= 1 = Left ("the text to replace occurs " ++ show (T.count (negOld c) src) ++ " times")
  | otherwise =
      let (before, _) = T.breakOn (negOld c) src
          mutated = T.replace (negOld c) (negNew c) src
          upTo = T.take (T.length before + negOffset c) mutated
          line = T.count "\n" upTo + 1
          col = T.foldl' (\k ch -> if ch == '\t' then ((k - 1) `div` 8 + 1) * 8 + 1 else k + 1) 1
                         (T.takeWhileEnd (/= '\n') upTo)
      in Right (mutated, (line, col))

-- | The position of the first error GHC reports in the given file:
-- @file:L:C: error@, @file:L:C-C2: error@ or @file:(L,C)-(L2,C2): error@.
firstErrorPosition :: FilePath -> String -> Maybe (Int, Int)
firstErrorPosition file msgs = case [p | t <- tails msgs, (file ++ ":") `isPrefixOf` t, Just p <- [parse (drop (length file + 1) t)]] of
  (p : _) -> Just p
  [] -> Nothing
  where
    parse s = case s of
      ('(' : r) | (l, ',' : r') <- span isDigit r, (c, _) <- span isDigit r', ok l c -> Just (read l, read c)
      _ | (l, ':' : r) <- span isDigit s, (c, _) <- span isDigit r, ok l c -> Just (read l, read c)
      _ -> Nothing
    ok l c = not (null l) && not (null c)
