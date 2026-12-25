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
  , negProgram :: String   -- ^ the name of a test program
  , negOld     :: Text     -- ^ must occur exactly once
  , negNew     :: Text
  , negOffset  :: Int      -- ^ offset of the offending token inside 'negNew'
  }

negativeCases :: [Negative]
negativeCases =
  [ Negative "n01" "type mismatch in an instance method" "Queues"
      "let def = Size(7)" "let def = Size('x')" 15
  , Negative "n02" "undefined name inside a trailing block" "Shapes"
      "putStrLn(\"total: \" ++" "putStrLine(\"total: \" ++" 0
  , Negative "n03" "type misspelt in a parameter annotation" "Shapes"
      "k: String): String =" "k: Strng): String =" 3
  , Negative "n04" "type misspelt in a return annotation" "Shapes"
      "largest(shapes: [Shape]): Maybe<Shape>" "largest(shapes: [Shape]): Mayb<Shape>" 26
  , Negative "n05" "class misspelt in a where constraint" "Shapes"
      "where MonadState<Int, m> =" "where MonadStat<Int, m> =" 6
  , Negative "n06" "missing constraint" "Queues"
      "String where Show<a> = match (Q.lookup(0, q)) {\n  Just(x) -> \"starts with \" ++ show"
      "String = match (Q.lookup(0, q)) {\n  Just(x) -> \"starts with \" ++ show" 65
  , Negative "n07" "wrong field in a record construction" "Shapes"
      "Rect { width = 2, height = 3 }" "Rect { width = 2, heigth = 3 }" 18
  , Negative "n08" "wrong field in a field access" "Shapes"
      "port = c.port + 1" "port = c.prt + 1" 7
  , Negative "n09" "wrong field in a spread update" "Shapes"
      "{ ...c, port = c.port + 1 }" "{ ...c, prt = c.port + 1 }" 8
  , Negative "n10" "type mismatch on an argument after an operator" "Statements"
      "\"b is \" ++ show(n)" "\"b is \" ++ n" 11
  , Negative "n11" "constructor misspelt in a match pattern" "Shapes"
      "Circle(r) -> pi" "Circl(r) -> pi" 0
  , Negative "n12" "wrong argument of a call" "Shapes"
      "evalStateT((do { tick; tick } : StateT<Int, IO, Unit>), 0)" "evalStateT((do { tick; tick } : StateT<Int, IO, Unit>), 'c')" 56
  , Negative "n13" "undefined name in a lambda with two parameters" "Shapes"
      "(a, b) => a + b, ((1" "(a, b) => a + bb, ((1" 14
  , Negative "n14" "type mismatch in a let of a block" "Statements"
      "let half = div(n, 2)" "let half = div(n, True)" 18
  , Negative "n15" "type variable misspelt in the middle of a head over several lines" "Layout"
      "  second: [b],\n" "  second: [bb],\n" 11
  , Negative "n16" "class misspelt in a constraint on a later line of a head" "Layout"
      "        Eq<b> =" "        Eqq<b> =" 8
  , Negative "n17" "type mismatch on a line with tabs" "Layout"
      "\tlet z\t=\ty * 2\n" "\tlet z\t=\ty * True\n" 13
  , Negative "n18" "type mismatch after characters outside the BMP" "Layout"
      "++ \"\35486\" ++" "++ 'c' ++" 3
  , Negative "n19" "undefined name in a comprehension" "Statements"
      "k != \"skip\"]" "kk != \"skip\"]" 0
  , Negative "n20" "undefined name in a guard" "Shapes"
      "| v > 5 ->" "| vv > 5 ->" 2
  , Negative "n21" "type misspelt in a constructor field" "Shapes"
      "Inner(Int, Int)" "Inner(Int, Itn)" 11
  , Negative "n22" "type misspelt in a GADT constructor" "Shapes"
      "BoolE(Bool): Expr<Bool>" "BoolE(Boool): Expr<Bool>" 6
  , Negative "n23" "type misspelt in a class method" "Shapes"
      "fn get(x: f, k: Key<f>): Maybe<Key<f>>" "fn get(x: f, k: Kye<f>): Maybe<Key<f>>" 16
  , Negative "n24" "class misspelt in a deriving clause" "Shapes"
      "deriving Show deriving (Semigroup, Monoid)" "deriving Show deriving (Semigroup, Monod)" 35
  , Negative "n25" "name that an import does not have" "Queues"
      "toList, (!=.) }" "toLst, (!=.) }" 0
  , Negative "n26" "name that the module of an alias does not export" "Queues"
      "Q.lookup(0, q)" "Q.rebalance(q)" 0
  , Negative "n27" "constructor of an opaque type" "Queues"
      "(Q.empty : Queue<Int>)" "(Q.Queue([], []) : Queue<Int>)" 1
  , Negative "n28" "undefined name inside a quotation: the position of the splice" "Templates"
      "([| p.px + p.py |])" "([| p.px + q.py |])" 0
  , Negative "n29" "undefined name inside a splice" "Templates"
      "$(power(3, [| x |]))" "$(powr(3, [| x |]))" 2
  , Negative "n30" "a literal that is not a Text" "Texts"
      "key = \"b\"" "key = 'b'" 6
  , Negative "n31" "undefined name in a condition pattern" "Shapes"
      "if (let Just(x) = m, x > k)" "if (let Just(x) = m, y > k)" 21
  , Negative "n32" "undefined name in a spread pattern's branch" "Statements"
      "print(sum(xs))" "print(sum(ys))" 10
  , Negative "n33" "type misspelt in a type argument" "Classes"
      "toL(fromL<Stack>([4, 5]))" "toL(fromL<Stak>([4, 5]))" 10
  , Negative "n34" "type mismatch at a type argument" "Classes"
      "toL(fromL<Stack>([4, 5]))" "toL(fromL<Bool>([4, 5]))" 10
  , Negative "n35" "method misspelt in a minimal attribute" "Classes"
      "@minimal(empty, insert, toL)" "@minimal(empty, insrt, toL)" 16
  , Negative "n36" "value of another type assigned to a variable in a loop" "Variables"
      "    i = i - 1\n" "    i = show(i)\n" 8
  , Negative "n37" "variable of another type in a condition inside its loop" "Variables"
      "if (i <= 0) { break }" "if (i) { break }" 4
  , Negative "n38" "variable used with another type after its loop" "Variables"
      "putStrLn(\"lift off\")" "putStrLn(i)" 9
  , Negative "n39" "value of another type assigned in the inner of two loops" "Variables"
      "found = [(i, j), ...found]" "found = (i, j)" 8
  , Negative "n40" "name that is not defined in an export list" "Branches"
      "  apply, clamp,\n" "  apply, clmp,\n" 9
  , Negative "n41" "type that is not defined in an export list" "Branches"
      "  Op(..),\n" "  Opp(..),\n" 2
  , Negative "n42" "value of another type in a `yield`" "Yield"
      "      yield x * 100\n" "      yield show(x)\n" 12
  , Negative "n43" "undefined name in a `yield`" "Yield"
      "yield map(toUpper, w)" "yield map(toUpper, ww)" 19
  , Negative "n44" "values that are not what the list of the loop holds: the position of the loop" "Yield"
      "  Line(n) -> (for (let i <- [0 .. n - 1]) { yield (i, 0) })" "  Line(n) -> (for (let i <- [0 .. n - 1]) { yield i })" 14
  , Negative "n45" "the list of a loop as an argument of another type" "Yield"
      "let s = sum(for (let x <- xs) {" "let s = not(for (let x <- xs) {" 12
  , Negative "n46" "a string in a show insertion: the position of the `#`" "Shows"
      "\"${name} is #{age}; next" "\"#{name} is #{age}; next" 1
  , Negative "n47" "a character in a show insertion" "Shows"
      "${[c]} ${show(c)}" "#{c} ${show(c)}" 0
  , Negative "n48" "a value that cannot be shown in a show insertion" "Shows"
      "#{length(xs)} numbers" "#{length} numbers" 0
  , Negative "n49" "a Text in a show insertion" "ShowsText"
      "\"${e.key}=#{e.value}\"" "\"#{e.key}=#{e.value}\"" 1
  , Negative "n50" "a number in a string insertion next to a show insertion" "Shows"
      "sum #{sum(xs)}, largest" "sum ${sum(xs)}, largest" 10
  , Negative "n51" "a `catch` clause for a type that is no exception: the position of the `catch`" "Tries"
      "} catch (e: Other) {\n      say(\"leaving at" "} catch (e: Int) {\n      say(\"leaving at" 2
  , Negative "n52" "undefined name in the block of a `try`" "Tries"
      "say(\"end of the block\")" "sy(\"end of the block\")" 0
  , Negative "n53" "undefined name in a `catch` clause" "Tries"
      "say(\"caught Boom #{k}\")" "say(\"caught Boom #{kk}\")" 19
  , Negative "n54" "undefined name in a `finally` block" "Tries"
      "    say(\"finally\")\n  }\n  say(\"after\")" "    say(finaly)\n  }\n  say(\"after\")" 8
  , Negative "n55" "a constructor with one field too many in the pattern of a clause" "Tries"
      "} catch (Boom(k)) {\n      caught" "} catch (Boom(k, j)) {\n      caught" 9
  , Negative "n56" "a clause whose value is of another type than that of the `try`" "Tries"
      "    pure(\"the clause for Other\")" "    say(\"the clause for Other\")" 4
  , Negative "n57" "a block whose value is of another type than that of the `try`" "Tries"
      "      _ -> pure(\"no exception\")" "      _ -> pure(n)" 16
  , Negative "n58" "a loop as the last statement of a function that gives a value: the `}` of the loop" "Leaves"
      "fn each(xs: [Int]): IO<Unit> {\n  for (let x <- xs) {\n    if (x > 2) { break }\n    putStrLn(\"  turn \" ++ show(x))\n  }"
      "fn each(xs: [Int]): IO<Int> {\n  for (let x <- xs) {\n    putStrLn(\"  turn \" ++ show(x))\n  }" 89
  , Negative "n59" "the same with a `break` in the loop: the `break`" "Leaves"
      "IO<Unit> {\n  for (let x <- xs) {\n    if (x > 2) { break }" "IO<Int> {\n  for (let x <- xs) {\n    if (x > 2) { break }" 49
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
