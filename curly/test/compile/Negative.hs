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
