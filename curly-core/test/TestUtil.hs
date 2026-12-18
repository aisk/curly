-- | Helpers shared by the test modules.
module TestUtil
  ( lexTokens'
  , showTokens
  , showMarks
  , parseRules
  , parseErrors
  , diagAt
  , lexRules
  , assertLossless
  , losslessProblem
  ) where

import Data.Array (elems)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty.HUnit

import Curly.Cst
import Curly.Diagnostic
import Curly.Lexer
import Curly.Parser
import Curly.Position
import Curly.Token

lexTokens' :: Text -> [Token]
lexTokens' = filter ((/= TkEOF) . tokKind) . elems . lexTokens . lexSource

-- | Tokens in a compact notation: @;A@ automatic
-- semicolon, @\<T@ TIGHT_LT (@\<T!@ mismatched), @>T@ CLOSE_ANGLE, @...S@
-- spread, @?M@ the mark that takes the result of an action, sensitive symbols with their occurrence class (@-{p}@ prefix,
-- @-{t}@ tight, @-{l}@ loose), @.R@ the dot that ends a forall binder list.
showTokens :: Text -> Text
showTokens = T.unwords . map one . lexTokens'
  where
    one t = case tokKind t of
      TkSemi | tokAuto t -> ";A"
      TkTightLt -> if tokMismatched t then "<T!" else "<T"
      TkCloseAngle -> ">T"
      TkSpread -> "...S"
      TkBindMark -> "?M"
      TkReservedOp | tokText t == "." -> ".R"
      _ -> tokText t <> case tokOcc t of
        OccNone -> ""
        OccPrefix -> "{p}"
        OccTight -> "{t}"
        OccLoose -> "{l}"

-- | Like 'showTokens' but showing the marks of opening parentheses
-- (@(LAM@, @(COND@, combined with @+@) instead of occurrence classes.
showMarks :: Text -> Text
showMarks = T.unwords . map one . lexTokens'
  where
    one t
      | tokKind t == TkOpenParen =
          let ms = [m | (m, on) <- [("LAM", tokLam t), ("COND", tokCond t)], on]
          in "(" <> T.intercalate "+" ms
      | tokAuto t = ";A"
      | otherwise = tokText t

lexRules :: Text -> [Text]
lexRules = map diagRule . lexDiagnostics . lexSource

-- | Rule identifiers of all diagnostics of a parse, in source order.
parseRules :: Text -> [Text]
parseRules = map diagRule . parseDiagnostics . parseModule

parseErrors :: Text -> [Diagnostic]
parseErrors = filter isError . parseDiagnostics . parseModule

-- | @(rule, line, column)@ of every diagnostic.
diagAt :: Text -> [(Text, Int, Int)]
diagAt src =
  [ (diagRule d, posLine p, posCol p)
  | d <- parseDiagnostics (parseModule src), let p = spanStart (diagSpan d) ]

-- | 'Nothing' if both the token stream and the tree reproduce the source.
losslessProblem :: Text -> Maybe String
losslessProblem src
  | tokensSource toks /= src = Just "concatenating the tokens does not give back the source"
  | nodeSource (parseTree result) /= src = Just "concatenating the leaves of the tree does not give back the source"
  | otherwise = Nothing
  where
    toks = elems (lexTokens (lexSource src))
    result = parseModule src

assertLossless :: Text -> Assertion
assertLossless src = case losslessProblem src of
  Nothing -> pure ()
  Just why -> assertFailure (why ++ ": " ++ show src)
