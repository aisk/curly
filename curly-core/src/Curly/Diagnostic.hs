-- |
-- Module      : Curly.Diagnostic
-- Description : Diagnostics of the lexer and the parser, and their rendering
--
-- Every diagnostic carries a
-- span in the @.curly@ file, a severity, a stable rule identifier (for tests,
-- for @// curly-ignore@ and for editors) and a message.  Rendering follows
-- GHC's @file:line:col: error:@ shape so that existing output parsers of
-- editors and build tools keep working, and adds a source excerpt.
--
-- The catalogue of rule identifiers lives next to the code that reports them
-- ("Curly.Lexer": @lex/...@ and @cpp/...@; "Curly.Parser": @syntax/...@).
module Curly.Diagnostic
  ( Severity (..)
  , Diagnostic (..)
  , mkError
  , mkWarning
  , mkInfo
  , isError
  , sortDiagnostics
  , renderDiagnostic
  , renderDiagnostics
  ) where

import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Position

-- | 'SevInfo' is for the lint rules that are heuristics with a real chance
-- of being wrong: a remark, printed as @info@.
data Severity = SevError | SevWarning | SevInfo
  deriving (Eq, Ord, Show)

data Diagnostic = Diagnostic
  { diagSeverity :: !Severity
  , diagRule     :: !Text   -- ^ stable identifier, e.g. @syntax/juxtaposition@
  , diagSpan     :: !Span
  , diagMessage  :: !Text
  } deriving (Eq, Show)

mkError :: Text -> Span -> Text -> Diagnostic
mkError = Diagnostic SevError

mkWarning :: Text -> Span -> Text -> Diagnostic
mkWarning = Diagnostic SevWarning

mkInfo :: Text -> Span -> Text -> Diagnostic
mkInfo = Diagnostic SevInfo

isError :: Diagnostic -> Bool
isError d = diagSeverity d == SevError

-- | Order by position (stable for equal positions).
sortDiagnostics :: [Diagnostic] -> [Diagnostic]
sortDiagnostics = sortOn (\d -> posOffset (spanStart (diagSpan d)))

-- | Render one diagnostic:
--
-- > src/Foo.curly:12:5: error: [syntax/juxtaposition]
-- >     message
-- >    |
-- > 12 | foo bar
-- >    |     ^^^
renderDiagnostic :: FilePath -> Text -> Diagnostic -> Text
renderDiagnostic file src d = T.unlines (header : body ++ excerpt)
  where
    Span s e = diagSpan d
    sev = case diagSeverity d of
      SevError   -> "error"
      SevWarning -> "warning"
      SevInfo    -> "info"
    header = T.concat
      [ T.pack file, ":", tshow (posLine s), ":", tshow (posCol s), ": ", sev
      , ": [", diagRule d, "]" ]
    body = map ("    " <>) (T.lines (diagMessage d))
    srcLines = T.splitOn "\n" src
    excerpt = case drop (posLine s - 1) srcLines of
      (l : _) | posLine s >= 1 ->
        let lno = tshow (posLine s)
            pad = T.replicate (T.length lno) " "
            shown = expandTabs (T.dropWhileEnd (== '\r') l)
            endCol | posLine e == posLine s = posCol e
                   | otherwise = T.length shown + 1
            width = max 1 (endCol - posCol s)
        in [ pad <> " |"
           , lno <> " | " <> shown
           , pad <> " | " <> T.replicate (posCol s - 1) " " <> T.replicate width "^" ]
      _ -> []

-- | Render all diagnostics, in position order.
renderDiagnostics :: FilePath -> Text -> [Diagnostic] -> Text
renderDiagnostics file src = T.concat . map (renderDiagnostic file src) . sortDiagnostics

-- Expand tabs with the same stops the column computation uses, so that the
-- caret line stays aligned with the excerpt.
expandTabs :: Text -> Text
expandTabs = T.pack . go 1 . T.unpack
  where
    go :: Int -> String -> String
    go _ [] = []
    go col ('\t' : r) =
      let next = ((col - 1) `div` 8 + 1) * 8 + 1
      in replicate (next - col) ' ' ++ go next r
    go col (c : r) = c : go (col + 1) r

tshow :: Int -> Text
tshow = T.pack . show
