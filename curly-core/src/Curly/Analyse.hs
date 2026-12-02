-- |
-- Module      : Curly.Analyse
-- Description : Everything curly has to say about one source text
--
-- The diagnostics of a file come from three places: the lexer and the
-- parser, the lint, and the emitter, which finds a few errors only while it
-- translates (@emit/...@, @raw/...@).  The emitter runs only on a file the
-- first two have no error for.  @curly check@, @curly build@, the
-- preprocessor and the language server all report the same set; this module
-- is the one place that puts it together.
module Curly.Analyse
  ( Analysis (..)
  , analyseSource
  , checkEmitOptions
  ) where

import Data.Text (Text)

import Curly.Diagnostic
import Curly.Emit
import Curly.Lint
import Curly.Parser

data Analysis = Analysis
  { anParsed      :: ParseResult
  , anDiagnostics :: [Diagnostic]
    -- ^ those of the parser, of the lint and of the emitter, in that order
    -- (not sorted by position)
  , anEmitted     :: Maybe EmitResult
    -- ^ the translation; 'Nothing' if any of the diagnostics is an error
  }

-- | Parse, lint and, if that leaves no error, translate.
analyseSource :: LintConfig -> EmitOptions -> Text -> Analysis
analyseSource lint opts src =
  let parsed = parseModuleWith (eoExtensions opts) src
      diags = parseDiagnostics parsed ++ lintModule lint parsed
      (more, result)
        | any isError diags = ([], Nothing)
        | otherwise = case emitModule opts parsed of
            Left ds -> (ds, Nothing)
            Right r -> ([], Just r)
  in Analysis parsed (diags ++ more) result

-- | The options to translate with when only the diagnostics are wanted and
-- nothing is written.  The path is a placeholder: whether the real path can
-- be written into a @LINE@ pragma (@emit/line-path@) depends on how the
-- build names the file, and is for the build to report.
checkEmitOptions :: EmitOptions
checkEmitOptions = defaultEmitOptions "Source.curly"
