-- |
-- Module      : Curly.Emit
-- Description : curly to Haskell source text
--
-- The emitter rewrites the source in place: the output has the tokens of the
-- source on the lines and columns they have in the @.curly@ file, with the
-- curly-specific syntax replaced by its Haskell counterpart, every layout
-- block written with explicit braces and semicolons, and @LINE@ \/ @COLUMN@
-- pragmas wherever the output could not stay aligned.  GHC therefore reports
-- positions in the @.curly@ file.
--
-- It works in two steps, see "Curly.Emit.Piece": the tree walk
-- ("Curly.Emit.Tree") and the layout pass ("Curly.Emit.Layout").
-- "Curly.Check" verifies the invariants E1–E11 on the result independently.
--
-- A file with syntax errors is not emitted.
--
-- Rule identifiers reported here:
--
-- [@emit/line-path@]         the path for the @LINE@ pragma contains a @"@ or a line break (E1)
-- [@emit/escaped-keyword@]   an escaped name that is a reserved word of Haskell too (@mdo@ and @rec@
--                            are reserved only in a file with @RecursiveDo@ on)
-- [@raw/dedent@]             a line of a raw declaration block starts left of the base column
-- [@raw/code-after-block@]   code follows, on the same line, a raw block that leaves a layout block open
-- [@internal/token-coverage@] a bug in the emitter: a token was skipped or handled twice
module Curly.Emit
  ( EmitOptions (..)
  , defaultEmitOptions
  , Positions (..)
  , EmitResult (..)
  , LayoutStats (..)
  , emitModule
  , emitSource
  ) where

import Data.Char (isSpace)
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Diagnostic
import Curly.Emit.Extensions
import Curly.Emit.Layout
import Curly.Emit.Monad
import Curly.Emit.Tree
import Curly.Cst
import Curly.Parser
import Curly.Position
import Curly.Pragma (extensionSwitches, switchedOn)
import Curly.Token

data EmitOptions = EmitOptions
  { eoLinePath     :: !Text
    -- ^ The path written into the @LINE@ pragmas, used verbatim (E1):
    -- relative to the package root for generated directories, exactly
    -- GHC's first argument for the preprocessor entry point.
  , eoPositions    :: !Positions
  , eoPreprocessor :: !Bool
    -- ^ The input is a @-pgmF@ source: the options that made GHC call the
    -- preprocessor are removed from its @OPTIONS_GHC@ pragmas.
  , eoExtensions   :: [Text]
    -- ^ Extensions that are on from outside the file (@-X@ on the command
    -- line), written as in a @LANGUAGE@ pragma.  They select the lexical
    -- modes of the lexer; the file header is applied after them.
  } deriving (Eq, Show)

defaultEmitOptions :: Text -> EmitOptions
defaultEmitOptions path = EmitOptions path PositionsFull False []

data EmitResult = EmitResult
  { erText       :: !Text
  , erExtensions :: [Text]        -- ^ the extensions of the automatic @LANGUAGE@ pragma
  , erStats      :: !LayoutStats
  } deriving (Eq, Show)

-- | Parse and emit.  The diagnostics are those of the lexer and the parser
-- followed by those of the emitter; there is a result only if none of them
-- is an error.
emitSource :: EmitOptions -> Text -> ([Diagnostic], Maybe EmitResult)
emitSource opts src =
  let parsed = parseModuleWith (eoExtensions opts) src
      diags = parseDiagnostics parsed
  in if any isError diags
       then (diags, Nothing)
       else case emitModule opts parsed of
         Left more -> (diags ++ more, Nothing)
         Right r -> (diags, Just r)

-- | Emit a file that parsed without errors.
emitModule :: EmitOptions -> ParseResult -> Either [Diagnostic] EmitResult
emitModule opts parsed
  | T.any (\c -> c == '"' || c == '\n' || c == '\r') (eoLinePath opts) =
      Left [mkError "emit/line-path" (pointSpan startPos)
              "the source file path contains `\"` or a line break; the file name of a `LINE` pragma has no escape mechanism, so such a file cannot be translated"]
  | any isError diags = Left diags
  | otherwise = Right (EmitResult text exts stats)
  where
    root = parseTree parsed
    exts = autoExtensions root
    filePragma t
      | eoPreprocessor opts = Just (withoutPreprocessorOptions t)
      | otherwise = Nothing
    -- The extension switches of the generated file in the order GHC reads
    -- them: the automatic pragma, then the header pragmas as they are
    -- written to the output.
    headerPragmas = [t | n <- childNodes root, nodeKind n == KFilePragma, t <- childTokens n]
    switches = [(e, True) | e <- exts]
               ++ concatMap (\t -> extensionSwitches (fromMaybe (tokText t) (filePragma t))) headerPragmas
    env = EmitEnv (parseTokenArray parsed) (switchedOn "RecursiveDo" switches) cpp emitExpr
    (pieces, diags) = runE env (emitModuleTree filePragma root)
    cpp = S.member "CPP" (parseExtensions parsed)
    (text, stats) = layoutPieces (LayoutOptions (eoLinePath opts) (eoPositions opts) exts cpp) pieces

-- The text of a file header pragma without the options that select the
-- preprocessor (@-F@, @-pgmF cmd@, @-optF arg@); empty if nothing is left.
withoutPreprocessorOptions :: Token -> Text
withoutPreprocessorOptions t
  | pragmaName t `notElem` ["OPTIONS_GHC", "OPTIONS"] = tokText t
  | kept == ws = tokText t
  | null kept = ""
  | otherwise = "{-# " <> T.unwords (name : kept) <> " #-}"
  where
    body = T.dropEnd 3 (T.drop 3 (tokText t))
    (name, rest) = T.break isSpace (T.stripStart body)
    ws = T.words rest
    kept = strip ws
    strip xs = case xs of
      ("-F" : more) -> strip more
      (o : _ : more) | o `elem` ["-pgmF", "-optF"] -> strip more
      (o : more) | "-pgmF" `T.isPrefixOf` o || "-optF" `T.isPrefixOf` o -> strip more
                 | otherwise -> o : strip more
      [] -> []
