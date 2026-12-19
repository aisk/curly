-- |
-- Module      : Curly.Emit
-- Description : curly to Haskell source text
--
-- The output is ordinary Haskell with explicit braces and semicolons.  Its
-- parts may stand in another order than in the source; @LINE@ and @COLUMN@
-- pragmas tell GHC where each of them comes from, so it reports positions in
-- the @.curly@ file.
--
-- It works in two steps, see "Curly.Emit.Piece": the tree walk
-- ("Curly.Emit.Tree") and the layout pass ("Curly.Emit.Layout").
-- "Curly.Check" verifies some properties of the result independently.
--
-- A file with syntax errors is not emitted.
--
-- Rule identifiers reported here:
--
-- [@emit/line-path@]         the path for the @LINE@ pragma contains a @"@ or a line break (E1)
-- [@emit/escaped-keyword@]   an escaped name that is a reserved word of Haskell too
-- [@internal/token-coverage@] a bug in the emitter: a token was skipped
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
import qualified Data.IntMap.Strict as IM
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
  , eoOverloadedStrings :: !Bool
    -- ^ String literals can have any type of class @IsString@ (the
    -- project's @overloaded-strings@ in curly.toml).
  } deriving (Eq, Show)

defaultEmitOptions :: Text -> EmitOptions
defaultEmitOptions path = EmitOptions path PositionsFull False False

data EmitResult = EmitResult
  { erText       :: !Text
  , erStats      :: !LayoutStats
  } deriving (Eq, Show)

-- | Parse and emit.  The diagnostics are those of the lexer and the parser
-- followed by those of the emitter; there is a result only if none of them
-- is an error.
emitSource :: EmitOptions -> Text -> ([Diagnostic], Maybe EmitResult)
emitSource opts src =
  let parsed = parseModule src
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
  | otherwise = Right (EmitResult text stats)
  where
    root = parseTree parsed
    filePragma t
      | eoPreprocessor opts = Just (withoutPreprocessorOptions t)
      | otherwise = Nothing
    exportsAll = or [ any ((== "export") . tokText) (childTokens h) | h <- childNodes root, nodeKind h == KModuleHeader ]
    env = EmitEnv { envTokens = parseTokenArray parsed, envExpr = emitExpr, envTyVars = S.empty, envSections = exportsAll
                  , envBreak = Nothing, envContinue = Nothing, envAcc = Nothing, envJumpAt = Nothing, envRegion = 0, envProtected = False, envMarks = IM.empty, envDepth = 1, envGuards = 0, envHelpers = S.empty
                  , envColumns = eoPositions opts == PositionsFull }
    run e = runE e (emitModuleTree (eoOverloadedStrings opts) filePragma root)
    (pieces, diags) = case run env of
      (ps, ds, helpers)
        | S.null helpers -> (ps, ds)
        -- the head of the module depends on the helper functions below it
        | otherwise -> let (ps', ds', _) = run env { envHelpers = helpers, envSections = False } in (ps', ds')
    header = "{-# LANGUAGE " <> T.intercalate ", " (fileExtensions (eoOverloadedStrings opts) root) <> " #-}{-# OPTIONS_GHC " <> fileOptions root <> " #-}"
    (text, stats) = layoutPieces (LayoutOptions (eoLinePath opts) (eoPositions opts) header) pieces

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
