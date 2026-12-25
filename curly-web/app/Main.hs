{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : Main
-- Description : curly for JavaScript
--
-- Exports one synchronous function, @translate(source, overloadedStrings)@.
-- It returns JSON:
--
-- > { "haskell": string | null
-- > , "diagnostics": [{ "severity", "rule", "message", "line", "col", "from", "to" }]
-- > , "tokens": [from, to, class, from, to, class, ...]
-- > , "haskellTokens": the same for the Haskell text }
--
-- Offsets count code points; the page converts them.
module Main (main) where

import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Wasm.Prim (JSString (..), fromJSString, toJSString)

import Curly.Analyse
import Curly.Cst
import Curly.Diagnostic
import Curly.Emit
import Curly.HsLex
import Curly.Json
import Curly.Lint
import Curly.Parser
import Curly.Position
import Curly.ToHs.Pretty
import Curly.Token

foreign export javascript "translate sync"
  translate :: JSString -> Bool -> IO JSString

main :: IO ()
main = pure ()

translate :: JSString -> Bool -> IO JSString
translate js overloaded = pure (toJSString (T.unpack (TE.decodeUtf8 (encode result))))
  where
    opts = (defaultEmitOptions "Main.curly") { eoPositions = PositionsHeader, eoOverloadedStrings = overloaded }
    analysis = analyseSource defaultLintConfig opts (T.pack (fromJSString js))
    haskell = readable . erText <$> anEmitted analysis
    result = JObject
      [ ("haskell", maybe JNull JString haskell)
      , ("diagnostics", JArray (map diagnostic (sortDiagnostics (anDiagnostics analysis))))
      , ("tokens", JArray (concatMap mark (sortOn (\(s, _) -> posOffset (spanStart s)) (marks Nothing (parseTree (anParsed analysis))))))
      , ("haskellTokens", JArray (maybe [] haskellMarks haskell))
      ]
    mark (s, c) = [int (posOffset (spanStart s)), int (posOffset (spanEnd s)), JString c]

-- | What @curly-tools to-hs --pretty@ prints, without the comparison by
-- GHC's parser; test/compare.mjs checks that the two agree.
readable :: Text -> Text
readable hs = fromMaybe (faithful o hs) (prettyLayout o hs)
  where o = readerLexOptions hs

diagnostic :: Diagnostic -> Value
diagnostic d = JObject
  [ ("severity", JString (case diagSeverity d of
      SevError -> "error"
      SevWarning -> "warning"
      SevInfo -> "info"))
  , ("rule", JString (diagRule d))
  , ("message", JString (diagMessage d))
  , ("line", int (posLine s))
  , ("col", int (posCol s))
  , ("from", int (posOffset s))
  , ("to", int (posOffset e))
  ]
  where Span s e = diagSpan d

int :: Int -> Value
int = JInt . toInteger

-- ---------------------------------------------------------------------------
-- Highlighting

-- | The pieces of the source that get a colour.  The first argument is the
-- kind of the node above.
marks :: Maybe NodeKind -> Node -> [(Span, Text)]
marks above n = concatMap child (nodeChildren n)
  where
    child (CNode c) = marks (Just (nodeKind n)) c
    child (CTok t) =
      concatMap trivia (tokLeading t)
        ++ [(tokSpan t, c) | Just c <- [classOf above (nodeKind n) t], spanLength (tokSpan t) > 0]
        ++ concatMap trivia (tokTrailing t)
    trivia t = [(triviaSpan t, "comment") | triviaKind t `elem` [TrLineComment, TrBlockComment, TrDocLine]]

classOf :: Maybe NodeKind -> NodeKind -> Token -> Maybe Text
classOf above kind t = case tokKind t of
  TkKeyword -> Just "keyword"
  TkVarId
    | kind == KAttribute || kind == KName && above == Just KAttribute -> Just "meta"
    -- names have nodes of their own, so this is a word of the syntax
    | kind `notElem` [KName, KEVar, KPVar, KTVar, KTCon, KError] -> Just "keyword"
    | kind == KEVar, tokText t `elem` ["break", "continue"] -> Just "keyword"
    | kind == KName, above == Just KDFn -> Just "function"
  TkConId -> Just "type"
  TkQConId -> Just "type"
  TkInteger -> Just "number"
  TkFloat -> Just "number"
  k | k `elem` [TkChar, TkString, TkStrOpen, TkStrMid, TkStrClose, TkQuasiQuote] -> Just "string"
    | k == TkPragma -> Just "meta"
    | k `elem` [TkVarSym, TkConSym, TkQVarSym, TkQConSym, TkReservedOp, TkBindMark, TkSpread] -> Just "operator"
  _ -> Nothing

-- | The same classes for the translation, which has no tree here: only its
-- tokens.
haskellMarks :: Text -> [Value]
haskellMarks hs = concat [ [int (hsOffset t), int (hsEndOffset t), JString c] | t <- tokens, Just c <- [hsClass t] ]
  where
    tokens = hsLex (readerLexOptions hs) hs
    importLines = [hsPhysLine t | t <- tokens, hsFirstOnLine t, hsText t == "import"]
    hsClass t = case hsKind t of
      HsKeyword -> Just "keyword"
      HsVarId
        | hsText t == "forall" -> Just "keyword"
        | hsText t `elem` ["qualified", "as", "hiding"], hsPhysLine t `elem` importLines -> Just "keyword"
      HsConId -> Just "type"
      HsInteger -> Just "number"
      HsFloat -> Just "number"
      k | k `elem` [HsChar, HsString, HsQuasiQuote] -> Just "string"
        | k == HsPragma -> Just "meta"
        | hsIsComment t -> Just "comment"
        | k `elem` [HsVarSym, HsConSym, HsReservedOp] -> Just "operator"
      _ -> Nothing
