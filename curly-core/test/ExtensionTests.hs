-- |
-- The extensions that change how a file is split into tokens: every mode
-- with its extension on and off, the ways of switching one (a @LANGUAGE@
-- pragma, @-X@ in an options pragma, an extension given from outside), and
-- the output for a file that uses the C preprocessor.
module ExtensionTests (extensionTests) where

import Data.Array (elems)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Check
import Curly.Diagnostic
import Curly.Emit
import Curly.Lexer
import Curly.Parser
import Curly.Token

-- The tokens, those of the new kinds marked: @L:@ label, @I:@ implicit
-- parameter, @S:@ splice, @Q:@ quotation bracket, @QQ:@ quasi-quote, @U:@
-- unboxed bracket, @CPP:@ directive; @;A@ is an automatic semicolon.
tokens :: [Text] -> Text -> [Text]
tokens exts = map one . filter ((/= TkEOF) . tokKind) . elems . lexTokens . lexSourceWith exts
  where
    one t = case tokKind t of
      TkSemi | tokAuto t -> ";A"
      TkLabel -> "L:" <> tokText t
      TkImplicitParam -> "I:" <> tokText t
      TkSplice -> "S:" <> tokText t
      TkThOpen -> "Q:" <> tokText t
      TkThClose -> "Q:" <> tokText t
      TkQuasiQuote -> "QQ:" <> tokText t
      TkOpenUnboxed -> "U:" <> tokText t
      TkCloseUnboxed -> "U:" <> tokText t
      TkCppDirective -> "CPP:" <> tokText t
      _ -> tokText t

-- (what, extensions, source, tokens)
tokenCases :: [(String, [Text], Text, [Text])]
tokenCases =
  [ ("MagicHash: names and literals take the hash", ["MagicHash"], "f#(x#, 1#, 2##, 'c'#, \"s\"#) +# M.g#"
    , ["f#", "(", "x#", ",", "1#", ",", "2##", ",", "'c'#", ",", "\"s\"#", ")", "+#", "M.g#"])
  , ("MagicHash off: the hash is an operator", [], "x# + 1#", ["x", "#", "+", "1", "#"])
  , ("MagicHash: a keyword with a hash is a name", ["MagicHash"], "let# = if#", ["let#", "=", "if#"])
  , ("OverloadedLabels: a label is one token", ["OverloadedLabels"], "f(#a, b # #c')", ["f", "(", "L:#a", ",", "b", "#", "L:#c'", ")"])
  , ("OverloadedLabels off", [], "f(#a)", ["f", "(", "#", "a", ")"])
  , ("ImplicitParams: a parameter is one token", ["ImplicitParams"], "?x + a ? b", ["I:?x", "+", "a", "?", "b"])
  , ("ImplicitParams off", [], "?x + a ? b", ["?", "x", "+", "a", "?", "b"])
  , ("TemplateHaskell: splices and name quotes", ["TemplateHaskell"], "$x + $(y) + $$z + a $ b + 'f + ''T"
    , ["S:$", "x", "+", "S:$", "(", "y", ")", "+", "S:$$", "z", "+", "a", "$", "b", "+", "'", "f", "+", "''", "T"])
  , ("TemplateHaskell off: `$` is an operator", [], "$x + $$z", ["$", "x", "+", "$$", "z"])
  , ("TemplateHaskell: quotation brackets", ["TemplateHaskell"], "[| a |] [e| a |] [|| a ||] [d| |] [t| T |] [p| x |]"
    , ["Q:[|", "a", "Q:|]", "Q:[e|", "a", "Q:|]", "Q:[||", "a", "Q:||]", "Q:[d|", "Q:|]", "Q:[t|", "T", "Q:|]", "Q:[p|", "x", "Q:|]"])
  , ("TemplateHaskell off: brackets and bars", [], "[| a |] [e| a |]", ["[", "|", "a", "|", "]", "[", "e", "|", "a", "|", "]"])
  , ("TemplateHaskellQuotes: the same tokens (the parser wants a splice inside a quotation)", ["TemplateHaskellQuotes"], "[| a |] $x", ["Q:[|", "a", "Q:|]", "S:$", "x"])
  , ("QuasiQuotes: the quote is one token, whatever is in it", ["QuasiQuotes"], "[sql|select * /* from \"t|] [M.q|a\n b|] [x | x] [e|1|]"
    , ["QQ:[sql|select * /* from \"t|]", "QQ:[M.q|a\n b|]", "[", "x", "|", "x", "]", "QQ:[e|1|]"])
  , ("QuasiQuotes with TemplateHaskell: e, d, t and p are quotations", ["QuasiQuotes", "TemplateHaskell"], "[e|1|] [q|1|]"
    , ["Q:[e|", "1", "Q:|]", "QQ:[q|1|]"])
  , ("QuasiQuotes off", [], "[sql|a|]", ["[", "sql", "|", "a", "|", "]"])
  , ("UnboxedTuples: the brackets", ["UnboxedTuples"], "(# a, b #) (# | x #)", ["U:(#", "a", ",", "b", "U:#)", "U:(#", "|", "x", "U:#)"])
  , ("UnboxedSums switches the same brackets", ["UnboxedSums"], "(# a #)", ["U:(#", "a", "U:#)"])
  , ("UnboxedTuples off", [], "(# a #)", ["(", "#", "a", "#", ")"])
  , ("MultilineStrings: one literal", ["MultilineStrings"], "\"\"\"a \"b\"\n c\"\"\" x", ["\"\"\"a \"b\"\n c\"\"\"", "x"])
  , ("MultilineStrings off: three literals", [], "\"\"\"a \"\"\"", ["\"\"", "\"a \"", "\"\""])
  , ("CPP: a directive is one token with a semicolon on both sides", ["CPP"], "let a = 1\n#if X\nlet b = 2\n#endif\nlet c = 3\n"
    , ["let", "a", "=", "1", ";A", "CPP:#if X", ";A", "let", "b", "=", "2", ";A", "CPP:#endif", ";A", "let", "c", "=", "3"])
  , ("CPP: a directive ends a statement that the next line would continue", ["CPP"], "let a = 1\n#else\n  + 2\n"
    , ["let", "a", "=", "1", ";A", "CPP:#else", ";A", "+", "2"])
  , ("CPP: a backslash continues the directive", ["CPP"], "#define F(x) \\\n  (x + 1)\nlet a = 1\n"
    , ["CPP:#define F(x) \\\n  (x + 1)", ";A", "let", "a", "=", "1"])
  , ("CPP: only in the first column, only a directive word", ["CPP"], "let a = b\n #if\n#x\n", ["let", "a", "=", "b", "#", "if", "#", "x"])
  , ("CPP off", [], "#if X\n", ["#", "if", "X"])
  ]

-- (what, extensions from outside, source, extensions asked about, those that are on)
switchCases :: [(String, [Text], Text, [Text], [Text])]
switchCases =
  [ ("a LANGUAGE pragma", [], "{-# LANGUAGE MagicHash, QuasiQuotes #-}\nlet x = 1\n", ["MagicHash", "QuasiQuotes", "CPP"], ["MagicHash", "QuasiQuotes"])
  , ("-X in OPTIONS_GHC", [], "{-# OPTIONS_GHC -Wall -XCPP #-}\nlet x = 1\n", ["CPP"], ["CPP"])
  , ("pragmas after the module documentation", [], "/** Doc. */\n{-# LANGUAGE MagicHash #-}\nmodule M\n", ["MagicHash"], ["MagicHash"])
  , ("an extension given from outside", ["TemplateHaskell"], "let x = 1\n", ["TemplateHaskell"], ["TemplateHaskell"])
  , ("the file switches off what is given from outside", ["MagicHash"], "{-# LANGUAGE NoMagicHash #-}\nlet x = 1\n", ["MagicHash"], [])
  , ("-X NoExt from outside", ["MagicHash", "NoMagicHash"], "let x = 1\n", ["MagicHash"], [])
  , ("the later pragma wins", [], "{-# LANGUAGE NoMagicHash #-}\n{-# LANGUAGE MagicHash #-}\nlet x = 1\n", ["MagicHash"], ["MagicHash"])
  , ("not after the first declaration", [], "let x = 1\n{-# LANGUAGE MagicHash #-}\n", ["MagicHash"], [])
  , ("not after the module header", [], "module M\n{-# LANGUAGE MagicHash #-}\n", ["MagicHash"], [])
  , ("a pragma inside a conditional counts", [], "{-# LANGUAGE CPP #-}\n#if X\n{-# LANGUAGE MagicHash #-}\n#endif\nmodule M\n", ["MagicHash"], ["MagicHash"])
  ]

cppSource :: Text
cppSource = T.unlines
  [ "{-# LANGUAGE CPP #-}"
  , "module M (f, g)"
  , ""
  , "#define LIMIT 3"
  , "fn f("
  , "  x: Int,"
  , "): Int = x + LIMIT"
  , ""
  , "#if LIMIT > 2"
  , "fn g(x: Int): Int = match (x) {"
  , "#ifdef SMALL"
  , "  0 -> 1"
  , "#endif"
  , "  _ -> {"
  , "    let y = f(x)"
  , "#ifdef SMALL"
  , "    let z = y"
  , "#else"
  , "    let z = y + 1"
  , "#endif"
  , "    z"
  , "  }"
  , "}"
  , "#endif"
  ]

path :: Text
path = "M.curly"

emitted :: Positions -> Text -> Text
emitted positions src = case emitSource (defaultEmitOptions path) { eoPositions = positions } src of
  (_, Just r) -> erText r
  (diags, Nothing) -> error ("not emitted: " ++ show (map diagRule diags))

rules :: Positions -> Text -> Text -> [Text]
rules positions src out = map vRule (checkOutput (CheckOptions path positions) src out)

-- (rule, what, the text to replace, the replacement)
cppInjections :: [(Text, String, Text, Text)]
cppInjections =
  [ ("E1/header", "a LINE pragma for a header", "#line 1 \"M.curly\"\n", "{-# LINE 1 \"M.curly\" #-}\n")
  , ("E1/header", "another path in the header", "#line 1 \"M.curly\"\n", "#line 1 \"N.curly\"\n")
  , ("E1/line-path", "another path in a later directive", "#line 5 \"M.curly\"", "#line 5 \"N.curly\"")
  , ("E1/line-section", "a line directive in front of a declaration", "\n#define LIMIT 3\n", "\n#define LIMIT 3\n#line 9 \"M.curly\"\n")
  , ("E1/token-line", "a directive that moved the lines after it", "#define LIMIT 3\n", "#define LIMIT 3\n\n")
  ]

extensionTests :: TestTree
extensionTests = testGroup "extensions that change the lexing"
  [ testGroup "tokens" [testCase what (tokens exts src @?= expected) | (what, exts, src, expected) <- tokenCases]
  , testGroup "switching"
      [ testCase what ([e | e <- asked, S.member e (lexExtensions (lexSourceWith given src))] @?= on)
      | (what, given, src, asked, on) <- switchCases ]
  , testCase "the parser reports the extensions it read the file with" $
      S.member "MagicHash" (parseExtensions (parseModuleWith ["MagicHash"] "let x# = 1#\n")) @?= True
  , testCase "an extension from outside reaches the emitter and the checker" $ do
      let src = "let x# = y# +# 1#\n"
      case emitSource (defaultEmitOptions path) { eoExtensions = ["MagicHash"] } src of
        (_, Just r) -> do
          assertBool (T.unpack (erText r)) ("x# = y# +# 1#" `T.isInfixOf` erText r)
          map vRule (checkOutputWith ["MagicHash"] (CheckOptions path PositionsFull) src (erText r)) @?= []
        (diags, Nothing) -> assertFailure (show (map diagRule diags))
  , testGroup "the output for a file with preprocessor directives"
      [ testCase "the header is a line directive after the automatic pragma" $
          take 3 (T.lines (emitted PositionsFull cppSource))
            @?= ["{-# LANGUAGE LexicalNegation #-}", "#line 1 \"M.curly\"", "{-# LANGUAGE CPP #-}"]
      , testCase "every directive is on its own line, in the first column, unchanged" $
          [l | l <- T.lines (emitted PositionsFull cppSource), "#" `T.isPrefixOf` l, not ("#line" `T.isPrefixOf` l)]
            @?= [l | l <- T.lines cppSource, "#" `T.isPrefixOf` l]
      , testCase "going back to the line of a clause is a line directive, not a pragma" $ do
          let out = emitted PositionsFull cppSource
          assertBool (T.unpack out) ("\n#line 5 \"M.curly\"\n" `T.isInfixOf` out)
          assertBool (T.unpack out) (not ("{-# LINE" `T.isInfixOf` out))
      , testCase "no violation" $ rules PositionsFull cppSource (emitted PositionsFull cppSource) @?= []
      , testCase "no violation (--positions=header)" $ rules PositionsHeader cppSource (emitted PositionsHeader cppSource) @?= []
      , testCase "a block with directives is a do block, its bindings one let each" $ do
          let out = emitted PositionsFull cppSource
          assertBool (T.unpack out) ("do {" `T.isInfixOf` out && not (" in " `T.isInfixOf` out))
      , testGroup "planted violations"
          [ testCase (T.unpack rule ++ ": " ++ what) $ do
              let out = emitted PositionsFull cppSource
              assertBool ("the text to replace is not in the output:\n" ++ T.unpack out) (old `T.isInfixOf` out)
              let found = rules PositionsFull cppSource (T.replace old new out)
              assertBool ("not caught; violations: " ++ show found) (rule `elem` found)
          | (rule, what, old, new) <- cppInjections ]
      , testCase "a directive inside a bracket is refused" $
          [diagRule d | d <- fst (emitSource (defaultEmitOptions path) "{-# LANGUAGE CPP #-}\nlet x = [\n#if A\n  1,\n#endif\n  2]\n"), isError d]
            @?= ["cpp/directive-position", "cpp/directive-position"]
      ]
  ]
