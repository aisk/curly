-- |
-- Lexer tests: small inputs, each labelled with the rule it is about
-- (docs/language.md).  The expected token strings use the
-- notation of 'TestUtil.showTokens'.
module LexerTests (lexerTests) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Position
import Curly.Token
import TestUtil

-- (label, source, expected rendering)
tokenCases :: [(String, Text, Text)]
tokenCases =
  [ ("type arguments: >> is two closers", "x : Map<k, Maybe<v>>", "x : Map <T k , Maybe <T v >T >T")
  , ("type arguments: >= after a list", "x : Ord<k>= e", "x : Ord <T k >T = e")
  , ("type arguments: >// is closer + comment", "x : Map<k, v>// c", "x : Map <T k , v >T")
  , ("type arguments: <*> glues", "x : Proxy<*>", "x : Proxy <*>")
  , ("type arguments: spaced < is an operator", "a < b", "a < b")
  , ("type arguments: < after whitespace is an operator", "a <b", "a < b")
  , ("type arguments: literal on the left", "0<n", "0 <T! n")
  , ("type arguments: <= is not TIGHT_LT", "a<=b", "a <= b")
  , ("type arguments: TIGHT_LT after ) ] and CLOSE_ANGLE", "x : (f)<a> -> [b]<c> -> T<a><b>", "x : ( f ) <T a >T -> [ b ] <T c >T -> T <T a >T <T b >T")
  , ("type arguments: TIGHT_LT after a backtick name", "x : `type`<a>", "x : `type` <T a >T")
  , ("type arguments: no TIGHT_LT after a keyword", "if<a", "if < a")
  , ("lambda: => glues with following symbols", "x=>-x", "x =>- x")
  , ("spread: spread cut from ...?", "{ ...?cfg, port = 80 }", "{ ...S ?{p} cfg , port = 80 }")
  , ("spread: spread cut from ...-", "{ ...-v, x = 0 }", "{ ...S -{p} v , x = 0 }")
  , ("spread: spread cut from ...$", "{ ...$(e), a = 1 }", "{ ...S ${p} ( e ) , a = 1 }")
  , ("spread: ... elsewhere is an operator", "a ... b", "a ... b")
  , ("dot: qualified names", "M.foo(M.Con, f . g, e.x)", "M.foo ( M.Con , f .{l} g , e .{t} x )")
  , ("dot: qualified operator and M.do", "a M.Sub.+ b; M.do { x }", "a M.Sub.+ b ; M.do { x }")
  , ("operators: : and :: and constructor operators", "x : a :: b :| c :+: d", "x : a :: b :| c :+: d")
  , ("operators: backtick operator and escaped name", "a `div` b; let `type` = 1", "a `div` b ; let `type` = 1")
  , ("operators: negation classes", "-x; a + -b; a - b; a-b; a - -b; -(-x)", "-{p} x ; a + -{p} b ; a -{l} b ; a -{t} b ; a -{l} -{p} b ; -{p} ( -{p} x )")
  , ("operators: a -b is a prefix minus (the parser rejects it)", "a -b", "a -{p} b")
  , ("comments: <//> is an operator", "a <//> b", "a <//> b")
  , ("comments: /**/ empty comment", "a /**/ b", "a b")
  , ("comments: line comments of any length", "a // c\nb //// d\nc /// doc\nd //^ after", "a ;A b ;A c ;A d")
  , ("comments: nested block comment", "a /* x /* y */ z */ b", "a b")
  , ("comments: no comments inside strings", "f(\"// not\", \"/* not */\")", "f ( \"// not\" , \"/* not */\" )")
  , ("comments: {-1} is a block with a negation", "{-1}", "{ -{p} 1 }")
  , ("identifiers: identifiers", "x' foldl' _x Con' M.N.x a_b", "x' foldl' _x Con' M.N.x a_b")
  , ("identifiers: context keywords are identifiers", "as qualified hiding family role via stock cases", "as qualified hiding family role via stock cases")
  , ("literals: numeric literals", "1 0xFF 0o17 0b101 1_000 1.5 1e10 2.5e-3 0x1.8p3", "1 0xFF 0o17 0b101 1_000 1.5 1e10 2.5e-3 0x1.8p3")
  , ("literals: strings with escapes and gaps", "\"a\\\"b\" \"x\\&y\" \"a\\  \\b\"", "\"a\\\"b\" \"x\\&y\" \"a\\  \\b\"")
  , ("literals: char literal vs tick", "f('a', 'x, ''T)", "f ( 'a' , ' x , '' T )")
  , ("literals: escaped char literals", "'\\n' '\\'' '\\x41' '\\\\'", "'\\n' '\\'' '\\x41' '\\\\'")
  , ("literals: promoted constructor tick", "x : 'Just<a>", "x : ' Just <T a >T")
  , ("special tokens: pragma is one token", "{-# INLINE f #-}\nlet x = 1", "{-# INLINE f #-} ;A let x = 1")
  , ("special tokens: raw block is one token", "let x = [hs| a |] b |]", "let x = [hs| a |] b | ]")
  , ("special tokens: raw block with a tag", "[hs:END| a |] b |END]", "[hs:END| a |] b |END]")
  , ("special tokens: [hs | is a list comprehension", "[hs | let hs <- handles]", "[ hs | let hs <- handles ]")
  , ("occurrence classes: classes of -", "a - b; a-b; f(-b); (- 1); (-1)", "a -{l} b ; a -{t} b ; f ( -{p} b ) ; ( -{l} 1 ) ; ( -{p} 1 )")
  , ("occurrence classes: keyword is closing", "else-b", "else -{t} b")
  , ("occurrence classes: keyword and _ are opening", "-match (x) { }; -_", "-{p} match ( x ) { } ; -{p} _")
  , ("occurrence classes: comments count as whitespace", "x/* c */-1; - /* c */x", "x -{p} 1 ; -{l} x")
  , ("comments: /* in the middle of a symbol string is not a comment", "a -/* b", "a -/* b")
  , ("occurrence classes: - glued to a symbol is one operator", "a -?v", "a -? v")
  , ("occurrence classes: classes of ! and ~", "!x; a ! b; a!b; ~x; a ~ b", "!{p} x ; a !{l} b ; a !{t} b ; ~{p} x ; a ~{l} b")
  , ("occurrence classes: classes of @", "x@p; @a; f@Int(x)", "x @{t} p ; @{p} a ; f @{t} Int ( x )")
  , ("occurrence classes: classes of .", "(.x); a.b; a . b; f .g", "( .{p} x ) ; a .{t} b ; a .{l} b ; f .{p} g")
  , ("line breaks: operator line continues", "let total = a\n  + b\nfoo(x)\n  . bar", "let total = a + b ;A foo ( x ) .{l} bar")
  , ("line breaks: parens / angles suppress", "let y = f(\n  1,\n  2\n)\ntype Big = Either<\n  Map<k, v>,\n  Int\n>\nz", "let y = f ( 1 , 2 ) ;A type Big = Either <T Map <T k , v >T , Int >T ;A z")
  , ("line breaks: if ( ) is not END", "if (x > 0)\n  foo\nelse\n  bar", "if ( x > 0 ) foo else bar")
  , ("line breaks: match ( ) is not END", "match (x)\n{ }", "match ( x ) { }")
  , ("line breaks: = | deriving continue", "data Shape\n  = Circle(Double)\n  | Rect(Double, Double)\n  deriving (Show)\nx", "data Shape = Circle ( Double ) | Rect ( Double , Double ) deriving ( Show ) ;A x")
  , ("line breaks: line-initial .field", "user\n  .profile\n  .name", "user .{p} profile .{p} name")
  , ("line breaks, N1: brackets suppress, braces inside re-enable", "f(\n  a,\n  {\n    b\n    c\n  }\n)", "f ( a , { b ;A c } )")
  , ("line breaks, N1: square brackets suppress", "[\n  a,\n  b\n]\nc", "[ a , b ] ;A c")
  , ("line breaks, N2: backtick after a field dot ends a statement", "r.`match`\nx", "r .{t} `match` ;A x")
  , ("line breaks, N2: pragma and raw block end a statement", "{-# INLINE f #-}\n[hs| x |]\ny", "{-# INLINE f #-} ;A [hs| x |] ;A y")
  , ("line breaks, N3: where continues", "fn f(x) = y\n  where { let y = 1 }", "fn f ( x ) = y where { let y = 1 }")
  , ("line breaks, N3: closers continue", "{\n  a\n}", "{ a }")
  , ("line breaks, N3: backtick continues", "a\n  `div` b", "a `div` b")
  , ("line breaks, N3: explicit ; gets no second semicolon", "a\n; b", "a ; b")
  , ("line breaks: an opening bracket on a new line starts a statement", "f\n(x)\ng\n{ y }", "f ;A ( x ) ;A g ;A { y }")
  , ("line breaks: a line that starts with - b or -d", "a\n- b\nc\n-d", "a -{l} b ;A c ;A -{p} d")
  , ("line breaks: !x and ~x start a statement", "a\n!x\n~y", "a ;A !{p} x ;A ~{p} y")
  , ("line breaks: context keywords do not continue", "import M\n  as X", "import M ;A as X")
  , ("line breaks: fixity ends a line", "infixl 6 <+>\nfn f(a) = a", "infixl 6 <+> ;A fn f ( a ) = a")
  , ("line breaks: fixity with a backtick operator", "infixr 5 `cons`\nx", "infixr 5 `cons` ;A x")
  , ("line breaks: fixity ends at ;", "infixl 6 <+>; fn f(a, b) = a <+>\n b", "infixl 6 <+> ; fn f ( a , b ) = a <+> b")
  , ("line breaks: a tick is not a symbol token", "x : T\n'A", "x : T ;A ' A")
  , ("brackets: mismatch: transparent N1", "a<b\nfoo >>= bar", "a <T! b ;A foo >>= bar")
  , ("brackets: mismatch at )", "f(a<b)", "f ( a <T! b )")
  , ("brackets: mismatch at ] } ; and end of file", "[a<b]; {a<b}; a<b; a<b", "[ a <T! b ] ; { a <T! b } ; a <T! b ; a <T! b")
  , ("brackets: no > is cut after a mismatch", "f(a<b) >> c", "f ( a <T! b ) >> c")
  , ("brackets: decl keyword closes, A = ','", "x : Map<k,\nfn f() = 1", "x : Map <T! k , fn f ( ) = 1")
  , ("brackets: decl keyword closes, A in END", "x : Map<k\nfn f() = 1", "x : Map <T! k ;A fn f ( ) = 1")
  , ("forall: the dot after forall binders is reserved", "f : forall a b. a -> b", "f : forall a b .R a -> b")
  ]

markCases :: [(String, Text, Text)]
markCases =
  [ ("brackets: LAM", "(x, y) => x", "(LAM x , y ) => x")
  , ("brackets: LAM on the outer group only", "((a, b)) => a", "(LAM ( a , b ) ) => a")
  , ("brackets: no LAM without =>", "(x, y) + 1", "( x , y ) + 1")
  , ("brackets: VIEW", "(f -> p)", "(VIEW f -> p )")
  , ("brackets: no VIEW when a level-0 : comes first", "(x : a -> b)", "( x : a -> b )")
  , ("brackets: VIEW ignores inner groups", "((a -> b), c)", "( (VIEW a -> b ) , c )")
  , ("brackets: COND", "if (c) a else b; match (e) { }", "if (COND c ) a else b ; match (COND e ) { }")
  , ("brackets: LAM and VIEW together", "((f -> p)) => p; (a -> b) => c", "(LAM (VIEW f -> p ) ) => p ; (LAM+VIEW a -> b ) => c")
  ]

lexerTests :: TestTree
lexerTests = testGroup "lexer"
  [ testGroup "tokens" [ testCase name (showTokens src @?= want) | (name, src, want) <- tokenCases ]
  , testGroup "marks" [ testCase name (showMarks src @?= want) | (name, src, want) <- markCases ]
  , testGroup "errors"
      [ testCase "operators: -- is an error (tight: operator token kept)" $ do
          lexRules "x--1" @?= ["lex/dash-operator"]
          showTokens "x--1" @?= "x -- 1"
      , testCase "operators: -- after whitespace: the rest of the line is skipped" $ do
          lexRules "x -- c\ny" @?= ["lex/dash-comment"]
          showTokens "x -- c\ny" @?= "x ;A y"
      , testCase "comments: //~ is an error" $ do
          lexRules "r & ratio //~ 2" @?= ["lex/slash-operator"]
          showTokens "r & ratio //~ 2" @?= "r & ratio"
      , testCase "comments: //= //- //* are errors" $
          map lexRules ["a //= b", "a //- b", "a //* b"] @?= replicate 3 ["lex/slash-operator"]
      , testCase "identifiers: __arg1 is reserved" $ lexRules "__arg1" @?= ["lex/reserved-identifier"]
      , testCase "identifiers: __arg and __argx are ordinary" $ lexRules "__arg __argx" @?= []
      , testCase "literals: char literal inside type arguments (warning)" $
          lexRules "x : T<'Z','S>" @?= ["lex/char-in-type-args"]
      , testCase "literals: no warning with a space after the comma" $ lexRules "x : T<'Z, 'S>" @?= []
      , testCase "special tokens: a backtick token contains no whitespace" $ lexRules "a ` b" @?= ["lex/bad-backtick"]
      , testCase "brackets: unmatched and unclosed brackets" $ do
          lexRules "f(a]" @?= ["lex/unclosed-bracket", "lex/unmatched-bracket"]
          lexRules "{ a" @?= ["lex/unclosed-bracket"]
          lexRules "a }" @?= ["lex/unmatched-bracket"]
      , testCase "brackets: an angle mismatch is not a lexer error" $ lexRules "a<b\nc" @?= []
      ]
  , testGroup "kinds"
      [ testCase "identifiers: hard keywords" $
          map tokKind (lexTokens' (T.unwords hardKeywords)) @?= map (const TkKeyword) hardKeywords
      , testCase "token kinds" $
          map tokKind (lexTokens' "x Con M.x M.Con M.+ M.:+ M.do _ 1 1.5 'c' \"s\" + :+ `f` ' {-# P #-} [hs| |]")
            @?= [ TkVarId, TkConId, TkQVarId, TkQConId, TkQVarSym, TkQConSym, TkQDo, TkUnderscore, TkInteger
                , TkFloat, TkChar, TkString, TkVarSym, TkConSym, TkBacktick, TkTick, TkPragma, TkRawHs ]
      , testCase "operators: reserved symbols" $
          map tokKind (lexTokens' "= : | <- -> => \\ ..") @?= replicate 8 TkReservedOp
      , testCase "operators: :: is a constructor operator" $ map tokKind (lexTokens' "::") @?= [TkConSym]
      ]
  , testGroup "flags and positions"
      [ testCase "occurrence classes: wsBefore / wsAfter / firstOnLine" $
          [ (tokText t, tokWsBefore t, tokWsAfter t, tokFirstOnLine t) | t <- lexTokens' "a+b /* c */ d\n  e" , not (tokAuto t) ]
            @?= [ ("a", True, False, True), ("+", False, False, False), ("b", False, True, False)
                , ("d", True, True, False), ("e", True, True, True) ]
      , testCase "positions: columns count code points; a tab advances to the next multiple of 8 plus 1" $
          [ (tokText t, posLine (spanStart (tokSpan t)), posCol (spanStart (tokSpan t))) | t <- lexTokens' "名字 = 1\n\tx\n ab\ty" , not (tokAuto t) ]
            @?= [("名字", 1, 1), ("=", 1, 4), ("1", 1, 6), ("x", 2, 9), ("ab", 3, 2), ("y", 3, 9)]
      , testCase "positions: a tab is reported once per file (warning)" $ lexRules "\tx\n\ty" @?= ["lex/tab"]
      , testCase "automatic semicolons are zero-width, at the end of the previous token" $
          [ (posLine (spanStart (tokSpan t)), posCol (spanStart (tokSpan t)), spanLength (tokSpan t)) | t <- lexTokens' "ab  // c\ncd", tokAuto t ]
            @?= [(1, 3, 0)]
      ]
  , testGroup "trivia"
      [ testCase "comments: comment kinds are kept as trivia" $
          [ triviaKind tr | t <- lexTokens' "/// d\na //^ e\n/** f */ b /* g */ // h\n", tr <- tokLeading t ++ tokTrailing t
                          , triviaKind tr `notElem` [TrWhitespace, TrNewline] ]
            @?= [TrDocLine, TrDocAfter, TrDocBlock, TrBlockComment, TrLineComment]
      , testCase "trailing trivia ends with the first newline" $
          case lexTokens' "a // c\n\n  b" of
            (a : _) -> T.concat (map triviaText (tokTrailing a)) @?= " // c\n"
            [] -> assertFailure "no tokens"
      ]
  ]
