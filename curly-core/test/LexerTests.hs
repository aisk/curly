-- |
-- Lexer tests: small inputs, each labelled with the rule it is about
-- (docs/language.md).  The expected token strings use the
-- notation of 'TestUtil.showTokens'.
module LexerTests (lexerTests) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Diagnostic (diagMessage)
import Curly.Lexer (lexDiagnostics, lexSource)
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
  , ("spread: spread cut from ...?", "{ ...?cfg, port = 80 }", "{ ...S ? cfg , port = 80 }")
  , ("spread: spread cut from ...-", "{ ...-v, x = 0 }", "{ ...S -{p} v , x = 0 }")
  , ("spread: spread cut from ...$", "{ ...$(e), a = 1 }", "{ ...S ${p} ( e ) , a = 1 }")
  , ("spread: ... elsewhere is an operator", "a ... b", "a ... b")
  , ("mark: a `?` that touches an operand", "f()? x? a.b? (e)? f<Int>()?", "f ( ) ?M x ?M a .{t} b ?M ( e ) ?M f <T Int >T ( ) ?M")
  , ("mark: after a literal, a string and a backtick name", "1? 'c'? \"s\"? `type`? [x]? {y}?", "1 ?M 'c' ?M \"s\" ?M `type` ?M [ x ] ?M { y } ?M")
  , ("mark: not after a keyword, `_` or an operator", "if? _? +?", "if ? _ ? +?")
  , ("mark: the statement ends at the end of the line", "{\n  f()?\n  g()\n}", "{ f ( ) ?M ;A g ( ) }")
  , ("mark: in front of operators, and behind a prefix minus", "f()? + 1; f()? |> g; -f()?", "f ( ) ?M + 1 ; f ( ) ?M |> g ; -{p} f ( ) ?M")
  , ("mark: ?. in front of a field name is a mark and a dot", "f()?.x; f()?._y", "f ( ) ?M .{t} x ; f ( ) ?M .{t} _y")
  , ("mark: a field on the next line", "f()?\n  .x", "f ( ) ?M .{p} x")
  , ("mark: the result applied", "f()?(y)", "f ( ) ?M ( y )")
  , ("mark: twice, with parentheses", "(f()?)?", "( f ( ) ?M ) ?M")
  , ("mark: operators with a `?` stay operators", "p?.Name; p ?. x; a ?? b; o .:? \"k\"; xs ^? l; o ?~ 1; (?); a M.? b", "p ?. Name ; p ?. x ; a ?? b ; o .:? \"k\" ; xs ^? l ; o ?~ 1 ; ( ? ) ; a M.? b")
  , ("mark: a `?` after a blank is an operator", "f() ?; a ? b : c; ?x", "f ( ) ? ; a ? b : c ; ? x")
  , ("mark: c? a : b has a mark (the parser reports the ternary)", "c? a : b", "c ?M a : b")
  , ("mark: other symbols behind it make one operator", "f()?+1; f()??; (f()?: T); x?.1", "f ( ) ?+ 1 ; f ( ) ?? ; ( f ( ) ?: T ) ; x ?. 1")
  , ("dot: qualified names", "M.foo(M.Con, f . g, e.x)", "M.foo ( M.Con , f .{l} g , e .{t} x )")
  , ("dot: qualified operator", "a M.Sub.+ b; M.f { x }", "a M.Sub.+ b ; M.f { x }")
  , ("operators: : and constructor operators", "x : a :| c :+: d", "x : a :| c :+: d")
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
  , ("strings: the parts around an expression", "f(\"a ${b + 1} c\")\nd", "f ( \"a ${ b + 1 } c\" ) ;A d")
  , ("strings: braces inside an expression", "\"${f({ a; b })}${c}\" x", "\"${ f ( { a ; b } ) }${ c }\" x")
  , ("strings: a string inside an expression", "\"a${\"b${c}\"}\"", "\"a${ \"b${ c }\" }\"")
  , ("strings: no expression", "\"$5 \\${a} $\" \"a\"", "\"$5 \\${a} $\" \"a\"")
  , ("strings: a show insertion", "f(\"a #{b + 1} c\")\nd", "f ( \"a #{ b + 1 } c\" ) ;A d")
  , ("strings: both insertions", "\"${a}#{b}${c} #{d}\" x", "\"${ a }#{ b }${ c } #{ d }\" x")
  , ("strings: a string inside a show insertion", "\"n#{length(\"b${c}#{d}\")}\"", "\"n#{ length ( \"b${ c }#{ d }\" ) }\"")
  , ("strings: a hash that opens nothing", "\"#1 # {x} a# \\#{a} \\# #\" \"%{e} {{e}} $={e}\"", "\"#1 # {x} a# \\#{a} \\# #\" \"%{e} {{e}} $={e}\"")
  , ("strings: a hash or a dollar in front of an insertion", "\"#${a} $#{b} ##{c} $${d}\"", "\"#${ a } $#{ b } ##{ c } $${ d }\"")
  , ("strings: a backslash in front of a show insertion", "\"\\\\#{a}\"", "\"\\\\#{ a }\"")
  , ("strings: three quotes with a show insertion", "\"\"\"a \"b\"\n  #{c} \\#{d}\"\"\"\nd", "\"\"\"a \"b\"\n  #{ c } \\#{d}\"\"\" ;A d")
  , ("strings: three quotes", "\"\"\"a \"b\"\n  ${c}\"\"\"\nd", "\"\"\"a \"b\"\n  ${ c }\"\"\" ;A d")
  , ("special tokens: pragma is one token", "{-# INLINE f #-}\nlet x = 1", "{-# INLINE f #-} ;A let x = 1")
  , ("special tokens: a quasi-quote is one token", "let x = [q| a // |] + b", "let x = [q| a // |] + b")
  , ("special tokens: [hs | is a list comprehension", "[hs | let hs <- handles]", "[ hs | let hs <- handles ]")
  , ("occurrence classes: classes of -", "a - b; a-b; f(-b); (- 1); (-1)", "a -{l} b ; a -{t} b ; f ( -{p} b ) ; ( -{l} 1 ) ; ( -{p} 1 )")
  , ("occurrence classes: keyword is closing", "else-b", "else -{t} b")
  , ("occurrence classes: keyword and _ are opening", "-match (x) { }; -_", "-{p} match ( x ) { } ; -{p} _")
  , ("occurrence classes: comments count as whitespace", "x/* c */-1; - /* c */x", "x -{p} 1 ; -{l} x")
  , ("comments: /* in the middle of a symbol string is not a comment", "a -/* b", "a -/* b")
  , ("occurrence classes: - glued to a symbol is one operator", "a -?v", "a -? v")
  , ("occurrence classes: classes of !", "!x; a ! b; a!b", "!{p} x ; a !{l} b ; a !{t} b")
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
  , ("line breaks, N2: pragma and quasi-quote end a statement", "{-# INLINE f #-}\n[q| x |]\ny", "{-# INLINE f #-} ;A [q| x |] ;A y")
  , ("line breaks, N3: where continues", "fn f(x) = y\n  where { let y = 1 }", "fn f ( x ) = y where { let y = 1 }")
  , ("line breaks, N3: closers continue", "{\n  a\n}", "{ a }")
  , ("line breaks, N3: an escaped name starts a statement", "a\n`match`(b)", "a ;A `match` ( b )")
  , ("line breaks, N3: explicit ; gets no second semicolon", "a\n; b", "a ; b")
  , ("line breaks: an opening bracket on a new line starts a statement", "f\n(x)\ng\n{ y }", "f ;A ( x ) ;A g ;A { y }")
  , ("line breaks: a line that starts with - b or -d", "a\n- b\nc\n-d", "a -{l} b ;A c ;A -{p} d")
  , ("line breaks: !x and @x start a statement", "a\n!x\n@y", "a ;A !{p} x ;A @{p} y")
  , ("line breaks: context keywords do not continue", "import M\n  as X", "import M ;A as X")
  , ("line breaks: fixity ends a line", "infixl 6 <+>\nfn f(a) = a", "infixl 6 <+> ;A fn f ( a ) = a")
  , ("line breaks: fixity with a backtick operator", "infixr 5 `cons`\nx", "infixr 5 `cons` ;A x")
  , ("line breaks: fixity ends at ;", "infixl 6 <+>; fn f(a, b) = a <+>\n b", "infixl 6 <+> ; fn f ( a , b ) = a <+> b")
  , ("line breaks: an operator at the end of a line continues", "let zs = xs ++\n  ys\nxs ++\n  zs", "let zs = xs ++ ys ;A xs ++ zs")
  , ("line breaks: `i++` that is a statement ends its line", "{\n  i++\n  i\n}\nj++\nj; k++\nk", "{ i ++ ;A i } ;A j ++ ;A j ; k ++ ;A k")
  , ("line breaks: `i++` as the first statement of a block with parameters", "f { x =>\n  i++\n  i\n}", "f { x => i ++ ;A i }")
  , ("line breaks: `xs++` that is not a statement continues", "let f = xs =>\n  xs++\n  ys\nlet g = a ++ xs++\n  ys\nf { x => y => \n  x++\n  y\n}\nxs.ys++\n  zs\nf(xs)++\n  zs", "let f = xs => xs ++ ys ;A let g = a ++ xs ++ ys ;A f { x => y => x ++ y } ;A xs .{t} ys ++ zs ;A f ( xs ) ++ zs")
  , ("line breaks: `xs ++` with a blank, and other operators, continue", "{\n  xs ++\n  ys\n  n+\n  m\n  a<>\n  b\n}", "{ xs ++ ys ;A n + m ;A a <> b }")
  , ("line breaks: a tick is not a symbol token", "x : T\n'A", "x : T ;A ' A")
  , ("brackets: mismatch: transparent N1", "a<b\nfoo >>= bar", "a <T! b ;A foo >>= bar")
  , ("brackets: mismatch at )", "f(a<b)", "f ( a <T! b )")
  , ("brackets: mismatch at ] } ; and end of file", "[a<b]; {a<b}; a<b; a<b", "[ a <T! b ] ; { a <T! b } ; a <T! b ; a <T! b")
  , ("brackets: no > is cut after a mismatch", "f(a<b) >> c", "f ( a <T! b ) >> c")
  , ("brackets: decl keyword closes, A = ','", "x : Map<k,\nfn f() = 1", "x : Map <T! k , fn f ( ) = 1")
  , ("brackets: decl keyword closes, A in END", "x : Map<k\nfn f() = 1", "x : Map <T! k ;A fn f ( ) = 1")
  , ("forall: its variables are type arguments", "f : forall<a, b: K> a -> b", "f : forall <T a , b : K >T a -> b")
  ]

markCases :: [(String, Text, Text)]
markCases =
  [ ("brackets: LAM", "(x, y) => x", "(LAM x , y ) => x")
  , ("brackets: LAM on the outer group only", "((a, b)) => a", "(LAM ( a , b ) ) => a")
  , ("brackets: no LAM without =>", "(x, y) + 1", "( x , y ) + 1")
  , ("brackets: COND", "if (c) a else b; match (e) { }", "if (COND c ) a else b ; match (COND e ) { }")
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
      , testCase "identifiers: the names of the translation are reserved" $ do
          lexRules "curly'x" @?= ["lex/reserved-identifier"]
          lexRules "Curly.x" @?= ["lex/reserved-identifier"]
          lexRules "Curly'Shown" @?= ["lex/reserved-identifier"]
          lexRules "curly __arg1 Curl.x Curly Curlys' M.Curly'x" @?= []
      , testCase "special tokens: a backtick token contains no whitespace" $ lexRules "a ` b" @?= ["lex/bad-backtick"]
      , testCase "brackets: unmatched and unclosed brackets" $ do
          lexRules "f(a]" @?= ["lex/unclosed-bracket", "lex/unmatched-bracket"]
          lexRules "{ a" @?= ["lex/unclosed-bracket"]
          lexRules "a }" @?= ["lex/unmatched-bracket"]
      , testCase "strings: an insertion that is not closed is named by its form" $ do
          let messages = map diagMessage . lexDiagnostics . lexSource
          messages "\"a ${b" @?= ["a `${` in this string has no matching `}`"]
          messages "\"a #{b" @?= ["a `#{` in this string has no matching `}`"]
          messages "\"a ${b} #{c" @?= ["a `#{` in this string has no matching `}`"]
          messages "\"\"\"a #{b}\n  ${c" @?= ["a `${` in this string has no matching `}`"]
      , testCase "brackets: an angle mismatch is not a lexer error" $ lexRules "a<b\nc" @?= []
      ]
  , testGroup "kinds"
      [ testCase "identifiers: hard keywords" $
          map tokKind (lexTokens' (T.unwords hardKeywords)) @?= map (const TkKeyword) hardKeywords
      , testCase "token kinds" $
          map tokKind (lexTokens' "x Con M.x M.Con M.+ M.:+ _ 1 1.5 'c' \"s\" + :+ `f` ' {-# P #-} [q| |] [t| |]")
            @?= [ TkVarId, TkConId, TkQVarId, TkQConId, TkQVarSym, TkQConSym, TkUnderscore, TkInteger
                , TkFloat, TkChar, TkString, TkVarSym, TkConSym, TkBacktick, TkTick, TkPragma, TkQuasiQuote, TkThOpen, TkThClose ]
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
          [ triviaKind tr | t <- lexTokens' "/// d\na // e\nb /* g */ // h\n", tr <- tokLeading t ++ tokTrailing t
                          , triviaKind tr `notElem` [TrWhitespace, TrNewline] ]
            @?= [TrDocLine, TrLineComment, TrBlockComment, TrLineComment]
      , testCase "trailing trivia ends with the first newline" $
          case lexTokens' "a // c\n\n  b" of
            (a : _) -> T.concat (map triviaText (tokTrailing a)) @?= " // c\n"
            [] -> assertFailure "no tokens"
      ]
  ]
