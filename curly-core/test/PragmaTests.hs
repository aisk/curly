-- |
-- Tests of what curly reads out of pragmas and of the extensions it switches
-- on by itself: the declaration pragmas with content in curly notation, the
-- extension switches of the file header, the words that are reserved only
-- under an extension, and the automatic @LANGUAGE@ pragma.
--
-- Every group has inputs the rule applies to and close ones it must leave
-- alone.
module PragmaTests (pragmaTests) where

import Data.Char (isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Analyse
import Curly.Check
import Curly.Diagnostic
import Curly.Emit
import Curly.Emit.Raw
import Curly.HsLex
import Curly.Lint
import Curly.Pragma
import Curly.Token
import TestUtil

path :: Text
path = "M.curly"

emitted :: Text -> Either [Text] EmitResult
emitted src = case emitSource (defaultEmitOptions path) src of
  (_, Just r) -> Right r
  (diags, Nothing) -> Left (map diagRule diags)

-- | The translation without blanks and position pragmas, to compare the
-- tokens and not their placement.
squashed :: Text -> Text
squashed src = case emitted src of
  Right r -> T.filter (not . isSpace) (dropColumns (erText r))
  Left rules -> error ("not emitted: " ++ show rules)
  where
    dropColumns t = case T.breakOn "{-# COLUMN " t of
      (before, rest)
        | T.null rest -> before
        | otherwise -> before <> dropColumns (T.drop 3 (snd (T.breakOn "#-}" rest)))

extensions :: Text -> [Text]
extensions src = either (\rules -> error ("not emitted: " ++ show rules)) erExtensions (emitted src)

violations :: Text -> Text -> [Text]
violations src out = map vRule (checkOutput (CheckOptions path PositionsFull) src out)

checked :: Text -> [Text]
checked src = case emitted src of
  Right r -> violations src (erText r)
  Left rules -> error ("not emitted: " ++ show rules)

analysed :: Text -> [Text]
analysed = map diagRule . anDiagnostics . analyseSource defaultLintConfig checkEmitOptions

kinds :: Text -> [TokenKind]
kinds = map tokKind . lexTokens'

hsKinds :: HsLexOptions -> Text -> [(HsTokenKind, Text)]
hsKinds opts src = [(hsKind t, hsText t) | t <- hsLex opts src, not (hsIsTrivia t)]

pragmaTests :: TestTree
pragmaTests = testGroup "pragmas and extensions"
  [ testGroup "words reserved only under an extension"
      [ testCase "the Haskell lexer reads rec, mdo and proc as names by default" $
          hsKinds defaultHsLexOptions "rec mdo proc do"
            @?= [(HsVarId, "rec"), (HsVarId, "mdo"), (HsVarId, "proc"), (HsKeyword, "do")]
      , testCase "rec and mdo are keywords with RecursiveDo, proc is not" $
          hsKinds defaultHsLexOptions { hsRecursiveDo = True } "rec mdo proc"
            @?= [(HsKeyword, "rec"), (HsKeyword, "mdo"), (HsVarId, "proc")]
      , testCase "proc and rec are keywords with Arrows, mdo is not" $
          hsKinds defaultHsLexOptions { hsArrows = True } "rec mdo proc"
            @?= [(HsKeyword, "rec"), (HsVarId, "mdo"), (HsKeyword, "proc")]
      , testCase "a function named rec passes the checker" $
          checked "fn `rec`(x: Int): Int = x + 1\nfn `mdo`(x: Int): Int = (`rec`)(x)\nfn proc(x: Int): Int = x\n" @?= []
      , testCase "the same output is a violation once the header switches RecursiveDo on" $ do
          let src = "fn `rec`(x: Int): Int = x + 1\n"
              out = either (error . show) erText (emitted src)
          assertBool (T.unpack out) ("{-# LANGUAGE " `T.isInfixOf` out)
          let planted = T.replace "{-# LANGUAGE " "{-# LANGUAGE RecursiveDo, " out
          assertBool (show (violations src planted)) ("E2/layout-brace" `elem` violations src planted)
      , testCase "... and not when the header switches it off again" $ do
          let src = "fn `rec`(x: Int): Int = x + 1\n"
              out = either (error . show) erText (emitted src)
              planted = T.replace "{-# LANGUAGE " "{-# LANGUAGE RecursiveDo, NoRecursiveDo, " out
          assertBool (show (violations src planted)) ("E2/layout-brace" `notElem` violations src planted)
      , testCase "an escaped rec is an error in a file that switches RecursiveDo on" $
          emitted "{-# LANGUAGE RecursiveDo #-}\nfn `rec`(x: Int): Int = x\n" @?= Left ["emit/escaped-keyword"]
      , testCase "... also through OPTIONS_GHC" $
          emitted "{-# OPTIONS_GHC -Wall -XRecursiveDo #-}\nfn `mdo`(x: Int): Int = x\n" @?= Left ["emit/escaped-keyword"]
      , testCase "... and not after NoRecursiveDo" $
          fmap (const ()) (emitted "{-# LANGUAGE RecursiveDo, NoRecursiveDo #-}\nfn `rec`(x: Int): Int = x\n") @?= Right ()
      , testCase "a raw block: no braces are put after a name rec" $ do
          let decl = completeSemicolons False False (1, 1) "f rec = rec\ng = 1\n"
          rdText decl @?= "f rec = rec\n;{-# COLUMN 1 #-}g = 1\n"
      , testCase "a raw block: a preprocessor directive takes no part in the layout" $ do
          let content = "f = a\n  where\n#if X\n    a = 1\n#else\n    a = 2\n#endif\ng = 1\n"
          rdText (completeSemicolons False True (1, 1) content)
            @?= "f = a\n  where\n#if X\n    a = 1\n#else\n    a = 2\n#endif\n;{-# COLUMN 1 #-}g = 1\n"
          rdDedent (completeSemicolons False True (1, 3) ("f = a\n#if X\n  g = 1\n#endif\n")) @?= []
      , testCase "a raw block that uses a name rec is translated and passes the checker" $
          checked "[hs|\nf :: Int -> Int\nf rec = rec + 1\ng :: Int\ng = f 1\n|]\n" @?= []
      ]
  , testGroup "extension switches"
      [ testCase "LANGUAGE names and -X flags, in order" $
          concatMap extensionSwitches
            ["{-# LANGUAGE GADTs, NoCPP #-}", "{-# OPTIONS_GHC -Wall -XArrows -XNoArrows #-}", "{-# options -XNondecreasingIndentation #-}", "{-# INLINE f #-}"]
            @?= [("GADTs", True), ("CPP", False), ("Arrows", True), ("Arrows", False), ("NondecreasingIndentation", True)]
      , testCase "the last switch decides" $
          map (`switchedOn` [("A", True), ("B", True), ("B", False), ("C", False), ("C", True)]) ["A", "B", "C", "D"]
            @?= [True, False, True, False]
      , testCase "-X in OPTIONS_GHC switches a lexical mode like a LANGUAGE pragma" $
          diagAt "{-# OPTIONS_GHC -Wall -XMagicHash #-}\nlet x = y# +# 1#\n" @?= []
      , testCase "-X in OPTIONS switches a lexical mode" $
          diagAt "{-# OPTIONS -XTemplateHaskell #-}\nlet x = $(y)\n" @?= []
      , testCase "a later pragma switches a mode off again" $
          diagAt "{-# LANGUAGE TemplateHaskell #-}\n{-# LANGUAGE NoTemplateHaskell #-}\nlet x = $(y)\n" @?= [("syntax/extension-off", 3, 9)]
      , testCase "in front of the module header a pragma of any name belongs to the file header" $ do
          diagAt "{-# LANGUAGE GADTs #-}\n{-# HLINT ignore \"Use camelCase\" #-}\n\nmodule M (x)\n\nimport Data.List\n\nlet x = 1\n" @?= []
          case emitSource (defaultEmitOptions "M.curly") "{-# HLINT ignore \"Use camelCase\" #-}\nmodule M (x)\nlet x = 1\n" of
            (_, Just r) -> assertBool (T.unpack (erText r)) ("{-# HLINT ignore \"Use camelCase\" #-}\nmodule M (x) where" `T.isInfixOf` erText r)
            (ds, Nothing) -> assertFailure (show (map diagRule ds))
      , testCase "a pragma after the first declaration is not a header pragma" $
          diagAt "let a = 1\n{-# LANGUAGE TemplateHaskell #-}\nlet x = $(y)\n" @?= [("syntax/extension-off", 3, 9)]
      , testCase "-XNoLexicalNegation is refused" $
          diagAt "{-# OPTIONS_GHC -XNoLexicalNegation #-}\nlet x = 1\n" @?= [("syntax/no-lexical-negation", 1, 1)]
      , testCase "other flags, other extensions and switching one off are fine" $
          concatMap diagAt
            [ "{-# OPTIONS_GHC -Wall -Wno-orphans #-}\nlet x = 1\n"
            , "{-# OPTIONS_GHC -XGADTs -XNoMagicHash #-}\nlet x = 1\n"
            , "{-# LANGUAGE NoTemplateHaskell #-}\nlet x = 1\n"
            , "{-# OPTIONS_GHC -fno-warn-XMagicHash #-}\nlet x = 1\n"
            , "{-# OPTIONS_HADDOCK -XMagicHash #-}\nlet x = 1\n" ] @?= []
      ]
  , testGroup "pragmas with content in curly notation"
      [ testCase "the lexer reads the content of SPECIALIZE token by token" $
          kinds "{-# SPECIALIZE f : Int #-}\n" @?= [TkPragmaOpen, TkVarId, TkReservedOp, TkConId, TkPragmaClose]
      , testCase "any other pragma is one token" $
          map kinds ["{-# INLINE f #-}\n", "{-# SCC \"a\" #-}\n", "{-# SPECIALIZED f : Int #-}\n"]
            @?= replicate 3 [TkPragma]
      , testCase "pragmas with content stay lossless" $
          mapM_ assertLossless
            [ "{-# SPECIALIZE f : Map<Int, a> -> a #-}\n", "{-# RULES\n\"a\" forall x. f(x) = x\n\"b\" g = h\n  #-}\n"
            , "{-# ANN module \"x\" #-}\n", "{-# COMPLETE A, B : T #-}\n", "{-# specialise f : Int" ]
      , testCase "SPECIALIZE: the type is translated" $
          assertInfix "{-#SPECIALIZEf::MapInta->a#-}" (squashed "{-# SPECIALIZE f : Map<Int, a> -> a #-}\nfn f(x) = x\n")
      , testCase "SPECIALISE INLINE with a phase, several types" $
          assertInfix "{-#SPECIALISEINLINE[~1]f::MaybeInt->Int,[a]->a#-}"
            (squashed "{-# SPECIALISE INLINE [~1] f : Maybe<Int> -> Int, [a] -> a #-}\nfn f(x) = x\n")
      , testCase "SPECIALIZE instance" $
          assertInfix "{-#SPECIALIZEinstanceC[MaybeInt]#-}"
            (squashed "instance C<[a]> {\n  {-# SPECIALIZE instance C<[Maybe<Int>]> #-}\n  fn m(x) = x\n}\n")
      , testCase "RULES: binders and both sides are translated" $
          assertInfix "{-#RULES\"f/f\"[2]forallg(x::Int).f(fxg)g=h(xs!!0);\"k\"k=h#-}"
            (squashed "{-# RULES\n\"f/f\" [2] forall g (x : Int). f(f(x, g), g) = h(xs !! 0)\n\"k\" k = h\n  #-}\n")
      , testCase "ANN: the expression is translated" $
          map squashed ["{-# ANN f Just(\"a\") #-}\n", "{-# ANN type T g(1, 2) #-}\n", "{-# ANN module [(1 : Int)] #-}\n"]
            `allInfix` ["{-#ANNf(Just\"a\")#-}", "{-#ANNtypeT(g12)#-}", "{-#ANNmodule[(1::Int)]#-}"]
      , testCase "COMPLETE: the colon in front of the type constructor is translated" $
          map squashed ["{-# COMPLETE A, B : T #-}\n", "{-# COMPLETE A, (:|) #-}\n"]
            `allInfix` ["{-#COMPLETEA,B::T#-}", "{-#COMPLETEA,(:|)#-}"]
      , testCase "COMPLETE: the type is a constructor, not a type expression" $
          diagAt "{-# COMPLETE A, B : T<Int> #-}\n" @?= [("syntax/unexpected-token", 1, 22)]
      , testCase "other pragmas are copied as they stand" $
          assertBool "changed" $ all (\p -> p `T.isInfixOf` either (error . show) erText (emitted (p <> "\nfn f(x: Int): Int = x\n")))
            ["{-# INLINE [1] f #-}", "{-# SCC f \"a<b :: c\" #-}", "{-# OPAQUE   f #-}"]
      , testCase "every identifier of a pragma is at its source column" $ do
          let src = "{-# SPECIALIZE lookupOr : Map<Int, a> -> a #-}\nfn lookupOr(x) = x\n"
              out = either (error . show) erText (emitted src)
              at name = [(hsLine t, hsCol t) | t <- hsLex defaultHsLexOptions out, hsText t == name]
          (take 1 (at "lookupOr"), at "Map", at "Int") @?= ([(1, 16)], [(1, 27)], [(1, 31)])
      , testCase "translated pragmas pass the checker" $
          checked (T.unlines
            [ "{-# SPECIALIZE f : Map<Int, a> -> a, [a] -> a #-}"
            , "fn f(x) = x"
            , "{-# RULES"
            , "\"f/f\" [~2] forall (x : Int) y. f(f(x), y) = -x"
            , "  #-}"
            , "{-# ANN f Just(\"note\") #-}"
            , "{-# COMPLETE A, B : T #-}" ]) @?= []
      , testCase "a Haskell signature in SPECIALIZE has a message of its own" $
          diagAt "{-# SPECIALIZE f :: Int -> Int #-}\nfn f(x) = x\n" @?= [("syntax/pragma-double-colon", 1, 18)]
      , testCase "... and in COMPLETE" $
          diagAt "{-# COMPLETE A, B :: T #-}\n" @?= [("syntax/pragma-double-colon", 1, 19)]
      , testCase "a pragma that is not closed" $
          lexRules "{-# SPECIALIZE f : Int\nfn f(x) = x\n" @?= ["lex/unterminated-pragma"]
      , testCase "a bracket of the content that the pragma end leaves open" $
          assertBool "no error" (not (null (parseErrors "{-# SPECIALIZE f : Map<Int, (a -> a #-}\nfn f(x) = x\n")))
      ]
  , testGroup "automatic extensions"
      [ uses "TypeOperators" "an operator in a type" "x : a + b\n"
      , uses "TypeOperators" "a name in backticks in a type" "x : a `Either` b\n"
      , uses "TypeOperators" "a type equality" "fn f<a, b>(x: a): b where a ~ b = x\n"
      , usesNot "TypeOperators" "a name in backticks in an expression" "let x = a `div` b\n"
      , usesNot "TypeOperators" "a function type" "x : a -> b\n"
      , usesNot "TypeOperators" "a lazy pattern" "fn f(~x) = x\n"
      , uses "EmptyCase" "a match without alternatives" "fn f(x) = match (x) { }\n"
      , uses "EmptyCase" "a match lambda without alternatives" "let f = match { }\n"
      , uses "LambdaCase" "a match lambda without alternatives" "let f = match { }\n"
      , usesNot "EmptyCase" "a match lambda with an alternative" "let f = match { _ -> 1 }\n"
      , uses "ExplicitForAll" "an instance with a forall" "instance forall a. C<[a]> { }\n"
      , usesNot "ExplicitForAll" "an instance without one" "instance C<[a]> { }\n"
      , uses "ParallelListComp" "a comprehension with two branches" "let x = [(a, b) | let a <- xs | let b <- ys]\n"
      , usesNot "ParallelListComp" "a comprehension with one" "let x = [(a, b) | let a <- xs, let b <- ys]\n"
      ]
  , testGroup "comprehensions"
      [ testCase "parallel branches are translated" $
          assertInfix "[(a,b)|a<-xs|b<-ys,b>0]" (squashed "let x = [(a, b) | let a <- xs | let b <- ys, b > 0]\n")
      , testCase "a generator without let: the message is about the generator" $
          diagAt "let x = [a | a <- xs | b <- ys]\n" @?= [("syntax/stray-bind-arrow", 1, 16)]
      , testCase "... also in the second branch" $
          diagAt "let x = [a | let a <- xs | b <- ys]\n" @?= [("syntax/stray-bind-arrow", 1, 30)]
      , testCase "the message names the fix" $
          assertBool "no let in the message"
            (any (("`let x <- xs`" `T.isInfixOf`) . diagMessage) (parseErrors "let x = [a | a <- xs]\n"))
      , testCase "a comparison with a negative number keeps the other message" $
          assertBool "the generator message"
            (not (any (("`let x <- xs`" `T.isInfixOf`) . diagMessage) (parseErrors "let x = a <-1\n")))
      ]
  , testGroup "all diagnostics of a file"
      [ testCase "an error only the emitter finds is reported" $
          analysed "fn `type`(x) = x\n" @?= ["emit/escaped-keyword"]
      , testCase "an error in a raw block is reported" $
          assertBool "no raw/ diagnostic" (any ("raw/" `T.isPrefixOf`) (analysed "[hs|\n  f :: Int\n  f = 1\n g = 2\n|]\n"))
      , testCase "a clean file has none" $
          analysed "fn `rec`(x: Int): Int = x\n" @?= []
      , testCase "the emitter does not run on a file with a syntax error" $
          analysed "fn `type`(x) = (x\n" @?= ["lex/unclosed-bracket"]
      , testCase "... nor on one with a lint error, and it does with a lint warning" $
          (analysed "fn `type`(): IO<()> = pure()\n", "emit/escaped-keyword" `elem` analysed "fn `type`(x: Int): Int = (() => x + 1)\n")
            @?= (["lint/unit-call-pure"], True)
      ]
  ]
  where
    uses ext what src = testCase (T.unpack ext ++ ": " ++ what) $
      assertBool (show (extensions src)) (ext `elem` extensions src)
    usesNot ext what src = testCase ("no " ++ T.unpack ext ++ ": " ++ what) $
      assertBool (show (extensions src)) (ext `notElem` extensions src)
    assertInfix needle hay = assertBool (T.unpack hay) (needle `T.isInfixOf` hay)
    allInfix hays needles = mapM_ (uncurry (flip assertInfix)) (zip hays needles)
