-- |
-- The project file @curly.toml@ ("Curly.Config"), and what its setting does
-- to the translation.
module ConfigTests (configTests) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Config
import Curly.Emit

configTests :: TestTree
configTests = testGroup "curly.toml"
  [ testCase "the setting, comments and blank lines" $ do
      parseConfig "" @?= Right defaultConfig
      parseConfig "# a comment\n\noverloaded-strings = true # on\n" @?= Right (Config True)
      parseConfig "overloaded-strings=false\n" @?= Right (Config False)
  , testCase "what is wrong is reported with its line" $ do
      fmap fst (leftOf (parseConfig "\nstrings = true\n")) @?= Just 2
      fmap fst (leftOf (parseConfig "overloaded-strings = yes\n")) @?= Just 1
  , testCase "no file above a source file: the defaults" $
      configFor "/nonexistent/dir/A.curly" >>= (@?= Right defaultConfig)
  , testCase "overloaded-strings switches the extension on" $ do
      assertBool "on" (" OverloadedStrings" `T.isInfixOf` emitted True)
      assertBool "off" (not (" OverloadedStrings" `T.isInfixOf` emitted False))
  , testCase "of Data.Text only the type is imported, so that a loop can use the folds of Data.Foldable" $ do
      let loop = emittedFrom True "fn f(xs) {\n  for (let x <- xs) { if (null(x)) { return x } }\n  \"\"\n}\n"
      assertBool "the type" ("import qualified Data.Text as Curly (Text)" `T.isInfixOf` loop)
      assertBool "the fold" ("import qualified Data.Foldable as Curly;" `T.isInfixOf` T.filter (/= ' ') loop
                             || "import qualified Data.Foldable as Curly" `T.isInfixOf` loop)
      assertBool "no other import of Data.Text" (T.count "Data.Text" loop == 1)
  , testCase "a show insertion is translated the same way, and a Text in one is refused only with overloaded-strings" $ do
      let src = "fn f(x, n) = \"a ${x} b #{n + 1}\"\n"
          -- without the blanks and the positions
          plain = T.filter (/= ' ') . T.concat . map (T.drop 3 . snd . T.breakOn "#-}") . T.splitOn "{-# COLUMN "
          translation = T.filter (/= ' ') "(\"a \" Curly.<> x Curly.<> \" b \" Curly.<> curly'show (n + 1))"
          refuses ty = " => Curly'Shown " <> ty
      assertBool "off" (translation `T.isInfixOf` plain (emittedFrom False src))
      assertBool "on" (translation `T.isInfixOf` plain (emittedFrom True src))
      map (\ty -> refuses ty `T.isInfixOf` emittedFrom False src) ["Curly.String", "Curly.Char", "Curly.Text"] @?= [True, True, False]
      map (\ty -> refuses ty `T.isInfixOf` emittedFrom True src) ["Curly.String", "Curly.Char", "Curly.Text"] @?= [True, True, True]
      assertBool "the imports have lists" $ all (`T.isInfixOf` emittedFrom True src)
        [ "import qualified Data.String as Curly (IsString, String, fromString)", "import qualified Text.Show as Curly (Show, show)"
        , "import qualified Data.Char as Curly (Char)", "import qualified GHC.TypeLits as Curly (TypeError, ErrorMessage (Text))" ]
      assertBool "a file without one has none of it" (not ("Shown" `T.isInfixOf` emittedFrom True "fn f(x) = \"a ${x} \\#{x}\"\n"))
  ]
  where
    leftOf = either Just (const Nothing)
    emitted :: Bool -> Text
    emitted on = emittedFrom on "let s = \"x\"\n"
    emittedFrom :: Bool -> Text -> Text
    emittedFrom on src = case emitSource (defaultEmitOptions "a.curly") { eoOverloadedStrings = on } src of
      (_, Just r) -> erText r
      (_, Nothing) -> "not emitted"
