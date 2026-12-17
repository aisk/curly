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
  ]
  where
    leftOf = either Just (const Nothing)
    emitted :: Bool -> Text
    emitted on = case emitSource (defaultEmitOptions "a.curly") { eoOverloadedStrings = on } "let s = \"x\"\n" of
      (_, Just r) -> erText r
      (_, Nothing) -> "not emitted"
