{-# OPTIONS_GHC -F -pgmF curly #-}
module Main

import Data.Text { Text }
import Data.Text as T
import Data.Text.IO as TIO

fn greeting(name: Text): Text = "hello, " <> name <> "!"

fn main(): IO<()> {
  let names = ["curly", "haskell"]
  TIO.putStrLn(T.intercalate(" ", map(name => greeting(name), names)))
}
