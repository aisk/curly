{-# OPTIONS_GHC -F -pgmF curly #-}
module Main (main)

import Data.List (intercalate)

fn greeting(name: String): String = "hello, " ++ name ++ "!"

fn main(): IO<()> {
  let names = ["curly", "haskell"]
  putStrLn(intercalate(" ", map(name => greeting(name), names)))
}
