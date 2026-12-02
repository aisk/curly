-- |
-- What the example files of @curly-core\/test\/data\/examples@ need around
-- them to be complete programs: imports in front, definitions of the names
-- they leave open and a @main@ behind, and the warnings a fragment cannot
-- avoid.  The fragment itself is compiled unchanged, with
-- @-Wall -Werror@ for everything else.
module ExampleStubs
  ( Stub (..)
  , stubs
  , unstubbed
  ) where

import Data.Text (Text)

data Stub = Stub
  { stubBlock  :: String    -- ^ example file, e.g. @bindings-1.curly@
  , stubBefore :: [Text]    -- ^ curly lines in front (imports)
  , stubAfter  :: [Text]    -- ^ curly lines behind
  , stubFlags  :: [String]  -- ^ GHC flags besides @-Wall -Werror@
  }

-- Fragments do not come with signatures and export lists.
noSignatures, unused :: String
noSignatures = "-Wno-missing-signatures"
unused = "-Wno-unused-top-binds"

mainUnit :: Text
mainUnit = "fn main(): IO<()> = pure(())"

stubs :: [Stub]
stubs =
  [ Stub "blocks.curly" [] ["fn main(): IO<()> = greet()"] []
  , Stub "local-definitions.curly" [] ["fn main(): IO<()> = print(f((1 : Int)))"] [noSignatures]
  , Stub "bindings-1.curly"
      ["import Data.Map (Map)", "import qualified Data.Map as M", "import Data.Maybe (fromMaybe)"]
      ["fn main(): IO<()> = print(lookupOr((0 : Int), 'k', M.empty))"] []
  , Stub "functions-1.curly" []
      ["fn main(): IO<()> {", "  greet(\"you\")", "  print((double((2 : Int)), sign(3)))", "}"] [noSignatures]
  , Stub "functions-2.curly" [] ["fn main(): IO<()> = print(fact(5))"] []
  , Stub "patterns.curly" []
      [ "k : String", "let k = \"a\"", "env : [(String, Int)]", "let env = [(\"a\", 1)]"
      , "fallback : String -> Int", "fn fallback(_) = 0", "fn main(): IO<()> = print(it)" ] [noSignatures]
  , Stub "monads.curly" ["import Data.IORef", "import System.IO"]
      ["fn main(): IO<()> = copyAll(stdin, stdout) >>= print"] []
  , Stub "data.curly" ["import Prelude (Show, Functor, Int, Double, IO, pure)"] [mainUnit] [unused]
  , Stub "records.curly" [] [mainUnit] [unused]
  , Stub "newtypes.curly" [] [mainUnit] [unused]
  , Stub "raw-blocks.curly"
      ["import Control.Arrow (Arrow, returnA)", "import GHC.Exts (groupWith, the)"]
      ["kvs : [(Int, String)]", "let kvs = [(1, \"a\")]", mainUnit]
      -- the raw blocks use arrow notation and `then group`; a file cannot turn Arrows on yet
      ["-XArrows", "-XTransformListComp", "-XRankNTypes", noSignatures, unused, "-Wno-unused-matches"]
  ]

-- | Examples that are not compiled this way, with the reason.
unstubbed :: [(String, String)]
unstubbed =
  [ ("modules.curly", "a module header that imports modules which do not exist (parsed by GHC only)")
  , ("program.curly", "compiled and run as a program")
  ]
