{-# LINE 1 "modules.curly" #-}
{-# LANGUAGE ExplicitNamespaces, LexicalNegation, PackageImports, PatternSynonyms #-}{-# COLUMN 1 #-}module Data.Queue (
  Queue, empty, push,
  Shape(..), Color(Red, Green),
  module Data.Foldable,
  pattern Empty, type (+++)
) where {

import Data.List (sortBy, nub);
import qualified Data.Map.Strict as M;
import Data.Maybe hiding (fromJust);
import "containers" Data.Set (Set);
import {-# SOURCE #-} Foo.Types (T);
import safe Foo as F
}
