-- |
-- Module      : Curly.FromHs.Fixity
-- Description : The fixity database and the scope of Haskell 2010 negation
--
-- GHC's parser attaches a negation to the operand that follows it; what it
-- negates is decided by the renamer from the fixities of the operators to its
-- right.  curly's negation always applies to the one operand that follows
-- (@LexicalNegation@), so from-hs has to find the Haskell 2010 scope itself
-- and write the parentheses.
--
-- Haskell 2010 negation behaves like a prefix operator of precedence 6: it
-- takes the whole chain of operators of precedence above 6 to its right and
-- stops at the first operator of precedence 6 or lower.  An operator whose
-- precedence is not known, met before the scope has ended, makes the scope
-- undecidable: from-hs does not guess (the module is left as @.hs@).
--
-- Which fixity a name has is decided from the imports of the module
-- ('resolveFixity'): the built-in table says which modules export an
-- operator, and an operator gets a fixity from the table only if an import
-- can bring it into scope.
--
-- This module has no dependency on GHC.
module Curly.FromHs.Fixity
  ( Assoc (..)
  , Fix (..)
  , defaultFix
  , FixityDb
  , builtinFixities
  , ImportView (..)
  , ImportItems (..)
  , Resolution (..)
  , resolveFixity
  , parseFixityFile
  , NegScope (..)
  , negationScope
  ) where

import Data.Char (isDigit)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T

data Assoc = AssocL | AssocR | AssocN
  deriving (Eq, Show)

data Fix = Fix !Int !Assoc
  deriving (Eq, Show)

-- | The fixity of an operator that has no fixity declaration.
defaultFix :: Fix
defaultFix = Fix 9 AssocL

-- | By unqualified name: a symbol, or the identifier that is written in
-- backquotes.
type FixityDb = M.Map Text Fix

-- | The result for one negation: how many of the operators to its right
-- belong to the negated expression.
data NegScope
  = NegScope !Int
  | NegUnknown !Int   -- ^ the operator at this index (counted from the negation) decides and is not known
  deriving (Eq, Show)

-- | @negationScope fixities@: @fixities@ are the operators to the right of
-- the negated operand, in order; 'Nothing' is an operator of unknown fixity.
negationScope :: [Maybe Fix] -> NegScope
negationScope = go 0
  where
    go n [] = NegScope n
    go n (Nothing : _) = NegUnknown n
    go n (Just (Fix p _) : rest)
      | p > 6 = go (n + 1) rest
      | otherwise = NegScope n

-- | A file of fixity declarations, one per line, in Haskell notation
-- (@infixl 6 +., -.@; backquoted identifiers allowed; @--@ comments).
parseFixityFile :: Text -> Either String FixityDb
parseFixityFile src = M.fromList . concat <$> mapM line (zip [1 :: Int ..] (T.lines src))
  where
    line (n, l) = case T.words (T.replace "," " " (fst (T.breakOn "--" l))) of
      [] -> Right []
      (kw : rest) | Just a <- assoc kw -> case rest of
        (p : ops) | T.all isDigit p, not (null ops) -> Right [(unquote o, Fix (read (T.unpack p)) a) | o <- ops]
        ops | not (null ops) -> Right [(unquote o, Fix 9 a) | o <- ops]
        _ -> bad n
      _ -> bad n
    bad n = Left ("line " ++ show n ++ ": expected `infixl|infixr|infix [precedence] operators`")
    assoc kw = lookup kw [("infixl", AssocL), ("infixr", AssocR), ("infix", AssocN)]
    unquote o = T.dropAround (== '`') o

-- | The built-in table: operators of base and of a few packages that are
-- used everywhere, each with the modules that are known to export it.  A
-- name can be listed several times, with different fixities for different
-- modules (@.&.@ of "Data.Bits" and of "Test.QuickCheck").  Functions that
-- are commonly written in backquotes and have no fixity declaration are
-- listed with the default fixity.  A row without modules describes a name
-- wherever it comes from.
builtinTable :: [([Text], Fix, [Text])]
builtinTable = [(T.words ms, Fix p a, T.words names) | (ms, a, p, names) <- rows]
  where
    rows =
      [ ("Prelude Data.Function Control.Category", AssocR, 9, ".")
      , ("Prelude Data.List Data.List.NonEmpty", AssocL, 9, "!!")
      , ("Prelude", AssocR, 8, "^ ^^ **")
      , ("Prelude", AssocL, 7, "* / quot rem div mod")
      , ("Prelude", AssocL, 6, "+ -")
      , ("Prelude Data.List", AssocR, 5, "++")
      , ("Prelude Data.List Data.Foldable", AssocN, 4, "elem notElem")
      , ("Prelude Data.Eq Data.Ord", AssocN, 4, "== /= < <= >= >")
      , ("Prelude Data.Functor Control.Applicative", AssocL, 4, "<$> <$ <*> *> <*")
      , ("Prelude Data.Semigroup Data.Monoid", AssocR, 6, "<>")
      , ("Prelude Data.Bool", AssocR, 3, "&&")
      , ("Prelude Data.Bool", AssocR, 2, "||")
      , ("Prelude Control.Monad", AssocL, 1, ">> >>=")
      , ("Prelude Control.Monad", AssocR, 1, "=<<")
      , ("Prelude Data.Function", AssocR, 0, "$")
      , ("Prelude", AssocR, 0, "$! seq")
        -- no fixity declaration: infixl 9
      , ("Prelude", AssocL, 9, "max min compare const divMod quotRem lookup zip zipWith map filter fmap mappend \
                               \replicate take drop splitAt subtract gcd lcm either maybe flip asTypeOf until \
                               \atan2 logBase mapM mapM_ foldr foldl foldMap traverse concatMap span dropWhile \
                               \takeWhile iterate all any showsPrec")
      , ("Data.List", AssocN, 5, "\\\\")
      , ("Data.List", AssocL, 9, "!? isPrefixOf isSuffixOf isInfixOf isSubsequenceOf union intersect insert delete \
                                 \elemIndex partition")
      , ("Data.Function", AssocL, 1, "&")
      , ("Data.Function", AssocL, 0, "on")
      , ("Data.Functor", AssocL, 1, "<&>")
      , ("Data.Functor", AssocL, 4, "$>")
      , ("Control.Monad", AssocR, 1, ">=> <=<")
      , ("Control.Monad", AssocL, 4, "<$!>")
      , ("Control.Applicative", AssocL, 3, "<|>")
      , ("Control.Applicative", AssocL, 4, "<**>")
      , ("Data.Bits", AssocL, 8, "shift rotate shiftL shiftR rotateL rotateR unsafeShiftL unsafeShiftR .<<. .>>. !<<. !>>.")
      , ("Data.Bits", AssocL, 7, ".&.")
      , ("Data.Bits", AssocL, 6, "xor .^.")
      , ("Data.Bits", AssocL, 5, ".|.")
      , ("Data.Bits", AssocL, 9, "testBit setBit clearBit complementBit")
      , ("Control.Arrow", AssocR, 3, "*** &&&")
      , ("Control.Arrow", AssocR, 2, "+++ |||")
      , ("Control.Arrow", AssocR, 5, "<+>")
      , ("Control.Arrow Control.Category", AssocR, 1, "<<< >>>")
      , ("Data.Ratio", AssocL, 7, "%")
      , ("Data.Complex", AssocN, 6, ":+")
      , ("Data.List.NonEmpty", AssocR, 5, ":| <|")
      , ("Data.Fixed", AssocL, 9, "div' mod'")
        -- containers, array, vector
      , ("Data.Sequence", AssocR, 5, "<| >< :<|")
      , ("Data.Sequence", AssocL, 5, "|> :|>")
      , ("Data.Map Data.Map.Strict Data.Map.Lazy Data.IntMap Data.IntMap.Strict Data.IntMap.Lazy Data.Set Data.IntSet"
        , AssocL, 9, "\\\\")
      , ("Data.Map Data.Map.Strict Data.Map.Lazy Data.IntMap Data.IntMap.Strict Data.IntMap.Lazy Data.Array \
         \Data.Array.IArray Data.Array.Unboxed Data.Vector Data.Vector.Unboxed Data.Vector.Storable \
         \Data.HashMap.Strict Data.HashMap.Lazy", AssocL, 9, "! !?")
      , ("Data.Array Data.Array.IArray Data.Array.Unboxed Data.Vector Data.Vector.Unboxed Data.Vector.Storable"
        , AssocL, 9, "//")
        -- filepath, deepseq
      , ("System.FilePath System.FilePath.Posix System.FilePath.Windows", AssocR, 5, "</>")
      , ("System.FilePath System.FilePath.Posix System.FilePath.Windows", AssocR, 7, "<.> -<.>")
      , ("Control.DeepSeq", AssocR, 0, "$!! deepseq")
        -- pretty printers
      , ("Text.PrettyPrint Text.PrettyPrint.HughesPJ", AssocL, 6, "<+>")
      , ("Prettyprinter Data.Text.Prettyprint.Doc", AssocR, 6, "<+>")
        -- lens, microlens
      , ("Control.Lens Control.Lens.Operators Lens.Micro Lens.Micro.Platform", AssocL, 8, "^. ^? ^.. ^?!")
      , ("Control.Lens Control.Lens.Operators Lens.Micro Lens.Micro.Platform", AssocR, 4, ".~ %~ ?~ +~ -~ *~ <>~")
      , ("Control.Lens Control.Lens.Operators Lens.Micro Lens.Micro.Platform", AssocL, 1, "& <&>")
      , ("Control.Lens Control.Lens.Operators Lens.Micro.Mtl Lens.Micro.Platform", AssocN, 4, ".= %= += -= *= ?=")
      , ("Data.Aeson Data.Aeson.Types", AssocR, 8, ".=")
        -- test libraries
      , ("Test.Hspec Test.Hspec.Expectations", AssocN, 1, "shouldBe shouldSatisfy shouldReturn shouldNotBe \
                                                         \shouldContain shouldMatchList shouldThrow shouldStartWith shouldEndWith")
      , ("Test.HUnit Test.Tasty.HUnit", AssocN, 1, "@?= @=? @?")
      , ("Test.QuickCheck Test.Tasty.QuickCheck", AssocR, 0, "==>")
      , ("Test.QuickCheck Test.Tasty.QuickCheck", AssocR, 1, ".&. .&&. .||.")
      , ("Test.QuickCheck Test.Tasty.QuickCheck", AssocN, 4, "=== =/=")
        -- parser combinators
      , ("Text.Parsec Text.ParserCombinators.Parsec Text.Megaparsec Data.Attoparsec.Text Data.Attoparsec.ByteString \
         \Data.Attoparsec.Combinator", AssocN, 0, "<?>")
      , ("Text.Parsec Text.ParserCombinators.Parsec", AssocR, 1, "<|>")
      , ("", AssocR, 5, "+:+")
      ]

-- | The table by unqualified name, for a name that is listed with one
-- fixity only.
builtinFixities :: FixityDb
builtinFixities = M.mapMaybe single byName
  where
    single fs = case fs of
      (f : rest) | all (== f) rest -> Just f
      _ -> Nothing

byName :: M.Map Text [Fix]
byName = M.fromListWith (flip (++)) [(n, [f]) | (_, f, names) <- builtinTable, n <- names]

byModule :: M.Map (Text, Text) Fix
byModule = M.fromList [((m, n), f) | (ms, f, names) <- builtinTable, m <- ms, n <- names]

-- | The operators of the Prelude are all in the table: a name that is not
-- listed for it does not come from it.
completeModules :: [Text]
completeModules = ["Prelude"]

-- | What one import declaration lets through.
data ImportItems
  = ImportAll
  | ImportOnly [Text] Bool   -- ^ the names of the list, sub-items included; whether an item is @T(..)@
  | ImportHiding [Text]
  deriving (Eq, Show)

-- | An import declaration, as far as names are concerned.
data ImportView = ImportView
  { ivModule    :: Text
  , ivAlias     :: Text     -- ^ the qualifier that names it: the @as@ name, or the module name
  , ivQualified :: Bool
  , ivItems     :: ImportItems
  } deriving (Eq, Show)

data Resolution
  = Resolved Fix
  | NotKnown           -- ^ in scope from somewhere, with a fixity the table does not have
  | Conflicting        -- ^ the candidates fall on both sides of the precedence of negation
  | Replaced           -- ^ hidden from the module the table has it for: it is another operator of that name
  | NotVisible         -- ^ no import brings the name into scope
  deriving (Eq, Show)

-- | The fixity of an imported name.  @qualifier@ is the module qualifier it
-- is written with, if any.
--
-- * An import of a module that the table lists for the name, and that lets
--   the name through, decides.
-- * Otherwise the name can only come from a module the table knows nothing
--   about (a re-export, a custom prelude).  It gets the fixity the table
--   has for the name, unless an import explicitly hides the name from a
--   module the table lists for it: then it is a different operator.
-- * Where several fixities are possible, the name is resolved if they agree
--   on what matters for negation, whether the precedence is above 6.
resolveFixity :: [ImportView] -> Maybe Text -> Text -> Resolution
resolveFixity views qualifier name
  | name == ":" = Resolved (Fix 5 AssocR)
  | not (null definite) = agree definite
  | null possible = NotVisible
  | hidden = Replaced
  | otherwise = maybe NotKnown agree (M.lookup name byName)
  where
    inScope = [v | v <- views, maybe (not (ivQualified v)) (== ivAlias v) qualifier]
    lets v = case ivItems v of
      ImportAll -> True
      ImportOnly names dots -> name `elem` names || (dots && not (ivModule v `elem` completeModules && not listed))
        where listed = M.member (ivModule v, name) byModule
      ImportHiding names -> name `notElem` names
    definite = [f | v <- inScope, lets v, Just f <- [M.lookup (ivModule v, name) byModule]]
    possible = [v | v <- inScope, lets v, ivModule v `notElem` completeModules]
    hidden = or [True | v <- inScope, ImportHiding names <- [ivItems v], name `elem` names, M.member (ivModule v, name) byModule]
    agree fs = case fs of
      (f : rest) | all (\g -> above g == above f) rest -> Resolved f
      _ -> Conflicting
    above (Fix p _) = p > 6
