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
-- This module has no dependency on GHC.
module Curly.FromHs.Fixity
  ( Assoc (..)
  , Fix (..)
  , defaultFix
  , FixityDb
  , builtinFixities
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

-- | Operators of base and of a few packages that are used everywhere.  Only
-- names whose fixity is the same in every well-known package that exports
-- them are listed (for instance @.=@ is @infix 4@ in lens and @infixr 8@ in
-- aeson: not listed); where packages disagree but stay on the same side of
-- 6, one of the declarations is given.  Functions of base that are commonly
-- written in backquotes and have no fixity declaration are listed with the
-- default fixity.
builtinFixities :: FixityDb
builtinFixities = M.fromList (concatMap entry table)
  where
    entry (a, p, names) = [(n, Fix p a) | n <- T.words names]
    table =
      [ (AssocR, 9, ".")
      , (AssocL, 9, "!! ! !? // \\\\")
      , (AssocR, 8, "^ ^^ ** .^.")
      , (AssocL, 8, "shift rotate shiftL shiftR rotateL rotateR unsafeShiftL unsafeShiftR .<<. .>>. !<<. !>>. ^. ^? ^.. ^?!")
      , (AssocL, 7, "* / quot rem div mod % .&.")
      , (AssocR, 7, "<.>")
      , (AssocL, 6, "+ - xor")
      , (AssocR, 6, "<>")
      , (AssocN, 6, ":+")
      , (AssocR, 5, ": ++ :| <| >< </> +:+")
      , (AssocL, 5, ".|. |>")
      , (AssocN, 4, "== /= < <= >= > elem notElem === =/=")
      , (AssocL, 4, "<$> <$ $> <*> *> <* <**> <$!>")
      , (AssocR, 4, ".~ %~ ?~ +~ -~ *~ <>~")
      , (AssocR, 3, "&& *** &&&")
      , (AssocL, 3, "<|>")
      , (AssocR, 2, "|| +++ |||")
      , (AssocL, 1, ">> >>= & <&>")
      , (AssocR, 1, "=<< >=> <=< .&&. .||.")
      , (AssocN, 1, "shouldBe shouldSatisfy shouldReturn shouldNotBe @?= @=? @?")
      , (AssocR, 0, "$ $! seq $!! deepseq ==>")
      , (AssocL, 0, "on")
      , (AssocN, 0, "<?>")
        -- no fixity declaration in base: infixl 9
      , (AssocL, 9, "isPrefixOf isSuffixOf isInfixOf isSubsequenceOf max min compare const divMod quotRem \
                    \union intersect lookup zip zipWith map filter fmap mappend replicate take drop splitAt \
                    \div' mod' subtract gcd lcm either maybe flip asTypeOf until")
      , (AssocR, 1, "<<< >>>")
      ]
