-- |
-- Module      : Curly.Emit.Type
-- Description : Emission of types and of names
--
-- Type syntax is Haskell's with three changes: application is written
-- @T\<a, b>@, the kind annotation is @:@, and the promoted cons is @'::@.
-- The emitter drops the angle brackets and commas and parenthesises an
-- argument where Haskell's juxtaposition needs it.
module Curly.Emit.Type
  ( TypeCtx (..)
  , emitType
  , emitName
  , nameText
  , rawParens
  , copyChildren
  , isComma
  , dropsTrailingComma
  ) where

import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Emit.Monad
import Curly.Emit.Piece
import Curly.Emit.Raw
import Curly.Position
import Curly.Token

-- | Where a type stands, which decides whether it needs parentheses.
data TypeCtx
  = TyAny       -- ^ anywhere a full type is allowed
  | TyOperand   -- ^ left of an arrow, operand of a type operator, a context (Haskell's @btype@)
  | TyArg       -- ^ argument of an application (Haskell's @atype@)
  deriving (Eq, Ord, Show)

emitType :: TypeCtx -> Node -> E ()
emitType ctx n
  | needsParens = parens (go n)
  | otherwise = go n
  where
    needsParens = case nodeKind n of
      KTFun -> ctx /= TyAny
      KTForall -> ctx /= TyAny
      KTQual -> ctx /= TyAny
      KTInfix -> ctx == TyArg
      KTApp -> ctx == TyArg
      KTKindApp -> ctx == TyArg
      _ -> False

go :: Node -> E ()
go n = case nodeKind n of
  KTVar -> mapM_ nameTok (childTokens n)
  KTApp -> mapM_ app (nodeChildren n)
  KTypeArgs -> mapM_ arg (nodeChildren n)
  KTypeArg -> parens (copyChildren (emitType TyAny) n)
  KTFun -> operands TyOperand TyAny
  KTQual -> operands TyOperand TyAny
  KTInfix -> operands TyOperand TyOperand
  KTKindApp -> mapM_ kindApp (zip [0 :: Int ..] (nodeChildren n))
  KTPromoted -> copyChildren (emitType TyArg) n
  KTRaw -> mapM_ rawParens (childTokens n)
  -- the multiplicity of a linear arrow touches its `%`
  KTMult -> copyChildren (emitType TyArg) n
  -- the body of a splice is an expression
  KTSplice -> copyChildren emitExprNode n
  _ -> copyChildren (emitType TyAny) n
  where
    app c = case c of
      CNode h | nodeKind h == KTypeArgs -> go h
              -- `T@k<a>` is `T @k a`: the kind application is part of the chain
              | nodeKind h == KTKindApp -> emitType TyOperand h
              | otherwise -> emitType TyArg h
      CTok t -> tok t
    arg c = case c of
      CNode a -> emitType TyArg a
      CTok t -> dropTok t   -- the angle brackets and the commas
    -- all operand nodes but the last in one context, the last in another
    operands ctxInit ctxLast =
      let nodes = filter ((/= KTMult) . nodeKind) (childNodes n)
          lastIx = length nodes - 1
          walk _ [] = pure ()
          walk i (CTok t : rest) = tok t >> walk i rest
          walk i (CNode c : rest)
            | nodeKind c == KTMult = go c >> walk i rest
            | otherwise = emitType (if i == lastIx then ctxLast else ctxInit) c >> walk (i + 1 :: Int) rest
      in walk 0 (nodeChildren n)
    kindApp (i, c) = case c of
      CNode h -> emitType (if i == 0 then TyOperand else TyArg) h
      CTok t | tokIsSym "@" t -> typeAppAt t
             | otherwise -> tok t

-- | The @\@@ of a type application.  It is tight in curly and must be a
-- prefix occurrence in Haskell (E4): the layout pass separates it from the
-- function with a blank or a pragma.
typeAppAt :: Token -> E ()
typeAppAt = tokWith (\p -> p { pcGlue = False, pcPrefix = True, pcGlueNext = True })

-- | Copy a node: tokens as they are, child nodes through the given action.
-- A comma directly before the closing bracket is dropped in the lists that
-- allow one.
copyChildren :: (Node -> E ()) -> Node -> E ()
copyChildren f n = walk (nodeChildren n)
  where
    trailing = dropsTrailingComma (nodeKind n)
    walk cs = case cs of
      (CTok c : rest@(CTok close : _)) | trailing, isComma c, isCloser (tokKind close) -> dropTok c >> walk rest
      (CTok t : rest) -> tok t >> walk rest
      (CNode c : rest) -> f c >> walk rest
      [] -> pure ()

isComma :: Token -> Bool
isComma = tokIs TkComma

-- | Node kinds whose comma-separated list may end in a comma that Haskell
-- does not accept.  Tuples are not among them: there a comma before the
-- parenthesis makes a tuple section.
dropsTrailingComma :: NodeKind -> Bool
dropsTrailingComma k = k `elem`
  [ KEntityList, KSubList, KEList, KERecordCon, KERecordUpdate, KPRecord, KPList, KFieldDeclList
  , KTList, KDeriving, KDDefault, KPatSynArgs ]

-- | A name in a binding or reference position that is not an expression
-- operand: 'KName' (an identifier, possibly escaped) or 'KParenOp'.
emitName :: Node -> E ()
emitName n = mapM_ one (nodeChildren n)
  where
    one c = case c of
      CTok t -> nameTok t
      CNode m -> emitName m

-- | The Haskell spelling of a name node, for the copy of a function name
-- that follows a synthesized signature.
nameText :: Node -> Text
nameText n = T.concat [ if tokKind t == TkBacktick then backtickBody t else respell t | t <- nodeTokens n ]

-- | A raw block in expression, type or pattern position: the
-- delimiters become parentheses and the content stays where it is.  A block
-- that spans lines must start at its source column, or the layout of the
-- Haskell inside it breaks; that is a correctness requirement (E2).
rawParens :: Token -> E ()
rawParens t = do
  let parts = splitRaw (tokText t)
      content = blankFinalComment (rawContent parts)
      start = advanceText (rawOpen parts) (spanStart (tokSpan t))
  dropTok t
  lead "("
  emitPiece (piece content (posLine start, posCol start)) { pcForce = T.any (== '\n') content }
  trail ")"
