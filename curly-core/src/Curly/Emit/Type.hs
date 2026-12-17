-- |
-- Module      : Curly.Emit.Type
-- Description : The tree walk: types and names
--
-- Types differ from Haskell in their application (@Map\<k, v>@), in function
-- types with several parameters (@(a, b) -> c@) and in the binders of a
-- @forall@.
module Curly.Emit.Type
  ( TypeCtx (..)
  , emitType
  , emitName
  , nameText
  , copyChildren
  , isComma
  , sepByTrail
  , emitBinders
  , freeTyVars
  , binderNames
  ) where

import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Emit.Monad
import Curly.Emit.Piece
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
      _ -> False

go :: Node -> E ()
go n = case nodeKind n of
  KTVar -> mapM_ nameTok (childTokens n)
  KTCon -> mapM_ nameTok (childTokens n)
  KTApp -> mapM_ (emitType TyArg) (childNodes n)
  KTypeArgs -> do
    mapM_ dropTok (childTokens n)
    mapM_ (emitType TyArg) (childNodes n)
  KTypeArg -> parens (copyChildren (emitType TyAny) n)
  KTFun -> case nodeChildren n of
    [CNode a, CTok arrow, CNode r] -> do
      let params = if nodeKind a == KTTuple then childNodes a else [a]
      mapM_ dropTok (if nodeKind a == KTTuple then childTokens a else [])
      mapM_ (\p -> emitType TyOperand p >> trail "->") (init params)
      mapM_ (emitType TyOperand) (take 1 (reverse params))
      tok arrow
      emitType TyAny r
    _ -> copyChildren (emitType TyAny) n
  KTQual -> operands TyOperand TyAny
  KTInfix -> operands TyOperand TyOperand
  KTForall -> do
    mapM_ dropTok (childTokens n)
    mapM_ (\c -> if nodeKind c == KGenerics then emitBinders [] c else emitType TyAny c) (childNodes n)
  KTPromoted -> promoted
  -- the body of a splice is an expression
  KTSplice -> copyChildren emitExprNode n
  _ -> copyChildren (emitType TyAny) n
  where
    -- all operand nodes but the last in one context, the last in another
    operands ctxInit ctxLast =
      let lastIx = length (childNodes n) - 1
          walk _ [] = pure ()
          walk i (CTok t : rest) = operator t >> walk i rest
          walk i (CNode c : rest) = emitType (if i == lastIx then ctxLast else ctxInit) c >> walk (i + 1 :: Int) rest
      in walk 0 (nodeChildren n)
    operator t
      | isSymbolKind (tokKind t) = tokWith (\p -> p { pcGlue = False, pcGlueNext = False, pcPrefix = True, pcSepNext = True }) t
      | otherwise = tok t
    -- `'[a, b]` is copied, `'[a, ...as]` is `(a ': as)`
    promoted = case childNodes n of
      [l] | nodeKind l == KTList, any (tokIs TkSpread) (childTokens l) -> do
              mapM_ dropTok (childTokens n ++ childTokens l)
              parens (sepByTrail "':" (map (emitType TyArg) (childNodes l)))
          | nodeKind l == KTList, firstIsChar l -> do
              mapM_ tok (childTokens n)
              trail "[ "
              mapM_ dropTok (childTokens l)
              sepByTrail "," (map (emitType TyAny) (childNodes l))
              trail "]"
      _ -> copyChildren (emitType TyAny) n
    firstIsChar l = any ((== KTLit) . nodeKind) (take 1 (childNodes l))

-- | @\<a, b: k>@ as @forall x a (b :: k).@; the extra variables come first.
emitBinders :: [Text] -> Node -> E ()
emitBinders extra g = do
  trail (T.unwords ("forall" : extra))
  mapM_ dropTok (childTokens g)
  mapM_ binder (childNodes g)
  emitPiece (trailPiece ".") { pcGlue = True, pcSepNext = True }
  where
    binder b
      | any (tokIsSym ":") (childTokens b) = parens (copyChildren part b)
      | otherwise = copyChildren part b
    part p | isTypeKind (nodeKind p) = emitType TyAny p
           | otherwise = emitName p

-- | Separate the actions by a synthesized token.
sepByTrail :: Text -> [E ()] -> E ()
sepByTrail s as = case as of
  [] -> pure ()
  [a] -> a
  (a : rest) -> a >> trail s >> sepByTrail s rest

-- | Copy a node: tokens as they are, child nodes through the given action.
-- A comma directly before the closing bracket is dropped.
copyChildren :: (Node -> E ()) -> Node -> E ()
copyChildren f n = walk (nodeChildren n)
  where
    walk cs = case cs of
      (CTok c : rest@(CTok close : _)) | isComma c, isCloser (tokKind close), nodeKind n /= KTTupleCon, nodeKind n /= KETupleCon ->
        dropTok c >> walk rest
      (CTok t : rest) -> tok t >> walk rest
      (CNode c : rest) -> f c >> walk rest
      [] -> pure ()

isComma :: Token -> Bool
isComma = tokIs TkComma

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

-- | The type variables free in some types.  Variables of a kind come first,
-- the others in the order they are first written.
freeTyVars :: [Node] -> [Text]
freeTyVars ns = nub (concatMap kinds ns ++ concatMap types ns)
  where
    types n = case nodeKind n of
      KTVar -> name n
      KTForall -> inForall (concatMap types (rest n)) n
      _ -> concatMap types (childNodes n)
    kinds n = case nodeKind n of
      k | k `elem` [KTypeArg, KTKindSig] -> concatMap kinds (childNodes n) ++ concatMap types (drop 1 (childNodes n))
      KTForall -> inForall (concatMap kinds (rest n)) n
                  ++ concat [types t | g <- childNodes n, nodeKind g == KGenerics, b <- childNodes g, t <- drop 1 (childNodes b)]
      _ -> concatMap kinds (childNodes n)
    rest n = [c | c <- childNodes n, nodeKind c /= KGenerics]
    inForall vs n = vs \\\ concat [binderNames g | g <- childNodes n, nodeKind g == KGenerics]
    xs \\\ ys = filter (`notElem` ys) xs
    name n = [if tokKind t == TkBacktick then backtickBody t else tokText t | t <- childTokens n]

-- | The variables a binder list declares.
binderNames :: Node -> [Text]
binderNames g = [nameText v | b <- childNodes g, nodeKind b == KTvBind, v <- take 1 (childNodes b)]
