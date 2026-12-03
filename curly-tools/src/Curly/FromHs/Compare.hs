{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- |
-- Module      : Curly.FromHs.Compare
-- Description : The round-trip comparer
--
-- @H → curly → H'@: both Haskell files are parsed with GHC's parser and the
-- two trees are compared after the normalization below, with source
-- positions and exact-print annotations blanked ('showAstData').
--
-- The normalization follows the shape of what the emitter writes:
--
-- * Parentheses are removed, except where the parser's tree would not tell
--   the two readings apart without them: the parser does not resolve
--   fixities and nests operator chains to the left in expressions and
--   patterns and to the right in types, so a parenthesized chain as the left
--   (right, in types) operand of an operator is kept.
-- * @let ds in e@ is a block: it becomes a @do@; a @do@ or @let@ that ends a
--   @do@ continues it; adjacent @let@ statements are one group.
-- * A negated numeric literal and a negative literal are the same.
-- * A function defined in infix form is the same as in prefix form; so is a
--   pattern synonym.
-- * @import M qualified@ is @import qualified M@.
-- * Layout information (virtual or explicit braces) is dropped.
--
-- The original file is read under Haskell 2010 negation and the generated
-- one under @LexicalNegation@.  Before comparing, the negations of the
-- original are rescoped with the decisions from-hs took (the comparer does
-- not redo the fixity analysis; the end-to-end tests check those decisions
-- against GHC itself).
module Curly.FromHs.Compare
  ( compareModules
  , normalizedAst
  ) where

import Data.Data (Data, cast, dataTypeOf, fromConstr, gmapT, indexConstr, typeOf)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Typeable (Typeable, eqT, tyConName, typeRepTyCon, (:~:) (..))

import GHC.Data.Bag (unionBags)
import GHC.Hs
import GHC.Hs.Dump (BlankEpAnnotations (..), BlankSrcSpan (..), showAstData)
import GHC.Types.Basic (Boxity (..))
import GHC.Types.Fixity (LexicalFixity (..))
import GHC.Types.SourceText
import GHC.Types.SrcLoc
import GHC.Utils.Outputable (showSDocUnsafe)

import Curly.FromHs.Parse (spanStart)

-- ---------------------------------------------------------------------------
-- Generic traversals

mkT :: forall a b. (Typeable a, Typeable b) => (b -> b) -> a -> a
mkT f = case eqT :: Maybe (a :~: b) of
  Just Refl -> f
  Nothing -> id

-- | Bottom-up.
everywhere :: (forall d. Data d => d -> d) -> (forall d. Data d => d -> d)
everywhere f = go
  where
    go :: forall d. Data d => d -> d
    go = f . gmapT go

-- | Drop every exact-print annotation ('showAstData' blanks only some of them).
blankAnns :: forall d. Data d => d -> d
blankAnns x
  | tyConName (typeRepTyCon (typeOf x)) == "EpAnn" = fromConstr (indexConstr (dataTypeOf x) 2)
  | otherwise = gmapT blankAnns x

-- ---------------------------------------------------------------------------
-- Negation

type Chain = (LHsExpr GhcPs, [(LHsExpr GhcPs, LHsExpr GhcPs)])

flatten :: LHsExpr GhcPs -> Chain
flatten e = case unLoc e of
  OpApp _ l op r -> let (first, rest) = flatten l in (first, rest ++ [(op, r)])
  _ -> (e, [])

leftNest :: Chain -> LHsExpr GhcPs
leftNest (first, rest) = foldl (\acc (op, r) -> noLocA (OpApp noAnn acc op r)) first rest

-- | Give every Haskell 2010 negation the scope from-hs decided for it: the
-- negation and the operators it takes become @-(…)@.
rescope :: M.Map (Int, Int) Int -> (forall d. Data d => d -> d)
rescope scopes = go
  where
    go :: forall d. Data d => d -> d
    go x = case cast x of
      Just (e :: LHsExpr GhcPs) -> fromMaybe x (cast (chain e))
      Nothing -> gmapT go x
    chain :: LHsExpr GhcPs -> LHsExpr GhcPs
    chain e = case unLoc e of
      OpApp{} -> leftNest (build (flatten e))
      NegApp{} -> leftNest (build (e, []))
      _ -> L (getLoc e) (gmapT go (unLoc e))
    build :: Chain -> Chain
    build (first, rest) = case unLoc first of
      NegApp x inner s ->
        let k = fromMaybe 0 (spanStart (getLocA first) >>= \p -> M.lookup p scopes)
            (inside, after) = splitAt k rest
            body = leftNest (build (inner, inside))
            neg = L (getLoc first) (NegApp x (if k > 0 then par body else body) s)
        in (neg, continue after)
      _ -> (chain first, continue rest)
    continue [] = []
    continue ((op, e) : more) = let (e', more') = build (e, more) in (op, e') : more'
    par b = noLocA (HsPar noAnn (L NoTokenLoc HsTok) b (L NoTokenLoc HsTok))

-- ---------------------------------------------------------------------------
-- Normalization

stripParE :: LHsExpr GhcPs -> LHsExpr GhcPs
stripParE e = case unLoc e of
  HsPar _ _ inner _ -> stripParE inner
  _ -> e

-- Pass 1: remember the parentheses that carry structure, as one-tuples
-- (which no source can contain).
markE :: HsExpr GhcPs -> HsExpr GhcPs
markE e = case e of
  OpApp x l op r | HsPar{} <- unLoc l, OpApp{} <- unLoc (stripParE l) ->
    OpApp x (noLocA (ExplicitTuple noAnn [Present noAnn (stripParE l)] Boxed)) op r
  _ -> e

markP :: Pat GhcPs -> Pat GhcPs
markP p = case p of
  ConPat x c (InfixCon l r) | ParPat{} <- unLoc l, ConPat _ _ InfixCon{} <- unLoc (stripParP l) ->
    ConPat x c (InfixCon (noLocA (TuplePat noAnn [stripParP l] Boxed)) r)
  _ -> p

stripParP :: LPat GhcPs -> LPat GhcPs
stripParP p = case unLoc p of
  ParPat _ _ inner _ -> stripParP inner
  _ -> p

markT :: HsType GhcPs -> HsType GhcPs
markT t = case t of
  HsOpTy x prom l op r | HsParTy{} <- unLoc r, HsOpTy{} <- unLoc (stripParT r) ->
    HsOpTy x prom l op (noLocA (HsTupleTy noAnn HsBoxedOrConstraintTuple [stripParT r]))
  _ -> t

stripParT :: LHsType GhcPs -> LHsType GhcPs
stripParT t = case unLoc t of
  HsParTy _ inner -> stripParT inner
  _ -> t

-- Pass 2.
normE :: LHsExpr GhcPs -> LHsExpr GhcPs
normE le@(L l e) = case e of
  HsPar _ _ inner _ -> inner
  HsLet _ _ binds _ body ->
    L l (mkDo [noLocA (LetStmt noAnn binds), noLocA (BodyStmt noExtField body noExtField noExtField)])
  HsDo x (DoExpr Nothing) (L _ stmts) -> L l (HsDo x (DoExpr Nothing) (noLocA (canonStmts stmts)))
  NegApp _ (L _ (HsOverLit x (OverLit ox v))) _ | Just v' <- negLit v -> L l (HsOverLit x (OverLit ox v'))
  _ -> le
  where
    mkDo stmts = HsDo noAnn (DoExpr Nothing) (noLocA (canonStmts stmts))

negLit :: OverLitVal -> Maybe OverLitVal
negLit v = case v of
  HsIntegral (IL src False n) -> Just (HsIntegral (IL (neg src) True (negate n)))
  HsFractional fl | not (fl_neg fl) -> Just (HsFractional fl { fl_text = neg (fl_text fl), fl_neg = True, fl_signi = negate (fl_signi fl) })
  _ -> Nothing
  where
    neg s = case s of
      SourceText t -> SourceText ('-' : t)
      NoSourceText -> NoSourceText

-- | A @do@ that ends a @do@ continues it; adjacent @let@s are one group.
canonStmts :: [ExprLStmt GhcPs] -> [ExprLStmt GhcPs]
canonStmts = merge . splice
  where
    splice stmts = case reverse stmts of
      (L _ s : before) | Just inner <- tailDo s -> reverse before ++ inner
      _ -> stmts
    tailDo s = case s of
      BodyStmt _ (L _ (HsDo _ (DoExpr Nothing) (L _ inner))) _ _ -> Just inner
      LastStmt _ (L _ (HsDo _ (DoExpr Nothing) (L _ inner))) _ _ -> Just inner
      _ -> Nothing
    merge (L l (LetStmt x (HsValBinds bx (ValBinds vx b1 s1))) : L _ (LetStmt _ (HsValBinds _ (ValBinds _ b2 s2))) : rest) =
      merge (L l (LetStmt x (HsValBinds bx (ValBinds vx (unionBags b1 b2) (s1 ++ s2)))) : rest)
    merge (s : rest) = s : merge rest
    merge [] = []

normP :: LPat GhcPs -> LPat GhcPs
normP lp@(L l p) = case p of
  ParPat _ _ inner _ -> inner
  NPat x (L ll (OverLit ox v)) (Just _) eq | Just v' <- negLit v -> L l (NPat x (L ll (OverLit ox v')) Nothing eq)
  _ -> lp

normT :: LHsType GhcPs -> LHsType GhcPs
normT lt = case unLoc lt of
  HsParTy _ inner -> inner
  _ -> lt

normCtxt :: HsMatchContext GhcPs -> HsMatchContext GhcPs
normCtxt c = case c of
  FunRhs f _ s -> FunRhs f Prefix s
  _ -> c

-- A pattern synonym with an infix head is the same as with a prefix head.
normPatSyn :: PatSynBind GhcPs GhcPs -> PatSynBind GhcPs GhcPs
normPatSyn b = case psb_args b of
  InfixCon l r -> b { psb_args = PrefixCon [] [l, r] }
  _ -> b

normImport :: ImportDecl GhcPs -> ImportDecl GhcPs
normImport i = case ideclQualified i of
  QualifiedPost -> i { ideclQualified = QualifiedPre }
  _ -> i

-- A declaration splice with and without its `$`.
normSpliceDecl :: SpliceDecl GhcPs -> SpliceDecl GhcPs
normSpliceDecl (SpliceDecl x s _) = SpliceDecl x s DollarSplice

normLayout :: LayoutInfo GhcPs -> LayoutInfo GhcPs
normLayout _ = NoLayoutInfo

normSortKey :: AnnSortKey -> AnnSortKey
normSortKey _ = NoAnnSortKey

normComments :: EpAnnComments -> EpAnnComments
normComments _ = EpaComments []

normToken :: TokenLocation -> TokenLocation
normToken _ = NoTokenLoc

-- An arrow written with UnicodeSyntax is the same arrow.
normArrow :: HsUniToken "->" "\8594" -> HsUniToken "->" "\8594"
normArrow _ = HsNormalTok

normalize :: Maybe (M.Map (Int, Int) Int) -> HsModule GhcPs -> HsModule GhcPs
normalize scopes = pass2 . pass1 . maybe id rescope scopes . blankAnns
  where
    pass1 :: HsModule GhcPs -> HsModule GhcPs
    pass1 = everywhere (mkT markE . mkT markP . mkT markT)
    pass2 :: HsModule GhcPs -> HsModule GhcPs
    pass2 = everywhere (mkT normE . mkT normP . mkT normT . mkT normCtxt . mkT normPatSyn . mkT normImport
                        . mkT normSpliceDecl . mkT normLayout . mkT normSortKey . mkT normToken . mkT normArrow . mkT normComments)

-- | The text that is compared.  'Just' scopes: the module was read under
-- Haskell 2010 negation and is rescoped first.
normalizedAst :: Maybe (M.Map (Int, Int) Int) -> HsModule GhcPs -> String
normalizedAst scopes m = showSDocUnsafe (showAstData BlankSrcSpan BlankEpAnnotations (normalize scopes m))

-- | 'Nothing' if the two modules are equivalent, otherwise an excerpt of
-- the two normalized trees around the first difference.
compareModules :: Maybe (M.Map (Int, Int) Int) -> HsModule GhcPs -> HsModule GhcPs -> Maybe String
compareModules scopes original generated
  | a == b = Nothing
  | otherwise = Just (excerpt (lines a) (lines b))
  where
    a = normalizedAst scopes original
    b = normalizedAst Nothing generated
    excerpt as bs =
      let common = length (takeWhile id (zipWith (==) as bs))
          from = max 0 (common - 6)
          side name ls = (name ++ ":") : map ("  " ++) (take 14 (drop from ls))
      in unlines (("first difference at line " ++ show (common + 1) ++ " of the normalized tree")
                  : side "original" as ++ side "round trip" bs)
