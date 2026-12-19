{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- |
-- Module      : Curly.ToHs.Compare
-- Description : Are two Haskell texts the same program?
--
-- Both texts are parsed with GHC's parser and the two trees are compared
-- after the normalization below, with source positions and exact-print
-- annotations blanked.  What is compared is the text of the two trees
-- ('astLines'), line by line as it is made ('firstDifference').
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
module Curly.ToHs.Compare
  ( compareModules
  , normalizedAst
  ) where

import Data.Data (Data, cast, dataTypeOf, fromConstr, gmapQ, gmapQi, gmapT, indexConstr, isAlgType, showConstr, toConstr, typeOf)
import Data.Typeable (Proxy (..), TyCon, TypeRep, Typeable, eqT, typeRep, typeRepTyCon, (:~:) (..))

import GHC.Data.Bag (unionBags)
import GHC.Hs
import GHC.Hs.Dump (BlankEpAnnotations (..), BlankSrcSpan (..), showAstData)
import GHC.Types.Basic (Boxity (..))
import GHC.Types.Fixity (LexicalFixity (..))
import GHC.Types.SourceText
import GHC.Types.SrcLoc
import GHC.Data.FastString (FastString)
import GHC.Types.Name.Occurrence (OccName, occNameString)
import GHC.Utils.Outputable (defaultSDocContext, showSDocOneLine)

-- ---------------------------------------------------------------------------
-- Generic traversals

mkT :: forall a b. (Typeable a, Typeable b) => (b -> b) -> a -> a
mkT f = case eqT :: Maybe (a :~: b) of
  Just Refl -> f
  Nothing -> id

-- | One walk over a tree that does three things.  On the way down every
-- exact-print annotation is dropped ('showAstData' blanks only some of
-- them) and a node is rewritten by the first function, which sees its
-- children as the parser made them; on the way up it is rewritten by the
-- second, which sees them as the walk left them.  Source positions and
-- strings are left alone: there is nothing to rewrite in them, and a tree
-- has more nodes in its positions than anywhere else.
rewrite :: (forall d. Data d => d -> d) -> (forall d. Data d => d -> d) -> (forall d. Data d => d -> d)
rewrite down up = go
  where
    go :: forall d. Data d => d -> d
    go x
      | typeRepTyCon (typeOf x) == epAnnTyCon = fromConstr (indexConstr (dataTypeOf x) 2)
      | opaque x = x
      | otherwise = up (gmapT go (down x))

epAnnTyCon :: TyCon
epAnnTyCon = typeRepTyCon (typeRep (Proxy :: Proxy (EpAnn ())))

-- | Is this a source position, or a text?
opaque :: Data d => d -> Bool
opaque x = typeOf x `elem` opaqueTypes

opaqueTypes :: [TypeRep]
opaqueTypes =
  [ typeRep (Proxy :: Proxy SrcSpan), typeRep (Proxy :: Proxy RealSrcSpan), typeRep (Proxy :: Proxy FastString)
  , typeRep (Proxy :: Proxy String), typeRep (Proxy :: Proxy SourceText), typeRep (Proxy :: Proxy OccName)
  , typeRep (Proxy :: Proxy ModuleName) ]

-- ---------------------------------------------------------------------------
-- Normalization

stripParE :: LHsExpr GhcPs -> LHsExpr GhcPs
stripParE e = case unLoc e of
  HsPar _ _ inner _ -> stripParE inner
  _ -> e

-- On the way down: remember the parentheses that carry structure, as one-tuples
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

-- On the way up.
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

normalize :: HsModule GhcPs -> HsModule GhcPs
normalize = rewrite mark norm
  where
    -- the first pass: what it looks for are the parentheses the second removes
    mark :: forall d. Data d => d -> d
    mark = mkT markE . mkT markP . mkT markT
    norm :: forall d. Data d => d -> d
    norm = mkT normE . mkT normP . mkT normT . mkT normCtxt . mkT normPatSyn . mkT normImport
      . mkT normSpliceDecl . mkT normLayout . mkT normSortKey . mkT normToken . mkT normArrow . mkT normComments

-- ---------------------------------------------------------------------------
-- The text of a tree

-- | A line of the text of a tree: how deep its node is, and a constructor
-- with its opening parenthesis, a closing parenthesis, or a leaf.
type Line = (Int, String)

-- | The lines that are compared.  They say what 'showAstData' says, with
-- source positions and exact-print annotations blanked, but they are made
-- one after the other in time and space that do not depend on how deep
-- the tree is.  ('showAstData' gives a document for the pretty printer,
-- which carries every line through every node around it, and indents it:
-- for a module with long, deeply nested functions that is minutes, and a
-- text of hundreds of megabytes.)
--
-- A leaf is what 'showAstData' has a form of its own for (a name, a source
-- position, the text of a literal, which it blanks), and so is a value of
-- a type without constructors; a leaf is written by 'showAstData' itself.
astLines :: Data d => d -> [Line]
astLines d = node 0 d []
  where
    node :: forall a. Data a => Int -> a -> [Line] -> [Line]
    node n x
      | Just str <- cast x = ((n, newlines (show (str :: String))) :)
      | Just fs <- cast x = ((n, "{FastString: " ++ newlines (show (fs :: FastString)) ++ "}") :)
      | Just name <- cast x = ((n, "{OccName: " ++ occNameString name ++ "}") :)
      | ty == srcSpanType || ty == realSrcSpanType = ((n, "{ ss }") :)
      | typeRepTyCon ty == listTyCon = ((n, "[") :) . items (n + 1) x . ((n, "]") :)
      | leaf = ((n, showSDocOneLine defaultSDocContext (showAstData BlankSrcSpan BlankEpAnnotations x)) :)
      | otherwise = ((n, '(' : showConstr (toConstr x)) :) . foldr (.) id (gmapQ (node (n + 1)) x) . ((n, ")") :)
      where
        ty = typeOf x
        leaf = ty `elem` leafTypes || (not (isAlgType (dataTypeOf x)) && null (gmapQ (const ()) x))
    -- as 'showAstData' has it: the two ways to end a line are one
    newlines ('\\' : 'r' : '\\' : 'n' : rest) = '\\' : 'n' : newlines rest
    newlines (c : rest) = c : newlines rest
    newlines [] = []
    -- the elements of a list, which is a chain of its two constructors
    items :: forall a. Data a => Int -> a -> [Line] -> [Line]
    items n x = case gmapQ (const ()) x of
      [_, _] -> gmapQi 0 (node n) x . gmapQi 1 (items n) x
      _ -> id

srcSpanType, realSrcSpanType :: TypeRep
srcSpanType = typeRep (Proxy :: Proxy SrcSpan)
realSrcSpanType = typeRep (Proxy :: Proxy RealSrcSpan)

listTyCon :: TyCon
listTyCon = typeRepTyCon (typeRep (Proxy :: Proxy [()]))

-- | The types 'showAstData' does not write as a constructor with its fields.
leafTypes :: [TypeRep]
leafTypes =
  [ typeRep (Proxy :: Proxy SourceText), typeRep (Proxy :: Proxy AddEpAnn), typeRep (Proxy :: Proxy EpaLocation)
  , typeRep (Proxy :: Proxy DeltaPos), typeRep (Proxy :: Proxy (HsLit GhcPs)), typeRep (Proxy :: Proxy Fixity)
  , typeRep (Proxy :: Proxy ModuleName) ]

-- | The text that is compared, a node to a line.
normalizedAst :: HsModule GhcPs -> String
normalizedAst = unlines . map snd . astLines . normalize

-- | 'Nothing' if the two modules are equivalent, otherwise an excerpt of
-- the two normalized trees around the first difference.
compareModules :: HsModule GhcPs -> HsModule GhcPs -> Maybe String
compareModules original generated =
  firstDifference (astLines (normalize original)) (astLines (normalize generated))

-- | The first place where two texts differ, with the lines around it.  The
-- texts are read side by side and only the last lines are kept, so that a
-- text that is made as it is read never has to be in memory as a whole.
firstDifference :: [Line] -> [Line] -> Maybe String
firstDifference = go (1 :: Int) []
  where
    go !n recent (a : as) (b : bs)
      | a == b = go (n + 1) (take before (a : recent)) as bs
    go _ _ [] [] = Nothing
    go n recent as bs =
      let side name ls =
            let part = reverse recent ++ take (shown - length recent) ls
                left = minimum (maxBound : map fst part)
            in (name ++ ":") : [replicate (2 + depth - left) ' ' ++ text | (depth, text) <- part]
      in Just (unlines (("first difference at line " ++ show n ++ " of the normalized tree")
                        : side "first" as ++ side "second" bs))
    before = 6
    shown = 14 :: Int
