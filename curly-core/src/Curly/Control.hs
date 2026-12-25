-- |
-- Module      : Curly.Control
-- Description : Return, loops and variables: what they do and where they may stand
--
-- @return@, @break@, @continue@, @yield@, @for@, @while@, @var@, assignments
-- and an @if@ without @else@ are statements.  The parser reads them wherever an
-- expression can stand, so that a misplaced one is understood;
-- 'controlChecks' then says where they are wrong.  The emitter
-- ("Curly.Emit.Tree") turns the statements after such a statement into a
-- value that is continued with or not, and asks this module what a
-- statement does: whether it leaves ('Effects') and how often control
-- reaches its end ('ends').
--
-- The positions of a statement are the statements of a block, and the
-- branches of an @if@ or a @match@ that is itself a statement or the whole
-- right side of a @let@.  A function, a lambda with a block and a trailing
-- block begin anew: @return@ leaves the innermost of them.
--
-- A loop in any other place is a collecting loop ('KECollect', which the
-- parser puts around it): its value is the list of what the @yield@
-- statements of its body give.  As the right side of a @let@, a bind or a
-- @var@ that is a statement, and as the body of a function, it is a part of
-- the statements around it, and can leave with @return@ and assign to their
-- variables; anywhere else it is closed.
--
-- A @try@ ('KETry') in one of the positions of a statement is a part of the
-- statements around it: its block and its clauses can leave, and the clauses
-- can assign.  The block cannot assign to a variable of the outside and
-- cannot @yield@: an exception would take that back.  Anywhere else a @try@
-- is closed, as a block of its own is.
--
-- @e?@ ('KEBind') is the result of the action @e@.  The action is run
-- before the statement the mark stands in ('marksOf'), and that statement
-- is the nearest of the positions above: a block, a lambda and a function
-- begin anew.  Where running it first would change whether or when it runs
-- (a branch inside an expression, the right side of @&&@, a later condition,
-- a guard), the mark is an error.
module Curly.Control
  ( -- * Parts of statements
    blockStatements
  , branchStatements
  , altBranches
  , rightSide
  , jumpName
    -- * What a statement does
  , Effects (..)
  , effects
  , isPlain
  , inert
  , hasEmptyBranch
  , bodyStatement
  , ends
  , isForever
  , leavesAfter
  , neverComesBack
  , collected
  , tryBlock
  , tryClauses
  , tryFinally
  , tryOf
  , loopRunsActions
  , statementActs
  , turnConditions
  , universe
    -- * Results of actions
  , marksOf
  , qualifierMarks
  , hasMarks
  , markOperand
  , bindMark
  , isDoBlock
  , dropsResult
  , endsWithDrop
  , isDeclaration
    -- * Checks
  , controlChecks
  , formChecks
  ) where

import Data.List (tails)
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Diagnostic
import Curly.Token

-- | A node and everything below it.
universe :: Node -> [Node]
universe n = n : concatMap universe (childNodes n)

-- | The statements of a block, without the parameters of a trailing block.
blockStatements :: Node -> [Node]
blockStatements n = [c | c <- childNodes n, nodeKind c /= KBlockParams]

-- | The statements of a branch: those of a block, or the one it is.
branchStatements :: Node -> [Node]
branchStatements n
  | nodeKind n == KEBlock = blockStatements n
  | otherwise = [n]

-- | The branches of an alternative of a @match@.
altBranches :: Node -> [Node]
altBranches alt = concat [take 1 (reverse (childNodes r)) | r <- childNodes alt, nodeKind r `elem` [KArrowRhs, KGuardAlt]]

-- | The @e?@ of a bind statement that is written with one.
bindMark :: Node -> Maybe Node
bindMark n = listToMaybe [m | nodeKind n == KSBind, r <- childNodes n, nodeKind r == KEqRhs, m <- childNodes r]

-- | An @if@, a @match@, a loop or a @try@ without the parentheses it needs in
-- front of a @?@.
asStatement :: Node -> Node
asStatement e = case childNodes e of
  [x] | nodeKind e == KEParen, nodeKind x `elem` [KEIf, KEMatch, KECollect, KETry] -> x
  _ -> e

-- | Is a block the value @do { … }@?
isDoBlock :: Node -> Bool
isDoBlock n = nodeKind n == KEBlock && any (tokIsKw "do") (take 1 (childTokens n))

-- | The right side of a @let@ or a bind statement: for a bind statement, the
-- action.
rightSide :: Node -> Maybe Node
rightSide n = case nodeKind n of
  KDLet -> listToMaybe [e | r <- childNodes n, nodeKind r == KEqRhs, e <- childNodes r]
  KSLetElse -> listToMaybe [e | r <- childNodes n, nodeKind r == KEqRhs, e <- childNodes r]
  KSBind | Just m <- bindMark n -> asStatement <$> markOperand m
  _ -> listToMaybe [e | e <- reverse (childNodes n), isExprKind (nodeKind e)]

-- ---------------------------------------------------------------------------
-- Results of actions

-- | The marks of a statement, in the order their actions run: from left to
-- right, and those inside the operand of a mark before that mark.  The
-- actions of these marks run before the statement.  Not among them are the
-- marks of what is a scope of its own or runs in its own time: a block, a
-- lambda, a local function, the branches of an @if@ and the alternatives of
-- a @match@, the conditions of a loop but for what the first generator of a
-- @for@ goes through, and the body of a loop.
marksOf :: Node -> [Node]
marksOf n = case nodeKind n of
  KEBind -> concatMap marksOf (childNodes n) ++ [n]
  KEBlock -> []
  KELambda -> []
  KEMatchLambda -> []
  KDFn -> []
  KETrailing -> concatMap marksOf (take 1 (childNodes n))
  KEIf -> concatMap firstCondition (take 1 (childNodes n))
  KEMatch -> concatMap marksOf [c | c <- childNodes n, nodeKind c /= KAlt]
  KEFor -> concat [marksOf e | c <- take 1 (childNodes n), q <- take 1 (childNodes c), nodeKind q == KQBind, Just e <- [rightSide q]]
  KEWhile -> []
  KETry -> []
  KSLetElse -> maybe [] marksOf (rightSide n)
  KSBind -> maybe [] marksOf (rightSide n)
  KEListComp -> []
  KEQuote -> []
  KESplice -> []
  KModifiers -> []
  _ -> concatMap marksOf (childNodes n)
  where firstCondition c = concatMap marksOf (take 1 (childNodes c))

-- | The marks of one condition of a loop: their actions run in every turn
-- that gets to the condition.
qualifierMarks :: Node -> [Node]
qualifierMarks q
  | nodeKind q `elem` [KQBind, KQLet] = concatMap marksOf (childNodes q)
  | otherwise = marksOf q

hasMarks :: Node -> Bool
hasMarks = not . null . marksOf

-- | The action a mark takes the result of.
markOperand :: Node -> Maybe Node
markOperand m = listToMaybe [e | nodeKind m == KEBind, e <- childNodes m]

-- | @let _ = e?@: an action that is run
-- for what it does.  It is no value, and can be the last statement only of a
-- block whose value is not used.
dropsResult :: Node -> Bool
dropsResult s = case filter (isPatKind . nodeKind) (childNodes s) of
  [p] | nodeKind p == KPWild -> nodeKind s == KSBind
  _ -> False

-- | Does a sequence of statements end with such a statement?
endsWithDrop :: [Node] -> Bool
endsWithDrop ss = any dropsResult (take 1 (reverse ss))

-- | A definition among the statements of a block.  Definitions that follow
-- each other form one group and see each other.  A @let@ that takes the
-- result of an action is none: it stands between the groups, as a
-- @let p = e?@ does.
isDeclaration :: Node -> Bool
isDeclaration s = isDeclStmtKind (nodeKind s) && not (hasMarks s)

-- Has a statement a branch that is no block and takes the result of an
-- action?  The action belongs to the branch, so the statement cannot be
-- written as one expression.
markedBranch :: Node -> Bool
markedBranch s = case nodeKind s of
  KEIf -> any branch (drop 1 (childNodes s))
  KEMatch -> any branch (concatMap altBranches [a | a <- childNodes s, nodeKind a == KAlt])
  k | k `elem` [KDLet, KSBind], Just e <- rightSide s, nodeKind e `elem` [KEIf, KEMatch] -> markedBranch e
  _ -> False
  where branch b = nodeKind b /= KEBlock && (hasMarks b || markedBranch b)

-- | @break@ or @continue@, standing alone.
jumpName :: Node -> Maybe Text
jumpName n = case childTokens n of
  [t] | nodeKind n == KEVar, tokKind t == TkVarId, tokText t `elem` ["break", "continue"] -> Just (tokText t)
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- What a statement does

-- | The ways a statement reaches beyond itself.
data Effects = Effects
  { efReturns   :: !Bool
  , efBreaks    :: !Bool           -- ^ leaves a loop around it
  , efContinues :: !Bool
  , efYields    :: !Bool           -- ^ adds to the list of a collecting loop around it
  , efAssigns   :: !(S.Set Text)   -- ^ the variables from outside it assigns to
  } deriving (Eq, Show)

instance Semigroup Effects where
  Effects a b c y d <> Effects a' b' c' y' d' = Effects (a || a') (b || b') (c || c') (y || y') (S.union d d')

instance Monoid Effects where
  mempty = Effects False False False False S.empty

-- | The effects of a sequence of statements.
effects :: [Node] -> Effects
effects ss =
  let e = foldMap one ss
      own = S.fromList [tokText t | s <- ss, nodeKind s == KSVar, p <- take 1 (childNodes s), t <- patBinders p]
  in e { efAssigns = S.difference (efAssigns e) own }
  where
    one s = case nodeKind s of
      KEReturn -> mempty { efReturns = True }
      KSAssign -> mempty { efAssigns = S.fromList [tokText t | v <- take 1 (childNodes s), t <- childTokens v] }
      KEIf -> foldMap (effects . branchStatements) (drop 1 (childNodes s))
      KEMatch -> foldMap (effects . branchStatements) (concatMap altBranches [a | a <- childNodes s, nodeKind a == KAlt])
      KEFor -> loop s
      KEWhile -> loop s
      KECollect -> (foldMap loop (childNodes s)) { efYields = False }
      KSYield -> mempty { efYields = True }
      KSLetElse -> foldMap (effects . blockStatements) [b | b <- drop 1 (childNodes s), nodeKind b == KEBlock]
      KETry -> foldMap (effects . blockStatements) (tryBlock s ++ map snd (tryClauses s))
      k | k `elem` [KDLet, KSBind], Just e <- rightSide s, nodeKind e `elem` [KEIf, KEMatch, KETry] -> one e
        | Just e <- collected s -> one e
      KEVar | Just j <- jumpName s -> mempty { efBreaks = j == "break", efContinues = j == "continue" }
      _ -> mempty
    loop s = (foldMap (effects . blockStatements) (drop 1 (childNodes s))) { efBreaks = False, efContinues = False }

-- | The collecting loop that is the whole right side of a @let@, a bind or
-- a @var@.  Such a loop is a part of the statements around it: what leaves
-- it leaves them.
collected :: Node -> Maybe Node
collected s
  | nodeKind s `elem` [KDLet, KSBind, KSVar], Just e <- rightSide s, nodeKind e == KECollect = Just e
  | otherwise = Nothing

-- | The block of a @try@.
tryBlock :: Node -> [Node]
tryBlock t = take 1 [b | b <- childNodes t, nodeKind b == KEBlock]

-- | The @catch@ clauses of a @try@, each with its block.
tryClauses :: Node -> [(Node, Node)]
tryClauses t = [(c, b) | c <- childNodes t, nodeKind c == KCatch, b <- take 1 [b | b <- childNodes c, nodeKind b == KEBlock]]

-- | The @finally@ block of a @try@.
tryFinally :: Node -> [Node]
tryFinally t = take 1 [b | f <- childNodes t, nodeKind f == KFinally, b <- childNodes f, nodeKind b == KEBlock]

-- | The @try@ that is the whole right side of a @let@ or a bind.  Such a
-- @try@ is a part of the statements around it.
tryOf :: Node -> Maybe Node
tryOf s
  | nodeKind s `elem` [KDLet, KSBind], Just e <- rightSide s, nodeKind e == KETry = Just e
  | otherwise = Nothing

-- | Does the body of a loop run actions?  Then the loop is an action that
-- gives its list, and otherwise the list itself.  GHC cannot tell the two
-- apart where the loop is continued with its list, so this decides.
loopRunsActions :: Node -> Bool
loopRunsActions l = case nodeKind l of
  KECollect -> any loopRunsActions (childNodes l)
  _ -> any statementActs (concatMap blockStatements (drop 1 (childNodes l))) || not (null (concatMap qualifierMarks (turnConditions l)))

-- | The conditions of a loop that are looked at in every turn: all of a
-- @while@, and those of a @for@ after its first generator, which is gone
-- through once.
turnConditions :: Node -> [Node]
turnConditions l = case concatMap childNodes (take 1 (childNodes l)) of
  (q : more) | nodeKind l == KEFor, nodeKind q == KQBind -> more
  qs -> qs

-- | Does a statement run an action?  A bind does, and an expression that
-- stands as a statement; definitions, assignments, jumps and @yield@ do
-- not, unless they take the result of an action with @?@.  A statement
-- that contains statements (a loop, an @if@ with blocks, a @match@) runs
-- what they run.
statementActs :: Node -> Bool
statementActs s = case nodeKind s of
  _ | hasMarks s -> True
  KSBind -> True
  KSLetElse -> any (any statementActs . blockStatements) [b | b <- drop 1 (childNodes s), nodeKind b == KEBlock]
  KEVar | Just _ <- jumpName s -> False
  KEReturn -> False
  KETry -> True
  -- what these do is what the statements in them do, also where nothing of
  -- it gets out of them: a loop whose `break` is its own, a branch that
  -- assigns to its own variable
  KEIf -> any (any statementActs . branchStatements) (drop 1 (childNodes s))
  KEMatch -> any (any statementActs . branchStatements) (concatMap altBranches [a | a <- childNodes s, nodeKind a == KAlt])
  KEFor -> loopRunsActions s
  KEWhile -> loopRunsActions s
  k | isPlain s -> isExprKind k
  _ -> False

-- | A statement the rest of the block simply follows: nothing in it leaves,
-- and it introduces no variable and no early exit.  A @try@ is none: the
-- ways out of it meet behind its @finally@ block.  Nor is a statement that
-- is 'inert': it is no action that the rest could follow.
isPlain :: Node -> Bool
isPlain s = nodeKind s `notElem` [KSVar, KSLetElse, KETry] && effects [s] == mempty && not (hasEmptyBranch s) && not (markedBranch s)
  && not (inert s)

-- | A loop, an @if@ or a @match@ that is a statement and runs no action:
-- what is in it are jumps, definitions, variables of its own and
-- assignments to them, and statements like itself.
--
-- > for (let j in row) { if (j == 0) { break } }
--
-- Nothing it does is seen from outside, but it is no action either, and in
-- a function that is not one it cannot be written as a statement of a @do@.
-- It is translated as the statements that leave or assign are: with the
-- rest of the block as what its end goes on with.
inert :: Node -> Bool
inert s = nodeKind s `elem` [KEFor, KEWhile, KEIf, KEMatch] && not (statementActs s)

-- | Has an @if@ or a @match@ a branch that does nothing, @{ }@, or one that
-- ends with @let _ = e?@ and so has no value?  The rest of the block follows
-- such a branch directly, so the statement is not an expression with a
-- value in every branch.
hasEmptyBranch :: Node -> Bool
hasEmptyBranch s = case nodeKind s of
  KEIf -> any branch (drop 1 (childNodes s))
  KEMatch -> any branch (concatMap altBranches [a | a <- childNodes s, nodeKind a == KAlt])
  _ -> False
  where
    branch b = nodeKind b == KEBlock && (null (blockStatements b) || endsWithDrop (blockStatements b))
      || any hasEmptyBranch (branchStatements b)

-- | The body of @fn f(x) = match (x) { … }@, of
-- @fn f(x) = if (c) … else …@ and of @fn f(x) = try { … } catch …@: the
-- @match@, the @if@ or the @try@, which is then the one statement of the
-- function, as in @fn f(x) { match (x) { … } }@.  The body of a lambda is
-- given as it is, without a @=@.
bodyStatement :: Node -> Maybe Node
bodyStatement r = case childNodes r of
  [e] | nodeKind r == KEqRhs, statementLike e -> Just e
  _ | statementLike r -> Just r
    | otherwise -> Nothing
  where statementLike e = nodeKind e `elem` [KEMatch, KETry] || nodeKind e == KEIf && length (childNodes e) == 3

-- | At how many places does control reach the end of the statements?  Zero:
-- every path leaves.
ends :: [Node] -> Int
ends ss = case reverse ss of
  [] -> 1
  (s : _) | isPlain s, nodeKind s /= KEWhile -> 1
  (s : _) -> case nodeKind s of
    KEReturn -> 0
    KEVar -> 0
    KEIf -> sum (map (ends . branchStatements) bs) + (if length bs < 2 then 1 else 0)
      where bs = drop 1 (childNodes s)
    KEWhile | isForever s, not (or [efBreaks (effects (blockStatements b)) | b <- drop 1 (childNodes s)]) -> 0
    -- an alternative with several patterns is written once for each
    KEMatch -> sum [ends (branchStatements b) * length (filter (isPatKind . nodeKind) (childNodes a)) | a <- childNodes s, nodeKind a == KAlt, b <- altBranches a]
    KETry -> sum (map (ends . blockStatements) (tryBlock s ++ map snd (tryClauses s)))
    _ -> 1

-- | Do the statements that follow a statement of the body of a loop leave
-- the function on every path, with @return@?  Then nothing after that
-- statement goes on with the loop, or with what follows it.
leavesAfter :: [Node] -> Bool
leavesAfter rest = not (null rest) && ends rest == 0 && not (efBreaks does || efContinues does || efYields does)
  where does = effects rest

-- | A statement that is a call of one of the functions that are known not
-- to come back, @throwIO(e)@ or @exitFailure@: its result is of any type,
-- and nothing is lost where it is not used.  The functions are known by
-- their names, with or without a qualifier.
neverComesBack :: Node -> Bool
neverComesBack s = case nodeKind s of
  KEVar -> case childTokens s of
    [t] -> tokKind t `elem` [TkVarId, TkQVarId] && T.takeWhileEnd (/= '.') (tokText t) `elem` names
    _ -> False
  KECall -> any neverComesBack (take 1 (childNodes s))
  _ -> False
  where
    names =
      [ "throwIO", "throw", "throwM", "throwError", "throwSTM", "throwE", "ioError", "error", "errorWithoutStackTrace"
      , "exitWith", "exitFailure", "exitSuccess", "die", "fail" ]

-- | @while (True)@: it ends only with @break@.
isForever :: Node -> Bool
isForever s = nodeKind s == KEWhile && map tokText (concatMap nodeTokens (take 1 (childNodes s))) == ["(", "True", ")"]

-- ---------------------------------------------------------------------------
-- Checks

data Ctx = Ctx
  { cxReturn :: Maybe Text                  -- ^ why @return@ is wrong here
  , cxLoop   :: Maybe Text                  -- ^ why @break@ and @continue@ are wrong here
  , cxVars   :: M.Map Text (Maybe Text)     -- ^ the variables in scope, and why they cannot be assigned to
  , cxYield  :: Maybe (Text, Text)          -- ^ why @yield@ is wrong here: the rule and the text
  , cxMark   :: Maybe (Text, Text)          -- ^ why @e?@ is wrong here: the rule and the text
  , cxPure   :: Maybe (Text, Text)
    -- ^ why @e?@ is wrong in every statement of the function: its declared
    -- result is no action ('plainResult')
  , cxNames  :: S.Set Text                  -- ^ the names the file defines or imports by name
  }

-- What the last statement of a sequence is for.
data Need
  = Nothing_   -- ^ its value is dropped
  | Result     -- ^ it is the value of the block
  | Value Bool -- ^ it is the value of a @let@ (or of a bind statement)
  deriving Eq

-- | The misuses of the statements of this module in a file.
controlChecks :: Node -> [Diagnostic]
controlChecks root = expression (Ctx (Just inExpression) (Just noLoop) M.empty (Just noCollecting) (Just outsideBlock) Nothing (definedNames root)) root

-- | Forms that look right and are not in the language, each with what is
-- written in its place: a function, a call or a lambda without arguments,
-- the statement @let p <- e@, and a block that is a value without @do@.
formChecks :: Node -> [Diagnostic]
formChecks root0 = patternName ++ go Nothing root0
  where
    -- Haskell takes the word away from a file that imports pattern synonyms
    patternName =
      [ mkError "syntax/pattern-as-name" (tokSpan t)
          "`pattern` cannot be a name in a file that has `pattern` in an import or export list: choose another name"
      | any (\n -> nodeKind n == KEntity && any (tokIsKw "pattern") (childTokens n)) (universe root0)
      , t <- nodeTokens root0, tokKind t == TkVarId, tokText t == "pattern" ]
    go parent n = here parent n ++ concatMap (go (Just n)) (childNodes n)
    here parent n = unitName n ++ case nodeKind n of
      KDFn | (ps : _) <- [c | c <- childNodes n, nodeKind c == KParamList, null (childNodes c)] ->
        at ps "syntax/no-parameters"
          ("a function has at least one parameter, and a value without one is defined with `let`: `" <> definition n <> "`")
      KELambda | (ps : e : _) <- childNodes n, nodeKind ps == KParamList, null (childNodes ps) ->
        at ps "syntax/no-parameters"
          ("a lambda has at least one parameter: "
            <> (if nodeKind e == KEBlock then "a block that is a value is `do { … }`" else "without one it is the expression behind the `=>`")
            <> ", and nothing runs before it is used; a function of the unit value is `(Unit) => …`")
      KECall | [f, as] <- childNodes n, nodeKind as == KArgList, null (childNodes as) ->
        at as "syntax/empty-arguments" $ case short f of
          "pure" -> "`pure` needs the value: the action that does nothing is `pure(Unit)`"
          name -> "a call has at least one argument: `" <> name <> "` alone is the value or the action, `" <> name
            <> "?` is the result of the action, and the unit value is passed as `" <> name <> "(Unit)`"
      KSBind | Nothing <- bindMark n, Just e <- rightSide n, nodeKind e /= KECollect || loopRunsActions e, (a : _) <- [t | t <- childTokens n, tokText t == "<-"] ->
        [mkError "syntax/bind-arrow" (tokSpan a)
          ("the result of an action is taken with `=` and a `?` behind the action: `let " <> maybe "x" short (listToMaybe (childNodes n)) <> " = " <> marked e <> "`")]
      KEBlock | not (isDoBlock n), Just p <- parent, not (braced p n), nodeSpan n `notElem` map nodeSpan equalsBlocks ->
        atStart n "syntax/block-value" "a block that is a value starts with `do`: `do { … }`"
      k | k `elem` [KEUnit, KPUnit, KTUnit], not (ownMessage parent n) ->
        at n "syntax/unit" "the unit type and its one value are written `Unit`, Haskell's `()`"
      k | k `elem` [KECall, KERecordCon, KPConApp, KPRecord, KTApp], (c : _) <- childNodes n, isUnit c ->
        at n "syntax/unit-argument" "`Unit` stands alone: the unit type has no parameters, and its value has no fields"
      _ -> []
    -- `() -> T` and `yield ()` have errors of their own, and `'()` is the value in a type
    ownMessage parent n = case parent of
      Just p -> nodeKind p `elem` [KTPromoted, KSYield] || nodeKind p == KTFun && (nodeSpan <$> listToMaybe (childNodes p)) == Just (nodeSpan n)
      Nothing -> False
    -- `Unit` cannot be defined, imported or exported
    unitName n =
      [ mkError "syntax/unit-name" (tokSpan t) (if imported then reserved <> "a `Unit` of another module is written with backticks, `` `Unit` ``, or with its module, `M.Unit`"
                                                else reserved <> "choose another name")
      | t <- declared, isUnitName t ]
      where
        reserved = "`Unit` is the unit type and its value, Haskell's `()`: "
        imported = nodeKind n `elem` [KEntity, KSubList]
        declared
          | nodeKind n `elem` [KDData, KDNewtype, KDTypeAlias, KDTypeFamily, KDClass] = [t | Just t <- [declName n]]
          | nodeKind n == KConstr || imported = concat [childTokens k | k <- childNodes n, nodeKind k == KName]
          | otherwise = []
    -- `fn f(x) = { … }` has an error of its own
    equalsBlocks = [b | f <- universe root0, nodeKind f == KDFn, r <- childNodes f, nodeKind r == KEqRhs, b <- childNodes r, nodeKind b == KEBlock]
    -- the places where the grammar has a block in braces
    braced p b = case nodeKind p of
      KEIf -> Just b /= listToMaybe (childNodes p)
      k -> k `elem` [KDFn, KELambda, KArrowRhs, KGuardAlt, KEFor, KEWhile, KETry, KCatch, KFinally, KSLetElse, KETrailing, KError]
    definition n = T.concat
      [ "let ", maybe "x" tokText (declName n), T.concat [short c | c <- childNodes n, nodeKind c == KTypeAnn]
      , if any ((== KEBlock) . nodeKind) (childNodes n) then " = do { … }" else if any ((== KEqRhs) . nodeKind) (childNodes n) then " = …" else "" ]
    marked e
      | nodeKind e == KECall, [f, as] <- childNodes e, null (childNodes as) = short f <> "?"
      | nodeKind e `elem` [KEVar, KECall, KEField, KETypeApp, KEParen] = short e <> "?"
      | nodeKind e == KEBlock, not (isDoBlock e) = "(do { … })?"
      | otherwise = "(" <> (if nodeKind e `elem` [KEIf, KEMatch, KETry, KECollect] then maybe "" tokText (firstToken e) <> " …" else short e) <> ")?"
    -- what is written there, if it is short
    short e = let text = T.strip (nodeSource e) in if T.length text <= 40 && not (T.any (== '\n') text) then text else "…"

-- The names a file gives a meaning of its own: what its patterns and
-- parameters bind, its functions, and what its import lists name.
definedNames :: Node -> S.Set Text
definedNames root = S.fromList (concatMap names (universe root))
  where
    names n = case nodeKind n of
      KPVar -> map tokText (childTokens n)
      KFieldPat -> [tokText t | f <- childNodes n, nodeKind f == KName, t <- childTokens f]
      KDFn -> [tokText t | Just t <- [declName n]]
      KImport -> [tokText t | e <- universe n, nodeKind e `elem` [KEntity, KName], t <- nodeTokens e]
      k | isDeclKind k, k /= KDLet -> [tokText t | Just t <- [declName n]]
      _ -> []

-- | The declared result of a function, if it is one of the types of the
-- Prelude that are no actions: a block of such a function runs none, and a
-- `?` in its statements cannot be right.
--
-- Only a type that is written as one of these names counts, and only in a
-- file that neither defines or imports the name itself nor imports the
-- Prelude by hand.  Every other type may be an action: a list, a function
-- and a pair are monads, `String` is a list, and a type of the program can
-- be a synonym of one.
plainResult :: S.Set Text -> Node -> Maybe Text
plainResult defined f = case [t | a <- childNodes f, nodeKind a == KTypeAnn, t0 <- childNodes a, Just t <- [resultOf t0]] of
  [t] | not (S.member "Prelude" defined) -> case (nodeKind t, nodeTokens t) of
    _ | isUnit t -> Just "Unit"
    (KTCon, [c]) | tokKind c == TkConId, tokText c `elem` plain, not (S.member (tokText c) defined) -> Just (tokText c)
    _ -> Nothing
  _ -> Nothing
  where
    -- of `let f: A -> B = x => …` that is what the arrow gives
    resultOf t
      | nodeKind f == KDFn = Just t
      | nodeKind f == KDLet, nodeKind t == KTFun = listToMaybe (reverse (childNodes t))
      | otherwise = Nothing
    plain = ["Int", "Integer", "Word", "Double", "Float", "Bool", "Char", "Ordering"]

inPlainFunction :: Text -> (Text, Text)
inPlainFunction ty = ("syntax/bind-mark-pure", "`?` takes the result of an action, and this function gives `" <> ty <> "`, which is no action: a function that is not an action cannot run one. Give it the type of an action, `IO<" <> ty <> ">`, or let the caller run the action and pass the result")

-- A place whose marks are the function's own: allowed, unless the function
-- is no action.
ownMarks :: Ctx -> Ctx
ownMarks cx = cx { cxMark = cxPure cx }

inExpression, noLoop :: Text
inExpression = "`return` is a statement of a block: it cannot stand inside an expression"
noLoop = "there is no loop around it; `break` and `continue` are statements of the body of a `for` or a `while`"

noCollecting, otherFunction :: (Text, Text)
noCollecting = ("syntax/yield-outside-loop", "`yield` adds a value to the list a loop gives, and no loop around it has a value that is used: give the loop a name, `let ys = for (…) { … }`")
otherFunction = ("syntax/yield-in-function", "`yield` belongs to the loop, and this is another function or a block of its own: use `for` and `if` in the place of `forM_` and `when`")

-- Why a block that is part of an expression cannot use `return`.
blockInExpression :: Text
blockInExpression = "this block is part of an expression, and `return` leaves a function: only the block of a function, a lambda or a call can use it, and the branches of a `match` or an `if` that is the whole body of a function, `fn f(x) = match (x) { … }`"

-- The block of a `try` and a `finally` block.
inTryBlock :: Text -> Text
inTryBlock x = "it is a variable of the code around this `try`, and an exception would leave it with the value it had before the block. Let the `try` give the new value, `let v = (try { … } catch …)?` and then `" <> x <> " = v`, or declare the variable inside the block; a `catch` clause can assign to it"

inFinally, leavesFinally :: Text
inFinally = "a `finally` block also runs when an exception passes through, and nothing after it could see the new value then"
leavesFinally = "cannot stand in a `finally` block: the block runs when the `try` is left, and does not decide where control goes"

yieldInTry :: (Text, Text)
yieldInTry = ("syntax/yield-in-try", "`yield` in the block of a `try`: an exception would take back what the block has added to the list. Let the `try` give the value and yield it after it: `let x = (try { … } catch (e: T) { continue }`, then `yield x`")

-- Why the result of an action cannot be taken in a place.
outsideBlock, inComprehension, inQuotation, laterCondition, inGuard :: (Text, Text)
outsideBlock = ("syntax/bind-mark-outside-block", "`?` takes the result of an action inside a block, and this definition is not in one: an action is `let name = do { … }`")
inComprehension = ("syntax/bind-mark-comprehension", "a list comprehension runs no actions: write a loop, `let ys = (for (…) { yield … })?`")
inQuotation = ("syntax/bind-mark-outside-block", "`?` takes the result of an action inside a block, and a quotation or a splice is not a statement of one: take the result first with `let x = e?`")
laterCondition = ("syntax/bind-mark-condition", "only the first condition can take the result of an action: the others are tested only if those before them hold. Nest a second `if`, or take the result first with `let x = e?`")
inGuard = ("syntax/bind-mark-condition", "a guard is tested without running anything: take the result before the `match`, `let x = e?`")

inBranch, afterOperator :: Text -> (Text, Text)
inBranch kw = ("syntax/bind-mark-branch", "`?` in a branch of " <> (if kw == "if" then "an `if`" else "a `match`") <> " that is part of an expression: its action would run before the choice is made. Make the `" <> kw <> "` a statement, or take its result, `let x = (…)?`, where each branch runs its own actions")
afterOperator op = ("syntax/bind-mark-short-circuit", "`?` after `" <> op <> "`: its action would run even when the left side has decided the result. Write `if (a) { … }`, or take the result first with `let x = e?`")

-- At the `?` of a mark.
atMark :: Node -> Text -> Text -> [Diagnostic]
atMark m rule msg = [mkError rule (tokSpan t) msg | t <- take 1 (reverse (childTokens m))]

-- The conditions of an `if`: only the action of the first can be run
-- before the `if`.
conditions :: Ctx -> Node -> [Diagnostic]
conditions cx c = concat
  [ expression (if first then cx else cx { cxMark = Just laterCondition }) q
  | (q, first) <- zip (childNodes c) (True : repeat False) ]

-- The conditions of a loop.  What the first generator of a `for` goes
-- through is found before the loop.  Every other condition of a `for` is
-- looked at for every element, in its turn, and the first condition of a
-- `while` in every turn.
loopConditions :: Ctx -> Node -> [Diagnostic]
loopConditions cx l = concat
  [ expression (place first) q
  | c <- take 1 (childNodes l), (q, first) <- zip (childNodes c) (True : repeat False) ]
  where
    place first
      | nodeKind l == KEFor = if first then cx else ownMarks cx
      | first = ownMarks cx
      | otherwise = cx { cxMark = Just laterCondition }

-- A branch of an `if` or a `match` that is part of an expression.
branchInside :: Text -> Ctx -> Node -> [Diagnostic]
branchInside kw cx b
  | nodeKind b == KEBlock = expression cx b
  | otherwise = breakValue cx b ++ expression cx { cxMark = Just (inBranch kw) } b

-- `break` or `continue` where a value is expected, in a loop.  They are
-- statements; in an expression the words are names, of the function `break`
-- of the Prelude and of nothing.
--
-- `continue` is reported wherever it stands alone ('expression').  `break`
-- alone can be meant as the function, as in `uncurry(break)`, so it is
-- reported only where it is all of a value that a jump is often taken for: a
-- branch of an `if` or a `match`, and the right side of an assignment, a
-- `var` and a `yield`.  Outside of a loop, where it is applied, and in a
-- file that defines or imports the name, the word is left alone.
jumpValue :: Ctx -> Node -> [Diagnostic]
jumpValue cx n = case (jumpName n, cxLoop cx) of
  (Just j, _) | S.member j (cxNames cx) -> []
  (Just j, Nothing) -> at n "syntax/misplaced-jump"
    ("`" <> j <> "` is a statement and gives no value: it cannot stand inside an expression. A branch can leave where its `match` or `if` is a statement of the loop, with blocks that assign, or the whole right side of a `let`: `let v = match (x) { 0 -> " <> j <> "; _ -> … }`"
      <> (if j == "break" then "; the function `break` of the Prelude is applied, `break(p, xs)`" else ""))
  (Just j, Just why) | why /= noLoop, why /= leavesFinally -> at n "syntax/break-outside-loop" ("`" <> j <> "`: " <> why)
  _ -> []

breakValue :: Ctx -> Node -> [Diagnostic]
breakValue cx n = [d | jumpName n == Just "break", d <- jumpValue cx n]

-- `yield - x` and `yield + 1` at the start of a statement of a loop whose
-- list is used: an operator follows the word, so it is a name there, and
-- the statement an expression.  In a file that has nothing of that name the
-- statement was meant.  Gives the operator.
yieldOperator :: Ctx -> Node -> Maybe Token
yieldOperator cx s = case nodeChildren s of
  CNode v : CTok op : _
    | nodeKind s == KEOpSeq, nodeKind v == KEVar, [t] <- childTokens v, tokKind t == TkVarId, tokText t == "yield"
    , cxYield cx == Nothing, not (S.member "yield" (cxNames cx)) -> Just op
  _ -> Nothing

-- Is a statement of the loop such a `yield`?  Then the loop is not taken
-- for one that runs actions because of it.
misreadYield :: Ctx -> Node -> Bool
misreadYield cx l = or
  [ True
  | nodeKind l == KECollect, loop <- childNodes l, b <- drop 1 (childNodes loop), s <- universe b
  , Just _ <- [yieldOperator cx { cxYield = Nothing } s] ]

-- The function of a call: a name that is applied is no jump.
callee :: Ctx -> Node -> [Diagnostic]
callee cx f = case jumpName f of
  Just _ -> []
  Nothing -> expression cx f

-- The alternatives of a `match`: the guards, and the branches with @branch@.
alternatives :: Ctx -> (Node -> [Diagnostic]) -> Node -> [Diagnostic]
alternatives cx branch a = concat
  [ if nodeKind r `notElem` [KArrowRhs, KGuardAlt] then expression cx r else
      concatMap (expression cx { cxMark = Just inGuard }) (init' (childNodes r)) ++ concatMap branch (take 1 (reverse (childNodes r)))
  | r <- childNodes a ]
  where init' xs = take (length xs - 1) xs

-- `e?` where the action itself is what is asked for.
wholeMark :: Text -> Node -> [Diagnostic]
wholeMark msg e = [d | nodeKind e == KEBind, d <- atMark e "syntax/bind-mark-whole" msg]

wholeBody :: Text
wholeBody = "the result here is the action itself, and `e?` would run it and then run its result: remove the `?`"

-- A node that is not a statement.
expression :: Ctx -> Node -> [Diagnostic]
expression cx n = case nodeKind n of
  KEBind -> [d | Just (rule, why) <- [cxMark cx], d <- atMark n rule why] ++ below
  KEOpSeq -> operands cx (nodeChildren n)
  KEMatch -> concat [if nodeKind c == KAlt then alternatives cx (branchInside "match" cx) c else expression cx c | c <- childNodes n]
  KEMatchLambda -> concat
    [ if nodeKind c == KAlt then alternatives cx (\b -> wholeMark wholeBody b ++ expression cx { cxMark = Nothing, cxPure = Nothing } b) c else expression cx c
    | c <- childNodes n ]
  KEListComp -> concatMap (expression cx { cxMark = Just inComprehension }) (childNodes n)
  KEQuote -> concatMap (expression cx { cxMark = Just inQuotation }) (childNodes n)
  KESplice -> concatMap (expression cx { cxMark = Just inQuotation }) (childNodes n)
  KDSplice -> concatMap (expression cx { cxMark = Just inQuotation }) (childNodes n)
  KDFn -> concatMap (functionBody True (inPlainFunction <$> plainResult (cxNames cx) n)) (childNodes n)
  KDLet | Just l <- rightSide n, nodeKind l == KELambda ->
    concatMap (expression cx) [c | c <- childNodes n, nodeKind c /= KEqRhs]
    ++ concatMap (functionBody True (inPlainFunction <$> plainResult (cxNames cx) n)) (childNodes l)
  KELambda -> concatMap (functionBody True Nothing) (childNodes n)
  KETrailing -> case childNodes n of
    [f, b] -> callee cx f ++ block (trailingCtx f) Result b
    cs -> concatMap (expression cx) cs
  KECall -> concatMap (callee cx) (take 1 (childNodes n)) ++ concatMap (expression cx) (drop 1 (childNodes n))
  KETypeApp -> concatMap (callee cx) (take 1 (childNodes n)) ++ concatMap (expression cx) (drop 1 (childNodes n))
  KEVar | jumpName n == Just "continue" -> jumpValue cx n
  KEBlock | isDoBlock n -> block (inner cx) { cxReturn = Nothing } Result n
          | otherwise -> block (inner cx { cxReturn = Just blockInExpression }) Result n
  KETry -> try_ False cx Result n
  KEReturn -> at n "syntax/misplaced-return" inExpression ++ below
  KEIf ->
    [d | length (childNodes n) == 2, d <- at n "syntax/if-without-else" "an `if` inside an expression needs an `else`; without one it can only be a statement of a block"]
    ++ concatMap (conditions cx) (take 1 (childNodes n)) ++ concatMap (branchInside "if" cx) (drop 1 (childNodes n))
  KEFor -> loopError ++ below
  KEWhile -> loopError ++ below
  KECollect -> collecting False cx n
  KSYield -> at n "syntax/yield-outside-loop" "`yield` is a statement of the body of a loop: it cannot stand inside an expression" ++ below
  KSAssign -> at n "syntax/misplaced-assignment" "an assignment is a statement of a block and cannot stand inside an expression" ++ below
  _ -> below
  where
    below = concatMap (expression cx) (childNodes n)
    -- the parser reads a loop as a statement where the branches of an `if`
    -- or a `match` could be statements, and they are not if the `else` of a
    -- `let` follows
    -- the operands after the first `&&` or `||` may not be looked at
    operands c cs = case cs of
      [] -> []
      CNode e : more -> expression c e ++ operands c more
      CTok t : more
        | tokKind t `elem` [TkVarSym, TkQVarSym], op <- T.takeWhileEnd (/= '.') (tokText t), op `elem` ["&&", "||"] ->
            operands c { cxMark = Just (maybe (afterOperator op) id (cxMark c)) } more
        | otherwise -> operands c more
    loopError = at n "syntax/misplaced-loop" "a loop is a statement of a block and has no value that could be used here: to use the list of what it yields, give the loop a name, `let ys = for (…) { … }`"
    functionBody named plain c
      | nodeKind c == KEBlock = block (own Nothing) Result c
      | named, Just e <- bodyStatement c = statements (own Nothing) Result [e]
      | named, nodeKind c == KEqRhs, [e] <- childNodes c, nodeKind e == KECollect = collecting True (own Nothing) e
      | nodeKind c == KEqRhs = concat [wholeMark wholeBody e | plain == Nothing, e <- childNodes c] ++ expression (own (Just inExpression)) c
      | isExprKind (nodeKind c) = wholeMark wholeBody c ++ breakValue (own (Just inExpression)) c ++ expression (own (Just inExpression)) c
      | otherwise = expression (own (Just inExpression)) c
      where own back = ownMarks (inner cx { cxReturn = back }) { cxPure = plain }
    trailingCtx f = case callName f of
      Just w | w `elem` ["when", "unless"] ->
        (inner cx) { cxReturn = Just ("`return` here would only end this block, and the statements after it would still run: write `if (c) { return … }` instead of `" <> w <> "`") }
      _ -> inner cx { cxReturn = Nothing }
    callName f = case [c | c <- universe f, nodeKind c == KEVar] of
      (v : _) | nodeKind f `elem` [KEVar, KECall] -> listToMaybe (map tokText (childTokens v))
      _ -> Nothing

-- Inside a function, a lambda or a nested block: no loop of the outside, and
-- the variables of the outside can only be read.
inner :: Ctx -> Ctx
inner cx = cx
  { cxLoop = Just (if cxLoop cx == Just noLoop then noLoop
                   else "`break` and `continue` belong to a loop in the same block, and this is another function or a block of its own")
  , cxYield = Just (if cxYield cx == Just noCollecting then noCollecting else otherFunction)
  , cxMark = Nothing
  , cxPure = Nothing
  , cxVars = M.map (const (Just "it is a variable of the code around this block, which gets its own copy: it can be read here but not changed. Let the block return the new value, or use `for` and `if`, which can assign to it, in the place of `forM_` and `when`")) (cxVars cx) }

at :: Node -> Text -> Text -> [Diagnostic]
at n rule msg = [mkError rule sp msg | Just sp <- [nodeSpan n]]

-- At the first word of a node: the `for` of a loop.
atStart :: Node -> Text -> Text -> [Diagnostic]
atStart n rule msg = [mkError rule (tokSpan t) msg | Just t <- [firstToken n]]

-- The statements of a block.  A block without statements does nothing: it
-- can be a branch of an `if` or a `match` whose value is not used, and
-- nothing else.
block :: Ctx -> Need -> Node -> [Diagnostic]
block cx need b = case blockStatements b of
  [] | need /= Nothing_ ->
    [ mkError "syntax/block-must-end-with-expression" (tokSpan t)
        "a block cannot be empty: the last statement of a block must be an expression, which is the block's value (an action that does nothing is `pure(Unit)`)"
    | t <- take 1 (reverse (childTokens b)) ]
  ss -> noValue need b ++ statements cx need ss

-- A block that ends with `let _ = e?` where its value is needed.
noValue :: Need -> Node -> [Diagnostic]
noValue need b =
  [ mkError "syntax/block-must-end-with-expression" (tokSpan t)
      "the last statement of a block must be an expression, which is the block's value: after `let _ = …?` that is `pure(Unit)`, the action that does nothing"
  | need /= Nothing_, endsWithDrop (blockStatements b), t <- take 1 (reverse (childTokens b)) ]

-- A `try`.  One that is a part of the statements around it (@open@) can
-- leave from its block and its clauses, and its clauses can assign and
-- `yield`; one that stands in an expression is checked as a block of its own
-- is.  The block of either cannot change what is outside it, and the
-- `finally` block can neither do that nor leave.
try_ :: Bool -> Ctx -> Need -> Node -> [Diagnostic]
try_ open cx0 need0 t = concat
  [ concat [expression cx c | c <- childNodes t, nodeKind c `notElem` [KEBlock, KCatch, KFinally]]
  , concatMap protected (tryBlock t)
  , concat [concat [expression cx c | c <- childNodes clause, c /= b] ++ untyped clause ++ block cx need b | (clause, b) <- tryClauses t]
  , concat [block final Nothing_ f ++ stale f | f <- tryFinally t] ]
  where
    cx = if open then ownMarks cx0 else inner cx0 { cxReturn = Just blockInExpression }
    need = case need0 of
      Value _ -> Value True
      _ | open -> need0
        | otherwise -> Result
    protected b = case blockStatements b of
      [] -> [ mkError "syntax/block-must-end-with-expression" (tokSpan c) "the block of a `try` cannot be empty"
            | c <- take 1 (reverse (childTokens b)) ]
      ss -> noValue need b
        ++ statements cx { cxVars = M.mapWithKey (\x -> maybe (Just (inTryBlock x)) Just) (cxVars cx)
                          , cxYield = Just (maybe yieldInTry id (cxYield cx)) } need ss
    final = (inner cx)
      { cxReturn = Just ("`return` " <> leavesFinally)
      , cxLoop = Just leavesFinally
      , cxYield = Just ("syntax/finally-leaves", "`yield` " <> leavesFinally)
      , cxVars = M.map (const (Just inFinally)) (cxVars cx) }
    untyped clause = case [p | p <- childNodes clause, isPatKind (nodeKind p)] of
      [p] | all ((/= KTypeAnn) . nodeKind) (childNodes clause), name p ->
        at p "syntax/catch-type" "a `catch` names the type of the exceptions it catches: `catch (e: IOException) { … }`; every exception is `catch (e: SomeException)`, and a pattern with a constructor needs no type, `catch (ErrorCall(msg))`"
      _ -> []
    name p = nodeKind p `elem` [KPVar, KPWild] || nodeKind p `elem` [KPParen, KPBang] && all name (childNodes p)
    -- the `finally` block is made before a clause runs
    assigned = S.intersection (efAssigns (foldMap (effects . blockStatements . snd) (tryClauses t))) (M.keysSet (cxVars cx))
    stale f =
      [ mkError "syntax/finally-variable" (tokSpan u)
          ("`" <> tokText u <> "` is assigned to in a `catch` clause of this `try`, and the `finally` block would see the value from before the `try`: read it after the `try`")
      | open, u <- freeUses f, S.member (tokText u) assigned ]

-- A collecting loop.  One that is a part of the statements around it
-- (@open@) can do what a loop that is a statement can; one that stands in an
-- expression can neither leave the function nor change a variable of the
-- outside, because only its list gets out of it.
collecting :: Bool -> Ctx -> Node -> [Diagnostic]
collecting open cx0 c = concat
  [ concat [at q "syntax/for-generator" "a `for` starts with what it goes through: `for (let x in xs) { … }`"
           | nodeKind l == KEFor, q <- take 1 (concatMap childNodes (take 1 (childNodes l))), nodeKind q /= KQBind]
    ++ loopConditions (if open then cx0 else cx0 { cxPure = Nothing }) l
    ++ concat [loopBody cx b | b <- drop 1 (childNodes l)]
  | l <- childNodes c ]
  where
    cx = (if open then cx0 else closed) { cxLoop = Nothing, cxYield = Nothing }
    -- its turns are an action of their own, whatever the function is
    closed = cx0
      { cxPure = Nothing
      , cxReturn = Just (maybe "this loop is part of an expression, and `return` leaves a function: a loop that is the whole right side of a `let`, `let ys = for (…) { … }`, can use it" id (cxReturn cx0))
      , cxVars = M.map (const (Just "it is a variable of the code around this loop, and only the list gets out of a loop that is part of an expression: a loop that is the whole right side of a `let`, `let ys = for (…) { … }`, can assign to it")) (cxVars cx0) }

-- The body of a loop.
loopBody :: Ctx -> Node -> [Diagnostic]
loopBody cx b = case blockStatements b of
  [] -> [ mkError "syntax/block-must-end-with-expression" (tokSpan t)
            "the body of a loop cannot be empty: a loop that does nothing in its turns can be left out"
        | t <- take 1 (reverse (childTokens b)) ]
  ss -> statements cx Nothing_ ss

statements :: Ctx -> Need -> [Node] -> [Diagnostic]
statements cx1 need ss0 = earlier ss0 ++ go cx0 ss0
  where
    cx0 = ownMarks cx1
    go _ [] = []
    go cx (s : rest) =
      statement cx (if null rest then need else Nothing_) s
      ++ (case rest of
            next : _ | ends [s] == 0 ->
              at next "syntax/unreachable"
                (if nodeKind s == KEWhile
                   then "this is never reached: the `while` before it has no end, its condition is `True` and there is no `break` in it"
                   else "this is never reached: every path through the statement before it leaves")
            _ -> [])
      ++ shadowed s rest
      ++ [ d | Value False <- [need], null rest, ends [s] > 0
             , d <- if any isAction (init ss0)
                      then at s "syntax/action-in-let" "this branch runs an action before it gives a value, so the `let` has to take the value out of an action as well: put the right side in parentheses with a `?` behind them, `let x = (…)?`, and write `pure(…)` for the value"
                      else concat [atMark m "syntax/action-in-let" markInLet | nodeKind s /= KEBind, m <- take 1 (concatMap marksOf ss0)] ]
      ++ go (declare s cx) rest
    declare s cx = cx { cxVars = M.union (M.fromList [(v, Nothing) | v <- variables s]) (cxVars cx) }
    variables s = [tokText t | nodeKind s == KSVar, p <- take 1 (childNodes s), t <- patBinders p]

    isAction s = nodeKind s `elem` [KSBind, KETry] || isExprKind (nodeKind s) && isPlain s

    -- one name for one variable: nothing in its scope takes the name again
    shadowed s rest =
      [ mkError "syntax/variable-shadowed" (tokSpan t)
          ("`" <> v <> "` is a variable declared with `var` above: choose another name here")
      | v <- variables s, r <- rest, t <- bound r, tokText t == v ]
    bound r = concat
      [ case nodeKind n of
          KPVar -> childTokens n
          KFieldPat | all ((== KName) . nodeKind) (childNodes n) -> concatMap childTokens (childNodes n)
          KDFn -> maybe [] pure (declName n)
          _ -> []
      | n <- universe r ]

    -- `let y = x; var x = 0`: definitions next to each other are one group in
    -- the output, where all see all.  A `let` is still read from top to
    -- bottom: a name of a `let` further down is an error, whatever stands
    -- between the two, and only a `fn` is seen above its definition.
    earlier ss = case ss of
      [] -> []
      _ | (g@(_ : _), rest) <- span (\x -> isDeclaration x && isPlain x) ss ->
            concat (zipWith3 below (scanl (++) [] (map letNames g)) g (drop 1 (tails g)))
            ++ concat [notYet s g | s <- take 1 rest] ++ earlier (drop 1 rest)
      (_ : rest) -> earlier rest

    letNames d = [tokText t | nodeKind d == KDLet, p <- childNodes d, isPatKind (nodeKind p), t <- patBinders p]

    below above d later =
      [ mkError "syntax/used-before-definition" (tokSpan t)
          ("`" <> tokText t <> "` is defined below, and a `let` is read from top to bottom: move the definition of `" <> tokText t <> "` up. Only a `fn` can be used above its definition")
      | t <- freeUses d, tokText t `elem` concatMap letNames later, tokText t `notElem` above ++ letNames d ]

    notYet s g =
            [ mkError "syntax/used-before-definition" (tokSpan t)
                ("`" <> tokText t <> "` is defined below, and this is the one from outside: move the definition up, or choose another name")
            | nodeKind s `elem` [KSVar, KSLetElse] || nodeKind s == KDLet
            , let names = map tokText (concatMap patBinders (take 1 (childNodes s)))
            , d <- g, t <- freeUses d, tokText t `elem` names ]

markInLet :: Text
markInLet = "this branch takes the result of an action with `?`, so the `let` has to take its value out of an action as well: put the right side in parentheses with a `?` behind them, `let x = (…)?`, and write `pure(…)` for the value"

statement :: Ctx -> Need -> Node -> [Diagnostic]
statement cx0 need s = case nodeKind s of
  KEBind -> wholeMark (case need of
      Nothing_ -> "`e?` is all of this statement: a statement runs its action as it is, remove the `?`"
      Result -> wholeBody
      Value False -> "this branch is an action, so the `let` has to take its value out of an action: put the right side in parentheses, `let x = (…)?`, and remove the `?` in the branch"
      Value True -> "the `?` behind the parentheses takes the result of the branch already: remove this one") s
    ++ concatMap (expression cx) (childNodes s)
  KEReturn -> [ d | Nothing <- [cxReturn cx], null (childNodes s), Just _ <- [cxPure cx]
                  , d <- at s "syntax/return-value" "`return` without a value gives `pure(Unit)`, and the result of this function is no action: write the result, `return e`" ]
    ++ [d | Just why <- [cxReturn cx], d <- at s (if why == "`return` " <> leavesFinally then "syntax/finally-leaves" else "syntax/misplaced-return") why]
    ++ concatMap (wholeMark "the result of the function is the action itself, and `return e?` would run it and then give its result back as the action: write `return e`") (childNodes s)
    ++ below
  KEVar | Just j <- jumpName s ->
    [ d | Just why <- [cxLoop cx]
        , d <- if why == leavesFinally then at s "syntax/finally-leaves" ("`" <> j <> "` " <> why)
               else at s "syntax/break-outside-loop" ("`" <> j <> "`: " <> why) ]
  KSAssign -> case childNodes s of
    (v : e) -> expression' e ++ concatMap (breakValue cx) e ++ concat
        [ atStart r "syntax/action-in-let" "a `try` runs actions, so its value comes out of an action: take it with `let v = (try …)?` and assign `x = v`"
        | r <- e, nodeKind r == KETry ]
      ++ case assignment v of
      [] | need /= Nothing_ -> at s "syntax/block-must-end-with-expression"
             "this block ends with an assignment, which is no value: the last statement of the block must be an expression"
      wrong -> wrong
    _ -> []
  KSVar -> case childNodes s of
    (p : e) | not (isVarPat p) -> at p "syntax/variable-pattern" "`var` declares one variable: `var x = …`" ++ expression' e
            | Just l <- collected s -> collecting True cx l ++ listOfAction l ++ selfReference l
            | otherwise -> expression' e ++ concatMap (breakValue cx) e ++ concat
                [ atStart r "syntax/variable-bind"
                    ("a variable is declared with a value: take the result of the `try` with a `let` first, `let first = (try …)?`, and write `var " <> T.concat (map tokText (take 1 (nodeTokens p))) <> " = first`")
                | r <- e, nodeKind r == KETry ]
    _ -> []
  KSLetElse -> letElse
  KSYield -> [d | Just (rule, why) <- [cxYield cx], d <- at s rule why]
    ++ [d | need /= Nothing_, d <- at s "syntax/block-must-end-with-expression"
                                     "this block ends with a `yield`, which is no value: the last statement of the block must be an expression"]
    ++ below ++ concatMap (breakValue cx) (childNodes s)
  KECollect -> collecting False cx s
  KETry -> try_ True cx need s
  KEIf -> [ d | isValue need, length (childNodes s) < 3
              , d <- at s "syntax/if-without-else" "this `if` gives the value of a `let` and needs an `else`" ]
          ++ concatMap (conditions cx) (take 1 (childNodes s)) ++ concatMap branch (drop 1 (childNodes s))
  KEMatch -> concat [if nodeKind c /= KAlt then expression cx c else alternatives cx branch c | c <- childNodes s]
  KEFor -> generatorFirst ++ loop
  KEWhile -> loop
  k | k `elem` [KDLet, KSBind], Just e <- rightSide s, nodeKind e `elem` [KEIf, KEMatch] -> takes ++ statement cx (Value (k == KSBind)) e ++ selfReference e
  k | Just e <- tryOf s ->
    takes ++ concatMap (expression cx) [c | c <- childNodes s, nodeKind c /= KEqRhs, c /= e] ++ try_ True cx (Value True) e ++ selfReference e
    ++ [d | k == KDLet, d <- atStart e "syntax/action-in-let" "a `try` runs actions, so its value comes out of an action: write `let x = (try …)?`"]
  KEOpSeq | CNode v : CTok op : _ <- nodeChildren s, nodeKind v == KEVar, [x] <- childTokens v, tokKind x == TkVarId
          , tokKind op == TkConSym, tokText op == ":=", M.member (tokText x) (cxVars cx) ->
    mkError "syntax/walrus" (tokSpan op)
      ("an assignment is written with `=`: `" <> tokText x <> " = …`; `:=` is an operator like any other, the name of a constructor a library can define")
    : expression cx s
  KEOpSeq | Just op <- yieldOperator cx s ->
    [ mkError "syntax/yield-operator" (tokSpan op)
        ("the value of a `yield` begins directly behind the word, and here the operator `" <> tokText op <> "` follows it, which makes `yield` a name that nothing defines: write "
          <> (if tokText op == "-" then "`yield -x` or `yield (-x)`" else "`yield e`, with the whole value behind it")) ]
    ++ expression cx s
  -- GHC cannot check `=` against `<-` here: where the loop leaves or
  -- assigns, what follows the statement is a function of the list
  KDLet | Just l <- collected s ->
    concatMap (expression cx) [c | c <- childNodes s, nodeKind c /= KEqRhs] ++ collecting True cx l ++ selfReference l
    ++ [d | loopRunsActions l, not (misreadYield cx l), d <- atStart l "syntax/action-in-let" "this loop runs actions, so its list comes out of an action: write `let ys = (for (…) { … })?`"]
  KSBind | Just l <- collected s ->
    takes ++ concatMap (expression cx) [c | c <- childNodes s, nodeKind c /= KEqRhs, c /= l] ++ collecting True cx l ++ selfReference l
    ++ [d | not (loopRunsActions l), d <- atStart l "syntax/pure-loop-bind" "this loop runs no action and its value is the list itself: write `let ys = for (…) { … }`"]
  _ -> expression cx s
  where
    cx = ownMarks cx0
    -- the `?` of a statement that is looked at without it
    takes = [d | Just m <- [bindMark s], Just (rule, why) <- [cxMark cx], d <- atMark m rule why]
    below = expression' (childNodes s)
    isValue v = case v of { Value _ -> True; _ -> False }
    selfReference e =
      [ mkError "syntax/used-before-definition" (tokSpan t)
          ("`" <> tokText t <> "` is being defined here: choose another name for the one or the other")
      | let names = map tokText (concatMap patBinders (filter (isPatKind . nodeKind) (childNodes s)))
      , t <- freeUses e, tokText t `elem` names ]
    expression' = concatMap (expression cx)
    branch b | nodeKind b == KEBlock = block cx need b
             | otherwise = statement cx need b
                 ++ [d | need == Value False, nodeKind b /= KEBind, m <- take 1 (marksOf b), d <- atMark m "syntax/action-in-let" markInLet]
    loop = loopConditions cx s
      ++ concat [loopBody cx { cxLoop = Nothing } b | b <- drop 1 (childNodes s)]
    generatorFirst = case concatMap childNodes (take 1 (childNodes s)) of
      (q : _) | nodeKind q /= KQBind -> at q "syntax/for-generator" "a `for` starts with what it goes through: `for (let x in xs) { … }`"
      _ -> []
    assignment v = case childTokens v of
      (t : _) -> case M.lookup (tokText t) (cxVars cx) of
        Just Nothing -> []
        Just (Just why) -> at v "syntax/outer-variable" ("`" <> tokText t <> "` cannot be assigned to here: " <> why)
        Nothing -> at v "syntax/missing-let"
          ("a definition in a block must start with `let`: `let " <> tokText t <> " = …`; only a variable declared with `var " <> tokText t <> " = …` can be assigned to; a record update is written `{ ...p, " <> tokText t <> " = … }`")
      [] -> []
    -- a list that is needed as a value, where the loop gives an action
    listOfAction l =
      [d | loopRunsActions l, not (misreadYield cx l), d <- atStart l "syntax/action-in-let" "this loop runs actions, so its list comes out of an action: take the list first, `let ys = (for (…) { … })?`"]
    letElse =
      let pat = take 1 (childNodes s)
          blocks = [b | b <- drop 1 (childNodes s), nodeKind b == KEBlock]
      in concat
          [ [ d | p <- pat, nodeKind p `elem` [KPVar, KPWild]
                , d <- at p "syntax/irrefutable-let-else" "this pattern matches every value, so the `else` would never run: remove it, or name the constructor to match, `let Just(x) = …`" ]
          , [ d | b <- blocks, ends (blockStatements b) /= 0
                , d <- at (maybe b id (listToMaybe (reverse (blockStatements b)))) "syntax/else-must-leave"
                    "the `else` of a `let` has to leave: it ends with `return`, `break` or `continue`" ]
          , maybe [] (expression cx) (rightSide s)
          , concat [listOfAction l | Just l <- [rightSide s], nodeKind l == KECollect]
          , concatMap (statements cx Nothing_ . blockStatements) blocks ]
