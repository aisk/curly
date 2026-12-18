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
  , hasEmptyBranch
  , bodyStatement
  , ends
  , isForever
  , collected
  , loopRunsActions
  , statementActs
  , universe
    -- * Checks
  , controlChecks
  ) where

import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe)
import qualified Data.Set as S
import Data.Text (Text)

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

-- | The right side of a @let@ or a bind statement.
rightSide :: Node -> Maybe Node
rightSide n = case nodeKind n of
  KDLet -> listToMaybe [e | r <- childNodes n, nodeKind r == KEqRhs, e <- childNodes r]
  KSLetElse -> listToMaybe [e | r <- childNodes n, nodeKind r == KEqRhs, e <- childNodes r]
  _ -> listToMaybe [e | e <- reverse (childNodes n), isExprKind (nodeKind e)]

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
      k | k `elem` [KDLet, KSBind], Just e <- rightSide s, nodeKind e `elem` [KEIf, KEMatch] -> one e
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

-- | Does the body of a loop run actions?  Then the loop is an action that
-- gives its list, and otherwise the list itself.  GHC cannot tell the two
-- apart where the loop is continued with its list, so this decides.
loopRunsActions :: Node -> Bool
loopRunsActions l = case nodeKind l of
  KECollect -> any loopRunsActions (childNodes l)
  _ -> any statementActs (concatMap blockStatements (drop 1 (childNodes l)))

-- | Does a statement of the body of a loop run an action?  A bind does, and
-- an expression that stands as a statement; definitions, assignments, jumps
-- and @yield@ do not.  A statement that contains such statements runs what
-- they run.
statementActs :: Node -> Bool
statementActs s = case nodeKind s of
  KSBind -> True
  KSLetElse -> any (any statementActs . blockStatements) [b | b <- drop 1 (childNodes s), nodeKind b == KEBlock]
  KEVar | Just _ <- jumpName s -> False
  KEReturn -> False
  k | isPlain s -> isExprKind k
  KEIf -> any (any statementActs . branchStatements) (drop 1 (childNodes s))
  KEMatch -> any (any statementActs . branchStatements) (concatMap altBranches [a | a <- childNodes s, nodeKind a == KAlt])
  KEFor -> loopRunsActions s
  KEWhile -> loopRunsActions s
  _ -> False

-- | A statement the rest of the block simply follows: nothing in it leaves,
-- and it introduces no variable and no early exit.
isPlain :: Node -> Bool
isPlain s = nodeKind s `notElem` [KSVar, KSLetElse] && effects [s] == mempty && not (hasEmptyBranch s)

-- | Has an @if@ or a @match@ a branch that does nothing, @{ }@?  The rest
-- of the block follows such a branch directly, so the statement is not an
-- expression with a value in every branch.
hasEmptyBranch :: Node -> Bool
hasEmptyBranch s = case nodeKind s of
  KEIf -> any branch (drop 1 (childNodes s))
  KEMatch -> any branch (concatMap altBranches [a | a <- childNodes s, nodeKind a == KAlt])
  _ -> False
  where branch b = nodeKind b == KEBlock && null (blockStatements b) || any hasEmptyBranch (branchStatements b)

-- | The body of @fn f(x) = match (x) { … }@ and of
-- @fn f(x) = if (c) … else …@: the @match@ or the @if@, which is then the
-- one statement of the function, as in @fn f(x) { match (x) { … } }@.
bodyStatement :: Node -> Maybe Node
bodyStatement r = case childNodes r of
  [e] | nodeKind r == KEqRhs, nodeKind e == KEMatch || nodeKind e == KEIf && length (childNodes e) == 3 -> Just e
  _ -> Nothing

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
    _ -> 1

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
  }

-- What the last statement of a sequence is for.
data Need
  = Nothing_   -- ^ its value is dropped
  | Result     -- ^ it is the value of the block
  | Value Bool -- ^ it is the value of a @let@ (or of a bind statement)
  deriving Eq

-- | The misuses of the statements of this module in a file.
controlChecks :: Node -> [Diagnostic]
controlChecks = expression (Ctx (Just inExpression) (Just noLoop) M.empty (Just noCollecting))

inExpression, noLoop :: Text
inExpression = "`return` is a statement of a block: it cannot stand inside an expression"
noLoop = "there is no loop around it; `break` and `continue` are statements of the body of a `for` or a `while`"

noCollecting, otherFunction :: (Text, Text)
noCollecting = ("syntax/yield-outside-loop", "`yield` adds a value to the list a loop gives, and no loop around it has a value that is used: give the loop a name, `let ys = for (…) { … }`")
otherFunction = ("syntax/yield-in-function", "`yield` belongs to the loop, and this is another function or a block of its own: use `for` and `if` in the place of `forM_` and `when`")

-- A node that is not a statement.
expression :: Ctx -> Node -> [Diagnostic]
expression cx n = case nodeKind n of
  KDFn -> concatMap (functionBody True) (childNodes n)
  KELambda -> concatMap (functionBody False) (childNodes n)
  KETrailing -> case childNodes n of
    [f, b] -> expression cx f ++ block (trailingCtx f) Result b
    cs -> concatMap (expression cx) cs
  KEBlock -> block (inner cx { cxReturn = Just "this block is part of an expression, and `return` leaves a function: only the block of a function, a lambda or a call can use it, and the branches of a `match` or an `if` that is the whole body of a function, `fn f(x) = match (x) { … }`" })
                   Result n
  KEReturn -> at n "syntax/misplaced-return" inExpression ++ below
  KEIf | length (childNodes n) == 2 ->
    at n "syntax/if-without-else" "an `if` inside an expression needs an `else`; without one it can only be a statement of a block" ++ below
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
    loopError = at n "syntax/misplaced-loop" "a loop is a statement of a block and has no value that could be used here: to use the list of what it yields, give the loop a name, `let ys = for (…) { … }`"
    functionBody named c
      | nodeKind c == KEBlock = block (inner cx { cxReturn = Nothing }) Result c
      | named, Just e <- bodyStatement c = statements (inner cx { cxReturn = Nothing }) Result [e]
      | named, nodeKind c == KEqRhs, [e] <- childNodes c, nodeKind e == KECollect = collecting True (inner cx { cxReturn = Nothing }) e
      | otherwise = expression (inner cx { cxReturn = Just inExpression }) c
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
        "a block cannot be empty: the last statement of a block must be an expression, which is the block's value (an action that does nothing is `pure(())`)"
    | t <- take 1 (reverse (childTokens b)) ]
  ss -> statements cx need ss

-- A collecting loop.  One that is a part of the statements around it
-- (@open@) can do what a loop that is a statement can; one that stands in an
-- expression can neither leave the function nor change a variable of the
-- outside, because only its list gets out of it.
collecting :: Bool -> Ctx -> Node -> [Diagnostic]
collecting open cx0 c = concat
  [ concat [at q "syntax/for-generator" "a `for` starts with what it goes through: `for (let x <- xs) { … }`"
           | nodeKind l == KEFor, q <- take 1 (concatMap childNodes (take 1 (childNodes l))), nodeKind q /= KQBind]
    ++ concatMap (expression cx0) (take 1 (childNodes l))
    ++ concat [loopBody cx b | b <- drop 1 (childNodes l)]
  | l <- childNodes c ]
  where
    cx = (if open then cx0 else closed) { cxLoop = Nothing, cxYield = Nothing }
    closed = cx0
      { cxReturn = Just (maybe "this loop is part of an expression, and `return` leaves a function: a loop that is the whole right side of a `let`, `let ys = for (…) { … }`, can use it" id (cxReturn cx0))
      , cxVars = M.map (const (Just "it is a variable of the code around this loop, and only the list gets out of a loop that is part of an expression: a loop that is the whole right side of a `let`, `let ys = for (…) { … }`, can assign to it")) (cxVars cx0) }

-- The body of a loop.
loopBody :: Ctx -> Node -> [Diagnostic]
loopBody cx b = case blockStatements b of
  [] -> [ mkError "syntax/block-must-end-with-expression" (tokSpan t)
            "the body of a loop cannot be empty: a loop that does nothing in its turns can be left out"
        | t <- take 1 (reverse (childTokens b)) ]
  ss -> statements cx Nothing_ ss

statements :: Ctx -> Need -> [Node] -> [Diagnostic]
statements cx0 need ss0 = earlier ss0 ++ go cx0 ss0
  where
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
      ++ [ d | Value False <- [need], null rest, ends [s] > 0, any isAction (init ss0)
             , d <- at s "syntax/action-in-let" "this branch runs an action before it gives a value, so the `let` has to take the value out of an action as well: use `<-`, and `pure(…)` for the value" ]
      ++ go (declare s cx) rest
    declare s cx = cx { cxVars = M.union (M.fromList [(v, Nothing) | v <- variables s]) (cxVars cx) }
    variables s = [tokText t | nodeKind s == KSVar, p <- take 1 (childNodes s), t <- patBinders p]

    isAction s = nodeKind s == KSBind || isExprKind (nodeKind s) && isPlain s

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

    -- `let y = x; var x = 0`: the `let`s before belong together and see each
    -- other, but not a name that comes from a `var` or a `let … else`
    earlier ss = case ss of
      [] -> []
      _ | (g@(_ : _), s : rest) <- span (\x -> isDeclStmtKind (nodeKind x) && isPlain x) ss ->
            [ mkError "syntax/used-before-definition" (tokSpan t)
                ("`" <> tokText t <> "` is defined below, and this is the one from outside: move the definition up, or choose another name")
            | nodeKind s `elem` [KSVar, KSLetElse] || nodeKind s == KDLet
            , let names = map tokText (concatMap patBinders (take 1 (childNodes s)))
            , d <- g, t <- freeUses d, tokText t `elem` names ]
            ++ earlier rest
      (_ : rest) -> earlier rest

statement :: Ctx -> Need -> Node -> [Diagnostic]
statement cx need s = case nodeKind s of
  KEReturn -> [d | Just why <- [cxReturn cx], d <- at s "syntax/misplaced-return" why] ++ below
  KEVar | Just j <- jumpName s -> [d | Just why <- [cxLoop cx], d <- at s "syntax/break-outside-loop" ("`" <> j <> "`: " <> why)]
  KSAssign -> case childNodes s of
    (v : e) -> expression' e ++ case assignment v of
      [] | need /= Nothing_ -> at s "syntax/block-must-end-with-expression"
             "this block ends with an assignment, which is no value: the last statement of the block must be an expression"
      wrong -> wrong
    _ -> []
  KSVar -> case childNodes s of
    (p : e) | not (isVarPat p) -> at p "syntax/variable-pattern" "`var` declares one variable: `var x = …`" ++ expression' e
            | Just l <- collected s -> collecting True cx l ++ listOfAction l ++ selfReference l
            | otherwise -> expression' e
    _ -> []
  KSLetElse -> letElse
  KSYield -> [d | Just (rule, why) <- [cxYield cx], d <- at s rule why]
    ++ [d | need /= Nothing_, d <- at s "syntax/block-must-end-with-expression"
                                     "this block ends with a `yield`, which is no value: the last statement of the block must be an expression"]
    ++ below
  KECollect -> collecting False cx s
  KEIf -> [ d | isValue need, length (childNodes s) < 3
              , d <- at s "syntax/if-without-else" "this `if` gives the value of a `let` and needs an `else`" ]
          ++ expression' (take 1 (childNodes s)) ++ concatMap branch (drop 1 (childNodes s))
  KEMatch -> concat
    [ if nodeKind c /= KAlt then expression cx c else
        concat [ expression' (conditions r) ++ concatMap branch (take 1 (reverse (childNodes r)))
               | r <- childNodes c, nodeKind r `elem` [KArrowRhs, KGuardAlt] ]
    | c <- childNodes s ]
  KEFor -> generatorFirst ++ loop
  KEWhile -> loop
  k | k `elem` [KDLet, KSBind], Just e <- rightSide s, nodeKind e `elem` [KEIf, KEMatch] -> statement cx (Value (k == KSBind)) e ++ selfReference e
  -- GHC cannot check `=` against `<-` here: where the loop leaves or
  -- assigns, what follows the statement is a function of the list
  KDLet | Just l <- collected s ->
    concatMap (expression cx) [c | c <- childNodes s, nodeKind c /= KEqRhs] ++ collecting True cx l ++ selfReference l
    ++ [d | loopRunsActions l, d <- atStart l "syntax/action-in-let" "this loop runs actions, so its list comes out of an action: use `<-`"]
  KSBind | Just l <- collected s ->
    concatMap (expression cx) [c | c <- childNodes s, c /= l] ++ collecting True cx l ++ selfReference l
    ++ [d | not (loopRunsActions l), d <- atStart l "syntax/pure-loop-bind" "this loop runs no action and its value is the list itself: use `=`"]
  _ -> expression cx s
  where
    below = expression' (childNodes s)
    isValue v = case v of { Value _ -> True; _ -> False }
    selfReference e =
      [ mkError "syntax/used-before-definition" (tokSpan t)
          ("`" <> tokText t <> "` is being defined here: choose another name for the one or the other")
      | let names = map tokText (concatMap patBinders (filter (isPatKind . nodeKind) (childNodes s)))
      , t <- freeUses e, tokText t `elem` names ]
    expression' = concatMap (expression cx)
    conditions r = take (length (childNodes r) - 1) (childNodes r)
    branch b | nodeKind b == KEBlock = block cx need b
             | otherwise = statement cx need b
    loop = expression' (take 1 (childNodes s))
      ++ concat [loopBody cx { cxLoop = Nothing } b | b <- drop 1 (childNodes s)]
    generatorFirst = case concatMap childNodes (take 1 (childNodes s)) of
      (q : _) | nodeKind q /= KQBind -> at q "syntax/for-generator" "a `for` starts with what it goes through: `for (let x <- xs) { … }`"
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
      [d | loopRunsActions l, d <- atStart l "syntax/action-in-let" "this loop runs actions, so its list comes out of an action: take the list first, `let ys <- for (…) { … }`"]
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
