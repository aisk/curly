{-# LINE 1 "modules.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{-# COLUMN 1 #-}module Data.Queue (Data.Foldable.toList, Data.List.NonEmpty.NonEmpty(..), (Data.List.NonEmpty.<|), {-* 队列 -}Data.Queue.Queue, Data.Queue.empty, {-* Ops -}Data.Queue.lookup, Data.Queue.filter, Data.Queue.one, Data.Queue.two, type (Data.Queue.~>), Data.Queue.Pair, Data.Queue.Def(..), Data.Queue.Void, (Data.Queue.!=.)) where {

       import Data.Foldable ( toList);
       import Data.List.NonEmpty ( NonEmpty(..), (<|));
import qualified{-# COLUMN 8 #-}Data.Map as Map;



-- | A queue.
              data Queue a ={-# COLUMN 20 #-}Queue    { front::[a], back::[a] };

-- | The empty one
           empty :: forall a.{-# COLUMN 19 #-}Queue a;{-# COLUMN 12 #-}empty           = Queue { front = [], back = [] };

   rebalance :: forall{-# COLUMN 14 #-}a.    Queue a -> Queue a;{-# COLUMN 4 #-}rebalance    q                      = case  (q.front) of {
  [] -> Queue { front = reverse q.back , back = [] };
  _ -> q
};




-- | Looks up.
          lookup :: forall a.
  -- | the index
     Int ->
  -- | the queue
     Queue a ->
   Maybe a;
{-# LINE 24 "modules.curly" #-}
          lookup

  n

  q =

(let {q' = rebalance q } in
  Map.lookup n (Map.fromList(zip [0..]  q'.front))
);{-# NOINLINE lookup #-};
          filter :: forall a. ({-# COLUMN 21 #-}a -> Bool) -> Queue a -> Queue a;{-# COLUMN 11 #-}filter p             q                      =
     q {
  front = [x |     x <- q.front, p x ],
  back = [x |     x <- q.back, p x ] };

           (one, two) = ((1 ::Int), 'x');
       type (~>) f  g  = forall a. f a  -> g a;
       type Pair a  = (a, a);
       class Def a where {def ::{-# COLUMN 32 #-}a };
       data Void;
          (!=.) :: Int ->  Int ->Bool;{-# COLUMN 11 #-}(!=.) a       b             = a /= b;
infix 4 !=.
}
