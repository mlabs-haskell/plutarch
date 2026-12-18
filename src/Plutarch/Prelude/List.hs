-- Needed because otherwise punsafeUncons is asymmetric with regard to pmatch
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

module Plutarch.Prelude.List
  ( pnil,
    pcons,
    pnull,
    pfoldr,
    pfoldl,
    plength,
    pindex,
    pfind,
    pfindIndices,
    pfilter,
    pany,
    pall,
    pelem,
    pcount,
    punsafeIndex,
    punsafeHead,
    punsafeTail,
    punsafeUncons,
    punsafeDrop,
  )
where

import Data.Kind (Type)
import Plutarch.Backend.Term (Term)
import Plutarch.Prelude.Maybe (PMaybe, pjust, pnothing)
import Plutarch.Primitive.BuiltinFun qualified as BF
import Plutarch.Primitive.Composite (PBList (PBCons, PBNil))
import Plutarch.Primitive.DerivedFun (pif)
import Plutarch.Primitive.DerivedFun qualified as DF
import Plutarch.Primitive.Eq (PEq, (#==))
import Plutarch.Primitive.Function (plam1)
import Plutarch.Primitive.Liftable (PLiftable, pconstant)
import Plutarch.Primitive.Match (pmatch)
import Plutarch.Primitive.Representation
  ( PlutarchType,
    pfundamental,
    punsafeSecondary,
    (#),
    (#$),
  )
import Plutarch.Primitive.Singular ((:~>))
import Plutarch.Primitive.Singular qualified as S
import Plutarch.Primitive.Term (pfix, plam')

-- | Returns the empty list.
--
-- @since 2.0.0
pnil ::
  forall (a :: Type).
  (PLiftable a) =>
  Term (PBList a)
pnil = pconstant []

-- | Adds an element to the front of a list.
--
-- @since 2.0.0
pcons ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term a ->
  Term (PBList a) ->
  Term (PBList a)
pcons x xs = BF.pmkCons # x # xs

-- | Checks whether a list is empty.
--
-- @since 2.0.0
pnull ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a) ->
  Term S.PBool
pnull xs = BF.pnullList # xs

-- | @since 2.0.0
pcount ::
  forall (a :: Type).
  (PlutarchType a) =>
  (Term a -> Term S.PBool) ->
  Term (PBList a) ->
  Term S.PNatural
pcount p =
  pfoldr
    ( \x acc ->
        pif
          (p x)
          (punsafeSecondary $ BF.paddInteger # pfundamental acc # pconstant 1)
          acc
    )
    (pconstant 0)

-- | @since 2.0.0
pfind ::
  forall (a :: Type).
  (PlutarchType a) =>
  (Term a -> Term S.PBool) ->
  Term (PBList a) ->
  Term (PMaybe a)
pfind p ell = go # ell
  where
    go :: Term (PBList a :~> PMaybe a)
    go = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> pnothing
      PBCons x xs' ->
        pif
          (p x)
          (pjust x)
          (self # xs')

-- | Returns the indices of the elements that satisfy the predicate, in
-- ascending order.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:findIndices findIndices>.
--
-- @since 2.0.0
pfindIndices ::
  forall (a :: Type).
  (PlutarchType a) =>
  (Term a -> Term S.PBool) ->
  Term (PBList a) ->
  Term (PBList S.PNatural)
pfindIndices p ell = go # pconstant 0 # ell
  where
    go :: Term (S.PInteger :~> PBList a :~> PBList S.PNatural)
    go = pfix $ \self -> plam' $ \ix -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> pconstant []
      PBCons x xs' ->
        let rest = self # (BF.paddInteger # ix # pconstant 1) # xs'
         in pif (p x) (BF.pmkCons # punsafeSecondary ix # rest) rest

-- | Keeps the elements that satisfy the predicate, in their original order.
--
-- @since 2.0.0
pfilter ::
  forall (a :: Type).
  (PlutarchType a) =>
  (Term a -> Term S.PBool) ->
  Term (PBList a) ->
  Term (PBList a)
pfilter p ell = go # ell
  where
    go :: Term (PBList a :~> PBList a)
    go = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      -- Builtin lists are typed, so we return the input's own empty list
      -- rather than constructing one.
      PBNil -> xs
      PBCons x xs' ->
        pif
          (p x)
          (BF.pmkCons # x #$ self # xs')
          (self # xs')

-- | Checks whether any element satisfies the predicate. Stops at the first
-- one that does.
--
-- @since 2.0.0
pany ::
  forall (a :: Type).
  (PlutarchType a) =>
  (Term a -> Term S.PBool) ->
  Term (PBList a) ->
  Term S.PBool
pany p ell = go # ell
  where
    go :: Term (PBList a :~> S.PBool)
    go = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> DF.pfalse
      PBCons x xs' -> pif (p x) DF.ptrue (self # xs')

-- | Checks whether all elements satisfy the predicate. Stops at the first one
-- that doesn't.
--
-- @since 2.0.0
pall ::
  forall (a :: Type).
  (PlutarchType a) =>
  (Term a -> Term S.PBool) ->
  Term (PBList a) ->
  Term S.PBool
pall p ell = go # ell
  where
    go :: Term (PBList a :~> S.PBool)
    go = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> DF.ptrue
      PBCons x xs' -> pif (p x) (self # xs') DF.pfalse

-- | Checks whether the element is in the list.
--
-- @since 2.0.0
pelem ::
  forall (a :: Type).
  (PEq a) =>
  Term a ->
  Term (PBList a) ->
  Term S.PBool
pelem x = pany (#== x)

-- | @since 2.0.0
pindex ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a) ->
  Term S.PNatural ->
  Term (PMaybe a)
pindex ell ix = go # pfundamental ix # ell
  where
    go :: Term (S.PInteger :~> PBList a :~> PMaybe a)
    go = pfix $ \self -> plam' $ \currIx -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> pnothing
      PBCons x xs' ->
        pif
          (currIx #== pconstant 0)
          (pjust x)
          (self # (BF.psubtractInteger # currIx # pconstant 1) # xs')

-- | @since 2.0.0
plength ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a) ->
  Term S.PNatural
plength = punsafeSecondary . pfoldr (\_ acc -> BF.paddInteger # pconstant 1 # acc) (pconstant 0)

-- | @since 2.0.0
pfoldr ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b) =>
  (Term a -> Term b -> Term b) ->
  Term b ->
  Term (PBList a) ->
  Term b
pfoldr f acc xs = go # xs
  where
    go :: Term (PBList a :~> b)
    go = pfix $ \self -> plam' $ \ell -> pmatch ell $ \case
      PBNil -> acc
      PBCons h t -> plam1 (f h) #$ self # t

-- | @since 2.0.0
pfoldl ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b) =>
  (Term b -> Term a -> Term b) ->
  Term b ->
  Term (PBList a) ->
  Term b
pfoldl f acc xs = go # acc # xs
  where
    go :: Term (b :~> PBList a :~> b)
    go = pfix $ \self -> plam' $ \acc' -> plam' $ \ell -> pmatch ell $ \case
      PBNil -> acc'
      PBCons h t -> self # f acc' h # t

-- | Retrieves the element at the given (zero-indexed) position in the 'PBList'
-- argument. This involves only two builtin calls, which makes this more
-- efficient than using a list crawl if you need an index higher than @0@.
--
-- = Note
--
-- This operation is unsafe: if given an index that is out of bounds, it will
-- error. We provide this operation for efficiency, but use it with care.
--
-- @since 2.0.0
punsafeIndex ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a) ->
  Term S.PNatural ->
  Term a
punsafeIndex ell i = BF.pheadList #$ BF.pdropList # i # ell

-- | Retrieves the first element of the argument. Faster than indexing or a
-- 'pmatch' if you don't need any other elements.
--
-- = Note
--
-- This operation is unsafe, as it will error on an empty argument.
--
-- @since 2.0.0
punsafeHead ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a) ->
  Term a
punsafeHead ell = BF.pheadList # ell

-- | As @'punsafeDrop' 1@, but faster and less code. This operation is unsafe
-- for the same reason as 'punsafeDrop' is.
--
-- @since 2.0.0
punsafeTail ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a) ->
  Term (PBList a)
punsafeTail ell = BF.ptailList # ell

-- | Get both the first element and all but the first element of the argument,
-- and pass it to the continuation given. Less code than a 'pmatch' if you know
-- that the argument is non-empty (and don't mind an error if it is).
--
-- @since 2.0.0
punsafeUncons ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b) =>
  Term (PBList a) ->
  Term (a :~> PBList a :~> b) ->
  Term b
punsafeUncons = DF.pheadTailList

-- | Discards the given number of items from the argument list and returns
-- whatever is left.
--
-- = Note
--
-- This operation is unsafe: if the number of items to discard is greater than
-- the length of the list argument, this will error.
--
-- @since 2.0.0
punsafeDrop ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term S.PNatural ->
  Term (PBList a) ->
  Term (PBList a)
punsafeDrop howMany ell = BF.pdropList # howMany # ell
