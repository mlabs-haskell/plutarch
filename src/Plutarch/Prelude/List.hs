-- Needed because otherwise punsafeUncons is asymmetric with regard to pmatch
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

module Plutarch.Prelude.List
  ( -- * Construction
    pnil,
    pcons,
    psingleton,
    preplicate,

    -- * Elements
    phead,
    ptail,
    plast,
    pindex,
    puniqueElement,

    -- * Queries
    pnull,
    plength,
    pelem,
    pnotElem,
    pelemBy,
    pany,
    pall,
    pcount,
    pcheckSorted,

    -- * Searching
    pfind,
    pfindIndex,
    pfindIndices,

    -- * Transformation
    pmap,
    pconcatMap,
    pmapMaybe,
    pzipWith,
    pfilter,
    preverse,
    pnub,
    pnubBy,

    -- * Combination
    pappend,
    prevAppend,
    pconcat,

    -- * Sublists
    ptake,
    pdrop,
    ptakeWhile,
    pdropWhile,

    -- * Folds
    pfoldr,
    pfoldrLazy,
    pfoldl,

    -- * Unsafe
    punsafeHead,
    punsafeTail,
    punsafeUncons,
    punsafeIndex,
  )
where

import Data.Kind (Type)
import Plutarch.Backend.Term (PDelayed, Term)
import Plutarch.Prelude.Maybe (PMaybe (PJust, PNothing), pjust, pnothing)
import Plutarch.Primitive.BuiltinFun qualified as BF
import Plutarch.Primitive.Composite (PBList (PBCons, PBNil))
import Plutarch.Primitive.DerivedFun (pif)
import Plutarch.Primitive.DerivedFun qualified as DF
import Plutarch.Primitive.Eq (PEq, (#==))
import Plutarch.Primitive.Function (plam1, plam2, plam3)
import Plutarch.Primitive.Liftable (PLiftable, pconstant)
import Plutarch.Primitive.Match (pmatch)
import Plutarch.Primitive.Ord (POrd, (#<=))
import Plutarch.Primitive.Representation
  ( PlutarchType (PRepresentation),
    pfundamental,
    punsafeSecondary,
    (#),
    (#$),
  )
import Plutarch.Primitive.Singular ((:~>))
import Plutarch.Primitive.Singular qualified as S
import Plutarch.Primitive.Term (pdelay, pfix, pforce, plam', punsafeCoerce)

-- | Returns the empty list.
--
-- @since 2.0.0
pnil ::
  forall (a :: Type).
  (PLiftable (PRepresentation a)) =>
  Term (PBList a)
pnil = punsafeCoerce $ pconstant @(PBList (PRepresentation a)) []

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
pcount p' xs' = pcountTerm # plam1 p' # xs'
  where
    pcountTerm :: Term ((a :~> S.PBool) :~> PBList a :~> S.PNatural)
    pcountTerm = plam2 $ \p xs ->
      pfoldr
        ( \x acc ->
            pif
              (p # x)
              (punsafeSecondary $ BF.paddInteger # pfundamental acc # pconstant 1)
              acc
        )
        (pconstant 0)
        xs

-- | @since 2.0.0
pfind ::
  forall (a :: Type).
  (PlutarchType a) =>
  (Term a -> Term S.PBool) ->
  Term (PBList a) ->
  Term (PMaybe a)
pfind p' ell' = pfindTerm # plam1 p' # ell'
  where
    pfindTerm :: Term ((a :~> S.PBool) :~> PBList a :~> PMaybe a)
    pfindTerm = plam2 $ \p ell -> go p # ell

    go :: Term (a :~> S.PBool) -> Term (PBList a :~> PMaybe a)
    go p = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> pnothing
      PBCons x xs' ->
        pif
          (p # x)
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
pfindIndices p' ell' = pfindIndicesTerm # plam1 p' # ell'
  where
    pfindIndicesTerm :: Term ((a :~> S.PBool) :~> PBList a :~> PBList S.PNatural)
    pfindIndicesTerm = plam2 $ \p ell -> go p # pconstant 0 # ell

    go :: Term (a :~> S.PBool) -> Term (S.PInteger :~> PBList a :~> PBList S.PNatural)
    go p = pfix $ \self -> plam' $ \ix -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> pconstant []
      PBCons x xs' ->
        let rest = self # (BF.paddInteger # ix # pconstant 1) # xs'
         in pif (p # x) (BF.pmkCons # punsafeSecondary ix # rest) rest

-- | Keeps the elements that satisfy the predicate, in their original order.
--
-- @since 2.0.0
pfilter ::
  forall (a :: Type).
  (PlutarchType a) =>
  (Term a -> Term S.PBool) ->
  Term (PBList a) ->
  Term (PBList a)
pfilter p' ell' = pfilterTerm # plam1 p' # ell'
  where
    pfilterTerm :: Term ((a :~> S.PBool) :~> PBList a :~> PBList a)
    pfilterTerm = plam2 $ \p ell -> go p # ell

    go :: Term (a :~> S.PBool) -> Term (PBList a :~> PBList a)
    go p = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      -- Builtin lists are typed, so we return the input's own empty list
      -- rather than constructing one.
      PBNil -> xs
      PBCons x xs' ->
        pif
          (p # x)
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
pany p' ell' = panyTerm # plam1 p' # ell'
  where
    panyTerm :: Term ((a :~> S.PBool) :~> PBList a :~> S.PBool)
    panyTerm = plam2 $ \p ell -> go p # ell

    go :: Term (a :~> S.PBool) -> Term (PBList a :~> S.PBool)
    go p = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> DF.pfalse
      PBCons x xs' -> pif (p # x) DF.ptrue (self # xs')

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
pall p' ell' = pallTerm # plam1 p' # ell'
  where
    pallTerm :: Term ((a :~> S.PBool) :~> PBList a :~> S.PBool)
    pallTerm = plam2 $ \p ell -> go p # ell

    go :: Term (a :~> S.PBool) -> Term (PBList a :~> S.PBool)
    go p = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> DF.ptrue
      PBCons x xs' -> pif (p # x) (self # xs') DF.pfalse

-- | Checks whether the element is in the list.
--
-- @since 2.0.0
pelem ::
  forall (a :: Type).
  (PEq a) =>
  Term a ->
  Term (PBList a) ->
  Term S.PBool
pelem y' xs' = pelemTerm # y' # xs'
  where
    pelemTerm :: Term (a :~> PBList a :~> S.PBool)
    pelemTerm = plam2 $ pelemBy (#==)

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
plength ell' = plengthTerm # ell'
  where
    plengthTerm :: Term (PBList a :~> S.PNatural)
    plengthTerm = plam1 $ punsafeSecondary . pfoldr (\_ acc -> BF.paddInteger # pconstant 1 # acc) (pconstant 0)

-- | @since 2.0.0
pfoldr ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b) =>
  (Term a -> Term b -> Term b) ->
  Term b ->
  Term (PBList a) ->
  Term b
pfoldr f' acc' xs' = pfoldrTerm # plam2 f' # acc' # xs'
  where
    pfoldrTerm :: Term ((a :~> b :~> b) :~> b :~> PBList a :~> b)
    pfoldrTerm = plam3 $ \f acc xs -> go f acc # xs

    go :: Term (a :~> b :~> b) -> Term b -> Term (PBList a :~> b)
    go f acc = pfix $ \self -> plam' $ \ell -> pmatch ell $ \case
      PBNil -> acc
      PBCons h t -> f # h #$ self # t

-- | Folds a list from the right, folding the rest of the list only where the
-- function forces it. Unlike 'pfoldr', this lets the function stop early by
-- not forcing its second argument. The initial value is delayed too, and is
-- only forced if the fold reaches the end of the list.
--
-- = Note
--
-- The function's second argument is the fold of the rest of the list, delayed.
-- Each 'Plutarch.Primitive.Term.pforce' of it evaluates it again, so force it
-- at most once on each path through the function.
--
-- @since 2.0.0
pfoldrLazy ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b) =>
  (Term a -> Term (PDelayed b) -> Term b) ->
  Term (PDelayed b) ->
  Term (PBList a) ->
  Term b
pfoldrLazy f' acc' xs' = pfoldrLazyTerm # plam2 f' # acc' # xs'
  where
    pfoldrLazyTerm :: Term ((a :~> PDelayed b :~> b) :~> PDelayed b :~> PBList a :~> b)
    pfoldrLazyTerm = plam3 $ \f acc xs -> go f acc # xs

    go :: Term (a :~> PDelayed b :~> b) -> Term (PDelayed b) -> Term (PBList a :~> b)
    go f acc = pfix $ \self -> plam' $ \ell -> pmatch ell $ \case
      PBNil -> pforce acc
      PBCons h t -> f # h # pdelay (self # t)

-- | @since 2.0.0
pfoldl ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b) =>
  (Term b -> Term a -> Term b) ->
  Term b ->
  Term (PBList a) ->
  Term b
pfoldl f' acc' xs' = pfoldlTerm # plam2 f' # acc' # xs'
  where
    pfoldlTerm :: Term ((b :~> a :~> b) :~> b :~> PBList a :~> b)
    pfoldlTerm = plam3 $ \f acc xs -> go f # acc # xs

    go :: Term (b :~> a :~> b) -> Term (b :~> PBList a :~> b)
    go f = pfix $ \self -> plam' $ \acc -> plam' $ \ell -> pmatch ell $ \case
      PBNil -> acc
      PBCons h t -> self # (f # acc # h) # t

-- | Checks whether the element is not in the list.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:notElem notElem>.
--
-- @since 2.0.0
pnotElem ::
  forall (a :: Type).
  (PEq a) =>
  Term a ->
  Term (PBList a) ->
  Term S.PBool
pnotElem x' xs' = pnotElemTerm # x' # xs'
  where
    pnotElemTerm :: Term (a :~> PBList a :~> S.PBool)
    pnotElemTerm = plam2 $ \x xs -> DF.pnot $ pelem x xs

-- | Checks whether the list has an element equal to the given one, using the
-- given equality. The equality is given the list's element first.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:elemBy elemBy>.
--
-- @since 2.0.0
pelemBy ::
  forall (a :: Type).
  (PlutarchType a) =>
  (Term a -> Term a -> Term S.PBool) ->
  Term a ->
  Term (PBList a) ->
  Term S.PBool
pelemBy eq' y' xs' = pelemByTerm # plam2 eq' # y' # xs'
  where
    pelemByTerm :: Term ((a :~> a :~> S.PBool) :~> a :~> PBList a :~> S.PBool)
    pelemByTerm = plam3 $ \eq y xs -> pany (\x -> eq # x # y) xs

-- | Returns the index of the first element that satisfies the predicate.
-- Returns 'PNothing' if there is none.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:findIndex findIndex>.
--
-- @since 2.0.0
pfindIndex ::
  forall (a :: Type).
  (PlutarchType a) =>
  (Term a -> Term S.PBool) ->
  Term (PBList a) ->
  Term (PMaybe S.PNatural)
pfindIndex p' ell' = pfindIndexTerm # plam1 p' # ell'
  where
    pfindIndexTerm :: Term ((a :~> S.PBool) :~> PBList a :~> PMaybe S.PNatural)
    pfindIndexTerm = plam2 $ \p ell -> go p # pconstant 0 # ell

    go :: Term (a :~> S.PBool) -> Term (S.PInteger :~> PBList a :~> PMaybe S.PNatural)
    go p = pfix $ \self -> plam' $ \ix -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> pnothing
      PBCons x xs' ->
        pif
          (p # x)
          (pjust $ punsafeSecondary ix)
          (self # (BF.paddInteger # ix # pconstant 1) # xs')

-- | Returns the first element of a list. Returns 'PNothing' if the list is
-- empty.
--
-- @since 2.0.0
phead ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a) ->
  Term (PMaybe a)
phead xs' = pheadTerm # xs'
  where
    pheadTerm :: Term (PBList a :~> PMaybe a)
    pheadTerm = plam1 $ \xs -> pmatch xs $ \case
      PBNil -> pnothing
      PBCons x _ -> pjust x

-- | Returns a list without its first element. Returns 'PNothing' if the list
-- is empty.
--
-- @since 2.0.0
ptail ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a) ->
  Term (PMaybe (PBList a))
ptail xs' = ptailTerm # xs'
  where
    ptailTerm :: Term (PBList a :~> PMaybe (PBList a))
    ptailTerm = plam1 $ \xs -> pmatch xs $ \case
      PBNil -> pnothing
      PBCons _ rest -> pjust rest

-- | Returns the last element of a list. Returns 'PNothing' if the list is
-- empty.
--
-- @since 2.0.0
plast ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a) ->
  Term (PMaybe a)
plast ell = go # ell
  where
    go :: Term (PBList a :~> PMaybe a)
    go = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> pnothing
      PBCons x xs' -> pmatch xs' $ \case
        PBNil -> pjust x
        PBCons _ _ -> self # xs'

-- | Returns the element of a list with exactly one element. Returns 'PNothing'
-- otherwise.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:uniqueElement uniqueElement>.
--
-- @since 2.0.0
puniqueElement ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a) ->
  Term (PMaybe a)
puniqueElement xs' = puniqueElementTerm # xs'
  where
    puniqueElementTerm :: Term (PBList a :~> PMaybe a)
    puniqueElementTerm = plam1 $ \xs -> pmatch xs $ \case
      PBNil -> pnothing
      PBCons x rest -> pif (pnull rest) (pjust x) pnothing

-- | Checks whether a list is sorted in ascending order. Equal neighbours are
-- allowed.
--
-- @since 2.0.0
pcheckSorted ::
  forall (a :: Type).
  (POrd a) =>
  Term (PBList a) ->
  Term S.PBool
pcheckSorted ell = go # ell
  where
    go :: Term (PBList a :~> S.PBool)
    go = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> DF.ptrue
      PBCons x xs' -> pmatch xs' $ \case
        PBNil -> DF.ptrue
        PBCons y _ -> pif (x #<= y) (self # xs') DF.pfalse

-- | Returns the list with only the given element.
--
-- @since 2.0.0
psingleton ::
  forall (a :: Type).
  (PlutarchType a, PLiftable (PRepresentation a)) =>
  Term a ->
  Term (PBList a)
psingleton x = pcons x pnil

-- | Returns a list of the given number of copies of the element.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:replicate replicate>.
--
-- @since 2.0.0
preplicate ::
  forall (a :: Type).
  (PlutarchType a, PLiftable (PRepresentation a)) =>
  Term S.PNatural ->
  Term a ->
  Term (PBList a)
preplicate n' x' = preplicateTerm # n' # x'
  where
    preplicateTerm :: Term (S.PNatural :~> a :~> PBList a)
    preplicateTerm = plam2 $ \n x -> go x # pfundamental n

    go :: Term a -> Term (S.PInteger :~> PBList a)
    go x = pfix $ \self -> plam' $ \k ->
      pif
        (k #== pconstant 0)
        pnil
        (pcons x $ self # (BF.psubtractInteger # k # pconstant 1))

-- | Applies the function to every element of a list.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:map map>.
--
-- @since 2.0.0
pmap ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b, PLiftable (PRepresentation b)) =>
  (Term a -> Term b) ->
  Term (PBList a) ->
  Term (PBList b)
pmap f' ell' = pmapTerm # plam1 f' # ell'
  where
    pmapTerm :: Term ((a :~> b) :~> PBList a :~> PBList b)
    pmapTerm = plam2 $ \f ell -> go f # ell

    go :: Term (a :~> b) -> Term (PBList a :~> PBList b)
    go f = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> pnil
      PBCons x xs' -> pcons (f # x) (self # xs')

-- | Applies the function to every element of a list and appends the resulting
-- lists.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:concatMap concatMap>.
--
-- @since 2.0.0
pconcatMap ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b, PLiftable (PRepresentation b)) =>
  (Term a -> Term (PBList b)) ->
  Term (PBList a) ->
  Term (PBList b)
pconcatMap f' ell' = pconcatMapTerm # plam1 f' # ell'
  where
    pconcatMapTerm :: Term ((a :~> PBList b) :~> PBList a :~> PBList b)
    pconcatMapTerm = plam2 $ \f -> pfoldr (pappend . (f #)) pnil

-- | Applies the function to every element of a list, keeping the 'PJust'
-- results.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Maybe.html#v:mapMaybe mapMaybe>.
--
-- @since 2.0.0
pmapMaybe ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b, PLiftable (PRepresentation b)) =>
  (Term a -> Term (PMaybe b)) ->
  Term (PBList a) ->
  Term (PBList b)
pmapMaybe f' ell' = pmapMaybeTerm # plam1 f' # ell'
  where
    pmapMaybeTerm :: Term ((a :~> PMaybe b) :~> PBList a :~> PBList b)
    pmapMaybeTerm = plam2 $ \f -> pfoldr (step f) pnil

    step :: Term (a :~> PMaybe b) -> Term a -> Term (PBList b) -> Term (PBList b)
    step f x acc = pmatch (f # x) $ \case
      PJust y -> pcons y acc
      PNothing -> acc

-- | Combines the elements of two lists at the same positions with the
-- function. Stops at the end of the shorter list.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:zipWith zipWith>.
--
-- @since 2.0.0
pzipWith ::
  forall (a :: Type) (b :: Type) (c :: Type).
  (PlutarchType a, PlutarchType b, PlutarchType c, PLiftable (PRepresentation c)) =>
  (Term a -> Term b -> Term c) ->
  Term (PBList a) ->
  Term (PBList b) ->
  Term (PBList c)
pzipWith f' ell1' ell2' = pzipWithTerm # plam2 f' # ell1' # ell2'
  where
    pzipWithTerm :: Term ((a :~> b :~> c) :~> PBList a :~> PBList b :~> PBList c)
    pzipWithTerm = plam3 $ \f ell1 ell2 -> go f # ell1 # ell2

    go :: Term (a :~> b :~> c) -> Term (PBList a :~> PBList b :~> PBList c)
    go f = pfix $ \self -> plam' $ \xs -> plam' $ \ys -> pmatch xs $ \case
      PBNil -> pnil
      PBCons x xs' -> pmatch ys $ \case
        PBNil -> pnil
        PBCons y ys' -> pcons (f # x # y) (self # xs' # ys')

-- | Appends the second list to the first.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:-43--43- (++)>.
--
-- @since 2.0.0
pappend ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a) ->
  Term (PBList a) ->
  Term (PBList a)
pappend ell1' ell2' = pappendTerm # ell1' # ell2'
  where
    pappendTerm :: Term (PBList a :~> PBList a :~> PBList a)
    pappendTerm = plam2 $ \ell1 ell2 -> go ell2 # ell1

    go :: Term (PBList a) -> Term (PBList a :~> PBList a)
    go ell2 = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> ell2
      PBCons x xs' -> pcons x (self # xs')

-- | Appends all the lists in a list.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:concat concat>.
--
-- @since 2.0.0
pconcat ::
  forall (a :: Type).
  (PlutarchType a, PLiftable (PRepresentation a)) =>
  Term (PBList (PBList a)) ->
  Term (PBList a)
pconcat ell' = pconcatTerm # ell'
  where
    pconcatTerm :: Term (PBList (PBList a) :~> PBList a)
    pconcatTerm = plam1 $ pfoldr pappend pnil

-- | Reverses a list.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:reverse reverse>.
--
-- @since 2.0.0
preverse ::
  forall (a :: Type).
  (PlutarchType a, PLiftable (PRepresentation a)) =>
  Term (PBList a) ->
  Term (PBList a)
preverse xs' = preverseTerm # xs'
  where
    preverseTerm :: Term (PBList a :~> PBList a)
    preverseTerm = plam1 $ \xs -> prevAppend xs pnil

-- | Puts the first list, reversed, in front of the second.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:revAppend revAppend>.
--
-- @since 2.0.0
prevAppend ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a) ->
  Term (PBList a) ->
  Term (PBList a)
prevAppend ell1 ell2 = go # ell2 # ell1
  where
    go :: Term (PBList a :~> PBList a :~> PBList a)
    go = pfix $ \self -> plam' $ \acc -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> acc
      PBCons x xs' -> self # pcons x acc # xs'

-- | Returns the given number of elements from the front of a list, or the whole
-- list if it is shorter.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:take take>.
--
-- @since 2.0.0
ptake ::
  forall (a :: Type).
  (PlutarchType a, PLiftable (PRepresentation a)) =>
  Term S.PNatural ->
  Term (PBList a) ->
  Term (PBList a)
ptake n ell = go # pfundamental n # ell
  where
    go :: Term (S.PInteger :~> PBList a :~> PBList a)
    go = pfix $ \self -> plam' $ \k -> plam' $ \xs ->
      pif
        (k #== pconstant 0)
        pnil
        ( pmatch xs $ \case
            PBNil -> xs
            PBCons x xs' -> pcons x (self # (BF.psubtractInteger # k # pconstant 1) # xs')
        )

-- | Returns the longest prefix of a list whose elements all satisfy the
-- predicate.
--
-- @since 2.0.0
ptakeWhile ::
  forall (a :: Type).
  (PlutarchType a, PLiftable (PRepresentation a)) =>
  (Term a -> Term S.PBool) ->
  Term (PBList a) ->
  Term (PBList a)
ptakeWhile p' ell' = ptakeWhileTerm # plam1 p' # ell'
  where
    ptakeWhileTerm :: Term ((a :~> S.PBool) :~> PBList a :~> PBList a)
    ptakeWhileTerm = plam2 $ \p ell -> go p # ell

    go :: Term (a :~> S.PBool) -> Term (PBList a :~> PBList a)
    go p = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> xs
      PBCons x xs' -> pif (p # x) (pcons x (self # xs')) pnil

-- | Drops elements from the front of a list while they satisfy the predicate.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:dropWhile dropWhile>.
--
-- @since 2.0.0
pdropWhile ::
  forall (a :: Type).
  (PlutarchType a) =>
  (Term a -> Term S.PBool) ->
  Term (PBList a) ->
  Term (PBList a)
pdropWhile p' ell' = pdropWhileTerm # plam1 p' # ell'
  where
    pdropWhileTerm :: Term ((a :~> S.PBool) :~> PBList a :~> PBList a)
    pdropWhileTerm = plam2 $ \p ell -> go p # ell

    go :: Term (a :~> S.PBool) -> Term (PBList a :~> PBList a)
    go p = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> xs
      PBCons x xs' -> pif (p # x) (self # xs') xs

-- | Removes duplicate elements from a list, keeping the first occurrence of
-- each.
--
-- = Note
--
-- This takes time quadratic in the length of the list.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:nub nub>.
--
-- @since 2.0.0
pnub ::
  forall (a :: Type).
  (PEq a, PLiftable (PRepresentation a)) =>
  Term (PBList a) ->
  Term (PBList a)
pnub ell' = pnubTerm # ell'
  where
    pnubTerm :: Term (PBList a :~> PBList a)
    pnubTerm = plam1 $ pnubBy (#==)

-- | Removes duplicate elements from a list, using the given equality, and keeps
-- the first occurrence of each.
--
-- = Note
--
-- This takes time quadratic in the length of the list.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:nubBy nubBy>.
--
-- @since 2.0.0
pnubBy ::
  forall (a :: Type).
  (PlutarchType a, PLiftable (PRepresentation a)) =>
  (Term a -> Term a -> Term S.PBool) ->
  Term (PBList a) ->
  Term (PBList a)
pnubBy eq' ell' = pnubByTerm # plam2 eq' # ell'
  where
    pnubByTerm :: Term ((a :~> a :~> S.PBool) :~> PBList a :~> PBList a)
    pnubByTerm = plam2 $ \eq ell -> go eq # pnil # ell

    go :: Term (a :~> a :~> S.PBool) -> Term (PBList a :~> PBList a :~> PBList a)
    go eq = pfix $ \self -> plam' $ \seen -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> xs
      PBCons x xs' ->
        pif
          (pelemBy (\a b -> eq # a # b) x seen)
          (self # seen # xs')
          (pcons x $ self # pcons x seen # xs')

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

-- | As @'pdrop' 1@ on a non-empty list, but faster and less code. This
-- operation is unsafe: it fails on an empty list.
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
  (Term a -> Term (PBList a) -> Term b) ->
  Term b
punsafeUncons ell k = DF.pheadTailList ell $ plam2 k

-- | Drops the given number of elements from the front of a list. Returns the
-- empty list if the list is shorter.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:drop drop>.
--
-- @since 2.0.0
pdrop ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term S.PNatural ->
  Term (PBList a) ->
  Term (PBList a)
pdrop howMany ell = BF.pdropList # howMany # ell
