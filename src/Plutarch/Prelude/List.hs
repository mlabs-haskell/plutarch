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
  Term (a :~> PBList a :~> PBList a)
pcons = BF.pmkCons

-- | Checks whether a list is empty.
--
-- @since 2.0.0
pnull ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a :~> S.PBool)
pnull = BF.pnullList

-- | @since 2.0.0
pcount ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term ((a :~> S.PBool) :~> PBList a :~> S.PNatural)
pcount = plam2 $ \p ell -> punsafeSecondary $ go p # pconstant 0 # ell
  where
    go :: Term (a :~> S.PBool) -> Term (S.PInteger :~> PBList a :~> S.PInteger)
    go p = pfix $ \self -> plam' $ \n -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> n
      PBCons x xs' -> self # pif (p # x) (BF.paddInteger # n # pconstant 1) n # xs'

-- | @since 2.0.0
pfind ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term ((a :~> S.PBool) :~> PBList a :~> PMaybe a)
pfind = plam2 $ \p ell -> go p # ell
  where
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
  Term ((a :~> S.PBool) :~> PBList a :~> PBList S.PNatural)
pfindIndices = plam2 $ \p ell -> go p # pconstant 0 # ell
  where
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
  Term ((a :~> S.PBool) :~> PBList a :~> PBList a)
pfilter = plam2 $ \p ell -> go p # ell
  where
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
  Term ((a :~> S.PBool) :~> PBList a :~> S.PBool)
pany = plam2 $ \p ell -> go p # ell
  where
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
  Term ((a :~> S.PBool) :~> PBList a :~> S.PBool)
pall = plam2 $ \p ell -> go p # ell
  where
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
  Term (a :~> PBList a :~> S.PBool)
pelem = plam2 $ \y ell -> pany # plam1 (#== y) # ell

-- | @since 2.0.0
pindex ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a :~> S.PNatural :~> PMaybe a)
pindex = plam2 $ \ell ix -> go # pfundamental ix # ell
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
  Term (PBList a :~> S.PNatural)
plength = plam1 $ \ell -> punsafeSecondary $ go # pconstant 0 # ell
  where
    go :: Term (S.PInteger :~> PBList a :~> S.PInteger)
    go = pfix $ \self -> plam' $ \n -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> n
      PBCons _ xs' -> self # (BF.paddInteger # n # pconstant 1) # xs'

-- | @since 2.0.0
pfoldr ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b) =>
  Term ((a :~> b :~> b) :~> b :~> PBList a :~> b)
pfoldr = plam3 $ \f acc xs -> go f acc # xs
  where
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
  Term ((a :~> PDelayed b :~> b) :~> PDelayed b :~> PBList a :~> b)
pfoldrLazy = plam3 $ \f acc xs -> go f acc # xs
  where
    go :: Term (a :~> PDelayed b :~> b) -> Term (PDelayed b) -> Term (PBList a :~> b)
    go f acc = pfix $ \self -> plam' $ \ell -> pmatch ell $ \case
      PBNil -> pforce acc
      PBCons h t -> f # h # pdelay (self # t)

-- | @since 2.0.0
pfoldl ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b) =>
  Term ((b :~> a :~> b) :~> b :~> PBList a :~> b)
pfoldl = plam3 $ \f acc xs -> go f # acc # xs
  where
    go :: Term (b :~> a :~> b) -> Term (b :~> PBList a :~> b)
    go f = pfix $ \self -> plam' $ \acc' -> plam' $ \ell -> pmatch ell $ \case
      PBNil -> acc'
      PBCons h t -> self # (f # acc' # h) # t

-- | Checks whether the element is not in the list.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:notElem notElem>.
--
-- @since 2.0.0
pnotElem ::
  forall (a :: Type).
  (PEq a) =>
  Term (a :~> PBList a :~> S.PBool)
pnotElem = plam2 $ \y ell -> DF.pnot $ pelem # y # ell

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
  Term ((a :~> a :~> S.PBool) :~> a :~> PBList a :~> S.PBool)
pelemBy = plam3 $ \eq y ell -> pany # plam1 (\x -> eq # x # y) # ell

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
  Term ((a :~> S.PBool) :~> PBList a :~> PMaybe S.PNatural)
pfindIndex = plam2 $ \p ell -> go p # pconstant 0 # ell
  where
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
  Term (PBList a :~> PMaybe a)
phead = plam1 $ \xs -> pmatch xs $ \case
  PBNil -> pnothing
  PBCons x _ -> pjust x

-- | Returns a list without its first element. Returns 'PNothing' if the list
-- is empty.
--
-- @since 2.0.0
ptail ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a :~> PMaybe (PBList a))
ptail = plam1 $ \xs -> pmatch xs $ \case
  PBNil -> pnothing
  PBCons _ xs' -> pjust xs'

-- | Returns the last element of a list. Returns 'PNothing' if the list is
-- empty.
--
-- @since 2.0.0
plast ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a :~> PMaybe a)
plast = plam1 $ \ell -> go # ell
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
  Term (PBList a :~> PMaybe a)
puniqueElement = plam1 $ \xs -> pmatch xs $ \case
  PBNil -> pnothing
  PBCons x xs' -> pif (pnull # xs') (pjust x) pnothing

-- | Checks whether a list is sorted in ascending order. Equal neighbours are
-- allowed.
--
-- @since 2.0.0
pcheckSorted ::
  forall (a :: Type).
  (POrd a) =>
  Term (PBList a :~> S.PBool)
pcheckSorted = plam1 $ \ell -> go # ell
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
  Term (a :~> PBList a)
psingleton = plam1 $ \x -> pcons # x # pnil

-- | Returns a list of the given number of copies of the element.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:replicate replicate>.
--
-- @since 2.0.0
preplicate ::
  forall (a :: Type).
  (PlutarchType a, PLiftable (PRepresentation a)) =>
  Term (S.PNatural :~> a :~> PBList a)
preplicate = plam2 $ \n x -> go x # pfundamental n
  where
    go :: Term a -> Term (S.PInteger :~> PBList a)
    go x = pfix $ \self -> plam' $ \k ->
      pif
        (k #== pconstant 0)
        pnil
        (pcons # x #$ self # (BF.psubtractInteger # k # pconstant 1))

-- | Applies the function to every element of a list.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:map map>.
--
-- @since 2.0.0
pmap ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b, PLiftable (PRepresentation b)) =>
  Term ((a :~> b) :~> PBList a :~> PBList b)
pmap = plam2 $ \f ell -> go f # ell
  where
    go :: Term (a :~> b) -> Term (PBList a :~> PBList b)
    go f = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> pnil
      PBCons x xs' -> pcons # (f # x) #$ self # xs'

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
  Term ((a :~> PBList b) :~> PBList a :~> PBList b)
pconcatMap = plam2 $ \f ell -> pfoldr # plam2 (\x acc -> pappend # (f # x) # acc) # pnil # ell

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
  Term ((a :~> PMaybe b) :~> PBList a :~> PBList b)
pmapMaybe = plam2 $ \f ell -> go f # ell
  where
    go :: Term (a :~> PMaybe b) -> Term (PBList a :~> PBList b)
    go f = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> pnil
      PBCons x xs' ->
        let rest = self # xs'
         in pmatch (f # x) $ \case
              PJust y -> pcons # y # rest
              PNothing -> rest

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
  Term ((a :~> b :~> c) :~> PBList a :~> PBList b :~> PBList c)
pzipWith = plam3 $ \f ell1 ell2 -> go f # ell1 # ell2
  where
    go :: Term (a :~> b :~> c) -> Term (PBList a :~> PBList b :~> PBList c)
    go f = pfix $ \self -> plam' $ \xs -> plam' $ \ys -> pmatch xs $ \case
      PBNil -> pnil
      PBCons x xs' -> pmatch ys $ \case
        PBNil -> pnil
        PBCons y ys' -> pcons # (f # x # y) #$ self # xs' # ys'

-- | Appends the second list to the first.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:-43--43- (++)>.
--
-- @since 2.0.0
pappend ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a :~> PBList a :~> PBList a)
pappend = plam2 $ \ell1 ell2 -> go ell2 # ell1
  where
    go :: Term (PBList a) -> Term (PBList a :~> PBList a)
    go ell2 = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> ell2
      PBCons x xs' -> pcons # x #$ self # xs'

-- | Appends all the lists in a list.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:concat concat>.
--
-- @since 2.0.0
pconcat ::
  forall (a :: Type).
  (PlutarchType a, PLiftable (PRepresentation a)) =>
  Term (PBList (PBList a) :~> PBList a)
pconcat = plam1 $ \ells -> pfoldr # pappend # pnil # ells

-- | Reverses a list.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:reverse reverse>.
--
-- @since 2.0.0
preverse ::
  forall (a :: Type).
  (PlutarchType a, PLiftable (PRepresentation a)) =>
  Term (PBList a :~> PBList a)
preverse = plam1 $ \xs -> prevAppend # xs # pnil

-- | Puts the first list, reversed, in front of the second.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:revAppend revAppend>.
--
-- @since 2.0.0
prevAppend ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a :~> PBList a :~> PBList a)
prevAppend = plam2 $ \ell1 ell2 -> go # ell2 # ell1
  where
    go :: Term (PBList a :~> PBList a :~> PBList a)
    go = pfix $ \self -> plam' $ \acc -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> acc
      PBCons x xs' -> self # (pcons # x # acc) # xs'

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
  Term (S.PNatural :~> PBList a :~> PBList a)
ptake = plam2 $ \n ell -> go # pfundamental n # ell
  where
    go :: Term (S.PInteger :~> PBList a :~> PBList a)
    go = pfix $ \self -> plam' $ \k -> plam' $ \xs ->
      pif
        (k #== pconstant 0)
        pnil
        ( pmatch xs $ \case
            PBNil -> xs
            PBCons x xs' -> pcons # x #$ self # (BF.psubtractInteger # k # pconstant 1) # xs'
        )

-- | Returns the longest prefix of a list whose elements all satisfy the
-- predicate.
--
-- @since 2.0.0
ptakeWhile ::
  forall (a :: Type).
  (PlutarchType a, PLiftable (PRepresentation a)) =>
  Term ((a :~> S.PBool) :~> PBList a :~> PBList a)
ptakeWhile = plam2 $ \p ell -> go p # ell
  where
    go :: Term (a :~> S.PBool) -> Term (PBList a :~> PBList a)
    go p = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> xs
      PBCons x xs' -> pif (p # x) (pcons # x #$ self # xs') pnil

-- | Drops elements from the front of a list while they satisfy the predicate.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-List.html#v:dropWhile dropWhile>.
--
-- @since 2.0.0
pdropWhile ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term ((a :~> S.PBool) :~> PBList a :~> PBList a)
pdropWhile = plam2 $ \p ell -> go p # ell
  where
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
  Term (PBList a :~> PBList a)
pnub = plam1 $ \ell -> pnubBy # plam2 (#==) # ell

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
  Term ((a :~> a :~> S.PBool) :~> PBList a :~> PBList a)
pnubBy = plam2 $ \eq ell -> go eq # pnil # ell
  where
    go :: Term (a :~> a :~> S.PBool) -> Term (PBList a :~> PBList a :~> PBList a)
    go eq = pfix $ \self -> plam' $ \seen -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> xs
      PBCons x xs' ->
        pif
          (pelemBy # eq # x # seen)
          (self # seen # xs')
          (pcons # x #$ self # (pcons # x # seen) # xs')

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
  Term (PBList a :~> S.PNatural :~> a)
punsafeIndex = plam2 $ \ell i -> BF.pheadList #$ BF.pdropList # i # ell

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
  Term (PBList a :~> a)
punsafeHead = BF.pheadList

-- | As @'pdrop' # 1@ on a non-empty list, but faster and less code. This
-- operation is unsafe: it fails on an empty list.
--
-- @since 2.0.0
punsafeTail ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a :~> PBList a)
punsafeTail = BF.ptailList

-- | Get both the first element and all but the first element of the argument,
-- and pass it to the continuation given. Less code than a 'pmatch' if you know
-- that the argument is non-empty (and don't mind an error if it is).
--
-- @since 2.0.0
punsafeUncons ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b) =>
  Term (PBList a :~> (a :~> PBList a :~> b) :~> b)
punsafeUncons = plam2 DF.pheadTailList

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
  Term (S.PNatural :~> PBList a :~> PBList a)
pdrop = BF.pdropList
