-- | Functions on builtin arrays.
--
-- Builtin arrays are read-only. Build one from a list with 'plistToArray', then
-- read its elements in constant time.
--
-- @since 2.0.0
module Plutarch.Prelude.Array
  ( plistToArray,
    plengthOfArray,
    pindexArray,
    punsafeIndexArray,
    pmultiIndexArray,
    punsafeMultiIndexArray,
  )
where

import Data.Kind (Type)
import Plutarch.Backend.Term (Term)
import Plutarch.Prelude.List (pall)
import Plutarch.Prelude.Maybe (PMaybe, pjust, pnothing)
import Plutarch.Primitive.BuiltinFun qualified as BF
import Plutarch.Primitive.Composite (PBList)
import Plutarch.Primitive.DerivedFun (pif)
import Plutarch.Primitive.Function (plam1, plam2)
import Plutarch.Primitive.Ord ((#<))
import Plutarch.Primitive.Representation (PlutarchType, (#))
import Plutarch.Primitive.Singular (PBArray, PNatural, (:~>))

-- | Builds an array from a list. Takes time linear in the length of the list.
--
-- @since 2.0.0
plistToArray ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBList a) ->
  Term (PBArray a)
plistToArray xs = BF.plistToArray # xs

-- | Returns the number of elements in an array.
--
-- @since 2.0.0
plengthOfArray ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBArray a) ->
  Term PNatural
plengthOfArray arr = BF.plengthOfArray # arr

-- | Returns the element at the given (zero-indexed) position. Returns
-- 'PNothing' if the position is out of bounds.
--
-- @since 2.0.0
pindexArray ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBArray a) ->
  Term PNatural ->
  Term (PMaybe a)
pindexArray arr' i' = pindexArrayTerm # arr' # i'
  where
    pindexArrayTerm :: Term (PBArray a :~> PNatural :~> PMaybe a)
    pindexArrayTerm = plam2 $ \arr i ->
      pif (i #< plengthOfArray arr) (pjust $ punsafeIndexArray arr i) pnothing

-- | Returns the element at the given (zero-indexed) position.
--
-- = Note
--
-- This operation is unsafe: it fails if the position is out of bounds.
--
-- @since 2.0.0
punsafeIndexArray ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBArray a) ->
  Term PNatural ->
  Term a
punsafeIndexArray arr i = BF.pindexArray # arr # i

-- | Returns the elements at the given (zero-indexed) positions, in the order of
-- the positions. Returns 'PNothing' if any position is out of bounds.
--
-- @since 2.0.0
pmultiIndexArray ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBArray a) ->
  Term (PBList PNatural) ->
  Term (PMaybe (PBList a))
pmultiIndexArray arr' ixs' = pmultiIndexArrayTerm # arr' # ixs'
  where
    pmultiIndexArrayTerm :: Term (PBArray a :~> PBList PNatural :~> PMaybe (PBList a))
    pmultiIndexArrayTerm = plam2 $ \arr ixs ->
      -- The length is computed once, rather than for every position.
      plam1
        ( \len ->
            pif (pall (#< len) ixs) (pjust $ punsafeMultiIndexArray arr ixs) pnothing
        )
        # plengthOfArray arr

-- | Returns the elements at the given (zero-indexed) positions, in the order of
-- the positions.
--
-- = Note
--
-- This operation is unsafe: it fails if any position is out of bounds.
--
-- @since 2.0.0
punsafeMultiIndexArray ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBArray a) ->
  Term (PBList PNatural) ->
  Term (PBList a)
punsafeMultiIndexArray arr ixs = BF.pmultiIndexArray # arr # ixs
