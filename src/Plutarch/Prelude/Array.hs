-- | Functions on builtin arrays.
--
-- Builtin arrays are read-only. Build one from a list with 'plistToArray', then
-- read its elements in constant time.
--
-- @since 2.0.0
module Plutarch.Prelude.Array
  ( BF.plistToArray,
    BF.plengthOfArray,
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

-- | Returns the element at the given (zero-indexed) position. Returns
-- 'PNothing' if the position is out of bounds.
--
-- @since 2.0.0
pindexArray ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBArray a :~> PNatural :~> PMaybe a)
pindexArray = plam2 $ \arr i ->
  pif (i #< BF.plengthOfArray # arr) (pjust $ punsafeIndexArray # arr # i) pnothing

-- | Returns the element at the given (zero-indexed) position.
--
-- = Note
--
-- This operation is unsafe: it fails if the position is out of bounds.
--
-- @since 2.0.0
punsafeIndexArray ::
  forall (a :: Type).
  Term (PBArray a :~> PNatural :~> a)
punsafeIndexArray = BF.pindexArray

-- | Returns the elements at the given (zero-indexed) positions, in the order of
-- the positions. Returns 'PNothing' if any position is out of bounds.
--
-- @since 2.0.0
pmultiIndexArray ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PBArray a :~> PBList PNatural :~> PMaybe (PBList a))
pmultiIndexArray = plam2 $ \arr ixs ->
  -- The length is computed once, rather than for every position.
  -- TODO: Consider moving loop-invariant binds out of loops in the backend, so
  -- that this explicit binding isn't needed. To stay sound for binds that can
  -- fail or are expensive, evaluate them on the first iteration and pass them
  -- on to the rest, rather than before the loop.
  -- See https://github.com/mlabs-haskell/plutarch/issues/121
  plam1
    ( \len ->
        pif (pall # plam1 (#< len) # ixs) (pjust $ punsafeMultiIndexArray # arr # ixs) pnothing
    )
    # (BF.plengthOfArray # arr)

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
  Term (PBArray a :~> PBList PNatural :~> PBList a)
punsafeMultiIndexArray = BF.pmultiIndexArray
