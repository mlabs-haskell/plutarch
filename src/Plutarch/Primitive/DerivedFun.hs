-- | @since 2.0.0
module Plutarch.Primitive.DerivedFun
  ( -- * 'PUnit'
    punit,

    -- * 'PBool'
    ptrue,
    pfalse,
    pif,
    pnot,
    por,
    pand,
    pands,

    -- * Numeric
    pisNegative,
    pisPositive,

    -- * List
    pheadTailList,
  )
where

import Data.Kind (Type)
import Data.Vector.NonEmpty qualified as NEVector
import Plutarch.Backend.Term (Term, toSomeTerm)
import Plutarch.Primitive.BuiltinFun qualified as BF
import Plutarch.Primitive.Composite (PBList)
import Plutarch.Primitive.Liftable (pconstant)
import Plutarch.Primitive.Representation
  ( PlutarchType (PRepresentation),
    pfundamental,
    (#),
  )
import Plutarch.Primitive.Singular
  ( PBool,
    PInteger,
    PUnit,
    (:~>),
  )
import Plutarch.Primitive.Term (punsafeCase, punsafeConstant)
import PlutusCore qualified as PLC

-- | The unit 'Term'.
--
-- @since 2.0.0
punit :: Term PUnit
punit = punsafeConstant . PLC.someValue $ ()

-- | Canonical true 'Term'.
--
-- @since 2.0.0
ptrue :: Term PBool
ptrue = punsafeConstant . PLC.someValue @Bool $ True

-- | Canonical false 'Term'.
--
-- @since 2.0.0
pfalse :: Term PBool
pfalse = punsafeConstant . PLC.someValue @Bool $ False

-- | Lazy if-then-else: only the branch that gets taken will be evaluated.
--
-- @since 2.0.0
pif ::
  forall (a :: Type).
  Term PBool ->
  Term a ->
  Term a ->
  Term a
pif cond ifT ifF =
  let tAsSome = toSomeTerm ifT
      fAsSome = toSomeTerm ifF
      -- This is backwards in UPLC `case`s: false first.
      handlers = NEVector.cons fAsSome $ NEVector.singleton tAsSome
   in punsafeCase cond handlers

-- | Lazy inclusive or: if the first argument evaluates as true, second argument
-- will not evaluate.
--
-- @since 2.0.0
por ::
  Term PBool ->
  Term PBool ->
  Term PBool
por x = pif x ptrue

-- | Lazy inclusive and: if the first argument evaluates as false, second
-- argument will not evaluate.
--
-- @since 2.0.0
pand ::
  Term PBool ->
  Term PBool ->
  Term PBool
pand x y = pif x y pfalse

-- | Lazy conjunction of all the given conditions: evaluation stops at the first
-- false one. Returns true on an empty list.
--
-- @since 2.0.0
pands ::
  [Term PBool] ->
  Term PBool
pands = \case
  [] -> ptrue
  [x] -> x
  x : xs -> pand x (pands xs)

-- | Logical negation.
--
-- @since 2.0.0
pnot ::
  Term PBool ->
  Term PBool
pnot x = pif x pfalse ptrue

-- | Checks if a given numeric type is negative. This is slightly more efficient
-- than a direct comparison to zero.
--
-- @since 2.0.0
pisNegative ::
  forall (a :: Type).
  (PlutarchType a, PRepresentation a ~ PInteger) =>
  Term a ->
  Term PBool
pisNegative t = BF.plessThanEqualsInteger # pfundamental t # pconstant (-1)

-- | Checks if a given numeric type is positive.
--
-- @since 2.0.0
pisPositive ::
  forall (a :: Type).
  (PlutarchType a, PRepresentation a ~ PInteger) =>
  Term a ->
  Term PBool
pisPositive t = BF.plessThanEqualsInteger # pconstant 1 # pfundamental t

-- | If a 'PBList' is known non-empty, and you need both the head and tail, this
-- is cheaper than a pattern match or builtins.
--
-- @since 2.0.0
pheadTailList ::
  forall (a :: Type) (r :: Type).
  Term (PBList a) ->
  Term (a :~> PBList a :~> r) ->
  Term r
pheadTailList ell = punsafeCase ell . NEVector.singleton . toSomeTerm
