{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Plutarch.Prelude.Maybe
  ( -- * Type
    PMaybe (..),

    -- * Construction
    pnothing,
    pjust,

    -- * Queries
    pisNothing,
    pisJust,

    -- * Elimination
    pmaybe,
    pfromMaybe,
    passertMaybe,
    punsafeFromJust,

    -- * Transformation
    pmapJust,
  )
where

import Data.Kind (Type)
import Plutarch.Backend.Term (Term)
import Plutarch.Primitive.BuiltinFun (pappendString)
import Plutarch.Primitive.Con (pcon)
import Plutarch.Primitive.Debug (pshow)
import Plutarch.Primitive.DerivedFun (pfalse, ptrue)
import Plutarch.Primitive.Error (pfail)
import Plutarch.Primitive.Function (plam1, plam2)
import Plutarch.Primitive.Liftable (pconstant)
import Plutarch.Primitive.Match (pmatch)
import Plutarch.Primitive.Ord (POrd (ple, plt))
import Plutarch.Primitive.Representation (PlutarchType, (#))
import Plutarch.Primitive.Singular (PBool, PString, (:~>))
import Plutarch.Primitive.Term (perror, plam')
import Plutarch.TH.Strategy
  ( Strategy (SOP),
    WhichInstances (AllInstances),
    deriveFor,
  )

-- | @since 2.0.0
data PMaybe (a :: Type)
  = PNothing
  | PJust (Term a)

deriveFor ''PMaybe SOP AllInstances

-- | @since 2.0.0
instance (POrd a) => POrd (PMaybe a) where
  plt = plam' $ \x -> plam' $ \y -> pmatch x $ \case
    PNothing -> pmatch y $ \case
      PNothing -> pfalse
      PJust _ -> ptrue
    PJust x' -> pmatch y $ \case
      PNothing -> pfalse
      PJust y' -> plt # x' # y'
  ple = plam' $ \x -> plam' $ \y -> pmatch x $ \case
    PNothing -> ptrue
    PJust x' -> pmatch y $ \case
      PNothing -> pfalse
      PJust y' -> ple # x' # y'

-- | @since 2.0.0
pnothing ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PMaybe a)
pnothing = pcon PNothing

-- | @since 2.0.0
pjust ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term a ->
  Term (PMaybe a)
pjust = pcon . PJust

-- | @since 2.0.0
pisNothing ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PMaybe a) ->
  Term PBool
pisNothing t' = pisNothingTerm # t'
  where
    pisNothingTerm :: Term (PMaybe a :~> PBool)
    pisNothingTerm = plam1 $ \t -> pmatch t $ \case
      PNothing -> ptrue
      PJust _ -> pfalse

-- | @since 2.0.0
pisJust ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PMaybe a) ->
  Term PBool
pisJust t' = pisJustTerm # t'
  where
    pisJustTerm :: Term (PMaybe a :~> PBool)
    pisJustTerm = plam1 $ \t -> pmatch t $ \case
      PNothing -> pfalse
      PJust _ -> ptrue

-- | Applies the function to the value inside a 'PJust'. Returns the default on
-- 'PNothing'.
--
-- @since 2.0.0
pmaybe ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b) =>
  Term b ->
  (Term a -> Term b) ->
  Term (PMaybe a) ->
  Term b
pmaybe def f t = pmatch t $ \case
  PNothing -> def
  PJust x -> f x

-- | Returns the value inside a 'PJust', or the default on 'PNothing'.
--
-- @since 2.0.0
pfromMaybe ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term a ->
  Term (PMaybe a) ->
  Term a
pfromMaybe def = pmaybe def id

-- | Applies the function to the value inside a 'PJust', keeping 'PNothing' as
-- is.
--
-- @since 2.0.0
pmapJust ::
  forall (a :: Type) (b :: Type).
  (PlutarchType a, PlutarchType b) =>
  (Term a -> Term b) ->
  Term (PMaybe a) ->
  Term (PMaybe b)
pmapJust f' t' = pmapJustTerm # plam1 f' # t'
  where
    pmapJustTerm :: Term ((a :~> b) :~> PMaybe a :~> PMaybe b)
    pmapJustTerm = plam2 $ \f -> pmaybe pnothing $ pjust . (f #)

-- | Returns the value inside a 'PJust'. Fails without a message on
-- 'PNothing'.
--
-- @since 2.0.0
punsafeFromJust ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term (PMaybe a) ->
  Term a
punsafeFromJust t' = punsafeFromJustTerm # t'
  where
    punsafeFromJustTerm :: Term (PMaybe a :~> a)
    punsafeFromJustTerm = plam1 $ \t -> pmatch t $ \case
      PNothing -> perror
      PJust x -> x

-- | Returns the value inside a 'PJust'. Fails with the message on 'PNothing',
-- as 'pfail'.
--
-- @since 2.0.0
passertMaybe ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term PString ->
  Term (PMaybe a) ->
  Term a
passertMaybe msg t = pmatch t $ \case
  PNothing -> pfail msg
  PJust x -> x
