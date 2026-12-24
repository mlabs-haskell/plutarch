{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Plutarch.LedgerApi.MaybeData
  ( -- * Type
    PMaybeData (..),

    -- * Construction
    pnothingData,
    pjustData,

    -- * Queries
    pisNothingData,
    pisJustData,

    -- * Elimination
    pmaybeData,
    pfromMaybeData,
    passertMaybeData,
    punsafeFromJustData,

    -- * Transformation
    pmapJustData,

    -- * Conversion
    pmaybeDataToMaybe,
    pmaybeToMaybeData,
  )
where

import Data.Kind (Type)
import Plutarch.Backend.Term (Term)
import Plutarch.Prelude.Maybe (PMaybe, pjust, pmaybe, pnothing)
import Plutarch.Primitive.BuiltinFun (pappendString)
import Plutarch.Primitive.CanData (PCanData, pfromData, ptoData)
import Plutarch.Primitive.Con (pcon)
import Plutarch.Primitive.Debug (pshow)
import Plutarch.Primitive.DerivedFun (pfalse, ptrue)
import Plutarch.Primitive.Error (pfail)
import Plutarch.Primitive.Function (plam1, plam2)
import Plutarch.Primitive.Liftable
  ( PLiftable (AsHaskell),
    PLiftableData (PLiftableData),
    PlutusRepresentable,
    PlutusRepresentableData (PlutusRepresentableData),
    pconstant,
  )
import Plutarch.Primitive.Match (pmatch)
import Plutarch.Primitive.Representation (PlutarchType, pfundamental, (#))
import Plutarch.Primitive.Singular (PAsData, PBool, PString, (:~>))
import Plutarch.Primitive.Term (perror)
import Plutarch.TH.Strategy
  ( Strategy (DataPlutus),
    WhichInstances (AllInstances),
    deriveFor,
  )
import PlutusTx.Prelude qualified as PTx
import Type.Reflection (Typeable)

-- | @since 2.0.0
data PMaybeData (a :: Type)
  = PJustData (Term (PAsData a))
  | PNothingData

deriveFor ''PMaybeData DataPlutus AllInstances

-- | @since 2.0.0
pnothingData ::
  forall (a :: Type).
  (PCanData a) =>
  Term (PMaybeData a)
pnothingData = pcon PNothingData

-- | @since 2.0.0
pjustData ::
  forall (a :: Type).
  (PCanData a) =>
  Term (PAsData a) ->
  Term (PMaybeData a)
pjustData = pcon . PJustData

-- | @since 2.0.0
pisNothingData ::
  forall (a :: Type).
  (PCanData a) =>
  Term (PMaybeData a) ->
  Term PBool
pisNothingData t' = pisNothingDataTerm # t'
  where
    pisNothingDataTerm :: Term (PMaybeData a :~> PBool)
    pisNothingDataTerm = plam1 $ pmaybeData ptrue $ const pfalse

-- | @since 2.0.0
pisJustData ::
  forall (a :: Type).
  (PCanData a) =>
  Term (PMaybeData a) ->
  Term PBool
pisJustData t' = pisJustDataTerm # t'
  where
    pisJustDataTerm :: Term (PMaybeData a :~> PBool)
    pisJustDataTerm = plam1 $ pmaybeData pfalse $ const ptrue

-- | Applies the function to the value inside a 'PJustData', still
-- data-encoded. Returns the default on 'PNothingData'.
--
-- @since 2.0.0
pmaybeData ::
  forall (a :: Type) (b :: Type).
  (PCanData a, PlutarchType b) =>
  Term b ->
  (Term (PAsData a) -> Term b) ->
  Term (PMaybeData a) ->
  Term b
pmaybeData def f t = pmatch t $ \case
  PJustData x -> f x
  PNothingData -> def

-- | Returns the data-encoded value inside a 'PJustData', or the default on
-- 'PNothingData'.
--
-- @since 2.0.0
pfromMaybeData ::
  forall (a :: Type).
  (PCanData a) =>
  Term (PAsData a) ->
  Term (PMaybeData a) ->
  Term (PAsData a)
pfromMaybeData def = pmaybeData def id

-- | Returns the data-encoded value inside a 'PJustData'. Fails with the
-- message on 'PNothingData', as 'pfail'.
--
-- @since 2.0.0
passertMaybeData ::
  forall (a :: Type).
  (PCanData a) =>
  Term PString ->
  Term (PMaybeData a) ->
  Term (PAsData a)
passertMaybeData msg = pmaybeData (pfail msg) id

-- | Returns the data-encoded value inside a 'PJustData'. Fails without a
-- message on 'PNothingData'.
--
-- @since 2.0.0
punsafeFromJustData ::
  forall (a :: Type).
  (PCanData a) =>
  Term (PMaybeData a) ->
  Term (PAsData a)
punsafeFromJustData t' = punsafeFromJustDataTerm # t'
  where
    punsafeFromJustDataTerm :: Term (PMaybeData a :~> PAsData a)
    punsafeFromJustDataTerm = plam1 $ pmaybeData perror id

-- | Applies the function to the data-encoded value inside a 'PJustData',
-- keeping 'PNothingData' as is.
--
-- @since 2.0.0
pmapJustData ::
  forall (a :: Type) (b :: Type).
  (PCanData a, PCanData b) =>
  (Term (PAsData a) -> Term (PAsData b)) ->
  Term (PMaybeData a) ->
  Term (PMaybeData b)
pmapJustData f' t' = pmapJustDataTerm # plam1 f' # t'
  where
    pmapJustDataTerm :: Term ((PAsData a :~> PAsData b) :~> PMaybeData a :~> PMaybeData b)
    pmapJustDataTerm = plam2 $ \f -> pmaybeData pnothingData $ pjustData . (f #)

-- | Converts a data-encoded maybe into a 'PMaybe', decoding the value inside.
--
-- @since 2.0.0
pmaybeDataToMaybe ::
  forall (a :: Type).
  (PCanData a) =>
  Term (PMaybeData a) ->
  Term (PMaybe a)
pmaybeDataToMaybe t' = pmaybeDataToMaybeTerm # t'
  where
    pmaybeDataToMaybeTerm :: Term (PMaybeData a :~> PMaybe a)
    pmaybeDataToMaybeTerm = plam1 $ pmaybeData pnothing $ pjust . pfromData

-- | Converts a 'PMaybe' into a data-encoded maybe, encoding the value inside.
--
-- @since 2.0.0
pmaybeToMaybeData ::
  forall (a :: Type).
  (PCanData a) =>
  Term (PMaybe a) ->
  Term (PMaybeData a)
pmaybeToMaybeData t' = pmaybeToMaybeDataTerm # t'
  where
    pmaybeToMaybeDataTerm :: Term (PMaybe a :~> PMaybeData a)
    pmaybeToMaybeDataTerm = plam1 $ pmaybe pnothingData $ pjustData . ptoData

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData (PTx.Maybe a))
  instance
    (PTx.ToData a, PTx.FromData a, Typeable a) => PlutusRepresentable (PTx.Maybe a)

-- | @since 2.0.0
deriving via
  (PLiftableData (PMaybeData a) (PTx.Maybe (AsHaskell a)))
  instance
    ( PLiftable a,
      PCanData a,
      PTx.ToData (AsHaskell a),
      PTx.FromData (AsHaskell a),
      Typeable (AsHaskell a)
    ) =>
    PLiftable (PMaybeData a)
