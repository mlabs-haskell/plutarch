{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Plutarch.LedgerApi.AssocMap
  ( PMapData (..),

    -- * Construction
    pemptyMap,
    psingletonMap,

    -- * Query
    pnullMap,
    plookupMap,
    pfindKeyMap,

    -- * Iteration
    pfoldrMapWithKey,
    panyMapWithKey,
    pallMapWithKey,
    pfilterMapWithKey,
  )
where

import Data.Kind (Type)
import Plutarch.Backend.Term (Term)
import Plutarch.Prelude.List (pall, pany, pcons, pfilter, pfind, pfoldr, pnil, pnull)
import Plutarch.Prelude.Maybe (PMaybe (PJust, PNothing), pjust, pnothing)
import Plutarch.Primitive.BuiltinFun (pmapData, punMapData)
import Plutarch.Primitive.CanData (PCanData (pfromData, ptoData))
import Plutarch.Primitive.Composite (PBList (PBCons, PBNil), PBPair (PBPair))
import Plutarch.Primitive.Con (PCon (pcon'), pcon)
import Plutarch.Primitive.Debug (PDebug (pdebug), pshow)
import Plutarch.Primitive.Eq ((#==))
import Plutarch.Primitive.Function (plam1, plam2)
import Plutarch.Primitive.Liftable
  ( PLiftable (AsHaskell),
    PLiftableData (PLiftableData),
    PlutusRepresentable,
    PlutusRepresentableData (PlutusRepresentableData),
    pconstant,
  )
import Plutarch.Primitive.Match (PMatch (pmatch'), pmatch)
import Plutarch.Primitive.Representation
  ( PlutarchType (PRepresentation),
    pfundamental,
    punsafeSecondary,
    (#),
  )
import Plutarch.Primitive.Singular (PAsData, PBool, PData)
import Plutarch.Primitive.Term (pfix, plam', punsafeCoerce)
import Plutarch.Primitive.Validate (PValidateData (pwithValidated))
import PlutusCore.Data qualified as PLCData
import PlutusLedgerApi.V4 qualified as PLA
import PlutusTx.IsData.Class qualified as PTxData
import Type.Reflection (Typeable)

-- | A data-encoded association list from keys to values. Like Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-AssocMap.html#t:Map Map>,
-- it is well-defined if no key appears more than once. This is not checked,
-- and functions that build a map from a well-defined one keep it well-defined.
-- The keys are not assumed to be in any order.
--
-- @since 2.0.0
newtype PMapData (k :: Type) (v :: Type)
  = PMapData (Term (PBList (PBPair (PAsData k) (PAsData v))))

-- | @since 2.0.0
instance PlutarchType (PMapData k v) where
  type PRepresentation (PMapData k v) = PData

-- | @since 2.0.0
instance PMatch (PMapData k v) where
  pmatch' t f =
    let asList = punsafeSecondary $ punMapData # t
     in f (PMapData asList)

-- | @since 2.0.0
instance PCon (PMapData k v) where
  pcon' (PMapData asList) = pfundamental (pmapData # asList)

-- | @since 2.0.0
instance PDebug (PMapData k v) where
  pdebug t f = pmatch t $ \(PMapData inner) -> f (pshow inner)

-- | @since 2.0.0
instance PCanData (PMapData k v)

-- | Checks that we have a @Map@ constructor of @Data@, that every entry is a
-- @Data@-encoded pair, that every pair validates as a pair of @k@ and @v@.
-- Like Plinth's @fromBuiltinData@, it doesn't check that the keys are unique,
-- as that would require quadratic time.
--
-- @since 2.0.0
instance (PValidateData k, PValidateData v) => PValidateData (PMapData k v) where
  pwithValidated :: Term PData -> (forall (r :: Type). (PlutarchType r) => Term r -> Term r)
  pwithValidated d r =
    let asList = punMapData # d
     in go # asList
    where
      go = pfix $ \self -> plam' $ \ell -> pmatch ell $ \case
        PBNil -> r
        PBCons x xs -> pmatch x $ \(PBPair k v) ->
          pwithValidated @k k . pwithValidated @v v $ self # xs

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData (PLA.Map k v))
  instance
    ( PTxData.ToData k,
      PTxData.ToData v,
      Typeable k,
      Typeable v,
      PTxData.FromData k,
      PTxData.FromData v
    ) =>
    PlutusRepresentable (PLA.Map k v)

-- | @since 2.0.0
deriving via
  (PLiftableData (PMapData k v) (PLA.Map (AsHaskell k) (AsHaskell v)))
  instance
    ( PTxData.ToData (AsHaskell k),
      PTxData.ToData (AsHaskell v),
      Typeable (AsHaskell k),
      Typeable (AsHaskell v),
      PTxData.FromData (AsHaskell k),
      PTxData.FromData (AsHaskell v)
    ) =>
    PLiftable (PMapData k v)

-- Construction

-- | Returns the empty map.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-AssocMap.html#v:empty empty>.
--
-- @since 2.0.0
pemptyMap :: forall (k :: Type) (v :: Type). Term (PMapData k v)
pemptyMap = punsafeSecondary . pconstant @PData $ PLCData.Map []

-- | Returns a map with a single entry.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-AssocMap.html#v:singleton singleton>.
--
-- @since 2.0.0
psingletonMap ::
  forall (k :: Type) (v :: Type).
  (PCanData k, PCanData v) =>
  Term k ->
  Term v ->
  Term (PMapData k v)
psingletonMap k v =
  pcon . PMapData $
    pcons (pcon $ PBPair (ptoData k) (ptoData v)) (punsafeCoerce $ pnil @(PBPair PData PData))

-- Query

-- | Checks whether a map has no entries.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-AssocMap.html#v:null null>.
--
-- @since 2.0.0
pnullMap :: forall (k :: Type) (v :: Type). Term (PMapData k v) -> Term PBool
pnullMap m = pmatch m $ \(PMapData entries) -> pnull entries

-- | Returns the value at the given key. Returns 'PNothing' if not present. If
-- the key appears more than once, returns the value of the first entry.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-AssocMap.html#v:lookup lookup>.
--
-- @since 2.0.0
plookupMap ::
  forall (k :: Type) (v :: Type).
  (PCanData v) =>
  Term (PAsData k) ->
  Term (PMapData k v) ->
  Term (PMaybe v)
plookupMap key m = pmatch m $ \(PMapData entries) ->
  pmatch (pfind (plam1 $ \entry -> pmatch entry $ \(PBPair k _) -> k #== key) entries) $ \case
    PJust entry -> pmatch entry $ \(PBPair _ v) -> pjust $ pfromData v
    PNothing -> pnothing

-- | Returns the key of the first entry with the given value. Returns
-- 'PNothing' if not present.
--
-- @since 2.0.0
pfindKeyMap ::
  forall (k :: Type) (v :: Type).
  (PCanData k) =>
  Term (PAsData v) ->
  Term (PMapData k v) ->
  Term (PMaybe k)
pfindKeyMap value m = pmatch m $ \(PMapData entries) ->
  pmatch (pfind (plam1 $ \entry -> pmatch entry $ \(PBPair _ v) -> v #== value) entries) $ \case
    PJust entry -> pmatch entry $ \(PBPair k _) -> pjust $ pfromData k
    PNothing -> pnothing

-- Iteration

-- | Folds over the entries of a map from the right, in the order they are
-- stored.
--
-- @since 2.0.0
pfoldrMapWithKey ::
  forall (k :: Type) (v :: Type) (b :: Type).
  (PCanData k, PCanData v, PlutarchType b) =>
  (Term k -> Term v -> Term b -> Term b) ->
  Term b ->
  Term (PMapData k v) ->
  Term b
pfoldrMapWithKey f acc m = pmatch m $ \(PMapData entries) ->
  pfoldr (plam2 $ \entry acc' -> withEntry entry $ \k v -> f k v acc') acc entries

-- | Checks whether any entry of a map satisfies the predicate. Stops at the
-- first one that does.
--
-- @since 2.0.0
panyMapWithKey ::
  forall (k :: Type) (v :: Type).
  (PCanData k, PCanData v) =>
  (Term k -> Term v -> Term PBool) ->
  Term (PMapData k v) ->
  Term PBool
panyMapWithKey p m = pmatch m $ \(PMapData entries) ->
  pany (plam1 $ \entry -> withEntry entry p) entries

-- | Checks whether every entry of a map satisfies the predicate. Stops at the
-- first one that doesn't.
--
-- @since 2.0.0
pallMapWithKey ::
  forall (k :: Type) (v :: Type).
  (PCanData k, PCanData v) =>
  (Term k -> Term v -> Term PBool) ->
  Term (PMapData k v) ->
  Term PBool
pallMapWithKey p m = pmatch m $ \(PMapData entries) ->
  pall (plam1 $ \entry -> withEntry entry p) entries

-- | Keeps only the entries of a map that satisfy the predicate.
--
-- @since 2.0.0
pfilterMapWithKey ::
  forall (k :: Type) (v :: Type).
  (PCanData k, PCanData v) =>
  (Term k -> Term v -> Term PBool) ->
  Term (PMapData k v) ->
  Term (PMapData k v)
pfilterMapWithKey p m = pmatch m $ \(PMapData entries) ->
  pcon . PMapData $ pfilter (plam1 $ \entry -> withEntry entry p) entries

-- Helpers

withEntry ::
  forall (k :: Type) (v :: Type) (r :: Type).
  (PCanData k, PCanData v, PlutarchType r) =>
  Term (PBPair (PAsData k) (PAsData v)) ->
  (Term k -> Term v -> Term r) ->
  Term r
withEntry entry f = pmatch entry $ \(PBPair k v) -> f (pfromData k) (pfromData v)
