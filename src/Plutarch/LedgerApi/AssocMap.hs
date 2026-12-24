{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Plutarch.LedgerApi.AssocMap
  ( PMapData (..),

    -- * Construction
    pemptyMap,
    psingletonMap,
    pmapFromList,
    punsafeMapFromList,

    -- * Query
    pnullMap,
    plookupMap,
    pfindKeyMap,
    pmemberMap,

    -- * Modification
    pinsertMap,
    pdeleteMap,
    padjustMap,
    pupdateMap,
    palterMap,

    -- * Conversion
    pkeysMap,
    pelemsMap,

    -- * Iteration
    pfoldrMapWithKey,
    panyMapWithKey,
    pallMapWithKey,
    pfilterMapWithKey,

    -- * Transformation
    pmapMap,
    pmapMapWithKey,
    pmapMaybeMap,
    pmapMaybeMapWithKey,
  )
where

import Data.Kind (Type)
import Plutarch.Backend.Term (Term)
import Plutarch.Prelude.List (pall, pany, pcons, pfilter, pfind, pfoldr, pnil, pnull)
import Plutarch.Prelude.Maybe (PMaybe (PJust, PNothing), pjust, pnothing)
import Plutarch.Primitive.BuiltinFun (pmapData, pnilData, punMapData)
import Plutarch.Primitive.CanData (PCanData)
import Plutarch.Primitive.Composite (PBList (PBCons, PBNil), PBPair (PBPair))
import Plutarch.Primitive.Con (pcon)
import Plutarch.Primitive.Debug (PDebug (pdebug), pshow)
import Plutarch.Primitive.DerivedFun (pfalse, pif, ptrue)
import Plutarch.Primitive.Eq ((#==))
import Plutarch.Primitive.Function (plam1, plam2, plam3, plam4)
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
import Plutarch.Primitive.Singular (PAsData, PBool, PData, (:~>))
import Plutarch.Primitive.Term (pfix, plam', punsafeCoerce)
import Plutarch.Primitive.Validate (PValidateData (pwithValidated))
import PlutusCore.Data qualified as PLCData
import PlutusLedgerApi.V4 qualified as PLA
import PlutusTx.IsData.Class qualified as PTxData
import Type.Reflection (Typeable)

-- | A data-encoded association list from keys to values. Like Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#t:Map Map>,
-- it is well-defined if no key appears more than once. This is not checked,
-- and functions that build a map from a well-defined one keep it well-defined.
-- The keys are not assumed to be in any order.
--
-- Build one from a list of entries with 'pmapFromList', which checks for
-- duplicate keys, or 'punsafeMapFromList', which doesn't.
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
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:empty empty>.
--
-- @since 2.0.0
pemptyMap :: forall (k :: Type) (v :: Type). Term (PMapData k v)
pemptyMap = punsafeSecondary . pconstant @PData $ PLCData.Map []

-- | Returns a map with a single entry.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:singleton singleton>.
--
-- @since 2.0.0
psingletonMap ::
  forall (k :: Type) (v :: Type).
  (PCanData k, PCanData v) =>
  Term (PAsData k) ->
  Term (PAsData v) ->
  Term (PMapData k v)
psingletonMap k' v' = psingletonMapTerm # k' # v'
  where
    psingletonMapTerm :: Term (PAsData k :~> PAsData v :~> PMapData k v)
    psingletonMapTerm = plam2 $ \k v ->
      punsafeMapFromList $
        pcons (pcon $ PBPair k v) (punsafeCoerce $ pnil @(PBPair PData PData))

-- | Builds a map from a list of entries. Returns 'PNothing' if a key appears
-- more than once. Keys are compared by their data encoding.
--
-- Unlike Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:safeFromSOPList safeFromSOPList>,
-- which keeps the first entry for each key, this rejects repeated keys.
--
-- = Note
--
-- This takes time quadratic in the length of the list. If you know the list
-- has no duplicate keys, consider 'punsafeMapFromList', which takes constant
-- time.
--
-- @since 2.0.0
pmapFromList ::
  forall (k :: Type) (v :: Type).
  Term (PBList (PBPair (PAsData k) (PAsData v))) ->
  Term (PMaybe (PMapData k v))
pmapFromList entries' = pmapFromListTerm # entries'
  where
    pmapFromListTerm :: Term (PBList (PBPair (PAsData k) (PAsData v)) :~> PMaybe (PMapData k v))
    pmapFromListTerm = plam1 $ \entries ->
      pif (go # entries) (pjust $ punsafeMapFromList entries) pnothing

    -- Checks that no entry's key appears again later in the list.
    go :: Term (PBList (PBPair (PAsData k) (PAsData v)) :~> PBool)
    go = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> ptrue
      PBCons entry rest -> pmatch entry $ \(PBPair k _) ->
        pif (pany (\other -> pmatch other $ \(PBPair k' _) -> k' #== k) rest) pfalse (self # rest)

-- | Builds a map from a list of entries without checking that no key appears
-- more than once. If one does, the map isn't well-defined.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:unsafeFromBuiltinList unsafeFromBuiltinList>.
--
-- @since 2.0.0
punsafeMapFromList ::
  forall (k :: Type) (v :: Type).
  Term (PBList (PBPair (PAsData k) (PAsData v))) ->
  Term (PMapData k v)
punsafeMapFromList entries = punsafeSecondary . pfundamental $ pmapData # entries

-- Query

-- | Checks whether a map has no entries.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:null null>.
--
-- @since 2.0.0
pnullMap :: forall (k :: Type) (v :: Type). Term (PMapData k v) -> Term PBool
pnullMap m' = pnullMapTerm # m'
  where
    pnullMapTerm :: Term (PMapData k v :~> PBool)
    pnullMapTerm = plam1 $ \m -> pmatch m $ \(PMapData entries) -> pnull entries

-- | Returns the value at the given key. Returns 'PNothing' if not present. If
-- the key appears more than once, returns the value of the first entry.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:lookup lookup>.
--
-- @since 2.0.0
plookupMap ::
  forall (k :: Type) (v :: Type).
  Term (PAsData k) ->
  Term (PMapData k v) ->
  Term (PMaybe (PAsData v))
plookupMap key' m' = plookupMapTerm # key' # m'
  where
    plookupMapTerm :: Term (PAsData k :~> PMapData k v :~> PMaybe (PAsData v))
    plookupMapTerm = plam2 $ \key m -> pmatch m $ \(PMapData entries) ->
      pmatch (pfind (\entry -> pmatch entry $ \(PBPair k _) -> k #== key) entries) $ \case
        PJust entry -> pmatch entry $ \(PBPair _ v) -> pjust v
        PNothing -> pnothing

-- | Returns the key of the first entry with the given value. Returns
-- 'PNothing' if not present.
--
-- @since 2.0.0
pfindKeyMap ::
  forall (k :: Type) (v :: Type).
  Term (PAsData v) ->
  Term (PMapData k v) ->
  Term (PMaybe (PAsData k))
pfindKeyMap value' m' = pfindKeyMapTerm # value' # m'
  where
    pfindKeyMapTerm :: Term (PAsData v :~> PMapData k v :~> PMaybe (PAsData k))
    pfindKeyMapTerm = plam2 $ \value m -> pmatch m $ \(PMapData entries) ->
      pmatch (pfind (\entry -> pmatch entry $ \(PBPair _ v) -> v #== value) entries) $ \case
        PJust entry -> pmatch entry $ \(PBPair k _) -> pjust k
        PNothing -> pnothing

-- | Checks whether a map has an entry with the given key.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:member member>.
--
-- @since 2.0.0
pmemberMap :: forall (k :: Type) (v :: Type). Term (PAsData k) -> Term (PMapData k v) -> Term PBool
pmemberMap key' m' = pmemberMapTerm # key' # m'
  where
    pmemberMapTerm :: Term (PAsData k :~> PMapData k v :~> PBool)
    pmemberMapTerm = plam2 $ \key m -> pmatch m $ \(PMapData entries) ->
      pany (\entry -> pmatch entry $ \(PBPair k _) -> k #== key) entries

-- Modification

-- | Sets the value at the given key. If the map has an entry with the key, its
-- value is replaced in place. Otherwise a new entry is added at the end.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:insert insert>.
--
-- @since 2.0.0
pinsertMap ::
  forall (k :: Type) (v :: Type).
  (PCanData k, PCanData v) =>
  Term (PAsData k) ->
  Term (PAsData v) ->
  Term (PMapData k v) ->
  Term (PMapData k v)
pinsertMap key' value' m' = pinsertMapTerm # key' # value' # m'
  where
    pinsertMapTerm :: Term (PAsData k :~> PAsData v :~> PMapData k v :~> PMapData k v)
    pinsertMapTerm = plam3 $ \key value ->
      let new = pcon $ PBPair key value
       in modifyMap key (\_ _ rest -> pcons new rest) (pcons new)

-- | Removes the entry with the given key. Returns the map unchanged if there is
-- none.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:delete delete>.
--
-- @since 2.0.0
pdeleteMap ::
  forall (k :: Type) (v :: Type).
  Term (PAsData k) ->
  Term (PMapData k v) ->
  Term (PMapData k v)
pdeleteMap key' m' = pdeleteMapTerm # key' # m'
  where
    pdeleteMapTerm :: Term (PAsData k :~> PMapData k v :~> PMapData k v)
    pdeleteMapTerm = plam2 $ \key -> modifyMap key (\_ _ rest -> rest) id

-- | Applies the function to the value at the given key. Returns the map
-- unchanged if there is no entry with the key.
--
-- @since 2.0.0
padjustMap ::
  forall (k :: Type) (v :: Type).
  (PCanData k, PCanData v) =>
  (Term (PAsData v) -> Term (PAsData v)) ->
  Term (PAsData k) ->
  Term (PMapData k v) ->
  Term (PMapData k v)
padjustMap f' key' m' = padjustMapTerm # plam1 f' # key' # m'
  where
    padjustMapTerm :: Term ((PAsData v :~> PAsData v) :~> PAsData k :~> PMapData k v :~> PMapData k v)
    padjustMapTerm = plam3 $ \f key ->
      modifyMap key (\k v rest -> pcons (pcon $ PBPair k $ f # v) rest) id

-- | Applies the function to the value at the given key, replacing the value
-- with the result, or removing the entry if the result is 'PNothing'. Returns
-- the map unchanged if there is no entry with the key.
--
-- @since 2.0.0
pupdateMap ::
  forall (k :: Type) (v :: Type).
  (PCanData k, PCanData v) =>
  (Term (PAsData v) -> Term (PMaybe (PAsData v))) ->
  Term (PAsData k) ->
  Term (PMapData k v) ->
  Term (PMapData k v)
pupdateMap f' key' m' = pupdateMapTerm # plam1 f' # key' # m'
  where
    pupdateMapTerm :: Term ((PAsData v :~> PMaybe (PAsData v)) :~> PAsData k :~> PMapData k v :~> PMapData k v)
    pupdateMapTerm = plam3 $ \f key -> modifyMap key (found f) id

    found ::
      Term (PAsData v :~> PMaybe (PAsData v)) ->
      Term (PAsData k) ->
      Term (PAsData v) ->
      Term (PBList (PBPair (PAsData k) (PAsData v))) ->
      Term (PBList (PBPair (PAsData k) (PAsData v)))
    found f k v rest = pmatch (f # v) $ \case
      PJust v' -> pcons (pcon $ PBPair k v') rest
      PNothing -> rest

-- | Sets the entry at the given key from the function, which gets the current
-- value, or 'PNothing' if there is none. A 'PJust' result replaces the value
-- in place, or adds a new entry at the end. A 'PNothing' result removes the
-- entry, if there is one.
--
-- @since 2.0.0
palterMap ::
  forall (k :: Type) (v :: Type).
  (PCanData k, PCanData v) =>
  (Term (PMaybe (PAsData v)) -> Term (PMaybe (PAsData v))) ->
  Term (PAsData k) ->
  Term (PMapData k v) ->
  Term (PMapData k v)
palterMap f' key' m' = palterMapTerm # plam1 f' # key' # m'
  where
    palterMapTerm :: Term ((PMaybe (PAsData v) :~> PMaybe (PAsData v)) :~> PAsData k :~> PMapData k v :~> PMapData k v)
    palterMapTerm = plam3 $ \f key ->
      modifyMap key (\k v rest -> set k (f # pjust v) rest) (set key $ f # pnothing)

    -- Puts an entry with the key in front of the entries if there is a value.
    set ::
      Term (PAsData k) ->
      Term (PMaybe (PAsData v)) ->
      Term (PBList (PBPair (PAsData k) (PAsData v))) ->
      Term (PBList (PBPair (PAsData k) (PAsData v)))
    set k mv entries = pmatch mv $ \case
      PJust v' -> pcons (pcon $ PBPair k v') entries
      PNothing -> entries

-- Conversion

-- | Returns the keys of a map, in the order they are stored.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:keys keys>.
--
-- @since 2.0.0
pkeysMap :: forall (k :: Type) (v :: Type). Term (PMapData k v) -> Term (PBList (PAsData k))
pkeysMap m' = pkeysMapTerm # m'
  where
    pkeysMapTerm :: Term (PMapData k v :~> PBList (PAsData k))
    pkeysMapTerm = plam1 $ \m -> pmatch m $ \(PMapData entries) ->
      pfoldr (\entry acc -> pmatch entry $ \(PBPair k _) -> pcons k acc) pnilData entries

-- | Returns the values of a map, in the order they are stored.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:elems elems>.
--
-- @since 2.0.0
pelemsMap :: forall (k :: Type) (v :: Type). Term (PMapData k v) -> Term (PBList (PAsData v))
pelemsMap m' = pelemsMapTerm # m'
  where
    pelemsMapTerm :: Term (PMapData k v :~> PBList (PAsData v))
    pelemsMapTerm = plam1 $ \m -> pmatch m $ \(PMapData entries) ->
      pfoldr (\entry acc -> pmatch entry $ \(PBPair _ v) -> pcons v acc) pnilData entries

-- Iteration

-- | Folds over the entries of a map from the right, in the order they are
-- stored.
--
-- @since 2.0.0
pfoldrMapWithKey ::
  forall (k :: Type) (v :: Type) (b :: Type).
  (PlutarchType b) =>
  (Term (PAsData k) -> Term (PAsData v) -> Term b -> Term b) ->
  Term b ->
  Term (PMapData k v) ->
  Term b
pfoldrMapWithKey f' acc' m' = pfoldrMapWithKeyTerm # plam3 f' # acc' # m'
  where
    pfoldrMapWithKeyTerm :: Term ((PAsData k :~> PAsData v :~> b :~> b) :~> b :~> PMapData k v :~> b)
    pfoldrMapWithKeyTerm = plam3 $ \f acc m -> pmatch m $ \(PMapData entries) ->
      pfoldr (\entry rest -> withEntry entry $ \k v -> f # k # v # rest) acc entries

-- | Checks whether any entry of a map satisfies the predicate. Stops at the
-- first one that does.
--
-- @since 2.0.0
panyMapWithKey ::
  forall (k :: Type) (v :: Type).
  (Term (PAsData k) -> Term (PAsData v) -> Term PBool) ->
  Term (PMapData k v) ->
  Term PBool
panyMapWithKey p' m' = panyMapWithKeyTerm # plam2 p' # m'
  where
    panyMapWithKeyTerm :: Term ((PAsData k :~> PAsData v :~> PBool) :~> PMapData k v :~> PBool)
    panyMapWithKeyTerm = plam2 $ \p m -> pmatch m $ \(PMapData entries) ->
      pany (`withEntry` (\k v -> p # k # v)) entries

-- | Checks whether every entry of a map satisfies the predicate. Stops at the
-- first one that doesn't.
--
-- @since 2.0.0
pallMapWithKey ::
  forall (k :: Type) (v :: Type).
  (Term (PAsData k) -> Term (PAsData v) -> Term PBool) ->
  Term (PMapData k v) ->
  Term PBool
pallMapWithKey p' m' = pallMapWithKeyTerm # plam2 p' # m'
  where
    pallMapWithKeyTerm :: Term ((PAsData k :~> PAsData v :~> PBool) :~> PMapData k v :~> PBool)
    pallMapWithKeyTerm = plam2 $ \p m -> pmatch m $ \(PMapData entries) ->
      pall (`withEntry` (\k v -> p # k # v)) entries

-- | Keeps only the entries of a map that satisfy the predicate.
--
-- @since 2.0.0
pfilterMapWithKey ::
  forall (k :: Type) (v :: Type).
  (Term (PAsData k) -> Term (PAsData v) -> Term PBool) ->
  Term (PMapData k v) ->
  Term (PMapData k v)
pfilterMapWithKey p' m' = pfilterMapWithKeyTerm # plam2 p' # m'
  where
    pfilterMapWithKeyTerm :: Term ((PAsData k :~> PAsData v :~> PBool) :~> PMapData k v :~> PMapData k v)
    pfilterMapWithKeyTerm = plam2 $ \p m -> pmatch m $ \(PMapData entries) ->
      punsafeMapFromList $ pfilter (`withEntry` (\k v -> p # k # v)) entries

-- Transformation

-- | Applies the function to every value of a map.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:map map>.
--
-- @since 2.0.0
pmapMap ::
  forall (k :: Type) (v :: Type) (w :: Type).
  (PCanData k, PCanData w) =>
  (Term (PAsData v) -> Term (PAsData w)) ->
  Term (PMapData k v) ->
  Term (PMapData k w)
pmapMap f' m' = pmapMapTerm # plam1 f' # m'
  where
    pmapMapTerm :: Term ((PAsData v :~> PAsData w) :~> PMapData k v :~> PMapData k w)
    pmapMapTerm = plam2 $ \f -> transformMap $ \k v rest -> pcons (pcon $ PBPair k $ f # v) rest

-- | Applies the function to every entry of a map, replacing its value with the
-- result.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:mapWithKey mapWithKey>.
--
-- @since 2.0.0
pmapMapWithKey ::
  forall (k :: Type) (v :: Type) (w :: Type).
  (PCanData k, PCanData w) =>
  (Term (PAsData k) -> Term (PAsData v) -> Term (PAsData w)) ->
  Term (PMapData k v) ->
  Term (PMapData k w)
pmapMapWithKey f' m' = pmapMapWithKeyTerm # plam2 f' # m'
  where
    pmapMapWithKeyTerm :: Term ((PAsData k :~> PAsData v :~> PAsData w) :~> PMapData k v :~> PMapData k w)
    pmapMapWithKeyTerm = plam2 $ \f -> transformMap $ \k v rest ->
      pcons (pcon $ PBPair k $ f # k # v) rest

-- | Applies the function to every value of a map, replacing the value with the
-- result, or removing the entry if the result is 'PNothing'.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:mapMaybe mapMaybe>.
--
-- @since 2.0.0
pmapMaybeMap ::
  forall (k :: Type) (v :: Type) (w :: Type).
  (PCanData k, PCanData w) =>
  (Term (PAsData v) -> Term (PMaybe (PAsData w))) ->
  Term (PMapData k v) ->
  Term (PMapData k w)
pmapMaybeMap f' m' = pmapMaybeMapTerm # plam1 f' # m'
  where
    pmapMaybeMapTerm :: Term ((PAsData v :~> PMaybe (PAsData w)) :~> PMapData k v :~> PMapData k w)
    pmapMaybeMapTerm = plam2 $ \f -> transformMap $ \k v rest -> pmatch (f # v) $ \case
      PJust w -> pcons (pcon $ PBPair k w) rest
      PNothing -> rest

-- | Applies the function to every entry of a map, replacing its value with the
-- result, or removing the entry if the result is 'PNothing'.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-tx/PlutusTx-Data-AssocMap.html#v:mapMaybeWithKey mapMaybeWithKey>.
--
-- @since 2.0.0
pmapMaybeMapWithKey ::
  forall (k :: Type) (v :: Type) (w :: Type).
  (PCanData k, PCanData w) =>
  (Term (PAsData k) -> Term (PAsData v) -> Term (PMaybe (PAsData w))) ->
  Term (PMapData k v) ->
  Term (PMapData k w)
pmapMaybeMapWithKey f' m' = pmapMaybeMapWithKeyTerm # plam2 f' # m'
  where
    pmapMaybeMapWithKeyTerm :: Term ((PAsData k :~> PAsData v :~> PMaybe (PAsData w)) :~> PMapData k v :~> PMapData k w)
    pmapMaybeMapWithKeyTerm = plam2 $ \f -> transformMap $ \k v rest -> pmatch (f # k # v) $ \case
      PJust w -> pcons (pcon $ PBPair k w) rest
      PNothing -> rest

-- Helpers

withEntry ::
  forall (k :: Type) (v :: Type) (r :: Type).
  (PlutarchType r) =>
  Term (PBPair (PAsData k) (PAsData v)) ->
  (Term (PAsData k) -> Term (PAsData v) -> Term r) ->
  Term r
withEntry entry f = pmatch entry $ \(PBPair k v) -> f k v

-- Rebuilds the entries up to the one with the given key, and replaces that
-- entry and the ones after it with what 'found' returns, given the entry's key,
-- its value and the entries after it. If no entry has the key, appends what
-- 'missing' returns, given the empty list at the end.
modifyMap ::
  forall (k :: Type) (v :: Type).
  Term (PAsData k) ->
  ( Term (PAsData k) ->
    Term (PAsData v) ->
    Term (PBList (PBPair (PAsData k) (PAsData v))) ->
    Term (PBList (PBPair (PAsData k) (PAsData v)))
  ) ->
  (Term (PBList (PBPair (PAsData k) (PAsData v))) -> Term (PBList (PBPair (PAsData k) (PAsData v)))) ->
  Term (PMapData k v) ->
  Term (PMapData k v)
modifyMap key' found' missing' m' = modifyMapTerm # key' # plam3 found' # plam1 missing' # m'
  where
    modifyMapTerm ::
      Term
        ( PAsData k
            :~> (PAsData k :~> PAsData v :~> PBList (PBPair (PAsData k) (PAsData v)) :~> PBList (PBPair (PAsData k) (PAsData v)))
            :~> (PBList (PBPair (PAsData k) (PAsData v)) :~> PBList (PBPair (PAsData k) (PAsData v)))
            :~> PMapData k v
            :~> PMapData k v
        )
    modifyMapTerm = plam4 $ \key found missing m -> pmatch m $ \(PMapData entries) ->
      punsafeMapFromList $ go key found missing # entries

    go ::
      Term (PAsData k) ->
      Term (PAsData k :~> PAsData v :~> PBList (PBPair (PAsData k) (PAsData v)) :~> PBList (PBPair (PAsData k) (PAsData v))) ->
      Term (PBList (PBPair (PAsData k) (PAsData v)) :~> PBList (PBPair (PAsData k) (PAsData v))) ->
      Term (PBList (PBPair (PAsData k) (PAsData v)) :~> PBList (PBPair (PAsData k) (PAsData v)))
    go key found missing = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      -- Builtin lists are typed, so we pass on the input's own empty list
      -- rather than constructing one.
      PBNil -> missing # xs
      PBCons entry rest -> pmatch entry $ \(PBPair k v) ->
        pif (k #== key) (found # k # v # rest) (pcons entry $ self # rest)

-- Rebuilds every entry with 'step', given the entry's key, its value and the
-- rebuilt rest of the entries. 'step' must use the rest exactly once on each
-- path, as it is the recursive call itself: each use runs it again.
transformMap ::
  forall (k :: Type) (v :: Type) (w :: Type).
  ( Term (PAsData k) ->
    Term (PAsData v) ->
    Term (PBList (PBPair (PAsData k) (PAsData w))) ->
    Term (PBList (PBPair (PAsData k) (PAsData w)))
  ) ->
  Term (PMapData k v) ->
  Term (PMapData k w)
transformMap step m = pmatch m $ \(PMapData entries) -> punsafeMapFromList $ go # entries
  where
    go :: Term (PBList (PBPair (PAsData k) (PAsData v)) :~> PBList (PBPair (PAsData k) (PAsData w)))
    go = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      -- The input's empty list has the same builtin type as the output's, so
      -- we reuse it rather than constructing one.
      PBNil -> punsafeCoerce xs
      PBCons entry rest -> pmatch entry $ \(PBPair k v) -> step k v (self # rest)
