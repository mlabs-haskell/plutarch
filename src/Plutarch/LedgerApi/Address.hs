{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Plutarch.LedgerApi.Address
  ( PAccountId (..),
    PAddress (..),

    -- * Functions
    ppubKeyHashAddress,
    pscriptHashAddress,
    ptoPubKeyHash,
    ptoScriptHash,
  )
where

import Optics.Core (re, (%), (^.))
import Optics.TH (makeFieldLabelsNoPrefix)
import Plutarch.Backend.Term (Term)
import Plutarch.LedgerApi.Credential
  ( PCredential (PPubKeyCredential, PScriptCredential),
    PPubKeyHash,
    PScriptHash,
    ppubKeyCredentialData,
    pscriptCredentialData,
  )
import Plutarch.LedgerApi.MaybeData (PMaybeData (PNothingData))
import Plutarch.Prelude.Maybe (PMaybe, pjust, pnothing)
import Plutarch.Primitive.BuiltinFun (pappendString)
import Plutarch.Primitive.CanData (PCanData (pfromData, ptoData), pencoded)
import Plutarch.Primitive.Con (inTerm, pcon)
import Plutarch.Primitive.Debug (pshow)
import Plutarch.Primitive.Function (plam1)
import Plutarch.Primitive.Liftable
  ( PLiftable,
    PLiftableData (PLiftableData),
    PLiftableDataList (PLiftableDataList),
    PlutusRepresentable (AsPlutus, haskToRepr, reprToHask),
    PlutusRepresentableData (PlutusRepresentableData),
    ReprError (UserSpecified),
    pconstant,
  )
import Plutarch.Primitive.Match (pmatch)
import Plutarch.Primitive.Representation
  ( pfundamental,
    (#),
  )
import Plutarch.Primitive.Singular (PAsData, (:~>))
import Plutarch.Primitive.Term (perror)
import Plutarch.Primitive.Validate
  ( PValidateData (pwithValidated),
  )
import Plutarch.TH.Strategy
  ( Strategy (DataList, Newtype),
    WhichInstances (AllInstances),
    deriveFor,
  )
import PlutusLedgerApi.V4 qualified as PLA
import PlutusTx.IsData.Class qualified as PTxData

-- | @since 2.0.0
newtype PAccountId = PAccountId (Term PCredential)

deriveFor ''PAccountId Newtype AllInstances

-- | @since 2.0.0
instance PlutusRepresentable PLA.AccountId where
  type AsPlutus PLA.AccountId = AsPlutus PLA.Credential
  haskToRepr = PTxData.toData
  reprToHask d = case PTxData.fromData d of
    Nothing -> Left . UserSpecified $ "Could not decode AccountId from Data"
    Just x -> pure x

-- | @since 2.0.0
deriving via
  PLiftableData PAccountId PLA.AccountId
  instance
    PLiftable PAccountId

-- | @since 2.0.0
instance PCanData PAccountId

-- | @since 2.0.0
instance PValidateData PAccountId where
  pwithValidated = pwithValidated @PCredential

-- | @since 2.0.0
data PAddress = PAddress
  { paddressCredential :: Term (PAsData PCredential),
    paddressStakingAccountId :: Term (PAsData (PMaybeData PAccountId))
  }

deriveFor ''PAddress DataList AllInstances

makeFieldLabelsNoPrefix ''PAddress

-- | @since 2.0.0
deriving via
  PlutusRepresentableData PLA.Address
  instance
    PlutusRepresentable PLA.Address

-- | @since 2.0.0
deriving via
  (PLiftableDataList PAddress PLA.Address)
  instance
    PLiftable PAddress

-- Functions

-- | Builds the address of a public key, with no staking account.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Address.html#v:pubKeyHashAddress pubKeyHashAddress>.
--
-- @since 2.0.0
ppubKeyHashAddress :: Term (PAsData PPubKeyHash) -> Term PAddress
ppubKeyHashAddress pkh =
  pcon $ PAddress (ppubKeyCredentialData pkh) (ptoData $ pcon PNothingData)

-- | Builds the address of a script, with no staking account.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Address.html#v:scriptHashAddress scriptHashAddress>.
--
-- @since 2.0.0
pscriptHashAddress :: Term (PAsData PScriptHash) -> Term PAddress
pscriptHashAddress hash =
  pcon $ PAddress (pscriptCredentialData hash) (ptoData $ pcon PNothingData)

-- | Returns the public key hash of an address. Returns 'PNothing' if the
-- address is locked by a script.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Address.html#v:toPubKeyHash toPubKeyHash>.
--
-- @since 2.0.0
ptoPubKeyHash :: Term PAddress -> Term (PMaybe PPubKeyHash)
ptoPubKeyHash addr' = ptoPubKeyHashTerm # addr'
  where
    ptoPubKeyHashTerm :: Term (PAddress :~> PMaybe PPubKeyHash)
    ptoPubKeyHashTerm = plam1 $ \addr -> pmatch (addr ^. inTerm #paddressCredential % re pencoded) $ \case
      PPubKeyCredential pkh -> pjust $ pfromData pkh
      PScriptCredential _ -> pnothing

-- | Returns the script hash of an address. Returns 'PNothing' if the address
-- is locked by a public key.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Address.html#v:toScriptHash toScriptHash>.
--
-- @since 2.0.0
ptoScriptHash :: Term PAddress -> Term (PMaybe PScriptHash)
ptoScriptHash addr' = ptoScriptHashTerm # addr'
  where
    ptoScriptHashTerm :: Term (PAddress :~> PMaybe PScriptHash)
    ptoScriptHashTerm = plam1 $ \addr -> pmatch (addr ^. inTerm #paddressCredential % re pencoded) $ \case
      PPubKeyCredential _ -> pnothing
      PScriptCredential hash -> pjust $ pfromData hash
