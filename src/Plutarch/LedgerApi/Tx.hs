{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | @since 2.0.0
module Plutarch.LedgerApi.Tx
  ( PTxId (..),
    PTxOutRef (..),
    PDatum (..),
    PDatumHash (..),
    POutputDatum (..),
    PTxOut (..),
    PRedeemer (..),

    -- * Functions
    pinlineDatum,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Coerce (coerce)
import Optics.Core (re, (%), (^.))
import Optics.TH (makeFieldLabelsNoPrefix)
import Plutarch.Backend.Term (Term)
import Plutarch.LedgerApi.Address (PAddress)
import Plutarch.LedgerApi.Credential (PScriptHash)
import Plutarch.LedgerApi.MaybeData (PMaybeData)
import Plutarch.Prelude.Maybe (PMaybe, pjust, pnothing)
import Plutarch.Primitive.BuiltinFun (pappendString, plengthOfByteString)
import Plutarch.Primitive.CanData (PCanData, pencoded, pfromData)
import Plutarch.Primitive.Con (inTerm, pcon)
import Plutarch.Primitive.Debug (pshow)
import Plutarch.Primitive.DerivedFun (pif)
import Plutarch.Primitive.Eq ((#==))
import Plutarch.Primitive.Liftable
  ( PLiftable (AsHaskell, plutToRepr, reprToPlut),
    PLiftableData (PLiftableData),
    PLiftableDataList (PLiftableDataList),
    PlutusRepresentable (AsPlutus, haskToRepr, reprToHask),
    PlutusRepresentableData (PlutusRepresentableData),
    ReprError (UserSpecified),
    pconstant,
  )
import Plutarch.Primitive.Match (pmatch)
import Plutarch.Primitive.Representation (pfundamental, (#))
import Plutarch.Primitive.Singular
  ( PAsData,
    PBValue,
    PByteString,
    PData,
    PInteger,
  )
import Plutarch.Primitive.Term (perror)
import Plutarch.Primitive.Validate
  ( PValidateData (pwithValidated),
    pvalidateData,
  )
import Plutarch.TH.Strategy
  ( Strategy (DataList, DataPlutus, Newtype),
    WhichInstances (AllInstances),
    deriveFor,
  )
import PlutusLedgerApi.V4 qualified as PLA
import PlutusTx.Prelude qualified as PTx

-- | @since 2.0.0
newtype PTxId = PTxId (Term PByteString)

deriveFor ''PTxId Newtype AllInstances

-- | @since 2.0.0
instance PlutusRepresentable PLA.TxId where
  type AsPlutus PLA.TxId = ByteString
  haskToRepr = PTx.fromBuiltin @PTx.BuiltinByteString . coerce
  reprToHask bs = case BS.length bs of
    32 -> Right . PLA.TxId . PTx.toBuiltin $ bs
    n -> Left . UserSpecified $ "Invalid length for TxId: " <> show n

-- | @since 2.0.0
instance PLiftable PTxId where
  type AsHaskell PTxId = PLA.TxId
  plutToRepr t = plutToRepr (pfundamental t)
  reprToPlut = pcon . PTxId . reprToPlut

-- | @since 2.0.0
instance PCanData PTxId

-- | Verifies that we have a @Data@-encoded 'PByteString' whose length is
-- exactly 32.
--
-- @since 2.0.0
instance PValidateData PTxId where
  pwithValidated d res =
    let bs = pfromData (pvalidateData d)
     in pif
          ((plengthOfByteString # bs) #== pconstant 32)
          res
          perror

-- | @since 2.0.0
data PTxOutRef = PTxOutRef
  { ptxOutRefId :: Term (PAsData PTxId),
    ptxOutRefIdx :: Term (PAsData PInteger)
  }

deriveFor ''PTxOutRef DataList AllInstances

makeFieldLabelsNoPrefix ''PTxOutRef

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.TxOutRef)
  instance
    PlutusRepresentable PLA.TxOutRef

-- | @since 2.0.0
deriving via
  (PLiftableDataList PTxOutRef PLA.TxOutRef)
  instance
    PLiftable PTxOutRef

-- | @since 2.0.0
newtype PDatum = PDatum (Term PData)

deriveFor ''PDatum Newtype AllInstances

-- | @since 2.0.0
instance PlutusRepresentable PLA.Datum where
  type AsPlutus PLA.Datum = PLA.Data
  haskToRepr = PTx.fromBuiltin @PTx.BuiltinData . coerce
  reprToHask = Right . PLA.Datum . PTx.toBuiltin

-- | @since 2.0.0
instance PLiftable PDatum where
  type AsHaskell PDatum = PLA.Datum
  plutToRepr t = plutToRepr (pfundamental t)
  reprToPlut = pcon . PDatum . reprToPlut

-- | @since 2.0.0
instance PCanData PDatum

-- | Essentially performs no validation: nothing can be said about a 'PDatum' in
-- general.
--
-- @since 2.0.0
instance PValidateData PDatum where
  pwithValidated = pwithValidated @PData

-- | @since 2.0.0
newtype PRedeemer = PRedeemer (Term PData)

deriveFor ''PRedeemer Newtype AllInstances

-- | @since 2.0.0
instance PlutusRepresentable PLA.Redeemer where
  type AsPlutus PLA.Redeemer = PLA.Data
  haskToRepr = PTx.fromBuiltin @PTx.BuiltinData . coerce
  reprToHask = Right . PLA.Redeemer . PTx.toBuiltin

-- | @since 2.0.0
instance PLiftable PRedeemer where
  type AsHaskell PRedeemer = PLA.Redeemer
  plutToRepr t = plutToRepr (pfundamental t)
  reprToPlut = pcon . PRedeemer . reprToPlut

-- | @since 2.0.0
instance PCanData PRedeemer

-- | Essentially performs no validation: nothing can be said about a 'PRedeemer' in
-- general.
--
-- @since 2.0.0
instance PValidateData PRedeemer where
  pwithValidated = pwithValidated @PData

-- | @since 2.0.0
newtype PDatumHash = PDatumHash (Term PByteString)

deriveFor ''PDatumHash Newtype AllInstances

-- | @since 2.0.0
instance PlutusRepresentable PLA.DatumHash where
  type AsPlutus PLA.DatumHash = ByteString
  haskToRepr = PTx.fromBuiltin @PTx.BuiltinByteString . coerce
  reprToHask bs = case BS.length bs of
    32 -> Right . PLA.DatumHash . PTx.toBuiltin $ bs
    n -> Left . UserSpecified $ "Invalid length for DatumHash: " <> show n

-- | @since 2.0.0
instance PLiftable PDatumHash where
  type AsHaskell PDatumHash = PLA.DatumHash
  plutToRepr t = plutToRepr (pfundamental t)
  reprToPlut = pcon . PDatumHash . reprToPlut

-- | @since 2.0.0
instance PCanData PDatumHash

-- | Verifies that we have a @Data@-encoded 'PByteString' whose length is
-- exactly 32.
--
-- @since 2.0.0
instance PValidateData PDatumHash where
  pwithValidated d res =
    let bs = pfromData (pvalidateData d)
     in pif
          ((plengthOfByteString # bs) #== pconstant 32)
          res
          perror

-- | @since 2.0.0
data POutputDatum
  = PNoOutputDatum
  | POutputDatumHash (Term (PAsData PDatumHash))
  | POutputDatum (Term (PAsData PDatum))

deriveFor ''POutputDatum DataPlutus AllInstances

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.OutputDatum)
  instance
    PlutusRepresentable PLA.OutputDatum

-- | @since 2.0.0
deriving via
  (PLiftableData POutputDatum PLA.OutputDatum)
  instance
    PLiftable POutputDatum

-- | @since 2.0.0
data PTxOut = PTxOut
  { ptxOutAddress :: Term (PAsData PAddress),
    ptxOutValue :: Term (PAsData PBValue),
    ptxOutDatum :: Term (PAsData POutputDatum),
    ptxOutReferenceScript :: Term (PAsData (PMaybeData PScriptHash))
  }

deriveFor ''PTxOut DataList AllInstances

makeFieldLabelsNoPrefix ''PTxOut

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.TxOut)
  instance
    PlutusRepresentable PLA.TxOut

-- | @since 2.0.0
deriving via
  (PLiftableDataList PTxOut PLA.TxOut)
  instance
    PLiftable PTxOut

-- Functions

-- | Returns the inline datum of an output. Returns 'PNothing' if the output
-- has no datum or only a datum hash.
--
-- @since 2.0.0
pinlineDatum :: Term PTxOut -> Term (PMaybe PDatum)
pinlineDatum o = pmatch (o ^. inTerm #ptxOutDatum % re pencoded) $ \case
  POutputDatum d -> pjust (pfromData d)
  _ -> pnothing
