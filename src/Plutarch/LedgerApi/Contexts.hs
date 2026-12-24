{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | @since 2.0.0
module Plutarch.LedgerApi.Contexts
  ( PGovernanceActionId (..),
    PProtocolVersion (..),
    PConstitution (..),
    PColdCommitteeCredential (..),
    PCommittee (..),
    PChangedParameters (..),
    PGovernanceAction (..),
    PProposalProcedure (..),
    PAccountBalanceInterval (..),
    PAccountBalanceIntervals (..),
    PHotCommitteeCredential (..),
    PDRepCredential (..),
    PDRep (..),
    PDelegatee (..),
    PTxCert (..),
    PVoter (..),
    PScriptPurpose (..),
    PTxInInfo (..),
    PVote (..),
    PTxInfo (..),
    PTopTxInfoSimplified (..),
    PTopTxInfo (..),
    PScriptInfo (..),
    PScriptContext (..),

    -- * Functions
    pfindInputByOutRef,
    pspendsOutput,
    pvaluePaidTo,
    pvaluePaidToCredential,
    pvaluePaidToAddress,
    psingleOutputTo,
    psingleOutputToCredential,
    psingleOutputToAddress,
    ptxGuardedBy,
    ptxSignedBy,
    pisTopLevelTx,
    pfindOwnInput,
    pgetContinuingOutputs,
    pvalueSpent,
    pvalueProduced,
    pfindContinuingOutputs,
    pownCurrencySymbol,
    pguardingTopTxInfo,
    pfindDatum,
    pfindDatumHash,
  )
where

import Optics.Core (re, (%), (^.))
import Optics.TH (makeFieldLabelsNoPrefix)
import Plutarch.Backend.Term (Term)
import Plutarch.LedgerApi.Address (PAccountId, PAddress)
import Plutarch.LedgerApi.AssocMap (PMapData, pfindKeyMap, plookupMap)
import Plutarch.LedgerApi.Credential (PCredential, PPubKeyHash, PScriptHash, ppubKeyCredentialData)
import Plutarch.LedgerApi.MaybeData (PMaybeData, pisNothingData, pmaybeDataToMaybe)
import Plutarch.LedgerApi.Ratio (PRationalData)
import Plutarch.LedgerApi.Time (PPosixTimeRange)
import Plutarch.LedgerApi.Tx (PDatum, PDatumHash, PRedeemer, PTxId, PTxOut, PTxOutRef)
import Plutarch.LedgerApi.Value (PCurrencySymbol, PLovelace, pemptyValue, punionValue)
import Plutarch.Prelude.List (pany, pelem, pfilter, pfind, pfindIndices, pfoldr)
import Plutarch.Prelude.Maybe (PMaybe (PJust, PNothing), pisNothing, pjust, pmapJust, pnothing)
import Plutarch.Primitive.BuiltinFun (pappendString)
import Plutarch.Primitive.CanData (PCanData (pfromData), pencoded)
import Plutarch.Primitive.Composite (PBList (PBCons, PBNil))
import Plutarch.Primitive.Con (inTerm, pcon)
import Plutarch.Primitive.Debug (pshow)
import Plutarch.Primitive.DerivedFun (pif)
import Plutarch.Primitive.Eq ((#==))
import Plutarch.Primitive.Function (plam1, plam2)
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
import Plutarch.Primitive.Singular (PAsData, PBValue, PBool, PData, PInteger, PNatural, (:~>))
import Plutarch.Primitive.Term (perror, pfix, plam')
import Plutarch.Primitive.Validate (PValidateData (pwithValidated))
import Plutarch.TH.Strategy
  ( Strategy (DataList, DataPlutus, DataPlutusCompact, Newtype),
    WhichInstances (AllInstances),
    deriveFor,
  )
import PlutusLedgerApi.V4 qualified as PLA
import PlutusTx.IsData.Class qualified as PTxData

-- | @since 2.0.0
data PGovernanceActionId = PGovernanceActionId
  { pgaidTxId :: Term (PAsData PTxId),
    pgaidGovActionIx :: Term (PAsData PInteger)
  }

deriveFor ''PGovernanceActionId DataList AllInstances

makeFieldLabelsNoPrefix ''PGovernanceActionId

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.GovernanceActionId)
  instance
    PlutusRepresentable PLA.GovernanceActionId

-- | @since 2.0.0
deriving via
  (PLiftableDataList PGovernanceActionId PLA.GovernanceActionId)
  instance
    PLiftable PGovernanceActionId

-- | @since 2.0.0
data PProtocolVersion = PProtocolVersion
  { ppvMajor :: Term (PAsData PInteger),
    ppvMinor :: Term (PAsData PInteger)
  }

deriveFor ''PProtocolVersion DataList AllInstances

makeFieldLabelsNoPrefix ''PProtocolVersion

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.ProtocolVersion)
  instance
    PlutusRepresentable PLA.ProtocolVersion

-- | @since 2.0.0
deriving via
  (PLiftableDataList PProtocolVersion PLA.ProtocolVersion)
  instance
    PLiftable PProtocolVersion

-- | @since 2.0.0
newtype PConstitution = PConstitution (Term (PAsData (PMaybeData PScriptHash)))

deriveFor ''PConstitution DataList AllInstances

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.Constitution)
  instance
    PlutusRepresentable PLA.Constitution

-- | @since 2.0.0
deriving via
  (PLiftableDataList PConstitution PLA.Constitution)
  instance
    PLiftable PConstitution

-- | @since 2.0.0
newtype PColdCommitteeCredential = PColdCommitteeCredential (Term PCredential)

deriveFor ''PColdCommitteeCredential Newtype AllInstances

-- | @since 2.0.0
instance PlutusRepresentable PLA.ColdCommitteeCredential where
  type AsPlutus PLA.ColdCommitteeCredential = AsPlutus PLA.Credential
  haskToRepr = PTxData.toData
  reprToHask d = case PTxData.fromData d of
    Nothing -> Left . UserSpecified $ "Could not decode ColdCommitteeCredential from Data"
    Just x -> pure x

-- | @since 2.0.0
instance PLiftable PColdCommitteeCredential where
  type AsHaskell PColdCommitteeCredential = AsHaskell PCredential
  plutToRepr t = plutToRepr (pmatch t $ \(PColdCommitteeCredential t') -> t')
  reprToPlut t = pcon . PColdCommitteeCredential $ reprToPlut t

-- | @since 2.0.0
instance PCanData PColdCommitteeCredential

-- | @since 2.0.0
instance PValidateData PColdCommitteeCredential where
  pwithValidated = pwithValidated @PCredential

-- | @since 2.0.0
data PCommittee = PCommittee (Term (PAsData (PMapData PColdCommitteeCredential PInteger))) (Term (PAsData PRationalData))

deriveFor ''PCommittee DataList AllInstances

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.Committee)
  instance
    PlutusRepresentable PLA.Committee

-- | @since 2.0.0
deriving via
  (PLiftableDataList PCommittee PLA.Committee)
  instance
    PLiftable PCommittee

-- | @since 2.0.0
newtype PChangedParameters = PChangedParameters (Term PData)

deriveFor ''PChangedParameters Newtype AllInstances

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.ChangedParameters)
  instance
    PlutusRepresentable PLA.ChangedParameters

-- | @since 2.0.0
instance PLiftable PChangedParameters where
  type AsHaskell PChangedParameters = AsHaskell PData
  plutToRepr t = plutToRepr (pmatch t $ \(PChangedParameters t') -> t')
  reprToPlut t = pcon . PChangedParameters $ reprToPlut t

-- | @since 2.0.0
instance PCanData PChangedParameters

-- | Essentially does nothing.
--
-- @since 2.0.0
instance PValidateData PChangedParameters where
  pwithValidated = pwithValidated @PData

-- | @since 2.0.0
data PGovernanceAction
  = PParameterChange (Term (PAsData (PMaybeData PGovernanceActionId))) (Term (PAsData PChangedParameters)) (Term (PAsData (PMaybeData PScriptHash)))
  | PHardForkInitiation (Term (PAsData (PMaybeData PGovernanceActionId))) (Term (PAsData PProtocolVersion))
  | PTreasuryWithdrawals (Term (PAsData (PMapData PCredential PLovelace))) (Term (PAsData (PMaybeData PScriptHash)))
  | PNoConfidence (Term (PAsData (PMaybeData PGovernanceActionId)))
  | PUpdateCommittee
      (Term (PAsData (PMaybeData PGovernanceActionId)))
      (Term (PAsData (PBList (PAsData PColdCommitteeCredential))))
      (Term (PAsData (PMapData PColdCommitteeCredential PInteger)))
      (Term (PAsData PRationalData))
  | PNewConstitution (Term (PAsData (PMaybeData PGovernanceActionId))) (Term (PAsData PConstitution))
  | PInfoAction

deriveFor ''PGovernanceAction DataPlutus AllInstances

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.GovernanceAction)
  instance
    PlutusRepresentable PLA.GovernanceAction

-- | @since 2.0.0
deriving via
  (PLiftableData PGovernanceAction PLA.GovernanceAction)
  instance
    PLiftable PGovernanceAction

-- | @since 2.0.0
data PProposalProcedure
  = PProposalProcedure
      (Term (PAsData PLovelace))
      (Term (PAsData PCredential))
      (Term (PAsData PGovernanceAction))

deriveFor ''PProposalProcedure DataList AllInstances

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.ProposalProcedure)
  instance
    PlutusRepresentable PLA.ProposalProcedure

-- | @since 2.0.0
deriving via
  (PLiftableDataList PProposalProcedure PLA.ProposalProcedure)
  instance
    PLiftable PProposalProcedure

-- | @since 2.0.0
data PAccountBalanceInterval
  = PAccountBalanceLowerBound (Term (PAsData PLovelace))
  | PAccountBalanceUpperBound (Term (PAsData PLovelace))
  | PAccountBalanceBothBounds (Term (PAsData PLovelace)) (Term (PAsData PLovelace))
  | PAccountBalanceExact (Term (PAsData PLovelace))

deriveFor ''PAccountBalanceInterval DataPlutusCompact AllInstances

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.AccountBalanceInterval)
  instance
    PlutusRepresentable PLA.AccountBalanceInterval

-- | @since 2.0.0
deriving via
  (PLiftableData PAccountBalanceInterval PLA.AccountBalanceInterval)
  instance
    PLiftable PAccountBalanceInterval

-- | @since 2.0.0
newtype PAccountBalanceIntervals
  = PAccountBalanceIntervals (Term (PMapData PAccountId PAccountBalanceInterval))

deriveFor ''PAccountBalanceIntervals Newtype AllInstances

-- | @since 2.0.0
instance PlutusRepresentable PLA.AccountBalanceIntervals where
  type AsPlutus PLA.AccountBalanceIntervals = AsPlutus (PLA.Map PLA.AccountId PLA.AccountBalanceInterval)
  haskToRepr = PTxData.toData
  reprToHask d = case PTxData.fromData d of
    Nothing -> Left . UserSpecified $ "Could not decode AccountBalanceIntervals from Data"
    Just x -> pure x

-- | @since 2.0.0
instance PLiftable PAccountBalanceIntervals where
  type AsHaskell PAccountBalanceIntervals = PLA.AccountBalanceIntervals
  plutToRepr t = plutToRepr (pmatch t $ \(PAccountBalanceIntervals t') -> t')
  reprToPlut t = pcon . PAccountBalanceIntervals $ reprToPlut t

-- | @since 2.0.0
instance PCanData PAccountBalanceIntervals

-- | @since 2.0.0
instance PValidateData PAccountBalanceIntervals where
  pwithValidated = pwithValidated @(PMapData PAccountId PAccountBalanceInterval)

-- | @since 2.0.0
newtype PHotCommitteeCredential = PHotCommitteeCredential (Term PCredential)

deriveFor ''PHotCommitteeCredential Newtype AllInstances

-- | @since 2.0.0
instance PlutusRepresentable PLA.HotCommitteeCredential where
  type AsPlutus PLA.HotCommitteeCredential = AsPlutus PLA.Credential
  haskToRepr = PTxData.toData
  reprToHask d = case PTxData.fromData d of
    Nothing -> Left . UserSpecified $ "Could not decode HotCommitteeCredential from Data"
    Just x -> pure x

-- | @since 2.0.0
instance PLiftable PHotCommitteeCredential where
  type AsHaskell PHotCommitteeCredential = AsHaskell PCredential
  plutToRepr t = plutToRepr (pmatch t $ \(PHotCommitteeCredential t') -> t')
  reprToPlut t = pcon . PHotCommitteeCredential $ reprToPlut t

-- | @since 2.0.0
instance PCanData PHotCommitteeCredential

-- | @since 2.0.0
instance PValidateData PHotCommitteeCredential where
  pwithValidated = pwithValidated @PCredential

-- | @since 2.0.0
newtype PDRepCredential = PDRepCredential (Term PCredential)

deriveFor ''PDRepCredential Newtype AllInstances

-- | @since 2.0.0
instance PlutusRepresentable PLA.DRepCredential where
  type AsPlutus PLA.DRepCredential = AsPlutus PLA.Credential
  haskToRepr = PTxData.toData
  reprToHask d = case PTxData.fromData d of
    Nothing -> Left . UserSpecified $ "Could not decode DRepCredential from Data"
    Just x -> pure x

-- | @since 2.0.0
instance PLiftable PDRepCredential where
  type AsHaskell PDRepCredential = AsHaskell PCredential
  plutToRepr t = plutToRepr (pmatch t $ \(PDRepCredential t') -> t')
  reprToPlut t = pcon . PDRepCredential $ reprToPlut t

-- | @since 2.0.0
instance PCanData PDRepCredential

-- | @since 2.0.0
instance PValidateData PDRepCredential where
  pwithValidated = pwithValidated @PCredential

-- | @since 2.0.0
data PDRep
  = PDRep (Term (PAsData PDRepCredential))
  | PDRepAlwaysAbstain
  | PDRepAlwaysNoConfidence

deriveFor ''PDRep DataPlutus AllInstances

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.DRep)
  instance
    PlutusRepresentable PLA.DRep

-- | @since 2.0.0
deriving via
  (PLiftableData PDRep PLA.DRep)
  instance
    PLiftable PDRep

-- | @since 2.0.0
data PDelegatee
  = PDelegStake (Term (PAsData PPubKeyHash))
  | PDelegVote (Term (PAsData PDRep))
  | PDelegStakeVote (Term (PAsData PPubKeyHash)) (Term (PAsData PDRep))

deriveFor ''PDelegatee DataPlutusCompact AllInstances

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.Delegatee)
  instance
    PlutusRepresentable PLA.Delegatee

-- | @since 2.0.0
deriving via
  (PLiftableData PDelegatee PLA.Delegatee)
  instance
    PLiftable PDelegatee

-- | @since 2.0.0
data PTxCert
  = PTxCertRegAccount (Term (PAsData PAccountId)) (Term (PAsData PLovelace))
  | PTxCertUnRegAccount (Term (PAsData PAccountId)) (Term (PAsData PLovelace))
  | PTxCertDelegAccount (Term (PAsData PAccountId)) (Term (PAsData PDelegatee))
  | PTxCertRegAccountDeleg (Term (PAsData PAccountId)) (Term (PAsData PDelegatee)) (Term (PAsData PLovelace))
  | PTxCertRegDRep (Term (PAsData PDRepCredential)) (Term (PAsData PLovelace))
  | PTxCertUpdateDRep (Term (PAsData PDRepCredential))
  | PTxCertUnRegDRep (Term (PAsData PDRepCredential)) (Term (PAsData PLovelace))
  | PTxCertPoolRegister (Term (PAsData PPubKeyHash)) (Term (PAsData PPubKeyHash))
  | PTxCertPoolRetire (Term (PAsData PPubKeyHash)) (Term (PAsData PInteger))
  | PTxCertAuthHotCommittee (Term (PAsData PColdCommitteeCredential)) (Term (PAsData PHotCommitteeCredential))
  | PTxCertResignColdCommittee (Term (PAsData PColdCommitteeCredential))

deriveFor ''PTxCert DataPlutusCompact AllInstances

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.TxCert)
  instance
    PlutusRepresentable PLA.TxCert

-- | @since 2.0.0
deriving via
  (PLiftableData PTxCert PLA.TxCert)
  instance
    PLiftable PTxCert

-- | @since 2.0.0
data PVoter
  = PCommitteeVoter (Term (PAsData PHotCommitteeCredential))
  | PDRepVoter (Term (PAsData PDRepCredential))
  | PStakePoolVoter (Term (PAsData PPubKeyHash))

deriveFor ''PVoter DataPlutusCompact AllInstances

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.Voter)
  instance
    PlutusRepresentable PLA.Voter

-- | @since 2.0.0
deriving via
  (PLiftableData PVoter PLA.Voter)
  instance
    PLiftable PVoter

-- | @since 2.0.0
data PScriptPurpose
  = PMinting (Term (PAsData PScriptHash)) (Term (PAsData PCurrencySymbol))
  | PSpending (Term (PAsData PScriptHash)) (Term (PAsData PTxOutRef))
  | PWithdrawing (Term (PAsData PScriptHash)) (Term (PAsData PCredential))
  | PCertifying (Term (PAsData PScriptHash)) (Term (PAsData PInteger)) (Term (PAsData PTxCert))
  | PVoting (Term (PAsData PScriptHash)) (Term (PAsData PVoter))
  | PProposing (Term (PAsData PScriptHash)) (Term (PAsData PInteger)) (Term (PAsData PProposalProcedure))
  | PGuarding (Term (PAsData PScriptHash)) (Term (PAsData PInteger))

deriveFor ''PScriptPurpose DataPlutusCompact AllInstances

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.ScriptPurpose)
  instance
    PlutusRepresentable PLA.ScriptPurpose

-- | @since 2.0.0
deriving via
  (PLiftableData PScriptPurpose PLA.ScriptPurpose)
  instance
    PLiftable PScriptPurpose

-- | @since 2.0.0
data PTxInInfo = PTxInInfo
  { poutRef :: Term (PAsData PTxOutRef),
    presolved :: Term (PAsData PTxOut)
  }

deriveFor ''PTxInInfo DataList AllInstances

makeFieldLabelsNoPrefix ''PTxInInfo

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.TxInInfo)
  instance
    PlutusRepresentable PLA.TxInInfo

-- | @ since 2.0.0
deriving via
  (PLiftableDataList PTxInInfo PLA.TxInInfo)
  instance
    PLiftable PTxInInfo

-- | @since 2.0.0
data PVote
  = PVoteNo
  | PVoteYes
  | PVoteAbstain

deriveFor ''PVote DataPlutus AllInstances

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.Vote)
  instance
    PlutusRepresentable PLA.Vote

-- | @ since 2.0.0
deriving via
  (PLiftableData PVote PLA.Vote)
  instance
    PLiftable PVote

-- | @since 2.0.0
data PTxInfo = PTxInfo
  { pid :: Term (PAsData PTxId),
    psubTxIx :: Term (PAsData (PMaybeData PInteger)),
    pinputs :: Term (PAsData (PBList (PAsData PTxInInfo))),
    preferenceInputs :: Term (PAsData (PBList (PAsData PTxInInfo))),
    poutputs :: Term (PAsData (PBList (PAsData PTxOut))),
    pmint :: Term (PAsData PBValue),
    ptxCerts :: Term (PAsData (PBList (PAsData PTxCert))),
    pwithdrawals :: Term (PAsData (PMapData PCredential PLovelace)),
    pdirectDeposits :: Term (PAsData (PMapData PCredential PLovelace)),
    paccountBalanceIntervals :: Term (PAsData PAccountBalanceIntervals),
    pvalidRange :: Term (PAsData PPosixTimeRange),
    pguards :: Term (PAsData (PBList (PAsData PCredential))),
    prequiredTopLevelGuards :: Term (PAsData (PMapData PCredential (PMaybeData PDatum))),
    predeemers :: Term (PAsData (PMapData PScriptPurpose PRedeemer)),
    pdata :: Term (PAsData (PMapData PDatumHash PDatum)),
    pvotes :: Term (PAsData (PMapData PVoter (PMapData PGovernanceActionId PVote))),
    pproposalProcedures :: Term (PAsData (PBList (PAsData PProposalProcedure))),
    pcurrentTreasuryAmount :: Term (PAsData (PMaybeData PLovelace)),
    ptreasuryDonation :: Term (PAsData PLovelace)
  }

deriveFor ''PTxInfo DataList AllInstances

makeFieldLabelsNoPrefix ''PTxInfo

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.TxInfo)
  instance
    PlutusRepresentable PLA.TxInfo

-- | @ since 2.0.0
deriving via
  (PLiftableDataList PTxInfo PLA.TxInfo)
  instance
    PLiftable PTxInfo

-- | Aggregated view of a top-level transaction together with all of its
-- sub-transactions.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#t:TopTxInfoSimplified TopTxInfoSimplified>.
--
-- @since 2.0.0
data PTopTxInfoSimplified = PTopTxInfoSimplified
  { pids :: Term (PAsData (PBList (PAsData PTxId))),
    pinputs :: Term (PAsData (PBList (PAsData PTxInInfo))),
    preferenceInputs :: Term (PAsData (PBList (PAsData PTxInInfo))),
    poutputs :: Term (PAsData (PBList (PAsData PTxOut))),
    pmints :: Term (PAsData PBValue),
    pburns :: Term (PAsData PBValue),
    ptxCerts :: Term (PAsData (PBList (PAsData PTxCert))),
    pwithdrawals :: Term (PAsData (PMapData PCredential PLovelace)),
    pdirectDeposits :: Term (PAsData (PMapData PCredential PLovelace)),
    pvalidRange :: Term (PAsData PPosixTimeRange),
    pguards :: Term (PAsData (PBList (PAsData PCredential))),
    prequiredTopLevelGuards :: Term (PAsData (PBList (PAsData PCredential))),
    predeemerHashes :: Term (PAsData (PBList (PAsData PScriptHash))),
    pdata :: Term (PAsData (PMapData PDatumHash PDatum)),
    pvotes :: Term (PAsData (PMapData PVoter (PMapData PGovernanceActionId PVote))),
    pproposalProcedures :: Term (PAsData (PBList (PAsData PProposalProcedure))),
    pcurrentTreasuryAmount :: Term (PAsData (PMaybeData PLovelace)),
    ptreasuryDonations :: Term (PAsData PLovelace)
  }

deriveFor ''PTopTxInfoSimplified DataList AllInstances

makeFieldLabelsNoPrefix ''PTopTxInfoSimplified

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.TopTxInfoSimplified)
  instance
    PlutusRepresentable PLA.TopTxInfoSimplified

-- | @since 2.0.0
deriving via
  (PLiftableDataList PTopTxInfoSimplified PLA.TopTxInfoSimplified)
  instance
    PLiftable PTopTxInfoSimplified

-- | Information about a top-level transaction and its sub-transactions. Only
-- available to guard scripts executed at the top level.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#t:TopTxInfo TopTxInfo>.
--
-- @since 2.0.0
data PTopTxInfo = PTopTxInfo
  { psubTransactions :: Term (PAsData (PBList (PAsData PTxInfo))),
    pdatums :: Term (PAsData (PMapData PTxId PDatum)),
    pstartingAccountBalanceIntervals :: Term (PAsData PAccountBalanceIntervals),
    psimplified :: Term (PAsData PTopTxInfoSimplified)
  }

deriveFor ''PTopTxInfo DataList AllInstances

makeFieldLabelsNoPrefix ''PTopTxInfo

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.TopTxInfo)
  instance
    PlutusRepresentable PLA.TopTxInfo

-- | @since 2.0.0
deriving via
  (PLiftableDataList PTopTxInfo PLA.TopTxInfo)
  instance
    PLiftable PTopTxInfo

-- | The purpose of the currently-executing script, together with information
-- associated with that purpose.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#t:ScriptInfo ScriptInfo>.
--
-- @since 2.0.0
data PScriptInfo
  = PMintingScript (Term (PAsData PCurrencySymbol))
  | PSpendingScript (Term (PAsData PTxOutRef)) (Term (PAsData (PMaybeData PDatum)))
  | PWithdrawingScript (Term (PAsData PAccountId))
  | -- | 0-based index of the 'PTxCert' in the transaction's certificates.
    PCertifyingScript (Term (PAsData PInteger)) (Term (PAsData PTxCert))
  | PVotingScript (Term (PAsData PVoter))
  | -- | 0-based index of the 'PProposalProcedure' in the transaction's proposal
    -- procedures.
    PProposingScript (Term (PAsData PInteger)) (Term (PAsData PProposalProcedure))
  | -- | 'PTopTxInfo' is present if and only if the guard is executed at the top
    -- level.
    PGuardingScript (Term (PAsData PInteger)) (Term (PAsData (PMaybeData PTopTxInfo)))

deriveFor ''PScriptInfo DataPlutusCompact AllInstances

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.ScriptInfo)
  instance
    PlutusRepresentable PLA.ScriptInfo

-- | @since 2.0.0
deriving via
  (PLiftableData PScriptInfo PLA.ScriptInfo)
  instance
    PLiftable PScriptInfo

-- | The argument every script receives.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#t:ScriptContext ScriptContext>.
--
-- @since 2.0.0
data PScriptContext = PScriptContext
  { ptxInfo :: Term (PAsData PTxInfo),
    predeemer :: Term (PAsData PRedeemer),
    pscriptInfo :: Term (PAsData PScriptInfo),
    pscriptHash :: Term (PAsData PScriptHash)
  }

deriveFor ''PScriptContext DataList AllInstances

makeFieldLabelsNoPrefix ''PScriptContext

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.ScriptContext)
  instance
    PlutusRepresentable PLA.ScriptContext

-- | @since 2.0.0
deriving via
  (PLiftableDataList PScriptContext PLA.ScriptContext)
  instance
    PLiftable PScriptContext

-- Functions

-- | Finds the input that spends the output with the given reference. Returns
-- 'PNothing' if not present.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:findTxInByTxOutRef findTxInByTxOutRef>.
--
-- @since 2.0.0
pfindInputByOutRef ::
  Term (PAsData PTxOutRef) ->
  Term (PBList (PAsData PTxInInfo)) ->
  Term (PMaybe PTxInInfo)
pfindInputByOutRef ref' inputs' = pfindInputByOutRefTerm # ref' # inputs'
  where
    pfindInputByOutRefTerm :: Term (PAsData PTxOutRef :~> PBList (PAsData PTxInInfo) :~> PMaybe PTxInInfo)
    pfindInputByOutRefTerm = plam2 $ \ref inputs ->
      pmatch (pfind (\i -> pfromData i ^. inTerm #poutRef #== ref) inputs) $ \case
        PJust i -> pjust (pfromData i)
        PNothing -> pnothing

-- | Checks whether the transaction spends the output with the given reference.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:spendsOutput spendsOutput>.
--
-- @since 2.0.0
pspendsOutput :: Term (PAsData PTxOutRef) -> Term PTxInfo -> Term PBool
pspendsOutput ref' txInfo' = pspendsOutputTerm # ref' # txInfo'
  where
    pspendsOutputTerm :: Term (PAsData PTxOutRef :~> PTxInfo :~> PBool)
    pspendsOutputTerm = plam2 $ \ref txInfo ->
      pany (\i -> pfromData i ^. inTerm #poutRef #== ref) $
        txInfo ^. inTerm #pinputs % re pencoded

-- | Finds the input that spends the output the script is validating. Returns
-- 'PNothing' if the script isn't spending.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:findOwnInput findOwnInput>.
--
-- @since 2.0.0
pfindOwnInput :: Term PScriptContext -> Term (PMaybe PTxInInfo)
pfindOwnInput ctx' = pfindOwnInputTerm # ctx'
  where
    pfindOwnInputTerm :: Term (PScriptContext :~> PMaybe PTxInInfo)
    pfindOwnInputTerm = plam1 $ \ctx -> pmatch (ctx ^. inTerm #pscriptInfo % re pencoded) $ \case
      PSpendingScript outRef _ ->
        pfindInputByOutRef outRef $ ctx ^. inTerm #ptxInfo % re pencoded % inTerm #pinputs % re pencoded
      _ -> pnothing

-- | Returns the total value of the outputs satisfying the predicate.
--
-- @since 2.0.0
pvaluePaidTo ::
  (Term (PAsData PTxOut) -> Term PBool) ->
  Term (PBList (PAsData PTxOut)) ->
  Term PBValue
pvaluePaidTo p' outputs' = pvaluePaidToTerm # plam1 p' # outputs'
  where
    pvaluePaidToTerm :: Term ((PAsData PTxOut :~> PBool) :~> PBList (PAsData PTxOut) :~> PBValue)
    pvaluePaidToTerm = plam2 $ \p -> pfoldr (step p) pemptyValue

    step p outData acc =
      let outVal = pfromData outData ^. inTerm #ptxOutValue % re pencoded
       in pif (p # outData) (punionValue outVal acc) acc

-- | Returns the total value paid to a credential, across all outputs whose
-- payment credential is the given one.
--
-- Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:valuePaidTo valuePaidTo>
-- corresponds to
-- @'pvaluePaidToCredential' . 'Plutarch.LedgerApi.Credential.ppubKeyCredentialData'@.
--
-- @since 2.0.0
pvaluePaidToCredential ::
  Term (PAsData PCredential) ->
  Term (PBList (PAsData PTxOut)) ->
  Term PBValue
pvaluePaidToCredential cred' outputs' = pvaluePaidToCredentialTerm # cred' # outputs'
  where
    pvaluePaidToCredentialTerm :: Term (PAsData PCredential :~> PBList (PAsData PTxOut) :~> PBValue)
    pvaluePaidToCredentialTerm = plam2 $ \cred -> pvaluePaidTo (toCredential cred)

-- | Returns the total value paid to an address, across all outputs whose
-- address is exactly the given one, including its staking part.
--
-- @since 2.0.0
pvaluePaidToAddress ::
  Term (PAsData PAddress) ->
  Term (PBList (PAsData PTxOut)) ->
  Term PBValue
pvaluePaidToAddress addr' outputs' = pvaluePaidToAddressTerm # addr' # outputs'
  where
    pvaluePaidToAddressTerm :: Term (PAsData PAddress :~> PBList (PAsData PTxOut) :~> PBValue)
    pvaluePaidToAddressTerm = plam2 $ \addr -> pvaluePaidTo (toAddress addr)

-- | Returns the total value of the transaction's inputs.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:valueSpent valueSpent>.
--
-- @since 2.0.0
pvalueSpent :: Term PTxInfo -> Term PBValue
pvalueSpent txInfo' = pvalueSpentTerm # txInfo'
  where
    pvalueSpentTerm :: Term (PTxInfo :~> PBValue)
    pvalueSpentTerm = plam1 $ \txInfo -> pfoldr step pemptyValue $ txInfo ^. inTerm #pinputs % re pencoded

    step inData acc =
      let inVal = pfromData inData ^. inTerm #presolved % re pencoded % inTerm #ptxOutValue % re pencoded
       in punionValue inVal acc

-- | Returns the total value of the transaction's outputs.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:valueProduced valueProduced>.
--
-- @since 2.0.0
pvalueProduced :: Term PTxInfo -> Term PBValue
pvalueProduced txInfo' = pvalueProducedTerm # txInfo'
  where
    pvalueProducedTerm :: Term (PTxInfo :~> PBValue)
    pvalueProducedTerm = plam1 $ \txInfo -> pfoldr step pemptyValue $ txInfo ^. inTerm #poutputs % re pencoded

    step outData acc =
      let outVal = pfromData outData ^. inTerm #ptxOutValue % re pencoded
       in punionValue outVal acc

-- | Finds the only output satisfying the predicate. Returns 'PNothing' if there
-- is no such output, or more than one.
--
-- @since 2.0.0
psingleOutputTo ::
  (Term (PAsData PTxOut) -> Term PBool) ->
  Term (PBList (PAsData PTxOut)) ->
  Term (PMaybe PTxOut)
psingleOutputTo p' outputs' = psingleOutputToTerm # plam1 p' # outputs'
  where
    psingleOutputToTerm :: Term ((PAsData PTxOut :~> PBool) :~> PBList (PAsData PTxOut) :~> PMaybe PTxOut)
    psingleOutputToTerm = plam2 $ \p outputs -> go p # outputs

    go :: Term (PAsData PTxOut :~> PBool) -> Term (PBList (PAsData PTxOut) :~> PMaybe PTxOut)
    go p = pfix $ \self -> plam' $ \xs -> pmatch xs $ \case
      PBNil -> pnothing
      PBCons outData rest ->
        pif
          (p # outData)
          (pif (pisNothing $ pfind (p #) rest) (pjust $ pfromData outData) pnothing)
          (self # rest)

-- | Finds the only output whose payment credential is the given one. Returns
-- 'PNothing' if there is no such output, or more than one.
--
-- @since 2.0.0
psingleOutputToCredential ::
  Term (PAsData PCredential) ->
  Term (PBList (PAsData PTxOut)) ->
  Term (PMaybe PTxOut)
psingleOutputToCredential cred' outputs' = psingleOutputToCredentialTerm # cred' # outputs'
  where
    psingleOutputToCredentialTerm :: Term (PAsData PCredential :~> PBList (PAsData PTxOut) :~> PMaybe PTxOut)
    psingleOutputToCredentialTerm = plam2 $ \cred -> psingleOutputTo (toCredential cred)

-- | Finds the only output whose address is exactly the given one, including
-- its staking part. Returns 'PNothing' if there is no such output, or more
-- than one.
--
-- @since 2.0.0
psingleOutputToAddress ::
  Term (PAsData PAddress) ->
  Term (PBList (PAsData PTxOut)) ->
  Term (PMaybe PTxOut)
psingleOutputToAddress addr' outputs' = psingleOutputToAddressTerm # addr' # outputs'
  where
    psingleOutputToAddressTerm :: Term (PAsData PAddress :~> PBList (PAsData PTxOut) :~> PMaybe PTxOut)
    psingleOutputToAddressTerm = plam2 $ \addr -> psingleOutputTo (toAddress addr)

-- | Gets the outputs in the current sub-transaction or top-level transaction
-- that pay to the same script address we are currently spending from. This
-- does not search the outputs of the whole transaction. Returns 'PNothing' if
-- the script isn't spending.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:getContinuingOutputs getContinuingOutputs>,
-- which fails instead of returning 'PNothing'.
--
-- @since 2.0.0
pgetContinuingOutputs :: Term PScriptContext -> Term (PMaybe (PBList (PAsData PTxOut)))
pgetContinuingOutputs ctx' = pgetContinuingOutputsTerm # ctx'
  where
    pgetContinuingOutputsTerm :: Term (PScriptContext :~> PMaybe (PBList (PAsData PTxOut)))
    pgetContinuingOutputsTerm = plam1 $ \ctx -> pmatch (pfindOwnInput ctx) $ \case
      PJust ownInput ->
        let address = ownInput ^. inTerm #presolved % re pencoded % inTerm #ptxOutAddress
         in plam1 (\ownAddress -> pjust $ pfilter (toAddress ownAddress) (outputs ctx)) # address
      PNothing -> pnothing

    outputs ctx = ctx ^. inTerm #ptxInfo % re pencoded % inTerm #poutputs % re pencoded

-- | Checks whether the transaction is guarded by the given credential, that
-- is, signed by it for a public key or authorized by it for a script.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:txGuardedBy txGuardedBy>.
--
-- @since 2.0.0
ptxGuardedBy :: Term (PAsData PCredential) -> Term PTxInfo -> Term PBool
ptxGuardedBy cred' txInfo' = ptxGuardedByTerm # cred' # txInfo'
  where
    ptxGuardedByTerm :: Term (PAsData PCredential :~> PTxInfo :~> PBool)
    ptxGuardedByTerm = plam2 $ \cred txInfo ->
      pelem cred $ txInfo ^. inTerm #pguards % re pencoded

-- | Checks whether the transaction is signed by the given public key.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:txSignedBy txSignedBy>.
--
-- @since 2.0.0
ptxSignedBy :: Term (PAsData PPubKeyHash) -> Term PTxInfo -> Term PBool
ptxSignedBy pkh = ptxGuardedBy $ ppubKeyCredentialData pkh

-- | Checks whether the transaction is a top-level one, that is, not a
-- sub-transaction of another.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:isTopLevelTx isTopLevelTx>.
--
-- @since 2.0.0
pisTopLevelTx :: Term PTxInfo -> Term PBool
pisTopLevelTx txInfo' = pisTopLevelTxTerm # txInfo'
  where
    pisTopLevelTxTerm :: Term (PTxInfo :~> PBool)
    pisTopLevelTxTerm = plam1 $ \txInfo -> pisNothingData $ txInfo ^. inTerm #psubTxIx % re pencoded

-- | Finds the indices of the outputs in the current sub-transaction or
-- top-level transaction that pay to the same script address we are currently
-- spending from. This does not search the outputs of the whole transaction.
-- Returns 'PNothing' if the script isn't spending.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:findContinuingOutputs findContinuingOutputs>,
-- which fails instead of returning 'PNothing'.
--
-- @since 2.0.0
pfindContinuingOutputs :: Term PScriptContext -> Term (PMaybe (PBList PNatural))
pfindContinuingOutputs ctx' = pfindContinuingOutputsTerm # ctx'
  where
    pfindContinuingOutputsTerm :: Term (PScriptContext :~> PMaybe (PBList PNatural))
    pfindContinuingOutputsTerm = plam1 $ \ctx -> pmatch (pfindOwnInput ctx) $ \case
      PJust ownInput ->
        let address = ownInput ^. inTerm #presolved % re pencoded % inTerm #ptxOutAddress
         in plam1 (\ownAddress -> pjust $ pfindIndices (toAddress ownAddress) (outputs ctx)) # address
      PNothing -> pnothing

    outputs ctx = ctx ^. inTerm #ptxInfo % re pencoded % inTerm #poutputs % re pencoded

-- | Returns the currency symbol of the policy the script is minting under.
-- Returns 'PNothing' if the script isn't minting.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:ownCurrencySymbol ownCurrencySymbol>,
-- which fails instead of returning 'PNothing'.
--
-- @since 2.0.0
pownCurrencySymbol :: Term PScriptContext -> Term (PMaybe PCurrencySymbol)
pownCurrencySymbol ctx' = pownCurrencySymbolTerm # ctx'
  where
    pownCurrencySymbolTerm :: Term (PScriptContext :~> PMaybe PCurrencySymbol)
    pownCurrencySymbolTerm = plam1 $ \ctx -> pmatch (ctx ^. inTerm #pscriptInfo % re pencoded) $ \case
      PMintingScript symbol -> pjust $ pfromData symbol
      _ -> pnothing

-- | Returns the information on the whole transaction, if the script is a guard
-- of the top-level transaction. Returns 'PNothing' otherwise.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:guardingTopTxInfo guardingTopTxInfo>.
--
-- @since 2.0.0
pguardingTopTxInfo :: Term PScriptContext -> Term (PMaybe PTopTxInfo)
pguardingTopTxInfo ctx' = pguardingTopTxInfoTerm # ctx'
  where
    pguardingTopTxInfoTerm :: Term (PScriptContext :~> PMaybe PTopTxInfo)
    pguardingTopTxInfoTerm = plam1 $ \ctx -> pmatch (ctx ^. inTerm #pscriptInfo % re pencoded) $ \case
      PGuardingScript _ topTxInfo -> pmaybeDataToMaybe $ pfromData topTxInfo
      _ -> pnothing

-- | Finds the datum with the given hash among the transaction's datums.
-- Returns 'PNothing' if not present.
--
-- The transaction's datums are those supplied by hash. Inline datums aren't
-- among them, see 'Plutarch.LedgerApi.Tx.pinlineDatum'.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:findDatum findDatum>.
--
-- @since 2.0.0
pfindDatum :: Term (PAsData PDatumHash) -> Term PTxInfo -> Term (PMaybe PDatum)
pfindDatum hash' txInfo' = pfindDatumTerm # hash' # txInfo'
  where
    pfindDatumTerm :: Term (PAsData PDatumHash :~> PTxInfo :~> PMaybe PDatum)
    pfindDatumTerm = plam2 $ \hash txInfo ->
      pmapJust pfromData $ plookupMap hash $ txInfo ^. inTerm #pdata % re pencoded

-- | Finds the hash of the given datum among the transaction's datums. Returns
-- 'PNothing' if not present.
--
-- The transaction's datums are those supplied by hash. Inline datums aren't
-- among them, see 'Plutarch.LedgerApi.Tx.pinlineDatum'.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V4-Contexts.html#v:findDatumHash findDatumHash>.
--
-- @since 2.0.0
pfindDatumHash :: Term (PAsData PDatum) -> Term PTxInfo -> Term (PMaybe PDatumHash)
pfindDatumHash datum' txInfo' = pfindDatumHashTerm # datum' # txInfo'
  where
    pfindDatumHashTerm :: Term (PAsData PDatum :~> PTxInfo :~> PMaybe PDatumHash)
    pfindDatumHashTerm = plam2 $ \datum txInfo ->
      pmapJust pfromData $ pfindKeyMap datum $ txInfo ^. inTerm #pdata % re pencoded

-- Helpers

-- Whether an output's payment credential is the given one.
toCredential :: Term (PAsData PCredential) -> Term (PAsData PTxOut) -> Term PBool
toCredential cred outData =
  let outCred = pfromData outData ^. inTerm #ptxOutAddress % re pencoded % inTerm #paddressCredential
   in outCred #== cred

-- Whether an output's address is exactly the given one.
toAddress :: Term (PAsData PAddress) -> Term (PAsData PTxOut) -> Term PBool
toAddress addr outData = pfromData outData ^. inTerm #ptxOutAddress #== addr
