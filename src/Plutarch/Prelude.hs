{-# LANGUAGE DuplicateRecordFields #-}

module Plutarch.Prelude
  ( -- * DSL types
    BackendTerm.Term,
    BackendTerm.TracingMode (..),
    BackendTerm.OptimizationMode (..),
    BackendTerm.TermEnv (..),

    -- * DSL construction operations

    -- ** Lambdas
    Function.plam1,
    Function.plam2,
    Function.plam3,
    Function.plam4,
    Function.plam5,
    Function.plam6,

    -- ** Application
    (Representation.#),
    (Representation.#$),

    -- ** Others
    PrimTerm.pforce,
    PrimTerm.pdelay,
    PrimTerm.pfix,
    PrimTerm.perror,
    PrimTerm.pcompiled,
    PrimTerm.pcompose,

    -- * Basic operations
    Representation.PlutarchType (..),
    Representation.pfundamental,
    Match.PMatch (..),
    Match.pmatch,
    Con.PCon (..),
    Con.pcon,
    CanData.PCanData (..),
    Validate.PValidateData (..),
    Validate.pvalidateData,

    -- * Lifting
    Lift.PlutusRepresentable (..),
    Lift.PLiftable (..),
    Lift.pconstant,

    -- * Target language

    -- ** Functions
    (S.:~>),

    -- ** Unit

    -- *** Type marker
    S.PUnit,

    -- *** Canonical value
    DF.punit,

    -- ** Bool

    -- *** Type marker
    S.PBool,

    -- *** Canonical values
    DF.ptrue,
    DF.pfalse,

    -- *** Operations
    DF.pif,
    DF.por,
    DF.pand,
    DF.pands,
    DF.pnot,

    -- ** Byte

    -- *** Type marker
    S.PByte,

    -- ** Integer

    -- *** Type marker
    S.PInteger,

    -- ** Natural

    -- *** Type marker
    S.PNatural,

    -- ** Positive

    -- *** Type marker
    S.PPositive,

    -- *** Haskell equivalent
    Lift.Positive,
    Lift.mkPositive,

    -- ** BLS12-381

    -- *** Type markers
    S.PBLS12_381_G1_Element,
    S.PBLS12_381_G2_Element,
    S.PBLS12_381_MlResult,

    -- ** Rational

    -- *** Type
    Ratio.PRational (PRational),

    -- *** Operations
    Ratio.prational,
    Ratio.precip,

    -- ** ByteString

    -- *** Type marker
    S.PByteString,

    -- ** String

    -- *** Type marker
    S.PString,

    -- *** Primitive operations
    BF.pappendString,

    -- ** Builtin list

    -- *** Type marker
    C.PBList (..),

    -- *** Operations
    List.pnil,
    List.pcons,
    List.pnull,
    List.pindex,
    List.plength,
    List.pfind,
    List.pfindIndices,
    List.pfilter,
    List.pany,
    List.pall,
    List.pelem,
    List.pcount,
    List.pfoldr,
    List.pfoldrLazy,
    List.pfoldl,
    List.pnotElem,
    List.pelemBy,
    List.pfindIndex,
    List.phead,
    List.ptail,
    List.plast,
    List.puniqueElement,
    List.pcheckSorted,
    List.psingleton,
    List.preplicate,
    List.pmap,
    List.pconcatMap,
    List.pzipWith,
    List.pappend,
    List.pconcat,
    List.preverse,
    List.prevAppend,
    List.ptake,
    List.pdrop,
    List.ptakeWhile,
    List.pdropWhile,
    List.pnub,
    List.pnubBy,

    -- ** Builtin pair

    -- *** Type marker
    C.PBPair (..),

    -- ** Builtin array

    -- *** Type marker
    S.PBArray,

    -- *** Operations
    Array.plistToArray,
    Array.plengthOfArray,
    Array.pindexArray,
    Array.pmultiIndexArray,

    -- ** Builtin value

    -- *** Type marker
    S.PBValue,

    -- *** Operations
    Value.plookupCoin,
    Value.pinsertCoin,
    Value.punionValue,
    Value.pvalueContains,
    Value.pscaleValue,
    Value.ppolicies,
    Value.pkeepPolicies,
    Value.pdropPolicies,
    Value.passetCount,
    Value.pisZeroValue,
    Value.pgeqValue,
    Value.pleqValue,
    Value.pgtValue,
    Value.pltValue,
    Value.pemptyValue,
    Value.padaSymbol,
    Value.padaToken,
    Value.psingletonValue,
    Value.plovelaceValue,
    Value.plovelaceOf,
    Value.psetLovelace,
    Value.pwithoutLovelace,

    -- ** Map value

    -- *** Type
    Value.PValue (PValue),

    -- *** Operations
    Value.ptoValue,
    Value.pfromValue,
    Value.pfoldrValue,
    Value.panyValue,
    Value.pallValue,
    Value.pfilterValue,
    Value.ppolicyTokens,

    -- ** Tracing
    Trace.ptraceDebug,
    Trace.ptraceError,

    -- ** Errors
    Error.pfail,
    Error.passert,

    -- ** Debug
    Debug.PDebug (..),
    Debug.pshow,

    -- ** Data

    -- *** Type markers
    S.PData,
    S.PAsData,

    -- *** Primitive operations
    BF.piData,
    BF.plistData,

    -- ** Maybe

    -- *** Type marker
    Maybe.PMaybe (..),

    -- *** Operations
    Maybe.pnothing,
    Maybe.pjust,
    Maybe.pisNothing,
    Maybe.pisJust,
    Maybe.pmaybe,
    Maybe.pfromMaybe,
    Maybe.pmapMaybe,
    Maybe.passertMaybe,

    -- ** Equality
    Eq.PEq (..),
    (Eq.#==),
    (Eq.#/=),

    -- ** Order
    Ord.POrd (..),
    (Ord.#<=),
    (Ord.#<),
    (Ord.#>=),
    (Ord.#>),
    Ord.pmin,
    Ord.pmax,

    -- ** Numeric

    -- *** Additive
    Additive.PAdditiveSemigroup (..),
    Additive.PAdditiveMonoid (..),
    Additive.PAdditiveGroup (..),
    (Additive.#+),
    Additive.psum,
    (Additive.#-),

    -- *** Multiplicative
    Multiplicative.PMultiplicativeSemigroup (..),
    Multiplicative.PMultiplicativeMonoid (..),
    (Multiplicative.#*),
    Multiplicative.pproduct,

    -- * Ledger types
    Credential.PPubKeyHash (..),
    Credential.PScriptHash (..),
    Credential.PCredential (..),
    Credential.ppubKeyCredentialData,
    Credential.pscriptCredentialData,
    Address.PAccountId (..),
    Address.PAddress (..),
    Address.ppubKeyHashAddress,
    Address.pscriptHashAddress,
    Address.ptoPubKeyHash,
    Address.ptoScriptHash,
    Time.PPosixTime (..),
    MaybeData.PMaybeData (..),
    MaybeData.pnothingData,
    MaybeData.pjustData,
    MaybeData.pisNothingData,
    MaybeData.pisJustData,
    MaybeData.pmaybeData,
    MaybeData.pfromMaybeData,
    MaybeData.passertMaybeData,
    MaybeData.pmapMaybeData,
    MaybeData.pmaybeDataToMaybe,
    MaybeData.pmaybeToMaybeData,
    Time.PPosixTimeRange (..),
    Time.pbefore,
    Time.pafter,
    Time.pinterval,
    Time.pfrom,
    Time.pto,
    Time.palways,
    Time.psingletonTimeRange,
    Time.pmember,
    Time.pisEmpty,
    Time.pcontains,
    Time.poverlaps,
    Time.pintersection,
    Time.phull,
    Tx.PTxId (..),
    Tx.PTxOutRef (..),
    Tx.PDatum (..),
    Tx.PDatumHash (..),
    Tx.POutputDatum (..),
    Tx.PTxOut (..),
    Contexts.PGovernanceActionId (..),
    Contexts.PProtocolVersion (..),
    Contexts.PConstitution (..),
    Contexts.PColdCommitteeCredential (..),
    RatioData.PRationalData (..),
    AssocMap.PMapData (..),
    AssocMap.pemptyMap,
    AssocMap.psingletonMap,
    AssocMap.pmapFromList,
    AssocMap.pnullMap,
    AssocMap.plookupMap,
    AssocMap.pfindKeyMap,
    AssocMap.pmemberMap,
    AssocMap.pinsertMap,
    AssocMap.pdeleteMap,
    AssocMap.padjustMap,
    AssocMap.pupdateMap,
    AssocMap.palterMap,
    AssocMap.pmapMap,
    AssocMap.pmapMapWithKey,
    AssocMap.pmapMaybeMap,
    AssocMap.pmapMaybeMapWithKey,
    AssocMap.pkeysMap,
    AssocMap.pelemsMap,
    AssocMap.pfoldrMapWithKey,
    AssocMap.panyMapWithKey,
    AssocMap.pallMapWithKey,
    AssocMap.pfilterMapWithKey,
    Contexts.PCommittee (..),
    Value.PLovelace (..),
    Contexts.PChangedParameters (..),
    Contexts.PGovernanceAction (..),
    Contexts.PProposalProcedure (..),
    Contexts.PAccountBalanceInterval (..),
    Contexts.PAccountBalanceIntervals (..),
    Contexts.PHotCommitteeCredential (..),
    Contexts.PDRepCredential (..),
    Contexts.PDRep (..),
    Contexts.PDelegatee (..),
    Contexts.PTxCert (..),
    Value.PCurrencySymbol (..),
    Value.PTokenName (..),
    Contexts.PVoter (..),
    Contexts.PScriptPurpose (..),
    Contexts.PVote (..),
    Tx.PRedeemer (..),
    Contexts.PTxInInfo (..),
    Contexts.PTxInfo (..),
    Contexts.PTopTxInfoSimplified (..),
    Contexts.PTopTxInfo (..),
    Contexts.PScriptInfo (..),
    Contexts.PScriptContext (..),
    Contexts.pfindInputByOutRef,
    Contexts.pspendsOutput,
    Contexts.pvaluePaidTo,
    Contexts.pvaluePaidToCredential,
    Contexts.pvaluePaidToAddress,
    Contexts.psingleOutputTo,
    Contexts.psingleOutputToCredential,
    Contexts.psingleOutputToAddress,
    Contexts.ptxGuardedBy,
    Contexts.ptxSignedBy,
    Contexts.pisTopLevelTx,
    Contexts.pfindOwnInput,
    Contexts.pgetContinuingOutputs,
    Contexts.pvalueSpent,
    Contexts.pvalueProduced,
    Contexts.pfindContinuingOutputs,
    Contexts.pownCurrencySymbol,
    Contexts.pguardingTopTxInfo,
    Contexts.pfindDatum,
    Contexts.pfindDatumHash,
    Tx.pinlineDatum,
    Tx.ppubKeyHashTxOut,
    Tx.ptxOutPubKey,
    Tx.ptxOutScriptHash,
    Tx.pisPubKeyOut,
    Tx.pisPayToScriptOut,

    -- ** Validator
    Validator.PHandlers (..),
    Validator.pdefaultHandlers,
    Validator.PMintHandler,
    Validator.PSpendHandler,
    Validator.PWithdrawHandler,
    Validator.PCertifyHandler,
    Validator.PVoteHandler,
    Validator.PProposeHandler,
    Validator.PGuardHandler,
    Validator.pminting,
    Validator.pspending,
    Validator.pwithdrawing,
    Validator.pcertifying,
    Validator.pvoting,
    Validator.pproposing,
    Validator.pguarding,
    Validator.pvalidator,

    -- * Optics
    CanData.pencoded,
    CanData.pforgetData,
    Match.pmatching,
    Con.inTerm,
    Con.pover,

    -- * Derivations
    Strategy.Strategy (..),
    Strategy.WhichInstances (..),
    Strategy.deriveFor,
  )
where

import Plutarch.Backend.Term qualified as BackendTerm
import Plutarch.LedgerApi.Address qualified as Address
import Plutarch.LedgerApi.AssocMap qualified as AssocMap
import Plutarch.LedgerApi.Contexts qualified as Contexts
import Plutarch.LedgerApi.Credential qualified as Credential
import Plutarch.LedgerApi.MaybeData qualified as MaybeData
import Plutarch.LedgerApi.Ratio qualified as RatioData
import Plutarch.LedgerApi.Time qualified as Time
import Plutarch.LedgerApi.Tx qualified as Tx
import Plutarch.LedgerApi.Validator qualified as Validator
import Plutarch.LedgerApi.Value qualified as Value
import Plutarch.Prelude.Array qualified as Array
import Plutarch.Prelude.List qualified as List
import Plutarch.Prelude.Maybe qualified as Maybe
import Plutarch.Prelude.Ratio qualified as Ratio
import Plutarch.Primitive.Additive qualified as Additive
import Plutarch.Primitive.BuiltinFun qualified as BF
import Plutarch.Primitive.CanData qualified as CanData
import Plutarch.Primitive.Composite qualified as C
import Plutarch.Primitive.Con qualified as Con
import Plutarch.Primitive.Debug qualified as Debug
import Plutarch.Primitive.DerivedFun qualified as DF
import Plutarch.Primitive.Eq qualified as Eq
import Plutarch.Primitive.Error qualified as Error
import Plutarch.Primitive.Function qualified as Function
import Plutarch.Primitive.Liftable qualified as Lift
import Plutarch.Primitive.Match qualified as Match
import Plutarch.Primitive.Multiplicative qualified as Multiplicative
import Plutarch.Primitive.Ord qualified as Ord
import Plutarch.Primitive.Representation qualified as Representation
import Plutarch.Primitive.Singular qualified as S
import Plutarch.Primitive.Term qualified as PrimTerm
import Plutarch.Primitive.Trace qualified as Trace
import Plutarch.Primitive.Validate qualified as Validate
import Plutarch.TH.Strategy qualified as Strategy
