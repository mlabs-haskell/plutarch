{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Defines a validator from one handler per script purpose.
--
-- Start from 'pdefaultHandlers', which handles no purpose, set a handler for
-- each purpose the script supports, and turn the result into a script with
-- 'pvalidator'.
--
-- > pvalidator
-- >   pdefaultHandlers
-- >     { pspend = pspending $ \datum redeemer ownRef ctx -> ...
-- >     }
--
-- 'pvalidator' validates the redeemer, and the datum if there is one, before
-- calling the handler. The script context comes from the ledger, so it is not
-- validated.
--
-- @since 2.0.0
module Plutarch.LedgerApi.Validator
  ( -- * Handlers
    PHandlers (..),
    pdefaultHandlers,
    PMintHandler,
    PSpendHandler,
    PWithdrawHandler,
    PCertifyHandler,
    PVoteHandler,
    PProposeHandler,
    PGuardHandler,
    pminting,
    pspending,
    pwithdrawing,
    pcertifying,
    pvoting,
    pproposing,
    pguarding,

    -- * Validator
    pvalidator,
  )
where

import Data.Kind (Type)
import Optics.Core (re, (%), (^.))
import Plutarch.Backend.Term (Term)
import Plutarch.LedgerApi.Address (PAccountId)
import Plutarch.LedgerApi.Contexts
  ( PProposalProcedure,
    PScriptContext,
    PScriptInfo
      ( PCertifyingScript,
        PGuardingScript,
        PMintingScript,
        PProposingScript,
        PSpendingScript,
        PVotingScript,
        PWithdrawingScript
      ),
    PTopTxInfo,
    PTxCert,
    PVoter,
  )
import Plutarch.LedgerApi.MaybeData (PMaybeData (PJustData, PNothingData))
import Plutarch.LedgerApi.Tx (PDatum (PDatum), PRedeemer (PRedeemer), PTxOutRef)
import Plutarch.LedgerApi.Value (PCurrencySymbol)
import Plutarch.Primitive.CanData (PCanData (pfromData), pencoded)
import Plutarch.Primitive.Con (inTerm)
import Plutarch.Primitive.DerivedFun (pif, punit)
import Plutarch.Primitive.Error (pfail)
import Plutarch.Primitive.Function (plam1)
import Plutarch.Primitive.Liftable (pconstant)
import Plutarch.Primitive.Match (pmatch)
import Plutarch.Primitive.Representation (PlutarchType, (#))
import Plutarch.Primitive.Singular (PAsData, PBool, PData, PInteger, PUnit, (:~>))
import Plutarch.Primitive.Term (punsafeCoerce)
import Plutarch.Primitive.Validate (PValidateData (pwithValidated), pvalidateData)

-- Handlers

-- | A handler for minting, given the redeemer, the currency symbol being minted
-- and the script context. Build one with 'pminting'.
--
-- @since 2.0.0
newtype PMintHandler
  = PMintHandler
      ( Term PData ->
        Term (PAsData PCurrencySymbol) ->
        Term PScriptContext ->
        Term PBool
      )

-- | A handler for spending, given the datum, the redeemer, the reference of the
-- output being spent and the script context. Build one with 'pspending'.
--
-- @since 2.0.0
newtype PSpendHandler
  = PSpendHandler
      ( Term (PMaybeData PDatum) ->
        Term PData ->
        Term (PAsData PTxOutRef) ->
        Term PScriptContext ->
        Term PBool
      )

-- | A handler for withdrawing, given the redeemer, the account being withdrawn
-- from and the script context. Build one with 'pwithdrawing'.
--
-- @since 2.0.0
newtype PWithdrawHandler
  = PWithdrawHandler
      ( Term PData ->
        Term (PAsData PAccountId) ->
        Term PScriptContext ->
        Term PBool
      )

-- | A handler for certifying, given the redeemer, the index of the certificate
-- in the transaction's certificates, the certificate and the script context.
-- Build one with 'pcertifying'.
--
-- @since 2.0.0
newtype PCertifyHandler
  = PCertifyHandler
      ( Term PData ->
        Term (PAsData PInteger) ->
        Term (PAsData PTxCert) ->
        Term PScriptContext ->
        Term PBool
      )

-- | A handler for voting, given the redeemer, the voter and the script context.
-- Build one with 'pvoting'.
--
-- @since 2.0.0
newtype PVoteHandler
  = PVoteHandler
      ( Term PData ->
        Term (PAsData PVoter) ->
        Term PScriptContext ->
        Term PBool
      )

-- | A handler for proposing, given the redeemer, the index of the proposal
-- procedure in the transaction's proposal procedures, the proposal procedure
-- and the script context. Build one with 'pproposing'.
--
-- @since 2.0.0
newtype PProposeHandler
  = PProposeHandler
      ( Term PData ->
        Term (PAsData PInteger) ->
        Term (PAsData PProposalProcedure) ->
        Term PScriptContext ->
        Term PBool
      )

-- | A handler for guarding, given the redeemer, the index of the guard, the
-- top-level transaction's information if the guard is executed at the top
-- level, and the script context. Build one with 'pguarding'.
--
-- @since 2.0.0
newtype PGuardHandler
  = PGuardHandler
      ( Term PData ->
        Term (PAsData PInteger) ->
        Term (PAsData (PMaybeData PTopTxInfo)) ->
        Term PScriptContext ->
        Term PBool
      )

-- | The handlers of a validator, one for each script purpose. A purpose without
-- a handler is handled by 'pelse', given the script context.
--
-- @since 2.0.0
data PHandlers = PHandlers
  { pmint :: Maybe PMintHandler,
    pspend :: Maybe PSpendHandler,
    pwithdraw :: Maybe PWithdrawHandler,
    pcertify :: Maybe PCertifyHandler,
    pvote :: Maybe PVoteHandler,
    ppropose :: Maybe PProposeHandler,
    pguard :: Maybe PGuardHandler,
    pelse :: Term PScriptContext -> Term PBool
  }

-- | Handles no script purpose, and fails in 'pelse'.
--
-- @since 2.0.0
pdefaultHandlers :: PHandlers
pdefaultHandlers =
  PHandlers
    { pmint = Nothing,
      pspend = Nothing,
      pwithdraw = Nothing,
      pcertify = Nothing,
      pvote = Nothing,
      ppropose = Nothing,
      pguard = Nothing,
      pelse = \_ -> pfail $ pconstant "script purpose not handled"
    }

-- | Builds a minting handler. The redeemer is validated as an @r@ before the
-- function runs.
--
-- @since 2.0.0
pminting ::
  forall (r :: Type).
  (PValidateData r) =>
  (Term r -> Term (PAsData PCurrencySymbol) -> Term PScriptContext -> Term PBool) ->
  Maybe PMintHandler
pminting f = Just . PMintHandler $ \raw symbol ctx -> withRedeemer raw $ \r -> f r symbol ctx

-- | Builds a spending handler. The datum, if there is one, is validated as a
-- @d@, and the redeemer as an @r@, before the function runs.
--
-- @since 2.0.0
pspending ::
  forall (d :: Type) (r :: Type).
  (PValidateData d, PValidateData r) =>
  ( Term (PMaybeData d) ->
    Term r ->
    Term (PAsData PTxOutRef) ->
    Term PScriptContext ->
    Term PBool
  ) ->
  Maybe PSpendHandler
pspending f = Just . PSpendHandler $ \datum raw ref ctx ->
  withDatum datum $ \d -> withRedeemer raw $ \r -> f d r ref ctx

-- | Builds a withdrawing handler. The redeemer is validated as an @r@ before
-- the function runs.
--
-- @since 2.0.0
pwithdrawing ::
  forall (r :: Type).
  (PValidateData r) =>
  (Term r -> Term (PAsData PAccountId) -> Term PScriptContext -> Term PBool) ->
  Maybe PWithdrawHandler
pwithdrawing f = Just . PWithdrawHandler $ \raw account ctx -> withRedeemer raw $ \r -> f r account ctx

-- | Builds a certifying handler. The redeemer is validated as an @r@ before
-- the function runs.
--
-- @since 2.0.0
pcertifying ::
  forall (r :: Type).
  (PValidateData r) =>
  ( Term r ->
    Term (PAsData PInteger) ->
    Term (PAsData PTxCert) ->
    Term PScriptContext ->
    Term PBool
  ) ->
  Maybe PCertifyHandler
pcertifying f = Just . PCertifyHandler $ \raw ix cert ctx -> withRedeemer raw $ \r -> f r ix cert ctx

-- | Builds a voting handler. The redeemer is validated as an @r@ before the
-- function runs.
--
-- @since 2.0.0
pvoting ::
  forall (r :: Type).
  (PValidateData r) =>
  (Term r -> Term (PAsData PVoter) -> Term PScriptContext -> Term PBool) ->
  Maybe PVoteHandler
pvoting f = Just . PVoteHandler $ \raw voter ctx -> withRedeemer raw $ \r -> f r voter ctx

-- | Builds a proposing handler. The redeemer is validated as an @r@ before
-- the function runs.
--
-- @since 2.0.0
pproposing ::
  forall (r :: Type).
  (PValidateData r) =>
  ( Term r ->
    Term (PAsData PInteger) ->
    Term (PAsData PProposalProcedure) ->
    Term PScriptContext ->
    Term PBool
  ) ->
  Maybe PProposeHandler
pproposing f = Just . PProposeHandler $ \raw ix proposal ctx -> withRedeemer raw $ \r -> f r ix proposal ctx

-- | Builds a guarding handler. The redeemer is validated as an @r@ before the
-- function runs.
--
-- @since 2.0.0
pguarding ::
  forall (r :: Type).
  (PValidateData r) =>
  ( Term r ->
    Term (PAsData PInteger) ->
    Term (PAsData (PMaybeData PTopTxInfo)) ->
    Term PScriptContext ->
    Term PBool
  ) ->
  Maybe PGuardHandler
pguarding f = Just . PGuardHandler $ \raw ix top ctx -> withRedeemer raw $ \r -> f r ix top ctx

-- Validator

-- | Builds a validator that calls the handler for the script's purpose. It
-- validates the redeemer, and the datum if there is one, before calling the
-- handler. A purpose without a handler is handled by 'pelse'. It returns unit
-- if the handler returns true, and fails if it returns false.
--
-- @since 2.0.0
pvalidator :: PHandlers -> Term (PData :~> PUnit)
pvalidator handlers = plam1 $ \rawCtx ->
  -- The context comes from the ledger, so it isn't validated.
  let ctx = pfromData (punsafeCoerce rawCtx :: Term (PAsData PScriptContext))
   in pif (dispatch handlers ctx) punit (pfail $ pconstant "validator returned false")

-- Helpers

-- Calls the handler for the script's purpose.
dispatch :: PHandlers -> Term PScriptContext -> Term PBool
dispatch handlers ctx =
  pmatch (ctx ^. inTerm #predeemer % re pencoded) $ \(PRedeemer redeemer) ->
    pmatch (ctx ^. inTerm #pscriptInfo % re pencoded) $ \case
      PMintingScript symbol -> case pmint handlers of
        Just (PMintHandler f) -> f redeemer symbol ctx
        Nothing -> unhandled
      PSpendingScript ref datum -> case pspend handlers of
        Just (PSpendHandler f) -> f (pfromData datum) redeemer ref ctx
        Nothing -> unhandled
      PWithdrawingScript account -> case pwithdraw handlers of
        Just (PWithdrawHandler f) -> f redeemer account ctx
        Nothing -> unhandled
      PCertifyingScript ix cert -> case pcertify handlers of
        Just (PCertifyHandler f) -> f redeemer ix cert ctx
        Nothing -> unhandled
      PVotingScript voter -> case pvote handlers of
        Just (PVoteHandler f) -> f redeemer voter ctx
        Nothing -> unhandled
      PProposingScript ix proposal -> case ppropose handlers of
        Just (PProposeHandler f) -> f redeemer ix proposal ctx
        Nothing -> unhandled
      PGuardingScript ix top -> case pguard handlers of
        Just (PGuardHandler f) -> f redeemer ix top ctx
        Nothing -> unhandled
  where
    unhandled :: Term PBool
    unhandled = pelse handlers ctx

-- Validates the redeemer as an @r@ and passes it on decoded. It is bound once,
-- so it is validated once, before the continuation runs.
withRedeemer ::
  forall (r :: Type) (b :: Type).
  (PValidateData r, PlutarchType b) =>
  Term PData ->
  (Term r -> Term b) ->
  Term b
withRedeemer raw k = plam1 k # pfromData (pvalidateData @r raw)

-- Validates the datum, if there is one, as a @d@. It is bound once, so it is
-- validated once, before the continuation runs.
withDatum ::
  forall (d :: Type) (b :: Type).
  (PValidateData d, PlutarchType b) =>
  Term (PMaybeData PDatum) ->
  (Term (PMaybeData d) -> Term b) ->
  Term b
withDatum datum k = plam1 (\md -> plam1 k # validate md) # datum
  where
    -- A validated datum has the same encoding, so the result is the input.
    validate :: Term (PMaybeData PDatum) -> Term (PMaybeData d)
    validate md = pmatch md $ \case
      PNothingData -> punsafeCoerce md
      PJustData d -> pmatch (pfromData d) $ \(PDatum raw) -> pwithValidated @d raw (punsafeCoerce md)
