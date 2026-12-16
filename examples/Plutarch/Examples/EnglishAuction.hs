{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}
-- TODO: `deriveFor` with `DataPlutus` emits an empty `() =>` instance context
-- here, which triggers -Wredundant-constraints.
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

-- | A simple English auction as a single Plutus V4 spending validator.
--
-- Each auction is one UTxO at the script address. It holds the lot (any
-- tokens, plus some lovelace to meet the minimum UTxO requirement) and, once
-- someone has bid, the highest bid in lovelace. Its inline datum records the
-- seller, the minimum bid, the deadline and the current highest bid.
--
-- * 'PMakeBid' is allowed strictly before the deadline. The bid must be at
--   least the minimum bid and greater than the current highest bid. The
--   auction must continue in exactly one output at the script address, with
--   the datum updated to the new bid and its value increased by the difference
--   between the new and the previous bid. The previous bidder, if any, must be
--   refunded their bid.
--
-- * 'PClose' is allowed strictly after the deadline. If there was a bid, the
--   seller must receive at least the winning bid and the winner must receive
--   the lot. Otherwise the seller must receive the lot back.
module Plutarch.Examples.EnglishAuction
  ( -- * Types
    PBid (..),
    PAuctionDatum (..),
    PAuctionRedeemer (..),

    -- * Errors
    AuctionError (..),
    auctionErrorMessage,

    -- * Validator
    pauctionValidator,
  )
where

import Data.Text (Text)
import Optics.Core (re, (%), (&), (.~), (^.))
import Optics.TH (makeFieldLabelsNoPrefix)
import Plutarch.Prelude
import Plutarch.Unsafe (punsafeCoerce)

-- Types

-- | A bid: the bidder's address, where a refund or the lot is paid, and how
-- much lovelace it's for.
data PBid = PBid
  { pbidder :: Term (PAsData PAddress),
    pamount :: Term (PAsData PInteger)
  }

deriveFor ''PBid DataList AllInstances

makeFieldLabelsNoPrefix ''PBid

-- | The state of an auction, kept as the inline datum of the auction UTxO.
data PAuctionDatum = PAuctionDatum
  { -- | Where the winning bid, or the unsold lot, is paid.
    pseller :: Term (PAsData PAddress),
    -- | In lovelace.
    pminBid :: Term (PAsData PInteger),
    -- | Bids are accepted strictly before this time, closing strictly after it.
    pdeadline :: Term (PAsData PPosixTime),
    phighestBid :: Term (PAsData (PMaybeData PBid))
  }

deriveFor ''PAuctionDatum DataList AllInstances

makeFieldLabelsNoPrefix ''PAuctionDatum

-- | The redeemer.
data PAuctionRedeemer
  = PMakeBid (Term (PAsData PBid))
  | PClose

deriveFor ''PAuctionRedeemer DataPlutus AllInstances

-- Errors

-- | Why the validator rejects a transaction. Before failing, the validator
-- traces the error's 'auctionErrorMessage'.
data AuctionError
  = NotSpendingScript
  | NoDatum
  | OwnInputNotFound
  | NotSingleScriptInput
  | BidAfterDeadline
  | BidBelowMinimum
  | BidNotAboveHighest
  | PreviousBidderNotRefunded
  | NotSingleContinuingOutput
  | ContinuingOutputWithoutDatum
  | WrongContinuingDatum
  | WrongContinuingValue
  | CloseNotAfterDeadline
  | LotNotReturnedToSeller
  | SellerNotPaid
  | LotNotPaidToWinner
  | Unreachable
  deriving stock (Eq, Show, Enum, Bounded)

-- | Returns the message traced for an error.
auctionErrorMessage :: AuctionError -> Text
auctionErrorMessage = \case
  NotSpendingScript -> "not a spending script"
  NoDatum -> "no datum"
  OwnInputNotFound -> "own input not found"
  NotSingleScriptInput -> "must spend exactly one script input"
  BidAfterDeadline -> "bid after deadline"
  BidBelowMinimum -> "bid below minimum"
  BidNotAboveHighest -> "bid not above highest bid"
  PreviousBidderNotRefunded -> "previous bidder not refunded"
  NotSingleContinuingOutput -> "expected exactly one continuing output"
  ContinuingOutputWithoutDatum -> "continuing output has no inline datum"
  WrongContinuingDatum -> "wrong continuing datum"
  WrongContinuingValue -> "wrong continuing value"
  CloseNotAfterDeadline -> "close not after deadline"
  LotNotReturnedToSeller -> "lot not returned to seller"
  SellerNotPaid -> "seller not paid"
  LotNotPaidToWinner -> "lot not paid to winner"
  Unreachable -> "unreachable: auction checks returned false"

-- Returns the traced message of an error as a term.
pmessage :: AuctionError -> Term PString
pmessage = pconstant . auctionErrorMessage

-- Validator

-- | The auction validator: returns unit if 'pauctionCheck' holds, and fails
-- otherwise.
--
-- The context is decoded without validation, as it comes from the ledger.
pauctionValidator :: Term (PData :~> PUnit)
pauctionValidator = plam1 $ \ctx ->
  pif
    (pauctionCheck $ pfromData $ punsafeCoerce ctx)
    punit
    (pfail $ pmessage Unreachable)

pauctionCheck :: Term PScriptContext -> Term PBool
pauctionCheck ctx =
  let txInfo = ctx ^. inTerm #ptxInfo % re pencoded
      inputs = txInfo ^. inTerm #pinputs % re pencoded
      outputs = txInfo ^. inTerm #poutputs % re pencoded
      range = txInfo ^. inTerm #pvalidRange % re pencoded
      ownCredential = pscriptCredentialData $ ctx ^. inTerm #pscriptHash
      action = pmatch (ctx ^. inTerm #predeemer % re pencoded) $ \(PRedeemer r) ->
        pfromData $ pvalidateData @PAuctionRedeemer r
   in pmatch (ctx ^. inTerm #pscriptInfo % re pencoded) $ \case
        PSpendingScript outRef mDatum ->
          pmatch (pfromData $ passertMaybeData (pmessage NoDatum) $ pfromData mDatum) $ \(PDatum rawDatum) ->
            let ownInputInfo =
                  passertMaybe (pmessage OwnInputNotFound) $ pfindInputByOutRef outRef inputs
                ownInput = ownInputInfo ^. inTerm #presolved % re pencoded
                datum = pfromData $ pvalidateData @PAuctionDatum rawDatum
             in pands
                  [ passert (pmessage NotSingleScriptInput) $
                      pcountInputsAt ownCredential inputs #== pconstant 1,
                    pmatch action $ \case
                      PMakeBid bid -> pcheckBid ownCredential outputs range ownInput datum bid
                      PClose -> pcheckClose outputs range ownInput datum
                  ]
        _ -> pfail $ pmessage NotSpendingScript

pcheckBid ::
  Term (PAsData PCredential) ->
  Term (PBList (PAsData PTxOut)) ->
  Term PPosixTimeRange ->
  Term PTxOut ->
  Term PAuctionDatum ->
  Term (PAsData PBid) ->
  Term PBool
pcheckBid ownCredential outputs range ownInput datum bid =
  let amount = pfromData bid ^. inTerm #pamount % re pencoded
      deadline = datum ^. inTerm #pdeadline % re pencoded
      minBid = datum ^. inTerm #pminBid % re pencoded
      inValue = poutputValue ownInput
      continuing =
        passertMaybe (pmessage NotSingleContinuingOutput) $
          psingleOutputToCredential ownCredential outputs
      newDatum = datum & inTerm #phighestBid .~ ptoData (pcon $ PJustData bid)
      continuingDatum =
        passertMaybe (pmessage ContinuingOutputWithoutDatum) $ pinlineDatum continuing
      expectedDatum = pcon $ PDatum $ pforgetData $ ptoData newDatum
      -- The continuing output must hold everything the auction held, with
      -- its lovelace changed by the difference between the bids.
      expectedValue previous = psetLovelace ((plovelaceOf inValue #- previous) #+ amount) inValue
      continuesWith previous =
        pands
          [ passert (pmessage WrongContinuingDatum) $ continuingDatum #== expectedDatum,
            passert (pmessage WrongContinuingValue) $
              pvalueContains # poutputValue continuing # expectedValue previous
          ]
   in pands
        [ passert (pmessage BidAfterDeadline) $ pafter deadline range,
          passert (pmessage BidBelowMinimum) $ minBid #<= amount,
          pmatch (datum ^. inTerm #phighestBid % re pencoded) $ \case
            PNothingData -> continuesWith $ pconstant 0
            PJustData previousBid ->
              let previous = pfromData previousBid
                  previousAmount = previous ^. inTerm #pamount % re pencoded
                  previousBidder = previous ^. inTerm #pbidder
                  refund = plovelaceOf $ pvaluePaidToAddress previousBidder outputs
               in pands
                    [ passert (pmessage BidNotAboveHighest) $ previousAmount #< amount,
                      passert (pmessage PreviousBidderNotRefunded) $ previousAmount #<= refund,
                      continuesWith previousAmount
                    ]
        ]

pcheckClose ::
  Term (PBList (PAsData PTxOut)) ->
  Term PPosixTimeRange ->
  Term PTxOut ->
  Term PAuctionDatum ->
  Term PBool
pcheckClose outputs range ownInput datum =
  let deadline = datum ^. inTerm #pdeadline % re pencoded
      seller = datum ^. inTerm #pseller
      lot = pwithoutLovelace $ poutputValue ownInput
   in pands
        [ passert (pmessage CloseNotAfterDeadline) $ pbefore deadline range,
          pmatch (datum ^. inTerm #phighestBid % re pencoded) $ \case
            PNothingData ->
              passert (pmessage LotNotReturnedToSeller) $
                pvalueContains # pvaluePaidToAddress seller outputs # lot
            PJustData winningBid ->
              let winning = pfromData winningBid
                  amount = winning ^. inTerm #pamount % re pencoded
                  winner = winning ^. inTerm #pbidder
                  paidToSeller = plovelaceOf $ pvaluePaidToAddress seller outputs
               in pands
                    [ passert (pmessage SellerNotPaid) $ amount #<= paidToSeller,
                      passert (pmessage LotNotPaidToWinner) $
                        pvalueContains # pvaluePaidToAddress winner outputs # lot
                    ]
        ]

-- Helpers

-- Returns the payment credential of an output's address.
poutputCredential :: Term PTxOut -> Term (PAsData PCredential)
poutputCredential o = o ^. inTerm #ptxOutAddress % re pencoded % inTerm #paddressCredential

-- Returns the value held by an output.
poutputValue :: Term PTxOut -> Term PBValue
poutputValue o = o ^. inTerm #ptxOutValue % re pencoded

-- Counts the inputs that spend outputs locked by the given credential.
pcountInputsAt :: Term (PAsData PCredential) -> Term (PBList (PAsData PTxInInfo)) -> Term PNatural
pcountInputsAt cred = pcount $ plam1 $ \i ->
  poutputCredential (pfromData i ^. inTerm #presolved % re pencoded) #== cred
