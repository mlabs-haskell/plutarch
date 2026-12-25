{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Plutarch.Examples.EnglishAuction
  ( AuctionError (..),
    auctionErrorMessage,
    pauctionValidator,
  )
import Plutarch.Helpers.Compile (termToUPLC)
import Plutarch.Helpers.Evaluate (evalUPLC, maxBudget)
import Plutarch.Prelude
import PlutusCore.Data qualified as PLC
import PlutusLedgerApi.V4 qualified as V4
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

main :: IO ()
main =
  defaultMain $
    testGroup
      "English auction"
      [ testGroup
          "Bid"
          [ accepts "first bid" $
              bidCtx noBid (bidder1, 10_000_000) bidWindow [] (bid bidder1 10_000_000),
            rejects "below the minimum bid" BidBelowMinimum $
              bidCtx noBid (bidder1, 5_000_000) bidWindow [] (bid bidder1 5_000_000),
            rejects "at the deadline" BidAfterDeadline $
              bidCtx noBid (bidder1, 10_000_000) (V4.POSIXTimeRange (Just 1_000) (Just 1_100)) [] (bid bidder1 10_000_000),
            rejects "with an unbounded upper end" BidAfterDeadline $
              bidCtx noBid (bidder1, 10_000_000) (V4.POSIXTimeRange (Just 0) Nothing) [] (bid bidder1 10_000_000),
            accepts "outbid with refund" $
              bidCtx firstBid (bidder2, 15_000_000) bidWindow [payTo bidder1 (ada 10_000_000)] (bid bidder2 15_000_000),
            rejects "outbid without refund" PreviousBidderNotRefunded $
              bidCtx firstBid (bidder2, 15_000_000) bidWindow [] (bid bidder2 15_000_000),
            rejects "refund under another staking credential" PreviousBidderNotRefunded $
              bidCtx
                firstBid
                (bidder2, 15_000_000)
                bidWindow
                [payToAddress (withAttackerStake bidder1) (ada 10_000_000)]
                (bid bidder2 15_000_000),
            rejects "not above the highest bid" BidNotAboveHighest $
              bidCtx firstBid (bidder2, 10_000_000) bidWindow [payTo bidder1 (ada 10_000_000)] (bid bidder2 10_000_000),
            rejects "continuing datum not updated" WrongContinuingDatum $
              withOutputs
                [scriptOutput (datum noBid) (ada 12_000_000 <> lot)]
                (bidCtx noBid (bidder1, 10_000_000) bidWindow [] (bid bidder1 10_000_000)),
            rejects "continuing output drops the lot" WrongContinuingValue $
              withOutputs
                [scriptOutput (datum (Just (bidder1, 10_000_000))) (ada 12_000_000)]
                (bidCtx noBid (bidder1, 10_000_000) bidWindow [] (bid bidder1 10_000_000)),
            rejects "no continuing output" NotSingleContinuingOutput $
              withOutputs [] (bidCtx noBid (bidder1, 10_000_000) bidWindow [] (bid bidder1 10_000_000)),
            rejects "continuing output without datum" ContinuingOutputWithoutDatum $
              withOutputs
                [V4.TxOut (V4.scriptHashAddress scriptHash) (ada 12_000_000 <> lot) V4.NoOutputDatum Nothing]
                (bidCtx noBid (bidder1, 10_000_000) bidWindow [] (bid bidder1 10_000_000))
          ],
        testGroup
          "Close"
          [ accepts "with a winner" $
              closeCtx firstBid closeWindow [payTo seller (ada 10_000_000), payTo bidder1 (ada 2_000_000 <> lot)],
            rejects "before the deadline" CloseNotAfterDeadline $
              closeCtx firstBid (V4.POSIXTimeRange (Just 500) Nothing) [payTo seller (ada 10_000_000), payTo bidder1 (ada 2_000_000 <> lot)],
            rejects "at the deadline" CloseNotAfterDeadline $
              closeCtx firstBid (V4.POSIXTimeRange (Just 1_000) Nothing) [payTo seller (ada 10_000_000), payTo bidder1 (ada 2_000_000 <> lot)],
            rejects "winner doesn't get the lot" LotNotPaidToWinner $
              closeCtx firstBid closeWindow [payTo seller (ada 10_000_000 <> lot), payTo bidder1 (ada 2_000_000)],
            rejects "seller underpaid" SellerNotPaid $
              closeCtx firstBid closeWindow [payTo seller (ada 9_000_000), payTo bidder1 (ada 2_000_000 <> lot)],
            rejects "seller paid under another staking credential" SellerNotPaid $
              closeCtx
                firstBid
                closeWindow
                [payToAddress (withAttackerStake seller) (ada 10_000_000), payTo bidder1 (ada 2_000_000 <> lot)],
            accepts "without bids" $
              closeCtx noBid closeWindow [payTo seller (ada 2_000_000 <> lot)],
            rejects "lot not returned to seller" LotNotReturnedToSeller $
              closeCtx noBid closeWindow [payTo seller (ada 2_000_000)],
            rejects "two auctions in one transaction" NotSingleScriptInput $
              withExtraInput
                (auctionInput otherAuctionRef noBid (ada 2_000_000 <> lot))
                (closeCtx noBid closeWindow [payTo seller (ada 2_000_000 <> lot)])
          ],
        testGroup
          "Context"
          [ rejects "minting purpose" NotSpendingScript $
              withScriptInfo (V4.MintingScript (V4.CurrencySymbol (V4.toBuiltin (hash 28 'h')))) validClose,
            rejects "spent output has no datum" NoDatum $
              withScriptInfo (V4.SpendingScript auctionRef Nothing) validClose,
            rejects "spent output not among inputs" OwnInputNotFound $
              withScriptInfo (V4.SpendingScript otherAuctionRef (Just (asDatum (datum noBid)))) validClose
          ]
      ]

-- Running the validator

-- The validator accepts the context without tracing anything.
accepts :: String -> V4.ScriptContext -> TestTree
accepts name ctx = testCase name $ run ctx >>= (@?= (True, []))

-- The validator rejects the context, tracing exactly the given error.
rejects :: String -> AuctionError -> V4.ScriptContext -> TestTree
rejects name err ctx = testCase name $ run ctx >>= (@?= (False, [auctionErrorMessage err]))

-- Runs the validator as it would be deployed, but with error traces kept.
-- Returns whether it accepted the context, and the traced messages.
-- Compilation errors fail the test rather than counting as a rejection.
run :: V4.ScriptContext -> IO (Bool, [Text])
run ctx = case termToUPLC env (pauctionValidator # pconstant (V4.toData ctx)) of
  Left err -> assertFailure ("compilation failed: " <> show err)
  Right script -> case evalUPLC maxBudget script of
    (res, _, logs) -> pure (either (const False) (const True) res, logs)
  where
    env = TermEnv ErrorTracing InternalExternal SafeInlining

-- Scenarios

type Highest = Maybe (ByteString, Integer)

noBid :: Highest
noBid = Nothing

firstBid :: Highest
firstBid = Just (bidder1, 10_000_000)

-- Strictly before the deadline at 1000.
bidWindow :: V4.POSIXTimeRange
bidWindow = V4.POSIXTimeRange (Just 0) (Just 900)

-- Strictly after the deadline at 1000.
closeWindow :: V4.POSIXTimeRange
closeWindow = V4.POSIXTimeRange (Just 1_001) Nothing

-- A bid on an auction in state `highest`. The continuing output holds the
-- lot, the minimum-UTxO lovelace and the new bid.
bidCtx :: Highest -> (ByteString, Integer) -> V4.POSIXTimeRange -> [V4.TxOut] -> PLC.Data -> V4.ScriptContext
bidCtx highest (who, amount) range extraOutputs redeemer =
  let continuing = scriptOutput (datum (Just (who, amount))) (ada (2_000_000 + amount) <> lot)
   in spending highest range [walletInput who] (continuing : extraOutputs) redeemer

closeCtx :: Highest -> V4.POSIXTimeRange -> [V4.TxOut] -> V4.ScriptContext
closeCtx highest range outputs = spending highest range [] outputs close

-- Spending the auction UTxO in state `highest`.
spending :: Highest -> V4.POSIXTimeRange -> [V4.TxInInfo] -> [V4.TxOut] -> PLC.Data -> V4.ScriptContext
spending highest range otherInputs outputs redeemer =
  V4.ScriptContext
    { V4.scriptContextTxInfo = txInfo (auctionInput auctionRef highest (auctionValue highest) : otherInputs) outputs range,
      V4.scriptContextRedeemer = V4.Redeemer (V4.dataToBuiltinData redeemer),
      V4.scriptContextScriptInfo = V4.SpendingScript auctionRef (Just (asDatum (datum highest))),
      V4.scriptContextScriptHash = scriptHash
    }

-- What the auction UTxO holds: the lot, the minimum-UTxO lovelace and the bid.
auctionValue :: Highest -> V4.Value
auctionValue highest = ada (2_000_000 + maybe 0 snd highest) <> lot

withOutputs :: [V4.TxOut] -> V4.ScriptContext -> V4.ScriptContext
withOutputs outputs ctx =
  ctx {V4.scriptContextTxInfo = (V4.scriptContextTxInfo ctx) {V4.txInfoOutputs = outputs}}

withScriptInfo :: V4.ScriptInfo -> V4.ScriptContext -> V4.ScriptContext
withScriptInfo info ctx = ctx {V4.scriptContextScriptInfo = info}

-- A close that would be accepted, to vary the script info of.
validClose :: V4.ScriptContext
validClose = closeCtx noBid closeWindow [payTo seller (ada 2_000_000 <> lot)]

withExtraInput :: V4.TxInInfo -> V4.ScriptContext -> V4.ScriptContext
withExtraInput input ctx =
  let info = V4.scriptContextTxInfo ctx
   in ctx {V4.scriptContextTxInfo = info {V4.txInfoInputs = V4.txInfoInputs info <> [input]}}

-- Datum and redeemer encodings

datum :: Highest -> PLC.Data
datum highest =
  PLC.List
    [ V4.toData (addressOf seller),
      PLC.I 10_000_000,
      PLC.I 1_000,
      maybe (PLC.Constr 1 []) (\(who, amount) -> PLC.Constr 0 [bidData who amount]) highest
    ]

bid :: ByteString -> Integer -> PLC.Data
bid who amount = PLC.Constr 0 [bidData who amount]

close :: PLC.Data
close = PLC.Constr 1 []

bidData :: ByteString -> Integer -> PLC.Data
bidData who amount = PLC.List [V4.toData (addressOf who), PLC.I amount]

asDatum :: PLC.Data -> V4.Datum
asDatum = V4.Datum . V4.dataToBuiltinData

-- Transaction pieces

txInfo :: [V4.TxInInfo] -> [V4.TxOut] -> V4.POSIXTimeRange -> V4.TxInfo
txInfo inputs outputs range =
  V4.TxInfo
    { V4.txInfoId = V4.TxId (V4.toBuiltin (hash 32 't')),
      V4.txInfoSubTxIx = Nothing,
      V4.txInfoInputs = inputs,
      V4.txInfoReferenceInputs = [],
      V4.txInfoOutputs = outputs,
      V4.txInfoMint = V4.emptyMintValue,
      V4.txInfoTxCerts = [],
      V4.txInfoWithdrawals = V4.unsafeFromList [],
      V4.txInfoDirectDeposits = V4.unsafeFromList [],
      V4.txInfoAccountBalanceIntervals = V4.AccountBalanceIntervals (V4.unsafeFromList []),
      V4.txInfoValidRange = range,
      V4.txInfoGuards = [],
      V4.txInfoRequiredTopLevelGuards = V4.unsafeFromList [],
      V4.txInfoRedeemers = V4.unsafeFromList [],
      V4.txInfoData = V4.unsafeFromList [],
      V4.txInfoVotes = V4.unsafeFromList [],
      V4.txInfoProposalProcedures = [],
      V4.txInfoCurrentTreasuryAmount = Nothing,
      V4.txInfoTreasuryDonation = V4.Lovelace 0
    }

auctionInput :: V4.TxOutRef -> Highest -> V4.Value -> V4.TxInInfo
auctionInput ref highest value = V4.TxInInfo ref (scriptOutput (datum highest) value)

walletInput :: ByteString -> V4.TxInInfo
walletInput who = V4.TxInInfo (V4.TxOutRef (V4.TxId (V4.toBuiltin (hash 32 'w'))) 0) (payTo who (ada 50_000_000))

scriptOutput :: PLC.Data -> V4.Value -> V4.TxOut
scriptOutput d value = V4.TxOut (V4.scriptHashAddress scriptHash) value (V4.OutputDatum (asDatum d)) Nothing

payTo :: ByteString -> V4.Value -> V4.TxOut
payTo who = payToAddress (addressOf who)

payToAddress :: V4.Address -> V4.Value -> V4.TxOut
payToAddress addr value = V4.TxOut addr value V4.NoOutputDatum Nothing

-- The address of a public key, without a staking part.
addressOf :: ByteString -> V4.Address
addressOf who = V4.pubKeyHashAddress (V4.PubKeyHash (V4.toBuiltin who))

-- The same payment key, but with the attacker's staking credential.
withAttackerStake :: ByteString -> V4.Address
withAttackerStake who =
  (addressOf who)
    { V4.addressStakingAccountId =
        Just (V4.AccountId (V4.PubKeyCredential (V4.PubKeyHash (V4.toBuiltin attacker))))
    }

-- Lovelace must come first for the value to be canonical, so `ada x <> lot`.
ada :: Integer -> V4.Value
ada = V4.lovelaceValue . V4.Lovelace

lot :: V4.Value
lot = V4.singleton (V4.CurrencySymbol (V4.toBuiltin (hash 28 'p'))) (V4.TokenName (V4.toBuiltin ("LOT" :: ByteString))) 1

-- Fixed identities

seller, bidder1, bidder2, attacker :: ByteString
seller = hash 28 's'
bidder1 = hash 28 'a'
bidder2 = hash 28 'b'
attacker = hash 28 'x'

scriptHash :: V4.ScriptHash
scriptHash = V4.ScriptHash (V4.toBuiltin (hash 28 'h'))

auctionRef :: V4.TxOutRef
auctionRef = V4.TxOutRef (V4.TxId (V4.toBuiltin (hash 32 'u'))) 0

otherAuctionRef :: V4.TxOutRef
otherAuctionRef = V4.TxOutRef (V4.TxId (V4.toBuiltin (hash 32 'u'))) 1

hash :: Int -> Char -> ByteString
hash n c = BS.replicate n (fromIntegral (fromEnum c))
