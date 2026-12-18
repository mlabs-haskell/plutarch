{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Orphanage () where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Coerce (coerce)
import Data.Kind (Type)
import Data.Maybe (fromJust)
import Data.Proxy (Proxy (Proxy))
import Data.Set qualified as Set
import GHC.TypeNats (KnownNat, Nat, natVal)
import PlutusLedgerApi.V3.MintValue (MintValue (UnsafeMintValue))
import PlutusLedgerApi.V4 qualified as V4
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import PlutusTx.Prelude qualified as PlutusTx
import Test.QuickCheck
  ( Arbitrary (arbitrary, shrink),
    Arbitrary1 (liftArbitrary, liftShrink),
    Gen,
    NonEmptyList (NonEmpty),
    NonNegative (NonNegative),
    NonZero (NonZero),
    Positive (Positive),
    chooseBoundedIntegral,
    chooseInt,
    elements,
    frequency,
    getNonEmpty,
    getNonNegative,
    getNonZero,
    getPositive,
    oneof,
    resize,
    scale,
    sized,
    vectorOf,
  )
import Test.QuickCheck.Helpers (neShrink, neShrinkOver, runShrink, toShrink)
import Test.QuickCheck.Instances ()

instance Arbitrary V4.Rational where
  arbitrary = do
    num <- arbitrary
    den <- getNonZero <$> arbitrary
    -- We know `den` must be nonzero, but we can't prove it to GHC, sigh
    -- We can't use the unsafe method either, because we still need reductions
    pure . fromJust . V4.ratio num $ den
  shrink r = do
    let n = V4.numerator r
    let d = V4.denominator r
    n' <- shrink n
    pure . fromJust . V4.ratio n' $ d

deriving via Blake2b224Hash instance Arbitrary V4.ScriptHash

deriving via Blake2b224Hash instance Arbitrary V4.PubKeyHash

-- Does not shrink.
instance Arbitrary V4.Credential where
  arbitrary = oneof [V4.PubKeyCredential <$> arbitrary, V4.ScriptCredential <$> arbitrary]

deriving via V4.Credential instance Arbitrary V4.AccountId

deriving via Integer instance Arbitrary V4.Lovelace

instance Arbitrary V4.AccountBalanceInterval where
  arbitrary =
    oneof
      [ V4.AccountBalanceLowerBound <$> arbitrary,
        V4.AccountBalanceUpperBound <$> arbitrary,
        do
          lb <- arbitrary
          delta <- getPositive <$> arbitrary
          pure . V4.AccountBalanceBothBounds lb $ lb + delta,
        V4.AccountBalanceExact <$> arbitrary
      ]
  shrink = \case
    V4.AccountBalanceLowerBound b -> V4.AccountBalanceLowerBound <$> shrink b
    V4.AccountBalanceUpperBound b -> V4.AccountBalanceUpperBound <$> shrink b
    V4.AccountBalanceBothBounds lb ub -> do
      (lb', ub') <- runShrink ((,) <$> neShrink lb <*> neShrink ub)
      guard (lb' < ub')
      pure . V4.AccountBalanceBothBounds lb' $ ub'
    V4.AccountBalanceExact b -> V4.AccountBalanceExact <$> shrink b

instance (Ord k, Arbitrary k) => Arbitrary1 (V4.Map k) where
  liftArbitrary genVal =
    V4.unsafeFromList <$> do
      keyList <- Set.toList <$> arbitrary
      traverse (\k -> (k,) <$> genVal) keyList
  liftShrink shrinkVal aMap =
    V4.unsafeFromList <$> do
      let asList = AssocMap.toList aMap
      liftShrink (\(k, v) -> (k,) <$> shrinkVal v) asList

instance (Arbitrary v, Arbitrary k, Ord k) => Arbitrary (V4.Map k v) where
  arbitrary = liftArbitrary arbitrary
  shrink = liftShrink shrink

deriving via
  (V4.Map V4.AccountId V4.AccountBalanceInterval)
  instance
    Arbitrary V4.AccountBalanceIntervals

deriving via V4.Credential instance Arbitrary V4.ColdCommitteeCredential

deriving via V4.Credential instance Arbitrary V4.HotCommitteeCredential

deriving via V4.Credential instance Arbitrary V4.DRepCredential

instance Arbitrary V4.DRep where
  arbitrary =
    oneof
      [ V4.DRep <$> arbitrary,
        pure V4.DRepAlwaysAbstain,
        pure V4.DRepAlwaysNoConfidence
      ]

instance Arbitrary V4.Delegatee where
  arbitrary =
    oneof
      [ V4.DelegStake <$> arbitrary,
        V4.DelegVote <$> arbitrary,
        V4.DelegStakeVote <$> arbitrary <*> arbitrary
      ]

instance Arbitrary V4.TxCert where
  arbitrary =
    oneof
      [ V4.TxCertRegAccount <$> arbitrary <*> arbitrary,
        V4.TxCertUnRegAccount <$> arbitrary <*> arbitrary,
        V4.TxCertDelegAccount <$> arbitrary <*> arbitrary,
        V4.TxCertRegAccountDeleg <$> arbitrary <*> arbitrary <*> arbitrary,
        V4.TxCertRegDRep <$> arbitrary <*> arbitrary,
        V4.TxCertUpdateDRep <$> arbitrary,
        V4.TxCertUnRegDRep <$> arbitrary <*> arbitrary,
        V4.TxCertPoolRegister <$> arbitrary <*> arbitrary,
        V4.TxCertPoolRetire <$> arbitrary <*> arbitrary,
        V4.TxCertAuthHotCommittee <$> arbitrary <*> arbitrary,
        V4.TxCertResignColdCommittee <$> arbitrary
      ]
  shrink = \case
    V4.TxCertRegAccount aid ll -> V4.TxCertRegAccount aid <$> shrink ll
    V4.TxCertUnRegAccount aid ll -> V4.TxCertUnRegAccount aid <$> shrink ll
    V4.TxCertDelegAccount _ _ -> []
    V4.TxCertRegAccountDeleg aid d ll -> V4.TxCertRegAccountDeleg aid d <$> shrink ll
    V4.TxCertRegDRep cred ll -> V4.TxCertRegDRep cred <$> shrink ll
    V4.TxCertUpdateDRep _ -> []
    V4.TxCertUnRegDRep cred ll -> V4.TxCertUnRegDRep cred <$> shrink ll
    V4.TxCertPoolRegister _ _ -> []
    V4.TxCertPoolRetire pkh i -> V4.TxCertPoolRetire pkh <$> shrink i
    V4.TxCertAuthHotCommittee _ _ -> []
    V4.TxCertResignColdCommittee _ -> []

instance Arbitrary V4.Voter where
  arbitrary =
    oneof
      [ V4.CommitteeVoter <$> arbitrary,
        V4.DRepVoter <$> arbitrary,
        V4.StakePoolVoter <$> arbitrary
      ]

instance Arbitrary V4.Vote where
  arbitrary = elements [V4.VoteYes, V4.VoteNo, V4.Abstain]

deriving via Blake2b256Hash instance Arbitrary V4.TxId

instance Arbitrary V4.GovernanceActionId where
  arbitrary = V4.GovernanceActionId <$> arbitrary <*> (getNonNegative <$> arbitrary)
  shrink (V4.GovernanceActionId tid ix) =
    V4.GovernanceActionId tid . getNonNegative <$> shrink (NonNegative ix)

instance Arbitrary V4.Committee where
  arbitrary = do
    committee <- liftArbitrary (getPositive <$> arbitrary)
    -- We can't have a quorum of 0
    num <- chooseInt (1, 100)
    let quorum = V4.unsafeRatio (fromIntegral num) 100
    pure . V4.Committee committee $ quorum
  shrink (V4.Committee committee quorum) = do
    committee' <- liftShrink (fmap getPositive . shrink . Positive) committee
    guard (not . AssocMap.null $ committee')
    pure . V4.Committee committee' $ quorum

deriving via (Maybe V4.ScriptHash) instance Arbitrary V4.Constitution

instance Arbitrary V4.ProtocolVersion where
  arbitrary = do
    NonNegative major <- arbitrary
    NonNegative minor <- arbitrary
    pure . V4.ProtocolVersion major $ minor
  shrink =
    toShrink
      ( \(V4.ProtocolVersion major minor) ->
          V4.ProtocolVersion <$> neShrink major <*> neShrink minor
      )

instance Arbitrary PlutusTx.BuiltinByteString where
  arbitrary = PlutusTx.toBuiltin @ByteString <$> arbitrary
  shrink = fmap (PlutusTx.toBuiltin @ByteString) . shrink . PlutusTx.fromBuiltin

instance Arbitrary PlutusTx.BuiltinData where
  arbitrary = sized $ \size -> go size
    where
      scaleDown :: forall (a :: Type). Gen a -> Gen a
      scaleDown = scale (`quot` 4)
      go :: Int -> Gen PlutusTx.BuiltinData
      go size
        | size <= 0 = oneof [genB, genI]
        | otherwise = oneof [genB, genI, genConstr, genList, genMap]
      genB :: Gen PlutusTx.BuiltinData
      genB = Builtins.mkB <$> arbitrary
      genI :: Gen PlutusTx.BuiltinData
      genI = Builtins.mkI <$> arbitrary
      genConstr :: Gen PlutusTx.BuiltinData
      genConstr =
        Builtins.mkConstr . getNonNegative
          <$> arbitrary
          <*> scaleDown (liftArbitrary arbitrary)
      genList :: Gen PlutusTx.BuiltinData
      genList =
        Builtins.mkList <$> scaleDown (liftArbitrary arbitrary)
      genMap :: Gen PlutusTx.BuiltinData
      genMap =
        Builtins.mkMap <$> scaleDown (liftArbitrary ((,) <$> arbitrary <*> arbitrary))
  shrink dat =
    Builtins.matchData
      dat
      shrinkConstr
      shrinkMap
      shrinkList
      (fmap (Builtins.mkI . getNonNegative) . shrink . NonNegative)
      (fmap Builtins.mkB . shrink)
    where
      shrinkConstr :: Integer -> [PlutusTx.BuiltinData] -> [PlutusTx.BuiltinData]
      shrinkConstr ix dats = do
        (ix', dats') <-
          runShrink
            ((,) <$> neShrinkOver @(NonNegative Integer) ix <*> neShrink dats)
        pure . Builtins.mkConstr ix' $ dats'
      shrinkMap :: [(PlutusTx.BuiltinData, PlutusTx.BuiltinData)] -> [PlutusTx.BuiltinData]
      shrinkMap kvs = Builtins.mkMap <$> shrink kvs
      shrinkList :: [PlutusTx.BuiltinData] -> [PlutusTx.BuiltinData]
      shrinkList ell = Builtins.mkList <$> shrink ell

instance Arbitrary V4.Data where
  {-# INLINEABLE arbitrary #-}
  arbitrary = PlutusTx.fromBuiltin @PlutusTx.BuiltinData <$> arbitrary
  {-# INLINEABLE shrink #-}
  shrink = fmap (PlutusTx.fromBuiltin @PlutusTx.BuiltinData) . shrink . PlutusTx.toBuiltin

-- Utterly bizarre missing instance
instance PlutusTx.ToData V4.Data where
  toBuiltinData = PlutusTx.toBuiltin

-- Same here
instance PlutusTx.FromData V4.Data where
  fromBuiltinData = pure . PlutusTx.fromBuiltin @PlutusTx.BuiltinData

instance Arbitrary V4.ChangedParameters where
  {-# INLINEABLE arbitrary #-}
  arbitrary =
    V4.ChangedParameters . Builtins.mkMap <$> do
      keyList <- liftArbitrary (chooseInt (0, 33))
      let keySet = Set.fromList keyList
      traverse (\k -> (Builtins.mkI . fromIntegral $ k,) <$> arbitrary) . Set.toList $ keySet

instance Arbitrary V4.GovernanceAction where
  arbitrary =
    oneof
      [ V4.ParameterChange <$> arbitrary <*> arbitrary <*> arbitrary,
        V4.HardForkInitiation <$> arbitrary <*> arbitrary,
        V4.TreasuryWithdrawals <$> arbitrary <*> arbitrary,
        V4.NoConfidence <$> arbitrary,
        V4.UpdateCommittee
          <$> arbitrary
          <*> arbitrary
          <*> arbitrary
          <*> (V4.unsafeRatio . fromIntegral <$> chooseInt (1, 100) <*> pure 100),
        V4.NewConstitution <$> arbitrary <*> arbitrary,
        pure V4.InfoAction
      ]
  shrink = \case
    V4.ParameterChange mgid cp msh ->
      runShrink (V4.ParameterChange <$> neShrink mgid <*> neShrink cp <*> neShrink msh)
    V4.HardForkInitiation mgid v ->
      runShrink (V4.HardForkInitiation <$> neShrink mgid <*> neShrink v)
    V4.TreasuryWithdrawals wdrls msh ->
      runShrink (V4.TreasuryWithdrawals <$> neShrink wdrls <*> neShrink msh)
    V4.NoConfidence msh -> V4.NoConfidence <$> shrink msh
    -- No quorum shrinking
    V4.UpdateCommittee mgid creds mems quorum ->
      runShrink (V4.UpdateCommittee <$> neShrink mgid <*> neShrink creds <*> neShrink mems <*> pure quorum)
    V4.NewConstitution mgid c ->
      runShrink (V4.NewConstitution <$> neShrink mgid <*> neShrink c)
    _ -> []

instance Arbitrary V4.ProposalProcedure where
  arbitrary = V4.ProposalProcedure <$> arbitrary <*> arbitrary <*> arbitrary
  shrink (V4.ProposalProcedure dep raddr ga) =
    runShrink (V4.ProposalProcedure <$> neShrink dep <*> neShrink raddr <*> neShrink ga)

-- A `CurrencySymbol` is either a BLAKE2b-244 hash or empty (representing the
-- Ada symbol). In a fully-fair generator, this makes it vanishingly unlikely
-- that the Ada symbol will be produced naturally (1 in 2^8^28 = 2^244) odds.
-- QuickCheck doesn't give us the ability to represent these odds faithfully:
-- thus, we merely make the Ada symbol as unlikely as we can. If you want to
-- ensure that the Ada symbol is covered by your tests, you need to make
-- dedicated tests for this. For this reason, we also don't shrink into the Ada
-- symbol (indeed, we don't shrink at all).
instance Arbitrary V4.CurrencySymbol where
  arbitrary =
    V4.CurrencySymbol
      <$> frequency
        [ (1, pure ""),
          (maxBound - 1, getSizedByteString . getBlake2b244Hash <$> arbitrary)
        ]

-- A `TokenName` is at most 32 bytes, and empty for Ada.
instance Arbitrary V4.TokenName where
  arbitrary = fmap (V4.TokenName . PlutusTx.toBuiltin @ByteString . BS.pack) $ do
    len <- chooseInt (0, 32)
    vectorOf len arbitrary
  shrink (V4.TokenName tn) =
    V4.TokenName . PlutusTx.toBuiltin @ByteString . BS.pack
      <$> shrink (BS.unpack . PlutusTx.fromBuiltin $ tn)

deriving via PlutusTx.BuiltinData instance Arbitrary V4.Datum

instance Arbitrary V4.TxOutRef where
  arbitrary = do
    refId <- arbitrary
    refIdX <- getNonNegative <$> arbitrary
    pure . V4.TxOutRef refId $ refIdX
  shrink (V4.TxOutRef tid ix) =
    V4.TxOutRef tid <$> (fmap getNonNegative . shrink . NonNegative $ ix)

instance Arbitrary V4.Address where
  arbitrary = V4.Address <$> arbitrary <*> arbitrary
  shrink (V4.Address cred mAccId) = V4.Address cred <$> shrink mAccId

deriving via Blake2b256Hash instance Arbitrary V4.DatumHash

instance Arbitrary V4.OutputDatum where
  arbitrary =
    oneof
      [ pure V4.NoOutputDatum,
        V4.OutputDatumHash <$> arbitrary,
        V4.OutputDatum <$> arbitrary
      ]

  -- We only shrink the OutputDatum case, since the others wouldn't shrink
  -- anyway.
  shrink = \case
    V4.OutputDatum d -> V4.OutputDatum <$> shrink d
    _ -> []

instance Arbitrary V4.TxOut where
  arbitrary =
    V4.TxOut
      <$> arbitrary
      <*> (getUtxoValue <$> arbitrary)
      <*> arbitrary
      <*> arbitrary
  shrink (V4.TxOut addr val outD refScript) =
    runShrink (V4.TxOut <$> neShrink addr <*> neShrinkOver @UTxOValue val <*> neShrink outD <*> neShrink refScript)

instance Arbitrary V4.TxInInfo where
  arbitrary = V4.TxInInfo <$> arbitrary <*> arbitrary
  shrink (V4.TxInInfo outRef resolved) =
    runShrink (V4.TxInInfo <$> neShrink outRef <*> neShrink resolved)

instance Arbitrary V4.MintValue where
  arbitrary = do
    -- Generate a set of currency symbols that aren't Ada
    keySet <- Set.fromList <$> liftArbitrary (V4.CurrencySymbol . getSizedByteString . getBlake2b244Hash <$> arbitrary)
    let keyList = Set.toList keySet
    -- For each key, generate a list of token name keys that aren't Ada
    keyVals <- traverse (scale (`quot` 8) . mkInner) keyList
    -- It is possible to generate both a positive and a negative quantity of the
    -- same asset, so we have to prune zeros, despite using the `NonZero`
    -- generator.
    pure
      . UnsafeMintValue
      . coerce
      . pruneZeroes
      . foldMap (\(cs, vals) -> foldMap (uncurry (V4.singleton cs)) vals)
      $ keyVals
    where
      mkInner :: V4.CurrencySymbol -> Gen (V4.CurrencySymbol, [(V4.TokenName, Integer)])
      mkInner cs =
        (cs,)
          . Set.toList
          . Set.fromList
          . getNonEmpty
          <$> liftArbitrary ((,) <$> genNonAdaTokenName <*> (getNonZero <$> arbitrary))
      genNonAdaTokenName :: Gen V4.TokenName
      genNonAdaTokenName = fmap (V4.TokenName . PlutusTx.toBuiltin @ByteString . BS.pack) . sized $ \size -> do
        len <- resize size . chooseInt $ (1, 32)
        vectorOf len . chooseBoundedIntegral $ (33, 126)
  shrink (UnsafeMintValue v) =
    UnsafeMintValue <$> do
      -- To ensure we don't break anything, we shrink in only two ways:
      --
      -- 1. Dropping keys (outer or inner); and
      -- 2. Shrinking amounts.
      --
      -- To make this a bit easier on ourselves, we first 'unpack' the `MintValue`
      -- completely, shrink the resulting (nested) list, then 'repack'. As neither
      -- of these changes affect order or uniqueness, we're safe.
      let asList = fmap AssocMap.toList <$> AssocMap.toList v
      shrunk <- liftShrink (\(cs, inner) -> (cs,) <$> liftShrink (\(tn, amount) -> (tn,) . getNonZero <$> shrink (NonZero amount)) inner) asList
      pure . AssocMap.unsafeFromList . fmap (fmap AssocMap.unsafeFromList) $ shrunk

deriving via Integer instance Arbitrary V4.POSIXTime

instance Arbitrary V4.POSIXTimeRange where
  arbitrary =
    oneof
      [ -- always
        pure . V4.POSIXTimeRange Nothing $ Nothing,
        -- lower bound only
        V4.POSIXTimeRange . Just <$> arbitrary <*> pure Nothing,
        -- upper bound only
        V4.POSIXTimeRange Nothing . Just <$> arbitrary,
        -- lower and upper
        do
          range <- arbitrary
          start <- getPositive <$> arbitrary
          pure . V4.POSIXTimeRange (Just start) . Just $ start + range
      ]

deriving via PlutusTx.BuiltinData instance Arbitrary V4.Redeemer

instance Arbitrary V4.ScriptPurpose where
  arbitrary =
    oneof
      [ V4.Minting <$> arbitrary <*> arbitrary,
        V4.Spending <$> arbitrary <*> arbitrary,
        V4.Withdrawing <$> arbitrary <*> arbitrary,
        V4.Certifying <$> arbitrary <*> arbitrary <*> arbitrary,
        V4.Voting <$> arbitrary <*> arbitrary,
        V4.Proposing <$> arbitrary <*> arbitrary <*> arbitrary,
        V4.Guarding <$> arbitrary <*> arbitrary
      ]
  shrink = \case
    V4.Minting sh cs -> V4.Minting sh <$> shrink cs
    V4.Spending sh tor -> V4.Spending sh <$> shrink tor
    V4.Withdrawing _ _ -> []
    V4.Certifying sh i cert ->
      runShrink (V4.Certifying <$> neShrink sh <*> neShrink i <*> neShrink cert)
    V4.Voting sh v -> V4.Voting sh <$> shrink v
    V4.Proposing sh i pp ->
      runShrink (V4.Proposing <$> neShrink sh <*> neShrink i <*> neShrink pp)
    V4.Guarding sh i -> V4.Guarding sh <$> shrink i

instance Arbitrary V4.TxInfo where
  arbitrary = do
    iid <- arbitrary
    subTxIx <- arbitrary
    ins <- getNonEmpty <$> arbitrary
    refIns <- arbitrary
    outs <- getNonEmpty <$> arbitrary
    mint <- arbitrary
    certs <- arbitrary
    wdrls <- arbitrary
    directs <- arbitrary
    abints <- arbitrary
    valid <- arbitrary
    guards <- arbitrary
    reqGuards <- arbitrary
    reds <- arbitrary
    dats <- arbitrary
    votes <- arbitrary
    pps <- arbitrary
    currT <- arbitrary
    tDonation <- arbitrary
    pure
      . V4.TxInfo
        iid
        subTxIx
        ins
        refIns
        outs
        mint
        certs
        wdrls
        directs
        abints
        valid
        guards
        reqGuards
        reds
        dats
        votes
        pps
        currT
      $ tDonation
  shrink (V4.TxInfo iid subTxIx ins refIns outs mint certs wdrls directs abints valid guards reqGuards reds dats votes pps currT tDonation) =
    runShrink
      ( V4.TxInfo
          <$> neShrink iid
          <*> neShrink subTxIx
          <*> neShrinkOver @(NonEmptyList V4.TxInInfo) ins
          <*> neShrink refIns
          <*> neShrinkOver @(NonEmptyList V4.TxOut) outs
          <*> neShrink mint
          <*> neShrink certs
          <*> neShrink wdrls
          <*> neShrink directs
          <*> neShrink abints
          <*> pure valid
          <*> neShrink guards
          <*> neShrink reqGuards
          <*> neShrink reds
          <*> neShrink dats
          <*> neShrink votes
          <*> neShrink pps
          <*> neShrink currT
          <*> neShrink tDonation
      )

instance Arbitrary V4.TopTxInfoSimplified where
  arbitrary = do
    ids <- arbitrary
    ins <- getNonEmpty <$> arbitrary
    refIns <- arbitrary
    outs <- getNonEmpty <$> arbitrary
    mints <- arbitrary
    burns <- arbitrary
    certs <- arbitrary
    wdrls <- arbitrary
    dds <- arbitrary
    valid <- arbitrary
    guards <- arbitrary
    reqGuards <- arbitrary
    redHashes <- arbitrary
    datas <- arbitrary
    votes <- arbitrary
    pps <- arbitrary
    currT <- arbitrary
    tDonations <- arbitrary
    pure
      . V4.TopTxInfoSimplified
        ids
        ins
        refIns
        outs
        mints
        burns
        certs
        wdrls
        dds
        valid
        guards
        reqGuards
        redHashes
        datas
        votes
        pps
        currT
      $ tDonations
  shrink (V4.TopTxInfoSimplified ids ins refIns outs mints burns certs wdrls dds valid guards reqGuards reds datas votes pps currT tDonations) =
    runShrink
      ( V4.TopTxInfoSimplified
          <$> neShrink ids
          <*> neShrinkOver @(NonEmptyList V4.TxInInfo) ins
          <*> neShrink refIns
          <*> neShrinkOver @(NonEmptyList V4.TxOut) outs
          <*> neShrink mints
          <*> neShrink burns
          <*> neShrink certs
          <*> neShrink wdrls
          <*> neShrink dds
          <*> pure valid
          <*> neShrink guards
          <*> neShrink reqGuards
          <*> neShrink reds
          <*> neShrink datas
          <*> neShrink votes
          <*> neShrink pps
          <*> neShrink currT
          <*> neShrink tDonations
      )

instance Arbitrary V4.TopTxInfo where
  arbitrary = do
    trans <- arbitrary
    dats <- arbitrary
    starts <- arbitrary
    simple <- arbitrary
    pure . V4.TopTxInfo trans dats starts $ simple
  shrink (V4.TopTxInfo trans dats starts simple) =
    runShrink
      ( V4.TopTxInfo
          <$> neShrink trans
          <*> neShrink dats
          <*> neShrink starts
          <*> neShrink simple
      )

instance Arbitrary V4.ScriptInfo where
  arbitrary =
    oneof
      [ V4.MintingScript <$> arbitrary,
        V4.SpendingScript <$> arbitrary <*> arbitrary,
        V4.WithdrawingScript <$> arbitrary,
        V4.CertifyingScript <$> arbitrary <*> arbitrary,
        V4.VotingScript <$> arbitrary,
        V4.ProposingScript <$> arbitrary <*> arbitrary,
        V4.GuardingScript <$> arbitrary <*> arbitrary
      ]
  shrink = \case
    V4.MintingScript cs -> V4.MintingScript <$> shrink cs
    V4.SpendingScript outRef mDat -> runShrink (V4.SpendingScript <$> neShrink outRef <*> neShrink mDat)
    V4.WithdrawingScript aid -> V4.WithdrawingScript <$> shrink aid
    V4.CertifyingScript i txCert -> runShrink (V4.CertifyingScript <$> neShrink i <*> neShrink txCert)
    V4.VotingScript v -> V4.VotingScript <$> shrink v
    V4.ProposingScript i pp -> runShrink (V4.ProposingScript <$> neShrink i <*> neShrink pp)
    V4.GuardingScript i mTxInfo -> runShrink (V4.GuardingScript <$> neShrink i <*> neShrink mTxInfo)

instance Arbitrary V4.ScriptContext where
  arbitrary = V4.ScriptContext <$> arbitrary <*> arbitrary <*> arbitrary <*> arbitrary
  shrink (V4.ScriptContext info red si sh) =
    runShrink (V4.ScriptContext <$> neShrink info <*> neShrink red <*> neShrink si <*> pure sh)

-- Helpers

newtype Blake2b224Hash = Blake2b224Hash {getBlake2b244Hash :: SizedByteString 28}
  deriving (Eq, Ord, Arbitrary) via (SizedByteString 28)
  deriving stock (Show)

newtype Blake2b256Hash = Blake2b256Hash {getBlake2b256Hash :: SizedByteString 32}
  deriving (Eq, Ord, Arbitrary) via (SizedByteString 32)
  deriving stock (Show)

newtype SizedByteString (n :: Nat) = UnsafeSizedByteString {getSizedByteString :: PlutusTx.BuiltinByteString}
  deriving (Eq, Ord) via PlutusTx.BuiltinByteString
  deriving stock (Show)

type role SizedByteString nominal

instance (KnownNat n) => Arbitrary (SizedByteString n) where
  arbitrary =
    UnsafeSizedByteString <$> do
      let len = fromIntegral . natVal $ Proxy @n
      asList <- vectorOf len arbitrary
      pure . PlutusTx.toBuiltin @ByteString . BS.pack $ asList

-- A 'PLA.Value' suitable for 'PLA.TxOut'. Specifically:
--

-- * The `PLA.Value` is sorted by both keys (meaning 'PLA.CurrencySymbol' and

--   'PLA.TokenName');

-- * There exists an Ada amount; and

-- * All amounts are positive.

--
-- = Note
--
-- This is designed to act as a modifier, and thus, we expose the constructor
-- even though it preserves invariants. If you use the constructor directly,
-- be /very/ certain that the Value being wrapped satisfies the invariants
-- described above: failing to do so means all guarantees of this type are off
-- the table.
newtype UTxOValue = UTxOValue V4.Value
  deriving (Eq) via V4.Value
  deriving stock (Show)

instance Arbitrary UTxOValue where
  arbitrary =
    UTxOValue <$> do
      Positive adaQuantity <- arbitrary
      -- Set of non-Ada currency symbols
      csSet <- Set.fromList <$> liftArbitrary (V4.CurrencySymbol . getSizedByteString . getBlake2b244Hash <$> arbitrary)
      let cses = Set.toList csSet
      -- For each key, generate a set of token names that aren't Ada, and a
      -- positive value
      table <- traverse (scale (`quot` 8) . mkInner) cses
      -- Jam the Ada value in there
      let table' = (V4.adaSymbol, [(V4.adaToken, adaQuantity)]) : table
      pure . pruneZeroes . V4.Value . AssocMap.unsafeFromList . fmap (fmap AssocMap.unsafeFromList) $ table'
    where
      mkInner :: V4.CurrencySymbol -> Gen (V4.CurrencySymbol, [(V4.TokenName, Integer)])
      mkInner cs =
        (cs,) <$> do
          -- Set of non-Ada token names
          tnSet <- Set.fromList <$> liftArbitrary genNonAdaTokenName
          let asList = Set.toList tnSet
          traverse (\tn -> (tn,) . getPositive <$> arbitrary) asList
      genNonAdaTokenName :: Gen V4.TokenName
      genNonAdaTokenName =
        V4.TokenName . PlutusTx.toBuiltin @ByteString . BS.pack <$> do
          len <- chooseInt (1, 32)
          -- ASCII printable range
          vectorOf len . chooseBoundedIntegral $ (33, 126)
  shrink (UTxOValue (V4.Value v)) =
    UTxOValue . V4.Value <$> do
      -- To ensure we don't break anything, we shrink in only two ways:
      --
      -- 1. Dropping keys (outer or inner)
      -- 2. Shrinking amounts
      --
      -- To make this a bit easier on ourselves, we first 'unpack' the Value
      -- completely, shrink the resulting (nested) list, then 'repack'. As neither
      -- of these changes affect order or uniqueness, we're safe.
      let asList = fmap AssocMap.toList <$> AssocMap.toList v
      shrunk <- liftShrink (\(cs, inner) -> (cs,) <$> liftShrink (\(tn, amount) -> (tn,) . getPositive <$> shrink (Positive amount)) inner) asList
      pure . AssocMap.unsafeFromList . fmap (fmap AssocMap.unsafeFromList) $ shrunk

getUtxoValue :: UTxOValue -> V4.Value
getUtxoValue = coerce

pruneZeroes :: V4.Value -> V4.Value
pruneZeroes (V4.Value assets) =
  V4.Value $
    AssocMap.unsafeFromList $
      filter (not . AssocMap.null . snd) $ -- After removing tokens now we may have empty currency list, so clear that as well
        AssocMap.toList (AssocMap.mapMaybe (assocMapNonEmpty . filter ((/= 0) . snd) . AssocMap.toList) assets) -- Remove all zero tokens
  where
    assocMapNonEmpty :: [(k, v)] -> Maybe (AssocMap.Map k v)
    assocMapNonEmpty [] = Nothing
    assocMapNonEmpty lst = Just $ AssocMap.unsafeFromList lst
