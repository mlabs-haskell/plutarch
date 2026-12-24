{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Plutarch.LedgerApi.Value
  ( PLovelace (..),
    PCurrencySymbol (..),
    PTokenName (..),
    PValue (..),

    -- * Builtins
    plookupCoin,
    pinsertCoin,
    punionValue,
    pvalueContains,
    pscaleValue,
    ppolicies,
    pkeepPolicies,
    pdropPolicies,
    passetCount,

    -- * Query
    pisZeroValue,

    -- * Comparison
    pgeqValue,
    pleqValue,
    pgtValue,
    pltValue,

    -- * Construction
    pemptyValue,
    padaSymbol,
    padaToken,
    psingletonValue,
    plovelaceValue,

    -- * Lovelace
    plovelaceOf,
    psetLovelace,
    pwithoutLovelace,

    -- * Conversion
    ptoValue,
    pfromValue,
    punsafeValue,

    -- * Iteration
    pfoldrValue,
    panyValue,
    pallValue,
    pfilterValue,
    ppolicyTokens,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Coerce (coerce)
import Data.Kind (Type)
import Plutarch.Backend.Term (Term)
import Plutarch.LedgerApi.AssocMap
  ( PMapData,
    pallMapWithKey,
    panyMapWithKey,
    pemptyMap,
    pfilterMapWithKey,
    pfoldrMapWithKey,
    plookupMap,
    pmapMaybeMapWithKey,
    pnullMap,
  )
import Plutarch.Prelude.Maybe (PMaybe, pjust, pmaybe, pnothing)
import Plutarch.Primitive.Additive
  ( PAdditiveGroup,
    PAdditiveMonoid,
    PAdditiveSemigroup,
  )
import Plutarch.Primitive.BuiltinFun (plengthOfByteString, punBData)
import Plutarch.Primitive.BuiltinFun qualified as BF
import Plutarch.Primitive.CanData (PCanData (pfromData, ptoData))
import Plutarch.Primitive.Composite (PBList)
import Plutarch.Primitive.Debug (PDebug)
import Plutarch.Primitive.DerivedFun (pand, pif, pnot)
import Plutarch.Primitive.Eq (PEq, (#==))
import Plutarch.Primitive.Function (plam1, plam2, plam3, plam4)
import Plutarch.Primitive.Liftable
  ( PLiftable (AsHaskell, plutToRepr, reprToPlut),
    PlutusRepresentable (AsPlutus, haskToRepr, reprToHask),
    ReprError (UserSpecified),
    pconstant,
  )
import Plutarch.Primitive.Match (PMatch (pmatch'), pmatch)
import Plutarch.Primitive.Ord ((#<=))
import Plutarch.Primitive.Representation
  ( PlutarchType (PRepresentation),
    pfundamental,
    punsafeSecondary,
    (#),
  )
import Plutarch.Primitive.Singular (PAsData, PBValue, PBool, PByteString, PData, PInteger, PNatural, (:~>))
import Plutarch.Primitive.Term (perror, punsafeCoerce)
import Plutarch.Primitive.Validate
  ( PValidateData (pwithValidated),
  )
import Plutarch.TH.Strategy
  ( Strategy (Newtype),
    WhichInstances (AllInstances),
    deriveFor,
  )
import PlutusCore.Value qualified as PLCValue
import PlutusLedgerApi.V4 qualified as PLA
import PlutusTx.Prelude qualified as PTx

-- | @since 2.0.0
newtype PLovelace = PLovelace (Term PInteger)

deriveFor ''PLovelace Newtype AllInstances

-- | @since 2.0.0
instance PAdditiveSemigroup PLovelace

-- | @since 2.0.0
instance PAdditiveMonoid PLovelace

-- | @since 2.0.0
instance PAdditiveGroup PLovelace

-- | @since 2.0.0
instance PlutusRepresentable PLA.Lovelace where
  type AsPlutus PLA.Lovelace = Integer
  haskToRepr = coerce
  reprToHask = Right . coerce

-- | @since 2.0.0
instance PLiftable PLovelace where
  type AsHaskell PLovelace = PLA.Lovelace
  plutToRepr t = plutToRepr (pfundamental t)
  reprToPlut = punsafeSecondary . pconstant

-- | @since 2.0.0
instance PCanData PLovelace

-- | @since 2.0.0
instance PValidateData PLovelace where
  pwithValidated = pwithValidated @PInteger

-- | @since 2.0.0
newtype PCurrencySymbol = PCurrencySymbol (Term PByteString)

deriveFor ''PCurrencySymbol Newtype AllInstances

-- | @since 2.0.0
instance PlutusRepresentable PLA.CurrencySymbol where
  type AsPlutus PLA.CurrencySymbol = ByteString
  haskToRepr = PTx.fromBuiltin @PTx.BuiltinByteString . coerce
  reprToHask bs
    | BS.null bs = Right . PLA.CurrencySymbol . PTx.toBuiltin $ bs
    | BS.length bs == 28 = Right . PLA.CurrencySymbol . PTx.toBuiltin $ bs
    | otherwise = Left . UserSpecified $ "Invalid length for CurrencySymbol"

-- | @since 2.0.0
instance PLiftable PCurrencySymbol where
  type AsHaskell PCurrencySymbol = PLA.CurrencySymbol
  plutToRepr t = plutToRepr (pfundamental t)
  reprToPlut = punsafeSecondary . pconstant

-- | @since 2.0.0
instance PCanData PCurrencySymbol

-- | @since 2.0.0
instance PValidateData PCurrencySymbol where
  pwithValidated d r =
    let asBS = punBData # d
     in pif
          ((plengthOfByteString # asBS) #== pconstant 0)
          r
          ( pif
              ((plengthOfByteString # asBS) #== pconstant 28)
              r
              perror
          )

-- | @since 2.0.0
newtype PTokenName = PTokenName (Term PByteString)

deriveFor ''PTokenName Newtype AllInstances

-- | @since 2.0.0
instance PlutusRepresentable PLA.TokenName where
  type AsPlutus PLA.TokenName = ByteString
  haskToRepr = PTx.fromBuiltin @PTx.BuiltinByteString . coerce
  reprToHask bs
    | BS.length bs <= 32 = Right . PLA.TokenName . PTx.toBuiltin $ bs
    | otherwise = Left . UserSpecified $ "Invalid length for TokenName"

-- | @since 2.0.0
instance PLiftable PTokenName where
  type AsHaskell PTokenName = PLA.TokenName
  plutToRepr t = plutToRepr (pfundamental t)
  reprToPlut = punsafeSecondary . pconstant

-- | @since 2.0.0
instance PCanData PTokenName

-- | @since 2.0.0
instance PValidateData PTokenName where
  pwithValidated d r =
    pif ((plengthOfByteString # (punBData # d)) #<= pconstant 32) r perror

-- | A value as a data-encoded map from each currency symbol to the amounts of
-- its tokens. Unlike 'PBValue', its tokens can be iterated over.
--
-- It has the same guarantees as the builtin value:
--
-- * Currency symbols are strictly ascending, and so are the token names under
--   each currency symbol, so neither repeats.
-- * Every currency symbol has at least one token.
-- * No amount is zero.
-- * Currency symbols and token names are at most 32 bytes.
-- * Amounts are in the range @[-2^127, 2^127 - 1]@.
--
-- Get one from a builtin value with 'ptoValue'. A map can only be turned into
-- one with 'punsafeValue', which doesn't check the guarantees.
--
-- @since 2.0.0
newtype PValue
  = PValue (Term (PMapData PCurrencySymbol (PMapData PTokenName PInteger)))

-- | @since 2.0.0
instance PlutarchType PValue where
  type PRepresentation PValue = PData

-- | @since 2.0.0
instance PMatch PValue where
  pmatch' t f = f . PValue . punsafeSecondary $ t

-- | Compares the data encodings, which are canonical.
--
-- @since 2.0.0
instance PEq PValue

-- | @since 2.0.0
instance PDebug PValue

-- | @since 2.0.0
instance PCanData PValue

-- | Checks the guarantees with the builtin that converts data into a builtin
-- value.
--
-- @since 2.0.0
instance PValidateData PValue where
  pwithValidated = pwithValidated @PBValue

-- | @since 2.0.0
instance PLiftable PValue where
  type AsHaskell PValue = PLCValue.Value
  plutToRepr t = plutToRepr $ pfromValue t
  reprToPlut v = ptoValue $ reprToPlut v

-- Builtins

-- | Returns the amount of the token in a value. Returns zero if the value
-- doesn't hold the token.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Value.html#v:valueOf valueOf>.
--
-- @since 2.0.0
plookupCoin :: Term PCurrencySymbol -> Term PTokenName -> Term PBValue -> Term PInteger
plookupCoin symbol token v = BF.plookupCoin # pfundamental symbol # pfundamental token # v

-- | Sets the amount of the token in a value, keeping all other tokens. Setting
-- it to zero removes the token's entry.
--
-- @since 2.0.0
pinsertCoin ::
  Term PCurrencySymbol ->
  Term PTokenName ->
  Term PInteger ->
  Term PBValue ->
  Term PBValue
pinsertCoin symbol token n v =
  BF.pinsertCoin # pfundamental symbol # pfundamental token # n # v

-- | Merges two values, adding the amounts of tokens present in both. Tokens
-- whose amounts sum to zero are removed. Fails if a sum is out of the range
-- @[-2^127, 2^127 - 1]@.
--
-- @since 2.0.0
punionValue :: Term PBValue -> Term PBValue -> Term PBValue
punionValue v1 v2 = BF.punionValue # v1 # v2

-- | Checks whether the first value holds at least the amount of every token in
-- the second. Fails if either value has a negative amount, such as the burns
-- in a transaction's mint.
--
-- @since 2.0.0
pvalueContains :: Term PBValue -> Term PBValue -> Term PBool
pvalueContains v1 v2 = BF.pvalueContains # v1 # v2

-- | Multiplies every amount in a value by the given factor. Tokens whose
-- amounts become zero are removed. Fails if a product is out of the range
-- @[-2^127, 2^127 - 1]@.
--
-- @since 2.0.0
pscaleValue :: Term PInteger -> Term PBValue -> Term PBValue
pscaleValue n v = BF.pscaleValue # n # v

-- | Returns the currency symbols of a value, in ascending order. Includes the
-- empty symbol of lovelace if the value holds any.
--
-- @since 2.0.0
ppolicies :: Term PBValue -> Term (PBList PCurrencySymbol)
ppolicies v = punsafeCoerce $ BF.ppolicies # v

-- | Keeps only the tokens under the given currency symbols.
--
-- @since 2.0.0
pkeepPolicies :: Term (PBList PCurrencySymbol) -> Term PBValue -> Term PBValue
pkeepPolicies symbols v = BF.pkeepPolicies # punsafeCoerce symbols # v

-- | Removes the tokens under the given currency symbols.
--
-- @since 2.0.0
pdropPolicies :: Term (PBList PCurrencySymbol) -> Term PBValue -> Term PBValue
pdropPolicies symbols v = BF.pdropPolicies # punsafeCoerce symbols # v

-- | Returns the number of distinct tokens in a value, including lovelace.
--
-- @since 2.0.0
passetCount :: Term PBValue -> Term PNatural
passetCount v = BF.passetCount # v

-- Query

-- | Checks whether a value holds no tokens.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Value.html#v:isZero isZero>.
--
-- @since 2.0.0
pisZeroValue :: Term PBValue -> Term PBool
pisZeroValue v = passetCount v #== pconstant 0

-- Comparison

-- | Checks whether the first value holds at least the amount of every token in
-- the second, with a token missing from a value counting as zero. Unlike
-- 'pvalueContains', this works with negative amounts. For values without
-- negative amounts, prefer 'pvalueContains', which is a single builtin.
--
-- This checks that the difference of the values has no negative amount, so it
-- fails if an amount of the difference is out of the range
-- @[-2^127, 2^127 - 1]@, or if the difference holds more than 40,000 tokens.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Value.html#v:geq geq>.
--
-- @since 2.0.0
pgeqValue :: Term PBValue -> Term PBValue -> Term PBool
pgeqValue l' r' = pgeqValueTerm # l' # r'
  where
    pgeqValueTerm :: Term (PBValue :~> PBValue :~> PBool)
    pgeqValueTerm = plam2 $ \l r ->
      pallValue (\_ _ n -> pconstant 0 #<= n) . ptoValue $ punionValue l (pscaleValue (pconstant (-1)) r)

-- | Checks whether the first value holds at most the amount of every token in
-- the second, with a token missing from a value counting as zero. Fails in the
-- same cases as 'pgeqValue'.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Value.html#v:leq leq>.
--
-- @since 2.0.0
pleqValue :: Term PBValue -> Term PBValue -> Term PBool
pleqValue l r = pgeqValue r l

-- | Checks whether the first value is greater than or equal to the second, as
-- in 'pgeqValue', and differs from it. This is not a pointwise comparison: a
-- token can have the same amount in both. Fails in the same cases as
-- 'pgeqValue'.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Value.html#v:gt gt>.
--
-- @since 2.0.0
pgtValue :: Term PBValue -> Term PBValue -> Term PBool
pgtValue l' r' = pgtValueTerm # l' # r'
  where
    pgtValueTerm :: Term (PBValue :~> PBValue :~> PBool)
    pgtValueTerm = plam2 $ \l r -> pand (pgeqValue l r) (pnot $ l #== r)

-- | Checks whether the first value is less than or equal to the second, as in
-- 'pleqValue', and differs from it. This is not a pointwise comparison: a
-- token can have the same amount in both. Fails in the same cases as
-- 'pgeqValue'.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Value.html#v:lt lt>.
--
-- @since 2.0.0
pltValue :: Term PBValue -> Term PBValue -> Term PBool
pltValue l r = pgtValue r l

-- Construction

-- | Returns the empty value.
--
-- @since 2.0.0
pemptyValue :: Term PBValue
pemptyValue = pconstant PLCValue.empty

-- | The currency symbol of lovelace, which is empty.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Value.html#v:adaSymbol adaSymbol>.
--
-- @since 2.0.0
padaSymbol :: Term PCurrencySymbol
padaSymbol = pconstant PLA.adaSymbol

-- | The token name of lovelace, which is empty.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Value.html#v:adaToken adaToken>.
--
-- @since 2.0.0
padaToken :: Term PTokenName
padaToken = pconstant PLA.adaToken

-- | Builds the value that holds only the given amount of the token.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Value.html#v:singleton singleton>.
--
-- @since 2.0.0
psingletonValue :: Term PCurrencySymbol -> Term PTokenName -> Term PInteger -> Term PBValue
psingletonValue symbol token n = pinsertCoin symbol token n pemptyValue

-- | Builds the value that holds only the given amount of lovelace.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Value.html#v:lovelaceValue lovelaceValue>.
--
-- @since 2.0.0
plovelaceValue :: Term PInteger -> Term PBValue
plovelaceValue n = psetLovelace n pemptyValue

-- Lovelace

-- | Returns the amount of lovelace in a value.
--
-- @since 2.0.0
plovelaceOf :: Term PBValue -> Term PInteger
plovelaceOf = plookupCoin padaSymbol padaToken

-- | Sets the amount of lovelace in a value, keeping all other tokens. Setting
-- it to zero removes the lovelace entry.
--
-- @since 2.0.0
psetLovelace :: Term PInteger -> Term PBValue -> Term PBValue
psetLovelace = pinsertCoin padaSymbol padaToken

-- | Removes the lovelace from a value, keeping all other tokens.
--
-- @since 2.0.0
pwithoutLovelace :: Term PBValue -> Term PBValue
pwithoutLovelace = psetLovelace (pconstant 0)

-- Conversion

-- | Converts a builtin value into a 'PValue'. Takes time linear in the size of
-- the value.
--
-- @since 2.0.0
ptoValue :: Term PBValue -> Term PValue
ptoValue v = punsafeCoerce $ BF.pvalueData # v

-- | Converts a 'PValue' into a builtin value. Takes time linear in the size of
-- the value.
--
-- @since 2.0.0
pfromValue :: Term PValue -> Term PBValue
pfromValue v = BF.punValueData # pfundamental v

-- | Turns a map into a 'PValue' without checking the guarantees. Functions on
-- a 'PValue' that breaks them may return wrong results or fail.
--
-- @since 2.0.0
punsafeValue :: Term (PMapData PCurrencySymbol (PMapData PTokenName PInteger)) -> Term PValue
punsafeValue m = punsafeSecondary $ pfundamental m

-- Iteration

-- | Folds over the tokens of a value from the right, in ascending order of
-- currency symbol and then token name.
--
-- @since 2.0.0
pfoldrValue ::
  forall (b :: Type).
  (PlutarchType b) =>
  (Term PCurrencySymbol -> Term PTokenName -> Term PInteger -> Term b -> Term b) ->
  Term b ->
  Term PValue ->
  Term b
pfoldrValue f' acc' v' = pfoldrValueTerm # plam4 f' # acc' # v'
  where
    pfoldrValueTerm :: Term ((PCurrencySymbol :~> PTokenName :~> PInteger :~> b :~> b) :~> b :~> PValue :~> b)
    pfoldrValueTerm = plam3 $ \f acc v -> pmatch v $ \(PValue m) ->
      pfoldrMapWithKey
        ( \symbol tokens policyAcc ->
            -- The symbol is decoded once, rather than for every token.
            plam1
              ( \sym ->
                  pfoldrMapWithKey
                    (\token amount rest -> f # sym # pfromData token # pfromData amount # rest)
                    policyAcc
                    (pfromData tokens)
              )
              # pfromData symbol
        )
        acc
        m

-- | Checks whether any token of a value satisfies the predicate. Stops at the
-- first one that does.
--
-- @since 2.0.0
panyValue ::
  (Term PCurrencySymbol -> Term PTokenName -> Term PInteger -> Term PBool) ->
  Term PValue ->
  Term PBool
panyValue p' v' = panyValueTerm # plam3 p' # v'
  where
    panyValueTerm :: Term ((PCurrencySymbol :~> PTokenName :~> PInteger :~> PBool) :~> PValue :~> PBool)
    panyValueTerm = plam2 $ \p v -> pmatch v $ \(PValue m) ->
      panyMapWithKey
        ( \symbol tokens ->
            -- The symbol is decoded once, rather than for every token.
            plam1
              ( \sym ->
                  panyMapWithKey
                    (\token amount -> p # sym # pfromData token # pfromData amount)
                    (pfromData tokens)
              )
              # pfromData symbol
        )
        m

-- | Checks whether every token of a value satisfies the predicate. Stops at the
-- first one that doesn't.
--
-- @since 2.0.0
pallValue ::
  (Term PCurrencySymbol -> Term PTokenName -> Term PInteger -> Term PBool) ->
  Term PValue ->
  Term PBool
pallValue p' v' = pallValueTerm # plam3 p' # v'
  where
    pallValueTerm :: Term ((PCurrencySymbol :~> PTokenName :~> PInteger :~> PBool) :~> PValue :~> PBool)
    pallValueTerm = plam2 $ \p v -> pmatch v $ \(PValue m) ->
      pallMapWithKey
        ( \symbol tokens ->
            -- The symbol is decoded once, rather than for every token.
            plam1
              ( \sym ->
                  pallMapWithKey
                    (\token amount -> p # sym # pfromData token # pfromData amount)
                    (pfromData tokens)
              )
              # pfromData symbol
        )
        m

-- | Keeps only the tokens of a value that satisfy the predicate.
--
-- @since 2.0.0
pfilterValue ::
  (Term PCurrencySymbol -> Term PTokenName -> Term PInteger -> Term PBool) ->
  Term PValue ->
  Term PValue
pfilterValue p' v' = pfilterValueTerm # plam3 p' # v'
  where
    pfilterValueTerm :: Term ((PCurrencySymbol :~> PTokenName :~> PInteger :~> PBool) :~> PValue :~> PValue)
    pfilterValueTerm = plam2 $ \p v -> pmatch v $ \(PValue m) ->
      punsafeValue $ pmapMaybeMapWithKey (keep p) m

    -- Filters the tokens of a currency symbol, and drops the symbol if none
    -- are left.
    keep ::
      Term (PCurrencySymbol :~> PTokenName :~> PInteger :~> PBool) ->
      Term (PAsData PCurrencySymbol) ->
      Term (PAsData (PMapData PTokenName PInteger)) ->
      Term (PMaybe (PAsData (PMapData PTokenName PInteger)))
    keep p symbol tokens =
      -- The symbol is decoded once, rather than for every token.
      let kept =
            plam1
              ( \sym ->
                  pfilterMapWithKey
                    (\token amount -> p # sym # pfromData token # pfromData amount)
                    (pfromData tokens)
              )
              # pfromData symbol
       in pif (pnullMap kept) pnothing (pjust $ ptoData kept)

-- | Returns the amounts of the tokens under the currency symbol, sorted by
-- token name. Returns an empty map if the value holds none.
--
-- @since 2.0.0
ppolicyTokens ::
  Term PCurrencySymbol ->
  Term PValue ->
  Term (PMapData PTokenName PInteger)
ppolicyTokens symbol' v' = ppolicyTokensTerm # symbol' # v'
  where
    ppolicyTokensTerm :: Term (PCurrencySymbol :~> PValue :~> PMapData PTokenName PInteger)
    ppolicyTokensTerm = plam2 $ \symbol v -> pmatch v $ \(PValue m) ->
      pmaybe pemptyMap pfromData $ plookupMap (ptoData symbol) m
