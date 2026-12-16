{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Plutarch.LedgerApi.Value
  ( PLovelace (..),
    PCurrencySymbol (..),
    PTokenName (..),

    -- * Builtins
    plookupCoin,
    pinsertCoin,
    BF.punionValue,
    BF.pvalueContains,
    BF.pscaleValue,
    ppolicies,
    pkeepPolicies,
    pdropPolicies,
    passetCount,
    pvalueToMap,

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
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Coerce (coerce)
import Plutarch.Backend.Term (Term)
import Plutarch.LedgerApi.AssocMap (PMapData)
import Plutarch.Primitive.Additive
  ( PAdditiveGroup,
    PAdditiveMonoid,
    PAdditiveSemigroup,
  )
import Plutarch.Primitive.BuiltinFun (plengthOfByteString, punBData)
import Plutarch.Primitive.BuiltinFun qualified as BF
import Plutarch.Primitive.CanData (PCanData (pfromData, ptoData))
import Plutarch.Primitive.Composite (PBList)
import Plutarch.Primitive.DerivedFun (pif)
import Plutarch.Primitive.Eq ((#==))
import Plutarch.Primitive.Liftable
  ( PLiftable (AsHaskell, plutToRepr, reprToPlut),
    PlutusRepresentable (AsPlutus, haskToRepr, reprToHask),
    ReprError (UserSpecified),
    pconstant,
  )
import Plutarch.Primitive.Match (pmatch)
import Plutarch.Primitive.Ord ((#<=))
import Plutarch.Primitive.Representation
  ( pfundamental,
    punsafeSecondary,
    (#),
  )
import Plutarch.Primitive.Singular (PBValue, PByteString, PInteger, PNatural)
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

-- | @sicne 2.0.0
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

-- @since 2.0.0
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

-- | Returns a value as a map from each currency symbol to the amounts of its
-- tokens. Both levels are sorted by key, and no amount is zero.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Value.html#v:getValue getValue>.
--
-- @since 2.0.0
pvalueToMap :: Term PBValue -> Term (PMapData PCurrencySymbol (PMapData PTokenName PInteger))
pvalueToMap v = pfromData $ punsafeCoerce $ ptoData v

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
