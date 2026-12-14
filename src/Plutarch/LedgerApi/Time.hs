{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Plutarch.LedgerApi.Time
  ( PPosixTime (..),
    PPosixTimeRange (..),

    -- * Functions
    pbefore,
    pafter,
  )
where

import Data.Coerce (coerce)
import Optics.Core (re, (%), (^.))
import Optics.TH (makeFieldLabelsNoPrefix)
import Plutarch.Backend.Term (Term)
import Plutarch.LedgerApi.MaybeData (PMaybeData (PJustData, PNothingData))
import Plutarch.Primitive.Additive
  ( PAdditiveGroup,
    PAdditiveMonoid,
    PAdditiveSemigroup,
  )
import Plutarch.Primitive.BuiltinFun (pappendString)
import Plutarch.Primitive.CanData (PCanData, pencoded, pfromData)
import Plutarch.Primitive.Con (inTerm)
import Plutarch.Primitive.Debug (pshow)
import Plutarch.Primitive.DerivedFun (pfalse)
import Plutarch.Primitive.Liftable
  ( PLiftable (AsHaskell, plutToRepr, reprToPlut),
    PLiftableDataList (PLiftableDataList),
    PlutusRepresentable (AsPlutus, haskToRepr, reprToHask),
    PlutusRepresentableData (PlutusRepresentableData),
    pconstant,
  )
import Plutarch.Primitive.Match (pmatch)
import Plutarch.Primitive.Ord ((#<), (#<=))
import Plutarch.Primitive.Representation
  ( pfundamental,
    punsafeSecondary,
    (#),
  )
import Plutarch.Primitive.Singular (PAsData, PBool, PInteger)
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

-- | @since 2.0.0
newtype PPosixTime = PPosixTime (Term PInteger)

deriveFor ''PPosixTime Newtype AllInstances

-- | @since 2.0.0
instance PAdditiveSemigroup PPosixTime

-- | @since 2.0.0
instance PAdditiveMonoid PPosixTime

-- | @since 2.0.0
instance PAdditiveGroup PPosixTime

-- | @since 2.0.0
instance PlutusRepresentable PLA.POSIXTime where
  type AsPlutus PLA.POSIXTime = Integer
  haskToRepr = coerce
  reprToHask = Right . coerce

-- | @since 2.0.0
instance PLiftable PPosixTime where
  type AsHaskell PPosixTime = PLA.POSIXTime
  plutToRepr t = plutToRepr (pfundamental t)
  reprToPlut = punsafeSecondary . pconstant

-- | @since 2.0.0
instance PCanData PPosixTime

-- | @since 2.0.0
instance PValidateData PPosixTime where
  pwithValidated = pwithValidated @PInteger

-- | = Note
--
-- The 'PValidateData' instance for 'PPosixTimeRange' only checks that the right
-- fields, of the right types, and in the right amount, are present in the
-- encoding. Importantly, it /does not/ verify that, if both fields are
-- @PJustData@, that the lower bound is not greater than the upper bound. If
-- this is important to you, ensure you check this yourself.
--
-- @since 2.0.0
data PPosixTimeRange = PPosixTimeRange
  { pfromInclusive :: Term (PAsData (PMaybeData PPosixTime)),
    ptoExclusive :: Term (PAsData (PMaybeData PPosixTime))
  }

deriveFor ''PPosixTimeRange DataList AllInstances

makeFieldLabelsNoPrefix ''PPosixTimeRange

-- | @since 2.0.0
deriving via
  (PlutusRepresentableData PLA.POSIXTimeRange)
  instance
    PlutusRepresentable PLA.POSIXTimeRange

-- | @since 2.0.0
deriving via
  (PLiftableDataList PPosixTimeRange PLA.POSIXTimeRange)
  instance
    PLiftable PPosixTimeRange

-- Functions

-- | Checks whether the time is strictly before every time in the range.
-- Returns false if the range has no lower bound.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Interval.html#v:before before>.
--
-- @since 2.0.0
pbefore :: Term PPosixTime -> Term PPosixTimeRange -> Term PBool
pbefore t range = pmatch (range ^. inTerm #pfromInclusive % re pencoded) $ \case
  PJustData from -> pfundamental t #< pfundamental (pfromData from)
  PNothingData -> pfalse

-- | Checks whether the time is after every time in the range. Returns false if
-- the range has no upper bound.
--
-- As the upper bound of a 'PPosixTimeRange' is exclusive, this holds when the
-- time is at or after it.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Interval.html#v:after after>.
--
-- @since 2.0.0
pafter :: Term PPosixTime -> Term PPosixTimeRange -> Term PBool
pafter t range = pmatch (range ^. inTerm #ptoExclusive % re pencoded) $ \case
  PJustData to -> pfundamental (pfromData to) #<= pfundamental t
  PNothingData -> pfalse
