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
    pinterval,
    pfrom,
    pto,
    palways,
    psingletonTimeRange,
    pmember,
    pisEmpty,
    pcontains,
    poverlaps,
    pintersection,
    phull,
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
    (#+),
  )
import Plutarch.Primitive.BuiltinFun (pappendString)
import Plutarch.Primitive.CanData (PCanData, pencoded, pfromData, ptoData)
import Plutarch.Primitive.Con (inTerm, pcon)
import Plutarch.Primitive.Debug (pshow)
import Plutarch.Primitive.DerivedFun (pand, pfalse, pif, pnot, por, ptrue)
import Plutarch.Primitive.Function (plam1, plam2)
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
import Plutarch.Primitive.Singular (PAsData, PBool, PInteger, (:~>))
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
pbefore t' range' = pbeforeTerm # t' # range'
  where
    pbeforeTerm :: Term (PPosixTime :~> PPosixTimeRange :~> PBool)
    pbeforeTerm = plam2 $ \t range -> pmatch (lower range) $ \case
      PJustData from -> pfundamental t #< time from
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
pafter t' range' = pafterTerm # t' # range'
  where
    pafterTerm :: Term (PPosixTime :~> PPosixTimeRange :~> PBool)
    pafterTerm = plam2 $ \t range -> pmatch (upper range) $ \case
      PJustData to -> time to #<= pfundamental t
      PNothingData -> pfalse

-- | Builds the range from the first time, inclusive, to the second, exclusive.
-- The bounds aren't checked: if the second time isn't after the first, the
-- range is empty.
--
-- Unlike Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Interval.html#v:interval interval>,
-- the second time is excluded.
--
-- @since 2.0.0
pinterval :: Term PPosixTime -> Term PPosixTime -> Term PPosixTimeRange
pinterval from to = mkRange (bound from) (bound to)

-- | Builds the range of all times at or after the given one.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Interval.html#v:from from>.
--
-- @since 2.0.0
pfrom :: Term PPosixTime -> Term PPosixTimeRange
pfrom from = mkRange (bound from) unbounded

-- | Builds the range of all times strictly before the given one.
--
-- @since 2.0.0
pto :: Term PPosixTime -> Term PPosixTimeRange
pto to = mkRange unbounded (bound to)

-- | The range of all times.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Interval.html#v:always always>.
--
-- @since 2.0.0
palways :: Term PPosixTimeRange
palways = mkRange unbounded unbounded

-- | Builds the range that contains only the given time.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Interval.html#v:singleton singleton>.
--
-- @since 2.0.0
psingletonTimeRange :: Term PPosixTime -> Term PPosixTimeRange
psingletonTimeRange t = pinterval t $ t #+ pconstant 1

-- | Checks whether the time is in the range.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Interval.html#v:member member>.
--
-- @since 2.0.0
pmember :: Term PPosixTime -> Term PPosixTimeRange -> Term PBool
pmember t' range' = pmemberTerm # t' # range'
  where
    pmemberTerm :: Term (PPosixTime :~> PPosixTimeRange :~> PBool)
    pmemberTerm = plam2 $ \t range ->
      pand
        ( pmatch (lower range) $ \case
            PJustData from -> time from #<= pfundamental t
            PNothingData -> ptrue
        )
        ( pmatch (upper range) $ \case
            PJustData to -> pfundamental t #< time to
            PNothingData -> ptrue
        )

-- | Checks whether the range contains no times.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Interval.html#v:isEmpty isEmpty>.
--
-- @since 2.0.0
pisEmpty :: Term PPosixTimeRange -> Term PBool
pisEmpty range' = pisEmptyTerm # range'
  where
    pisEmptyTerm :: Term (PPosixTimeRange :~> PBool)
    pisEmptyTerm = plam1 $ \range -> pnot $ nonEmpty (lower range) (upper range)

-- | Checks whether the first range contains every time in the second. Every
-- range contains an empty one.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Interval.html#v:contains contains>.
--
-- @since 2.0.0
pcontains :: Term PPosixTimeRange -> Term PPosixTimeRange -> Term PBool
pcontains outer' inner' = pcontainsTerm # outer' # inner'
  where
    pcontainsTerm :: Term (PPosixTimeRange :~> PPosixTimeRange :~> PBool)
    pcontainsTerm = plam2 $ \outer inner ->
      por (pisEmpty inner) $
        pand
          (lowerLE (lower outer) (lower inner))
          (upperLE (upper inner) (upper outer))

-- | Checks whether some time is in both ranges.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Interval.html#v:overlaps overlaps>.
--
-- @since 2.0.0
poverlaps :: Term PPosixTimeRange -> Term PPosixTimeRange -> Term PBool
poverlaps a' b' = poverlapsTerm # a' # b'
  where
    poverlapsTerm :: Term (PPosixTimeRange :~> PPosixTimeRange :~> PBool)
    poverlapsTerm = plam2 $ \a b ->
      nonEmpty
        (maxLower (lower a) (lower b))
        (minUpper (upper a) (upper b))

-- | Returns the range of times that are in both ranges. It may be empty.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Interval.html#v:intersection intersection>.
--
-- @since 2.0.0
pintersection :: Term PPosixTimeRange -> Term PPosixTimeRange -> Term PPosixTimeRange
pintersection a' b' = pintersectionTerm # a' # b'
  where
    pintersectionTerm :: Term (PPosixTimeRange :~> PPosixTimeRange :~> PPosixTimeRange)
    pintersectionTerm = plam2 $ \a b ->
      mkRange
        (maxLower (lower a) (lower b))
        (minUpper (upper a) (upper b))

-- | Returns the smallest range that contains both ranges. An empty range adds
-- no times, so the hull of a range and an empty one is that range. Plinth's
-- hull takes the outer bounds of both instead, so an empty range can widen it.
--
-- Corresponds to Plinth's
-- <https://plutus.cardano.intersectmbo.org/haddock/1.73.0.0/plutus-ledger-api/PlutusLedgerApi-V1-Interval.html#v:hull hull>.
--
-- @since 2.0.0
phull :: Term PPosixTimeRange -> Term PPosixTimeRange -> Term PPosixTimeRange
phull a' b' = phullTerm # a' # b'
  where
    phullTerm :: Term (PPosixTimeRange :~> PPosixTimeRange :~> PPosixTimeRange)
    phullTerm = plam2 $ \a b ->
      pif (pisEmpty a) b $
        pif (pisEmpty b) a $
          mkRange
            (minLower (lower a) (lower b))
            (maxUpper (upper a) (upper b))

-- Helpers

lower :: Term PPosixTimeRange -> Term (PMaybeData PPosixTime)
lower range = range ^. inTerm #pfromInclusive % re pencoded

upper :: Term PPosixTimeRange -> Term (PMaybeData PPosixTime)
upper range = range ^. inTerm #ptoExclusive % re pencoded

bound :: Term PPosixTime -> Term (PMaybeData PPosixTime)
bound = pcon . PJustData . ptoData

unbounded :: Term (PMaybeData PPosixTime)
unbounded = pcon PNothingData

mkRange :: Term (PMaybeData PPosixTime) -> Term (PMaybeData PPosixTime) -> Term PPosixTimeRange
mkRange from to = pcon $ PPosixTimeRange (ptoData from) (ptoData to)

time :: Term (PAsData PPosixTime) -> Term PInteger
time = pfundamental . pfromData

-- Whether some time is at or after the lower bound and before the upper one.
nonEmpty :: Term (PMaybeData PPosixTime) -> Term (PMaybeData PPosixTime) -> Term PBool
nonEmpty from to = pmatch from $ \case
  PNothingData -> ptrue
  PJustData x -> pmatch to $ \case
    PNothingData -> ptrue
    PJustData y -> time x #< time y

-- Whether the first lower bound is at or below the second.
lowerLE :: Term (PMaybeData PPosixTime) -> Term (PMaybeData PPosixTime) -> Term PBool
lowerLE a b = pmatch a $ \case
  PNothingData -> ptrue
  PJustData x -> pmatch b $ \case
    PNothingData -> pfalse
    PJustData y -> time x #<= time y

-- Whether the first upper bound is at or below the second.
upperLE :: Term (PMaybeData PPosixTime) -> Term (PMaybeData PPosixTime) -> Term PBool
upperLE a b = pmatch b $ \case
  PNothingData -> ptrue
  PJustData y -> pmatch a $ \case
    PNothingData -> pfalse
    PJustData x -> time x #<= time y

minLower ::
  Term (PMaybeData PPosixTime) ->
  Term (PMaybeData PPosixTime) ->
  Term (PMaybeData PPosixTime)
minLower a b = pif (lowerLE a b) a b

maxLower ::
  Term (PMaybeData PPosixTime) ->
  Term (PMaybeData PPosixTime) ->
  Term (PMaybeData PPosixTime)
maxLower a b = pif (lowerLE a b) b a

minUpper ::
  Term (PMaybeData PPosixTime) ->
  Term (PMaybeData PPosixTime) ->
  Term (PMaybeData PPosixTime)
minUpper a b = pif (upperLE a b) a b

maxUpper ::
  Term (PMaybeData PPosixTime) ->
  Term (PMaybeData PPosixTime) ->
  Term (PMaybeData PPosixTime)
maxUpper a b = pif (upperLE a b) b a
