-- | @since 2.0.0
module Plutarch.Unsafe
  ( -- * 'Term' wrapper
    BackendTerm.SomeTerm,
    BackendTerm.toSomeTerm,

    -- * Unsafe 'Term' construction
    PrimTerm.punsafeCase,
    PrimTerm.punsafeConstr,
    PrimTerm.punsafeCoerce,

    -- * Unsafe representation conversions
    Representation.punsafeSecondary,
    Representation.punsafeTranslate,

    -- * Unsafe 'PBList' operations
    List.punsafeHead,
    List.punsafeTail,
    List.punsafeUncons,
    List.punsafeIndex,

    -- * Unsafe 'PBArray' operations
    Array.punsafeIndexArray,
    Array.punsafeMultiIndexArray,

    -- * Unsafe 'PMaybe' operations
    Maybe.punsafeFromJust,

    -- * Unsafe 'PMaybeData' operations
    MaybeData.punsafeFromJustData,

    -- * Unsafe ledger construction
    AssocMap.punsafeMapFromList,
    Value.punsafeValue,

    -- * Unsafe 'Positive' construction
    Liftable.unsafeMkPositive,

    -- * Unsafe 'PRational' construction
    Ratio.punsafeRational,
  )
where

import Plutarch.Backend.Term qualified as BackendTerm
import Plutarch.LedgerApi.AssocMap qualified as AssocMap
import Plutarch.LedgerApi.MaybeData qualified as MaybeData
import Plutarch.LedgerApi.Value qualified as Value
import Plutarch.Prelude.Array qualified as Array
import Plutarch.Prelude.List qualified as List
import Plutarch.Prelude.Maybe qualified as Maybe
import Plutarch.Prelude.Ratio qualified as Ratio
import Plutarch.Primitive.Liftable qualified as Liftable
import Plutarch.Primitive.Representation qualified as Representation
import Plutarch.Primitive.Term qualified as PrimTerm
