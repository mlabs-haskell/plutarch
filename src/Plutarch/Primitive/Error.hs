module Plutarch.Primitive.Error
  ( pfail,
    passert,
  )
where

import Control.Monad.Reader (ask)
import Data.Kind (Type)
import Plutarch.Backend.Term
  ( PDelayed,
    Term (Term),
    TermEnv (TermEnv),
    TracingMode (NoTracing),
    asRawTerm,
  )
import Plutarch.Primitive.BuiltinFun (ptrace)
import Plutarch.Primitive.DerivedFun (pif, ptrue)
import Plutarch.Primitive.Representation (PlutarchType, (#))
import Plutarch.Primitive.Singular (PBool, PString)
import Plutarch.Primitive.Term (pdelay, perror, pforce)

-- | Fails, tracing the message unless tracing is off.
--
-- @since 2.0.0
pfail ::
  forall (a :: Type).
  (PlutarchType a) =>
  Term PString ->
  Term a
pfail msg = Term $ do
  TermEnv mode _ _ <- ask
  asRawTerm $ case mode of
    NoTracing -> perror
    -- The error is delayed, as builtin arguments are evaluated before the
    -- builtin is applied: a plain 'perror' would fail before the trace.
    _ -> pforce (ptrace @(PDelayed a) # msg # pdelay perror)

-- | True if the condition holds. Otherwise fails with the message, as
-- 'pfail'.
--
-- @since 2.0.0
passert :: Term PString -> Term PBool -> Term PBool
passert msg b = pif b ptrue (pfail msg)
