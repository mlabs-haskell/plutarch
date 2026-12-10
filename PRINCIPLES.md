# Plutarch 2.0 principles

Fundamental principles that guide the design of Plutarch 2.0.

## 1. Correctness over performance gains

An optimization must never change whether a script succeeds, or what it returns.
In particular, it must never make code fail (or loop) where the source program
wouldn't, e.g. by evaluating a partial computation on a path that never uses it.

Optimizations should be correct by construction: they must not be flaky or rely
on unverified assumptions. Whenever an analysis can't be sure that a
transformation is safe, it should fall back to the safe option, even if that
costs performance.

## 2. UPLC optimizations are a black box

Plutus's own UPLC optimizations (run via `optimizeUplc` when external
optimizations are enabled) are a bonus, not something we rely on. They can be
turned off (`OnlyInternal`), and their heuristics may change between plutus-core
versions.

Thus, the code we generate must be reasonable and sufficiently optimized on its
own, without the external UPLC optimizations enabled. Tests of our own code
generation should not run them either (see `internalGolden`), so that the
optimizations don't hide what we produce.
