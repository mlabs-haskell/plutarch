module Term (goldens) where

import Data.Kind (Type)
import Plutarch.Prelude
import Plutarch.Primitive.BuiltinFun qualified as BF
import Plutarch.Test.Golden
  ( Evaluation (Don'tEvaluateUPLC, EvaluateUPLC),
    debugGolden,
    internalGolden,
    releaseGolden,
  )
import TH.Data (PTheseData (PThatData, PTheseData, PThisData))
import Test.Tasty (TestTree, testGroup)

goldens :: TestTree
goldens =
  testGroup
    "Term"
    [ releaseGolden EvaluateUPLC "\\x -> (\\y -> y) ((\\z -> z) x)" "Term Case 1" case1,
      releaseGolden Don'tEvaluateUPLC "\\x -> force (delay x)" "Term Case 2" case2,
      releaseGolden Don'tEvaluateUPLC "(pif false 1 2) + (pif true 1 2)" "Term Case 3" case3,
      releaseGolden EvaluateUPLC "pif a then (b c) else (d e)" "Term Case 4" case4,
      releaseGolden EvaluateUPLC "sum 0 .. 9" "Term Case 5" case5,
      releaseGolden Don'tEvaluateUPLC "parallel let" "Term Case 6" case6,
      releaseGolden Don'tEvaluateUPLC "serial let" "Term Case 7" case7,
      internalGolden Don'tEvaluateUPLC "shared force in a case arm" "Term Case 8" case8,
      internalGolden Don'tEvaluateUPLC "shared force in a nested branch" "Term Case 9" case9,
      internalGolden EvaluateUPLC "unused parameter doesn't capture generated names" "Term Case 10" case10,
      internalGolden EvaluateUPLC "identity applied to more than one argument" "Term Case 11" case11,
      debugGolden EvaluateUPLC "Shared case handlers" "Term Case 12" case12,
      releaseGolden Don'tEvaluateUPLC "constant folding under a lambda" "Term Case 13" case13
    ]

-- Cases

-- Case 1: \x -> (\y -> y) ((\z -> z) x)
case1 :: Term (PInteger :~> PInteger)
case1 = plam1 $ \x -> plam1 id # (plam1 id # x)

-- Case 2: \x -> force (delay x)
case2 :: forall (a :: Type). Term (a :~> a)
case2 = plam1 $ \x -> pforce (pdelay x)

case3 :: Term PInteger
case3 =
  let f = plam1 $ \x -> pif x (pconstant 1) (pconstant 2)
   in (f # ptrue) #+ (f # pfalse)

case4 :: Term (PBool :~> PInteger)
case4 =
  let ten = pconstant 10
      twenty = pconstant 20
   in plam1 $ \b -> pif b (squares # ten # twenty) (sums # ten # twenty)
  where
    squares :: Term (PInteger :~> PInteger :~> PInteger)
    squares = plam2 $ \i j -> (square # i) #+ (square # j)
    sums :: Term (PInteger :~> PInteger :~> PInteger)
    sums = plam2 $ \i j -> (double # i) #+ (double # j)
    square :: Term (PInteger :~> PInteger)
    square = plam1 $ \x -> x #* x
    double :: Term (PInteger :~> PInteger)
    double = plam1 $ \x -> x #+ x

case5 :: Term PInteger
case5 = go # pconstant 0
  where
    go :: Term (PInteger :~> PInteger)
    go = pfix $ \self -> plam1 $ \i ->
      pif
        (i #== pconstant 10)
        (pconstant 0)
        (i #+ (self # (i #+ pconstant 1)))

case6 :: Term (PInteger :~> PInteger)
case6 = plam1 $ \x ->
  let squared = x #* x
      doubled = x #+ x
   in (doubled #+ squared) #+ (squared #+ doubled)

case7 :: Term (PInteger :~> PInteger)
case7 = plam1 $ \x ->
  let squareX = x #* x
      doubleSquareX = squareX #+ squareX
   in doubleSquareX #+ doubleSquareX

case8 :: Term (PBool :~> PBool :~> PData :~> PInteger)
case8 = plam3 $ \a b d ->
  let x = BF.punIData # d
   in pif
        a
        ((x #+ pconstant 1) #* (x #+ pconstant 2))
        (pif b (pconstant 0) (x #+ pconstant 3))

case9 :: Term (PBool :~> PBool :~> PBool :~> PData :~> PInteger)
case9 = plam4 $ \a b c d ->
  let x = BF.punIData # d
   in pif
        a
        (pif b ((x #+ pconstant 1) #* (x #+ pconstant 2)) (pconstant 0))
        (pif c (x #+ pconstant 3) (pconstant 0))

-- Regression test: a lambda parameter with no remaining uses (here `x4`, whose
-- only use collapses into an error) must not capture a generated name. The
-- expected result is 1000 + 1000 = 2000.
case10 :: Term PInteger
case10 = go # pconstant 5
  where
    go :: Term (PInteger :~> PInteger)
    go = plam1 $ \y ->
      let big = pconstant 1000
          f :: Term (PInteger :~> PInteger :~> PInteger :~> PInteger :~> PInteger)
          f = plam4 $ \x1 x2 x3 x4 ->
            pif
              (BF.pequalsInteger # big # y)
              (BF.paddInteger # x1 # (BF.paddInteger # x2 # (BF.paddInteger # x3 # (BF.paddInteger # x4 # perror))))
              big
       in (f # y # y # y # pconstant 7) #+ big

-- Regression test: applying the identity to more than one argument must not
-- drop the extra arguments. The expected result is 5 + 1 = 6.
case11 :: Term PInteger
case11 = identity # increment # pconstant 5
  where
    identity :: Term ((PInteger :~> PInteger) :~> PInteger :~> PInteger)
    identity = plam1 id
    increment :: Term (PInteger :~> PInteger)
    increment = plam1 (#+ pconstant 1)

case12 :: Term (PTheseData PInteger PInteger :~> PInteger)
case12 = plam1 $ \x -> pmatch x $ \case
  PThisData _ -> BF.pheadList # pconstant [2]
  PThatData _ -> BF.pheadList # pconstant [2]
  PTheseData i j -> pfromData i #+ pfromData j

-- Checks whether the external UPLC optimizer folds a closed builtin application.
-- It's under a lambda, so whole-program pre-evaluation can't fold it.
case13 :: Term (PInteger :~> PInteger)
case13 = plam1 $ \x -> x #+ (pconstant 1 #+ pconstant 2)
