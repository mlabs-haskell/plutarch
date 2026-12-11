module Term (goldens) where

import Data.Kind (Type)
import Plutarch.Prelude
import Plutarch.Primitive.BuiltinFun qualified as BF
import Plutarch.Test.Golden
  ( Evaluation (Don'tEvaluateUPLC, EvaluateUPLC),
    debugGolden,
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
      debugGolden EvaluateUPLC "Shared case handlers" "Term Case 8" case8,
      releaseGolden Don'tEvaluateUPLC "constant folding under a lambda" "Term Case 9" case9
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

case8 :: Term (PTheseData PInteger PInteger :~> PInteger)
case8 = plam1 $ \x -> pmatch x $ \case
  PThisData _ -> BF.pheadList # pconstant [2]
  PThatData _ -> BF.pheadList # pconstant [2]
  PTheseData i j -> pfromData i #+ pfromData j

-- Checks whether the external UPLC optimizer folds a closed builtin application.
-- It's under a lambda, so whole-program pre-evaluation can't fold it.
case9 :: Term (PInteger :~> PInteger)
case9 = plam1 $ \x -> x #+ (pconstant 1 #+ pconstant 2)
