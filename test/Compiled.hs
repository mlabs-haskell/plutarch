module Compiled (goldens) where

import Plutarch.Prelude
import Plutarch.Primitive.BuiltinFun qualified as BF
import Plutarch.Test.Golden (Evaluation (EvaluateUPLC), debugGolden, internalGolden, releaseGolden)
import TH.Data (PTheseData (PThatData, PTheseData, PThisData))
import Test.Tasty (TestTree, testGroup)

goldens :: TestTree
goldens =
  testGroup
    "Compiled"
    [ releaseGolden
        EvaluateUPLC
        "\\cond ifT ifF -> (compiled (\\cond' ifT' ifF' -> if cond' ifT' ifF') cond ifT ifF"
        "Compiled Case 1"
        case1,
      releaseGolden
        EvaluateUPLC
        "Builtin call over case"
        "Compiled Case 2"
        case2,
      debugGolden
        EvaluateUPLC
        "Non-affine lazy let-binding"
        "Compiled case 3"
        case3,
      internalGolden
        EvaluateUPLC
        "Shared force doesn't affect precompiled code"
        "Compiled Case 4"
        case4
    ]

-- Cases

-- Case 1: \cond ifT ifF -> (compiled (\cond' ifT' ifF' -> pif cond' ifT' ifF') cond ifT ifF
case1 ::
  Term (PBool :~> PInteger :~> PInteger :~> PInteger)
case1 = plam3 $ \cond ifT ifF -> pcompiled go # cond # ifT # ifF
  where
    go ::
      Term (PBool :~> PInteger :~> PInteger :~> PInteger)
    go = plam3 $ \cond' ifT' ifF' -> pif cond' ifT' ifF'

case2 ::
  Term (PAsData (PTheseData PByteString PInteger))
case2 =
  let fields = pcon . PBCons (pfundamental $ BF.piData # pconstant 42) . pcon $ PBNil
   in pvalidateData (BF.pconstrData # pconstant 1 # fields)

case3 :: Term (PTheseData PInteger PInteger :~> PInteger)
case3 = plam1 $ \x ->
  let square y = y #* y
   in pmatch x $ \case
        PThisData i -> square (pfromData i) #+ square (pfromData i)
        PThatData j -> square (pfromData j) #+ square (pfromData j)
        PTheseData i j -> square (pfromData i) #+ square (pfromData j)

-- Regression test: names inside precompiled code may share uniques with ours.
-- Sharing the force of our `y` must not rewrite the precompiled code's own
-- forces. The expected result is (100 + 1) * (100 + 2) + (7 + 7) = 10316.
case4 :: Term PInteger
case4 = go # ptrue # pfundamental (BF.piData # pconstant 7)
  where
    go :: Term (PBool :~> PData :~> PInteger)
    go = plam2 $ \c d ->
      let y = BF.punIData # d
       in pif
            c
            ((pcompiled inner # ptrue # pfalse # pfundamental (BF.piData # pconstant 100)) #+ (y #+ y))
            (pif c (y #+ pconstant 7) (pconstant 0))
    inner :: Term (PBool :~> PBool :~> PData :~> PInteger)
    inner = plam3 $ \a b d ->
      let x = BF.punIData # d
       in pif a ((x #+ pconstant 1) #* (x #+ pconstant 2)) (pif b (pconstant 0) (x #+ pconstant 3))
