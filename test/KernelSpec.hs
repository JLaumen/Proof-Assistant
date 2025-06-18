module KernelSpec (kernelTests) where

import Data.Set qualified as Set
import Racc.Logic.Formula (Formula (..))
import Racc.Logic.Kernel
  ( KernelError (..),
    assume,
    assumptions,
    conclusion,
    conjElimL,
    conjElimR,
    conjIntro,
    disjElim,
    disjIntroL,
    disjIntroR,
    falseElim,
    impElim,
    impIntro,
    trueIntro,
  )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

kernelTests :: TestTree
kernelTests =
  testGroup
    "Logic Kernel"
    [ testCase "assume and trueIntro" $ do
        let thA = assume (Var "a")
        assumptions thA @?= Set.singleton (Var "a")
        conclusion thA @?= Var "a"
        assumptions trueIntro @?= Set.empty
        conclusion trueIntro @?= Top,
      testCase "conjunction intro and elim" $ do
        let thAB = conjIntro (assume (Var "a")) (assume (Var "b"))
        conclusion thAB @?= And (Var "a") (Var "b")
        assumptions thAB @?= Set.fromList [Var "a", Var "b"]
        (conclusion <$> conjElimL thAB) @?= Right (Var "a")
        (conclusion <$> conjElimR thAB) @?= Right (Var "b")
        conjElimL trueIntro @?= Left (NotAConjunction Top)
        conjElimR trueIntro @?= Left (NotAConjunction Top),
      testCase "disjunction intro and elim" $ do
        let a = Var "a"
            b = Var "b"
            c = Var "c"
            thOr = assume (Or a b)
            thAC = impIntro a (assume c)
            thBC = impIntro b (assume c)
        conclusion (disjIntroL (assume a) b) @?= Or a b
        conclusion (disjIntroR a (assume b)) @?= Or a b
        case disjElim thOr thAC thBC of
          Left err -> fail ("Unexpected error: " <> show err)
          Right thC -> do
            conclusion thC @?= c
            assumptions thC @?= Set.fromList [Or a b, c]
        disjElim trueIntro thAC thBC @?= Left (InvalidDisjElim Top (Implies a c) (Implies b c)),
      testCase "implication intro supports weakening (unused assumption)" $ do
        let a = Var "a"
            b = Var "b"
            thATop = impIntro a trueIntro
            thK = impIntro a (impIntro b (assume a))
        assumptions thATop @?= Set.empty
        conclusion thATop @?= Implies a Top
        assumptions thK @?= Set.empty
        conclusion thK @?= Implies a (Implies b a),
      testCase "implication elim valid and error paths" $ do
        let a = Var "a"
            b = Var "b"
            thImp = assume (Implies a b)
            thA = assume a
            thB = assume b
        case impElim thImp thA of
          Left err -> fail ("Unexpected error: " <> show err)
          Right res -> do
            conclusion res @?= b
            assumptions res @?= Set.fromList [Implies a b, a]
        impElim thImp thB @?= Left (PremiseMismatch a b)
        impElim thA thB @?= Left (NotAnImplication a),
      testCase "falseElim valid and error paths" $ do
        let a = Var "a"
        (conclusion <$> falseElim (assume Bottom) a) @?= Right a
        falseElim trueIntro a @?= Left (NotBottom Top)
    ]
