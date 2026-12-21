module SearchSpec (searchTests) where

import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Racc.Logic.Formula (Formula (..))
import Racc.Logic.Kernel (assumptions, conclusion)
import Racc.Logic.Proof (Outcome (..), start, stepAll)
import Racc.Logic.Search (Frame (..), Verdict (..), search)
import Racc.Logic.Tactic (Goal (..), Tactic)
import Racc.Syntax.Parser (parseFormula)
import Support (ArbFormula (..), mustParse)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (Property, counterexample, discard, property, testProperty, (===))

searchTests :: TestTree
searchTests =
  testGroup
    "Proof search"
    [ testGroup "Provable" (map provable theorems),
      testGroup "Unprovable" (map unprovable nonTheorems),
      testCase "gives up at the limit, after that many goals" $ do
        formula <- mustParse parseFormula "(a -> b) -> (b -> c) -> a -> c"
        let (frames, verdict) = search 2 (Goal [] formula)
        verdict @?= GaveUp
        length frames @?= 2,
      testCase "shows where the search got stuck" $ do
        let (frames, verdict) = search 100 (Goal [] (Or (Var "a") (Var "b")))
        verdict @?= Unprovable
        map frameDeadEnd frames @?= [False, True, True],
      testProperty "whatever it finds is a proof" $ \(ArbFormula f) ->
        case snd (search 2000 (Goal [] f)) of
          Found tactics -> checks f tactics
          _ -> property True,
      -- Glivenko's theorem gives an independent criterion for provability.
      testProperty "proves the double negation of exactly the classical theorems" $
        \(ArbFormula f) ->
          case snd (search 2000 (Goal [] (Implies (Implies f Bottom) Bottom))) of
            GaveUp -> discard
            verdict -> (verdict /= Unprovable) === classical f,
      testProperty "never proves what is classically false" $ \(ArbFormula f) ->
        case snd (search 2000 (Goal [] f)) of
          Found _ -> classical f
          _ -> True
    ]

theorems :: [Text]
theorems =
  [ "((((a -> b) -> a) -> a) -> b) -> b",
    "~(a <-> ~a)",
    "~~(a \\/ ~a)",
    "(a -> b -> c) -> (a -> b) -> a -> c",
    "a /\\ (b \\/ c) <-> a /\\ b \\/ a /\\ c",
    "~(a \\/ b) <-> ~a /\\ ~b",
    "~~~a -> ~a",
    "(a \\/ b -> c) <-> (a -> c) /\\ (b -> c)",
    "(a -> b) -> ~b -> ~a",
    "~~(a -> b) -> ~~a -> ~~b",
    "(~~a -> ~~b) -> ~~(a -> b)",
    "(a \\/ (a -> b) -> b) -> b",
    "(True -> a) -> a",
    "((a -> b) -> c) -> b -> c"
  ]

nonTheorems :: [Text]
nonTheorems =
  [ "a",
    "False",
    "a \\/ ~a",
    "~~a -> a",
    "((a -> b) -> a) -> a",
    "~a \\/ ~~a",
    "(a -> b) \\/ (b -> a)",
    "~(a /\\ b) -> ~a \\/ ~b",
    "(a -> b \\/ c) -> (a -> b) \\/ (a -> c)",
    "(~b -> ~a) -> a -> b"
  ]

provable :: Text -> TestTree
provable source = testCase (show source) $ do
  formula <- mustParse parseFormula source
  case snd (search 1000 (Goal [] formula)) of
    Found tactics -> assertBool ("Not a proof: " <> show tactics) (isProof formula tactics)
    verdict -> assertFailure (show verdict)

unprovable :: Text -> TestTree
unprovable source = testCase (show source) $ do
  formula <- mustParse parseFormula source
  snd (search 1000 (Goal [] formula)) @?= Unprovable

checks :: Formula -> [Tactic] -> Property
checks formula tactics = counterexample (show tactics) (isProof formula tactics)

isProof :: Formula -> [Tactic] -> Bool
isProof formula tactics =
  case stepAll [("", tactic) | tactic <- tactics] (start formula) of
    Right (Proved theorem script) ->
      conclusion theorem == formula
        && Set.null (assumptions theorem)
        && length script == length tactics
    _ -> False

-- | Whether a formula is true in every row of its truth table.
classical :: Formula -> Bool
classical formula = all (`holds` formula) (Set.powerSet (variables formula))

variables :: Formula -> Set Text
variables = \case
  And a b -> variables a <> variables b
  Or a b -> variables a <> variables b
  Implies a b -> variables a <> variables b
  Top -> Set.empty
  Bottom -> Set.empty
  Var name -> Set.singleton name

holds :: Set Text -> Formula -> Bool
holds true = \case
  And a b -> holds true a && holds true b
  Or a b -> holds true a || holds true b
  Implies a b -> not (holds true a) || holds true b
  Top -> True
  Bottom -> False
  Var name -> name `Set.member` true
