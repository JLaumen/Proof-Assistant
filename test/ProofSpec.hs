module ProofSpec (proofTests) where

import Control.Monad (foldM)
import Data.Set qualified as Set
import Data.Text (Text)
import Racc.Logic.Formula (Formula (..))
import Racc.Logic.Kernel (Theorem, assumptions, conclusion)
import Racc.Logic.Proof
  ( Outcome (..),
    Proof,
    ProofError (..),
    currentGoal,
    openGoalCount,
    script,
    start,
    step,
    stepAll,
    undo,
  )
import Racc.Logic.Tactic (Goal (..), Tactic (..), TacticError (..))
import Racc.Syntax.Command (ProofCommand (..), parseProofCommand)
import Racc.Syntax.Parser (parseFormula)
import Support (mustParse)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

proofTests :: TestTree
proofTests =
  testGroup
    "Tactics & Proofs"
    [ completeProofTests,
      hypothesisTests,
      failureTests,
      undoTests
    ]

completeProofTests :: TestTree
completeProofTests =
  testGroup
    "Complete proofs"
    [ proves "a -> True" ["intro", "trivial"],
      proves "a -> b -> a" ["intro", "intro", "assumption"],
      proves
        "(a -> b -> c) -> (a -> b) -> a -> c"
        ["intro f", "intro g", "intro x", "apply f", "exact x", "apply g", "exact x"],
      proves
        "(a /\\ b) -> (b /\\ a)"
        ["intro h", "destruct h x y", "split", "exact y", "exact x"],
      proves
        "(a \\/ b) -> (b \\/ a)"
        ["intro h", "destruct h x y", "right", "exact x", "left", "exact y"],
      proves
        "~a -> a -> b"
        ["intro", "intro", "exfalso", "apply h1", "exact h2"],
      proves "False -> a" ["intro h", "destruct h"],
      proves "a <-> a" ["split", "intro", "assumption", "intro", "assumption"],
      proves
        "(a -> b) -> (b -> c) -> a -> c"
        ["intro f", "intro g", "intro x", "have y : b", "apply f", "exact x", "apply g", "exact y"],
      proves
        "~~(a \\/ ~a)"
        ["intro h", "apply h", "right", "intro x", "apply h", "left", "exact x"],
      -- Both parts of the conjunction are the same formula, which is also
      -- assumed separately.
      proves
        "a -> a /\\ a -> a"
        ["intro", "intro", "destruct h2", "exact h4"]
    ]

hypothesisTests :: TestTree
hypothesisTests =
  testGroup
    "Hypotheses"
    [ testCase "generated names skip names in use" $ do
        proof <- run "a -> b -> c -> a" ["intro h2", "intro", "intro"]
        goalHypotheses (currentGoal proof)
          @?= [("h2", Var "a"), ("h1", Var "b"), ("h3", Var "c")],
      testCase "destructing a conjunction replaces it, without reusing its name" $ do
        proof <- run "a /\\ b -> c" ["intro", "destruct h1"]
        goalHypotheses (currentGoal proof) @?= [("h2", Var "a"), ("h3", Var "b")],
      testCase "the name of a destructed hypothesis can be reused explicitly" $ do
        proof <- run "a /\\ b -> c" ["intro h", "destruct h h x"]
        goalHypotheses (currentGoal proof) @?= [("h", Var "a"), ("x", Var "b")],
      testCase "destructing a disjunction opens one goal per side" $ do
        proof <- run "a \\/ b -> c" ["intro h", "destruct h x y"]
        currentGoal proof @?= Goal [("x", Var "a")] (Var "c")
        openGoalCount proof @?= 2,
      testCase "have proves the formula first, then adds it" $ do
        proof <- run "a -> b" ["intro x", "have y : a"]
        currentGoal proof @?= Goal [("x", Var "a")] (Var "a")
        openGoalCount proof @?= 2
        next <- advance proof "exact x"
        currentGoal next @?= Goal [("x", Var "a"), ("y", Var "a")] (Var "b")
        openGoalCount next @?= 1
    ]

failureTests :: TestTree
failureTests =
  testGroup
    "Failing tactics"
    [ failsWith "a" [] "exact h" (UnknownHypothesis "h" []),
      failsWith "a -> b" ["intro x"] "apply h" (UnknownHypothesis "h" ["x"]),
      failsWith "a -> b" ["intro x"] "exact x" (HypothesisMismatch "x" (Var "a") (Var "b")),
      failsWith "a -> b" ["intro x"] "apply x" (CannotApply "x" (Var "a") (Var "b")),
      failsWith "a -> b" ["intro x"] "assumption" (NoMatchingHypothesis (Var "b")),
      failsWith "a -> b" ["intro x"] "destruct x" (CannotDestruct "x" (Var "a")),
      failsWith "a -> b -> c" ["intro x"] "intro x" (NameInUse "x"),
      failsWith "a -> b" ["intro x"] "have x : b" (NameInUse "x"),
      failsWith "a /\\ b -> c" ["intro h"] "destruct h x x" (NameInUse "x"),
      failsWith "a -> b \\/ c -> d" ["intro x", "intro h"] "destruct h y x" (NameInUse "x"),
      failsWith "False -> a" ["intro h"] "destruct h x y" (NothingToName "h"),
      failsWith "a" [] "intro" (GoalNotImplication (Var "a")),
      failsWith "a" [] "split" (GoalNotConjunction (Var "a")),
      failsWith "a" [] "left" (GoalNotDisjunction (Var "a")),
      failsWith "a" [] "right" (GoalNotDisjunction (Var "a")),
      failsWith "a" [] "trivial" (GoalNotTop (Var "a"))
    ]

undoTests :: TestTree
undoTests =
  testGroup
    "Undo"
    [ testCase "there is nothing to undo at the start" $ do
        proof <- run "a" []
        maybe (pure ()) (const (assertFailure "Expected no earlier proof")) (undo proof),
      testCase "undo works across branching subgoals" $ do
        split <- run "(a /\\ b) -> (b /\\ a)" ["intro h", "split"]
        openGoalCount split @?= 2
        destructed <- advance split "destruct h x y"
        restored <- maybe (assertFailure "Expected an earlier proof") pure (undo destructed)
        currentGoal restored @?= currentGoal split
        openGoalCount restored @?= 2
        script restored @?= ["intro h", "split"]
        (theorem, _) <-
          complete restored ["destruct h x y", "exact y", "destruct h x y", "exact x"]
        formula <- mustParse parseFormula "(a /\\ b) -> (b /\\ a)"
        assumptions theorem @?= Set.empty
        conclusion theorem @?= formula,
      testCase "several tactics at once are one step, and only solve the current goal" $ do
        split <- run "(a -> a) /\\ b" ["split"]
        let steps = [("intro x", Intro (Just "x")), ("exact x", Exact "x")]
        case stepAll steps split of
          Right (Open solved) -> do
            currentGoal solved @?= Goal [] (Var "b")
            script solved @?= ["split", "intro x", "exact x"]
            fmap script (undo solved) @?= Just ["split"]
          _ -> assertFailure "Expected one open goal"
    ]

-- | The steps complete a proof of the formula, and are recorded as its script.
proves :: Text -> [Text] -> TestTree
proves source steps = testCase ("proves " <> show source) $ do
  formula <- mustParse parseFormula source
  (theorem, recorded) <- complete (start formula) steps
  assumptions theorem @?= Set.empty
  conclusion theorem @?= formula
  recorded @?= steps

-- | Run steps, the last of which must complete the proof. Returns the theorem and
-- the recorded script.
complete :: Proof -> [Text] -> IO (Theorem, [Text])
complete _ [] = assertFailure "The script ended before the proof was complete"
complete proof (s : rest) = do
  outcome <- apply proof s
  case (outcome, rest) of
    (Right (Open next), _) -> complete next rest
    (Right (Proved theorem recorded), []) -> pure (theorem, recorded)
    (Right (Proved _ _), _) -> assertFailure ("The proof was complete after " <> show s)
    (Left err, _) -> assertFailure (show s <> " failed: " <> show err)

-- | After the given steps, the last one fails with the given error.
failsWith :: Text -> [Text] -> Text -> TacticError -> TestTree
failsWith source steps lastStep expected =
  testCase (show lastStep <> " on " <> show source) $ do
    proof <- run source steps
    outcome <- apply proof lastStep
    case outcome of
      Left err -> err @?= TacticFailed expected
      Right _ -> assertFailure "Expected the tactic to fail"

run :: Text -> [Text] -> IO Proof
run source steps = do
  formula <- mustParse parseFormula source
  foldM advance (start formula) steps

advance :: Proof -> Text -> IO Proof
advance proof source = do
  outcome <- apply proof source
  case outcome of
    Right (Open next) -> pure next
    Right (Proved _ _) -> assertFailure (show source <> " completed the proof")
    Left err -> assertFailure (show source <> " failed: " <> show err)

apply :: Proof -> Text -> IO (Either ProofError Outcome)
apply proof source = do
  tactic <- mustParseTactic source
  pure (step source tactic proof)

mustParseTactic :: Text -> IO Tactic
mustParseTactic source = do
  command <- mustParse parseProofCommand source
  case command of
    Run tactic -> pure tactic
    _ -> assertFailure (show source <> " is not a tactic")
