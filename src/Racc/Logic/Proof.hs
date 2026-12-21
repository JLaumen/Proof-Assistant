-- | An interactive proof as a pure value.
module Racc.Logic.Proof
  ( Proof,
    start,
    currentGoal,
    openGoalCount,
    script,
    Outcome (..),
    step,
    stepAll,
    undo,
    ProofError (..),
    renderProofError,
  )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Racc.Logic.Formula (Formula, quoteFormula)
import Racc.Logic.Kernel (KernelError (..), Theorem, assumptions, conclusion)
import Racc.Logic.Tactic
  ( Goal (..),
    Refinement (..),
    Tactic,
    TacticError,
    renderTacticError,
    runTactic,
    subgoals,
  )

-- | An unfinished proof. It always has a current goal: a proof without open
-- goals is a 'Theorem'.
data Proof = Proof
  { -- | The goal that the next tactic applies to.
    currentGoal :: !Goal,
    -- | The goals after the current one, and how to finish and check the proof.
    remainder :: !(Refinement (Theorem -> Either ProofError Theorem)),
    -- | Applied steps, latest first.
    reversedScript :: ![Text],
    previous :: !(Maybe Proof)
  }

start :: Formula -> Proof
start f =
  Proof
    { currentGoal = Goal [] f,
      remainder = Done (verify f),
      reversedScript = [],
      previous = Nothing
    }

-- | The number of open goals, including the current one.
openGoalCount :: Proof -> Int
openGoalCount proof = 1 + length (subgoals (remainder proof))

-- | The applied steps in chronological order.
script :: Proof -> [Text]
script = reverse . reversedScript

data Outcome
  = Open !Proof
  | -- | The proved theorem and the script that proves it.
    Proved !Theorem ![Text]

data ProofError
  = TacticFailed !TacticError
  | KernelFailed !KernelError
  | UndischargedAssumptions !(Set Formula)
  | WrongConclusion !Formula !Formula
  deriving (Eq, Show)

-- | Apply a tactic to the current goal, recording the given text in the script.
step :: Text -> Tactic -> Proof -> Either ProofError Outcome
step source tactic proof = do
  refinement <- first TacticFailed (runTactic tactic (currentGoal proof))
  case finish <$> refinement <*> remainder proof of
    Need goal rest ->
      Right $
        Open
          proof
            { currentGoal = goal,
              remainder = rest,
              reversedScript = steps,
              previous = Just proof
            }
    Done result -> do
      theorem <- result
      Right (Proved theorem (reverse steps))
  where
    steps = source : reversedScript proof
    finish result continue = first KernelFailed result >>= continue

-- | Apply tactics one after another, as a single step for 'undo'. Tactics after the
-- end of the proof are ignored.
stepAll :: [(Text, Tactic)] -> Proof -> Either ProofError Outcome
stepAll steps proof = asOneStep <$> foldM next (Open proof) steps
  where
    next outcome (source, tactic) = case outcome of
      Open current -> step source tactic current
      Proved _ _ -> Right outcome
    asOneStep = \case
      Open result -> Open result {previous = Just proof}
      outcome -> outcome

-- | Check that a finished proof is closed and proves what was asked.
verify :: Formula -> Theorem -> Either ProofError Theorem
verify expected theorem
  | not (Set.null (assumptions theorem)) =
      Left (UndischargedAssumptions (assumptions theorem))
  | conclusion theorem /= expected = Left (WrongConclusion expected (conclusion theorem))
  | otherwise = Right theorem

-- | The proof before the latest step, if there was one.
undo :: Proof -> Maybe Proof
undo = previous

renderProofError :: ProofError -> Text
renderProofError = \case
  TacticFailed err -> renderTacticError err
  KernelFailed err -> "The kernel rejected the proof: " <> renderKernelError err
  UndischargedAssumptions open ->
    "The kernel rejected the proof: it still assumes "
      <> T.intercalate ", " (map quoteFormula (Set.toList open))
      <> "."
  WrongConclusion expected actual ->
    "The kernel rejected the proof: it proves "
      <> quoteFormula actual
      <> " instead of "
      <> quoteFormula expected
      <> "."

renderKernelError :: KernelError -> Text
renderKernelError = \case
  NotAConjunction f -> quoteFormula f <> " is not a conjunction."
  NotAnImplication f -> quoteFormula f <> " is not an implication."
  NotBottom f -> quoteFormula f <> " is not ⊥."
  PremiseMismatch expected actual ->
    "the implication expects "
      <> quoteFormula expected
      <> ", but got "
      <> quoteFormula actual
      <> "."
  InvalidDisjElim f g h ->
    "cannot eliminate "
      <> quoteFormula f
      <> " using "
      <> quoteFormula g
      <> " and "
      <> quoteFormula h
      <> "."
