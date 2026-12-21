-- | Backward reasoning: tactics replace a goal by subgoals, together with the
-- kernel inferences that turn proofs of the subgoals into a proof of the goal.
module Racc.Logic.Tactic
  ( Name,
    Goal (..),
    Tactic (..),
    Refinement (..),
    subgoals,
    runTactic,
    freshNames,
    TacticError (..),
    renderTacticError,
  )
where

import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Racc.Logic.Formula (Formula (..), prettyFormula, quoteFormula)
import Racc.Logic.Kernel
  ( KernelError,
    Theorem,
    assume,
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

-- | The name of a hypothesis.
type Name = Text

-- | Uniquely named hypotheses, in order of introduction, and a formula to prove.
data Goal = Goal
  { goalHypotheses :: ![(Name, Formula)],
    goalTarget :: !Formula
  }
  deriving (Eq, Show)

data Tactic
  = Intro !(Maybe Name)
  | Exact !Name
  | Assumption
  | Apply !Name
  | Split
  | LeftSide
  | RightSide
  | Destruct !Name !(Maybe (Name, Name))
  | Trivial
  | Exfalso
  | Have !(Maybe Name) !Formula
  deriving (Eq, Show)

-- | A result that still needs proofs of zero or more subgoals. This is the free
-- applicative over goals, so the number of theorems supplied always matches the
-- number of subgoals.
data Refinement a
  = Done a
  | Need !Goal (Refinement (Theorem -> a))
  deriving (Functor)

instance Applicative Refinement where
  pure = Done
  Done f <*> x = f <$> x
  Need goal f <*> x = Need goal (flip <$> f <*> x)

need :: Goal -> Refinement Theorem
need goal = Need goal (Done id)

subgoals :: Refinement a -> [Goal]
subgoals = \case
  Done _ -> []
  Need goal next -> goal : subgoals next

data TacticError
  = UnknownHypothesis !Name ![Name]
  | NameInUse !Name
  | NoMatchingHypothesis !Formula
  | HypothesisMismatch !Name !Formula !Formula
  | CannotApply !Name !Formula !Formula
  | CannotDestruct !Name !Formula
  | NothingToName !Name
  | GoalNotImplication !Formula
  | GoalNotConjunction !Formula
  | GoalNotDisjunction !Formula
  | GoalNotTop !Formula
  deriving (Eq, Show)

renderTacticError :: TacticError -> Text
renderTacticError = \case
  UnknownHypothesis name [] ->
    "There is no hypothesis '" <> name <> "'; this goal has no hypotheses."
  UnknownHypothesis name names ->
    "There is no hypothesis '" <> name <> "'. Available: " <> T.intercalate ", " names <> "."
  NameInUse name -> "The name '" <> name <> "' is already in use."
  NoMatchingHypothesis target -> "No hypothesis matches the goal " <> quoteFormula target <> "."
  HypothesisMismatch name f target ->
    hypothesis name f <> " does not match the goal " <> quoteFormula target <> "."
  CannotApply name f target ->
    hypothesis name f <> " does not lead to the goal " <> quoteFormula target <> "."
  CannotDestruct name f -> hypothesis name f <> " is not a conjunction, disjunction or ⊥."
  NothingToName name ->
    "Destructing '" <> name <> "' (⊥) closes the goal, so there is nothing to name."
  GoalNotImplication target -> "The goal " <> quoteFormula target <> " is not an implication (→)."
  GoalNotConjunction target -> "The goal " <> quoteFormula target <> " is not a conjunction (∧)."
  GoalNotDisjunction target -> "The goal " <> quoteFormula target <> " is not a disjunction (∨)."
  GoalNotTop target -> "The goal " <> quoteFormula target <> " is not ⊤."
  where
    hypothesis name f = "Hypothesis '" <> name <> " : " <> prettyFormula f <> "'"

-- | Apply a tactic to a goal. Tactics check their preconditions up front, so a
-- 'KernelError' in the result indicates a bug in this module.
runTactic :: Tactic -> Goal -> Either TacticError (Refinement (Either KernelError Theorem))
runTactic tactic goal@(Goal _ target) = case tactic of
  Intro name -> case target of
    Implies a b -> do
      body <- addHypothesis (nameOr goal name) a goal {goalTarget = b}
      Right (Right . impIntro a <$> need body)
    _ -> Left (GoalNotImplication target)
  Exact name -> do
    f <- findHypothesis name goal
    if f == target
      then Right (Done (Right (assume f)))
      else Left (HypothesisMismatch name f target)
  Assumption
    | target `elem` map snd (goalHypotheses goal) -> Right (Done (Right (assume target)))
    | otherwise -> Left (NoMatchingHypothesis target)
  Apply name -> do
    f <- findHypothesis name goal
    case premisesFor target f of
      Nothing -> Left (CannotApply name f target)
      Just premises -> Right (foldl' supply (Done (Right (assume f))) premises)
  Split -> case target of
    And a b -> Right ((\p q -> Right (conjIntro p q)) <$> prove a <*> prove b)
    _ -> Left (GoalNotConjunction target)
  LeftSide -> case target of
    Or a b -> Right (Right . (`disjIntroL` b) <$> prove a)
    _ -> Left (GoalNotDisjunction target)
  RightSide -> case target of
    Or a b -> Right (Right . disjIntroR a <$> prove b)
    _ -> Left (GoalNotDisjunction target)
  Destruct name names -> destruct name names goal
  Trivial -> case target of
    Top -> Right (Done (Right trueIntro))
    _ -> Left (GoalNotTop target)
  Exfalso -> Right ((`falseElim` target) <$> prove Bottom)
  Have name f -> do
    body <- addHypothesis (nameOr goal name) f goal
    Right ((\p q -> impElim (impIntro f q) p) <$> prove f <*> need body)
  where
    prove f = need goal {goalTarget = f}
    supply implication premise =
      (\p q -> p >>= (`impElim` q)) <$> implication <*> prove premise

-- | Eliminate the named hypothesis, replacing it by its immediate parts.
destruct ::
  Name ->
  Maybe (Name, Name) ->
  Goal ->
  Either TacticError (Refinement (Either KernelError Theorem))
destruct name names goal = do
  f <- findHypothesis name goal
  case f of
    And a b -> do
      let (x, y) = fromMaybe (freshNames goal) names
      body <- addHypothesis x a remaining >>= addHypothesis y b
      Right (useBoth f a b <$> need body)
    Or a b -> do
      let (x, y) = fromMaybe (fresh, fresh) names
      left <- addHypothesis x a remaining
      right <- addHypothesis y b remaining
      Right (useEither f a b <$> need left <*> need right)
    Bottom -> case names of
      Nothing -> Right (Done (falseElim (assume f) (goalTarget goal)))
      Just _ -> Left (NothingToName name)
    _ -> Left (CannotDestruct name f)
  where
    -- Generated names also avoid the removed hypothesis, so that a name does not
    -- silently change meaning from one goal to the next.
    fresh = fst (freshNames goal)
    remaining = goal {goalHypotheses = filter ((/= name) . fst) (goalHypotheses goal)}
    useEither f a b p q = disjElim (assume f) (impIntro a p) (impIntro b q)
    useBoth f a b p = do
      proofOfA <- conjElimL (assume f)
      proofOfB <- conjElimR (assume f)
      withoutA <- impElim (impIntro a (impIntro b p)) proofOfA
      impElim withoutA proofOfB

-- | The premises left to prove when using a formula to reach a target. Prefers
-- the fewest premises.
premisesFor :: Formula -> Formula -> Maybe [Formula]
premisesFor target f
  | f == target = Just []
  | Implies a b <- f = (a :) <$> premisesFor target b
  | otherwise = Nothing

hypothesisNames :: Goal -> [Name]
hypothesisNames = map fst . goalHypotheses

findHypothesis :: Name -> Goal -> Either TacticError Formula
findHypothesis name goal =
  maybe (Left (UnknownHypothesis name (hypothesisNames goal))) Right $
    lookup name (goalHypotheses goal)

addHypothesis :: Name -> Formula -> Goal -> Either TacticError Goal
addHypothesis name f goal
  | name `elem` hypothesisNames goal = Left (NameInUse name)
  | otherwise = Right goal {goalHypotheses = goalHypotheses goal <> [(name, f)]}

nameOr :: Goal -> Maybe Name -> Name
nameOr goal = fromMaybe (fst (freshNames goal))

-- | The first two of @h1@, @h2@, ... that no hypothesis has.
freshNames :: Goal -> (Name, Name)
freshNames goal = (x, y)
  where
    taken = Set.fromList (hypothesisNames goal)
    (x, next) = from 1
    (y, _) = from next

    from :: Int -> (Name, Int)
    from n
      | candidate `Set.member` taken = from (n + 1)
      | otherwise = (candidate, n + 1)
      where
        candidate = "h" <> T.pack (show n)
