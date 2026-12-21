-- | Automatic proof search, based on the calculus G4ip. The search always ends,
-- and finds a proof whenever there is one.
--
-- Nothing here needs to be trusted: the result is a list of ordinary tactics.
module Racc.Logic.Search
  ( Frame (..),
    Verdict (..),
    search,
  )
where

import Control.Applicative (Alternative (..))
import Control.Monad (ap, join)
import Data.Foldable (asum, find, toList)
import Data.Set (Set)
import Data.Set qualified as Set
import Racc.Logic.Formula (Formula (..))
import Racc.Logic.Tactic
  ( Goal (..),
    Name,
    Tactic (..),
    freshNames,
    runTactic,
    subgoals,
  )

-- | A goal that the search looked at.
data Frame = Frame
  { frameGoal :: !Goal,
    -- | The steps that lead to the goal, latest first.
    frameSteps :: ![Tactic],
    -- | Whether there was nothing left to try.
    frameDeadEnd :: !Bool
  }
  deriving (Eq, Show)

data Verdict
  = -- | Tactics that solve the goal completely.
    Found ![Tactic]
  | -- | There is no proof.
    Unprovable
  | GaveUp
  deriving (Eq, Show)

-- | Search for a proof, looking at no more than the given number of goals.
search :: Int -> Goal -> ([Frame], Verdict)
search limit goal = go limit (solve (Node goal Set.empty []))
  where
    go :: Int -> Search Proof -> ([Frame], Verdict)
    go n = \case
      Fail -> ([], Unprovable)
      Result proof -> ([], Found (tactics (fst (prune proof))))
      Visit frame rest
        | n <= 0 -> ([], GaveUp)
        | otherwise -> let (frames, verdict) = go (n - 1) rest in (frame : frames, verdict)

-- | A computation that can fail, and reports the goals it visits along the way.
-- With '<|>', the second computation only runs if the first one fails.
data Search a
  = Visit !Frame (Search a)
  | Result a
  | Fail
  deriving (Functor)

instance Applicative Search where
  pure = Result
  (<*>) = ap

instance Monad Search where
  Visit frame rest >>= f = Visit frame (rest >>= f)
  Result x >>= f = f x
  Fail >>= _ = Fail

instance MonadFail Search where
  fail _ = Fail

instance Alternative Search where
  empty = Fail
  Visit frame rest <|> other = Visit frame (rest <|> other)
  Result x <|> _ = Result x
  Fail <|> other = other

-- | A tactic, with a proof of each of its subgoals.
data Proof = By !Tactic ![Proof]

tactics :: Proof -> [Tactic]
tactics (By tactic proofs) = tactic : concatMap tactics proofs

-- | Remove lemmas that turned out to be unnecessary. Also returns the names of the
-- hypotheses that are used.
prune :: Proof -> (Proof, Set Name)
prune (By tactic proofs) = case (tactic, map prune proofs) of
  (Have (Just name) _, [_, body])
    | name `Set.notMember` snd body -> body
  (_, pruned) -> (By tactic (map fst pruned), Set.unions (used : map snd pruned))
  where
    used = case tactic of
      Exact name -> Set.singleton name
      Apply name -> Set.singleton name
      Destruct name _ -> Set.singleton name
      _ -> Set.empty

data Node = Node
  { nodeGoal :: !Goal,
    -- | Implications that have been replaced by simpler hypotheses. Goals keep
    -- them, but using them again would make the search go in circles.
    nodeSpent :: !(Set Name),
    nodeSteps :: ![Tactic]
  }

spend :: Name -> Node -> Node
spend name node = node {nodeSpent = Set.insert name (nodeSpent node)}

-- | The subgoals after a tactic, if it applies.
refine :: Tactic -> Goal -> Maybe [Goal]
refine tactic = either (const Nothing) (Just . subgoals) . runTactic tactic

after :: Tactic -> Node -> Search [Node]
after tactic node = maybe Fail (pure . map next) (refine tactic (nodeGoal node))
  where
    next goal = node {nodeGoal = goal, nodeSteps = tactic : nodeSteps node}

solve :: Node -> Search Proof
solve node = case certainSteps node of
  next : _ -> Visit (frame False) next
  [] ->
    let options = choices node
     in Visit (frame (null options)) (join (asum options))
  where
    frame = Frame (nodeGoal node) (nodeSteps node)

-- | Apply a tactic and solve all of its subgoals.
continueWith :: Tactic -> Node -> Search Proof
continueWith tactic node = By tactic <$> (after tactic node >>= traverse solve)

-- | Steps that cannot turn a provable goal into an unprovable one, so that only the
-- first needs to be considered. Steps with a single subgoal come first.
certainSteps :: Node -> [Search Proof]
certainSteps node@(Node goal@(Goal hypotheses target) _ _) =
  [pure (By (Destruct name Nothing) []) | (name, Bottom) <- hypotheses]
    <> case target of
      Implies _ _ -> [continueWith (Intro (Just x)) node]
      _ -> pure <$> toList (evident goal)
    <> [continueWith (Destruct name (Just (x, y))) node | (name, And _ _) <- hypotheses]
    <> concat
      [ simplify name premise conclusion node
      | (name, premise, conclusion) <- implications node
      ]
    <> [continueWith Split node | And _ _ <- [target]]
    <> [ continueWith (Destruct name (Just (x, x))) node
       | (name, f@(Or _ _)) <- hypotheses,
         not (redundant goal f)
       ]
  where
    (x, y) = freshNames goal

-- | Replace an implication by its conclusion, or by simpler implications.
simplify :: Name -> Formula -> Formula -> Node -> [Search Proof]
simplify name premise conclusion node
  | Just proof <- evident goal {goalTarget = premise} =
      if conclusion == goalTarget goal
        then [pure (apply proof)]
        else [withLemmas [(conclusion, \_ _ -> apply proof)] rest]
  | otherwise = case premise of
      And a b ->
        [ withLemmas
            [ ( Implies a (Implies b conclusion),
                \x y -> intro x (intro y (apply (By Split [exact x, exact y])))
              )
            ]
            rest
        ]
      Or a b ->
        [ withLemmas
            [ (Implies a conclusion, \x _ -> intro x (apply (By LeftSide [exact x]))),
              (Implies b conclusion, \x _ -> intro x (apply (By RightSide [exact x])))
            ]
            rest
        ]
      _ -> []
  where
    goal = nodeGoal node
    rest = spend name node
    apply proof = By (Apply name) [proof]

-- | The ways to continue when no step is certain. If one succeeds, the others no
-- longer matter, and its result is the rest of the search.
choices :: Node -> [Search (Search Proof)]
choices node@(Node goal@(Goal _ target) _ _) =
  [pure <$> use name b node | (name, Implies _ b, c) <- implications node, c == target]
    <> [pure <$> continueWith side node | Or _ _ <- [target], side <- [LeftSide, RightSide]]
    <> [derive name b c | (name, Implies _ b, c) <- implications node, c /= target]
  where
    -- Once @c@ is proved, adding it as a hypothesis cannot hurt. So if the goal then
    -- fails, the other options would fail as well.
    derive name b c = do
      let lemma = Have (Just (fst (freshNames goal))) c
      [proveLemma, body] <- after lemma node
      proof <- use name b proveLemma
      pure ((\p -> By lemma [proof, p]) <$> solve (spend name body))

    -- Prove @c@ with @(a -> b) -> c@. While proving @a -> b@, only the weaker
    -- @b -> c@ is still needed.
    use name b proveConclusion = do
      [provePremise] <- after (Apply name) proveConclusion
      let weaker = Implies b (goalTarget (nodeGoal proveConclusion))
          proof x y = intro x (By (Apply name) [intro y (exact x)])
      By (Apply name) . pure <$> withLemmas [(weaker, proof)] (spend name provePremise)

-- | Solve a goal with extra hypotheses, leaving out those that would not help. Each
-- comes with its proof, which may use two fresh names.
withLemmas :: [(Formula, Name -> Name -> Proof)] -> Node -> Search Proof
withLemmas lemmas node = case lemmas of
  [] -> solve node
  (f, proof) : rest
    | redundant goal f -> withLemmas rest node
    | otherwise -> do
        let lemma = Have (Just x) f
        [_, body] <- after lemma node
        (\p -> By lemma [proof x y, p]) <$> withLemmas rest body
  where
    goal = nodeGoal node
    (x, y) = freshNames goal

-- | The implications that may still be used, with their premise and conclusion.
implications :: Node -> [(Name, Formula, Formula)]
implications (Node goal spent _) =
  [ (name, premise, conclusion)
  | (name, f@(Implies premise conclusion)) <- goalHypotheses goal,
    name `Set.notMember` spent,
    not (redundant goal f)
  ]

-- | Whether a hypothesis adds nothing to the others.
redundant :: Goal -> Formula -> Bool
redundant goal = \case
  Implies Bottom _ -> True
  Implies _ b -> known b
  Or a b -> known a || known b
  f -> known f
  where
    known f = f == Top || f `elem` map snd (goalHypotheses goal)

-- | A proof that only takes the target apart and looks up the pieces.
evident :: Goal -> Maybe Proof
evident goal@(Goal hypotheses target) =
  case find ((== target) . snd) hypotheses of
    Just (name, _) -> Just (exact name)
    Nothing -> case target of
      Top -> by Trivial
      And _ _ -> by Split
      Or _ _ -> by LeftSide <|> by RightSide
      Implies _ _ -> by (Intro (Just (fst (freshNames goal))))
      _ -> Nothing
  where
    by tactic = By tactic <$> (refine tactic goal >>= traverse evident)

intro :: Name -> Proof -> Proof
intro name proof = By (Intro (Just name)) [proof]

exact :: Name -> Proof
exact name = By (Exact name) []
