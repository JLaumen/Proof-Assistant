-- | The trusted kernel. Everything outside this module can only obtain a
-- 'Theorem' by applying the inference rules exported here.
module Racc.Logic.Kernel
  ( Theorem,
    assumptions,
    conclusion,
    KernelError (..),
    assume,
    trueIntro,
    falseElim,
    conjIntro,
    conjElimL,
    conjElimR,
    disjIntroL,
    disjIntroR,
    disjElim,
    impIntro,
    impElim,
  )
where

import Data.Set (Set)
import Data.Set qualified as Set
import Racc.Logic.Formula (Formula (..))

-- | A derivable sequent @assumptions ⊢ conclusion@. The constructor is
-- deliberately not exported.
data Theorem = Theorem
  { assumptions :: !(Set Formula),
    conclusion :: !Formula
  }
  deriving (Eq, Show)

-- | An inference rule applied to premises of the wrong shape.
data KernelError
  = NotAConjunction !Formula
  | NotAnImplication !Formula
  | NotBottom !Formula
  | PremiseMismatch !Formula !Formula
  | InvalidDisjElim !Formula !Formula !Formula
  deriving (Eq, Show)

-- | @a ⊢ a@
assume :: Formula -> Theorem
assume a = Theorem (Set.singleton a) a

-- | @⊢ ⊤@
trueIntro :: Theorem
trueIntro = Theorem Set.empty Top

-- | From @Γ ⊢ ⊥@ derive @Γ ⊢ a@.
falseElim :: Theorem -> Formula -> Either KernelError Theorem
falseElim (Theorem gamma c) a = case c of
  Bottom -> Right (Theorem gamma a)
  _ -> Left (NotBottom c)

-- | From @Γ ⊢ a@ and @Δ ⊢ b@ derive @Γ ∪ Δ ⊢ a ∧ b@.
conjIntro :: Theorem -> Theorem -> Theorem
conjIntro (Theorem gamma a) (Theorem delta b) =
  Theorem (Set.union gamma delta) (And a b)

-- | From @Γ ⊢ a ∧ b@ derive @Γ ⊢ a@.
conjElimL :: Theorem -> Either KernelError Theorem
conjElimL (Theorem gamma c) = case c of
  And a _ -> Right (Theorem gamma a)
  _ -> Left (NotAConjunction c)

-- | From @Γ ⊢ a ∧ b@ derive @Γ ⊢ b@.
conjElimR :: Theorem -> Either KernelError Theorem
conjElimR (Theorem gamma c) = case c of
  And _ b -> Right (Theorem gamma b)
  _ -> Left (NotAConjunction c)

-- | From @Γ ⊢ a@ derive @Γ ⊢ a ∨ b@.
disjIntroL :: Theorem -> Formula -> Theorem
disjIntroL (Theorem gamma a) b = Theorem gamma (Or a b)

-- | From @Γ ⊢ b@ derive @Γ ⊢ a ∨ b@.
disjIntroR :: Formula -> Theorem -> Theorem
disjIntroR a (Theorem gamma b) = Theorem gamma (Or a b)

-- | From @Γ ⊢ a ∨ b@, @Δ ⊢ a → c@ and @Σ ⊢ b → c@ derive @Γ ∪ Δ ∪ Σ ⊢ c@.
disjElim :: Theorem -> Theorem -> Theorem -> Either KernelError Theorem
disjElim (Theorem gamma f) (Theorem delta g) (Theorem sigma h) =
  case (f, g, h) of
    (Or a b, Implies a' c, Implies b' c')
      | a == a',
        b == b',
        c == c' ->
          Right (Theorem (Set.unions [gamma, delta, sigma]) c)
    _ -> Left (InvalidDisjElim f g h)

-- | From @Γ ⊢ b@ derive @Γ \\ {a} ⊢ a → b@. The formula @a@ need not occur in
-- @Γ@, which makes weakening admissible.
impIntro :: Formula -> Theorem -> Theorem
impIntro a (Theorem gamma b) = Theorem (Set.delete a gamma) (Implies a b)

-- | From @Γ ⊢ a → b@ and @Δ ⊢ a@ derive @Γ ∪ Δ ⊢ b@.
impElim :: Theorem -> Theorem -> Either KernelError Theorem
impElim (Theorem gamma f) (Theorem delta a') = case f of
  Implies a b
    | a == a' -> Right (Theorem (Set.union gamma delta) b)
    | otherwise -> Left (PremiseMismatch a a')
  _ -> Left (NotAnImplication f)
