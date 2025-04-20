module Racc.Logic.Formula
  ( Formula (..),
    prettyFormula,
    quoteFormula,
  )
where

import Data.Text (Text)
import Data.Text qualified as T

-- | Intuitionistic propositional logic formulas.
-- Negation (@¬a@) is @Implies a Bottom@, and bi-implication (@a ↔ b@) is
-- @And (Implies a b) (Implies b a)@.
data Formula
  = And !Formula !Formula
  | Or !Formula !Formula
  | Implies !Formula !Formula
  | Top
  | Bottom
  | Var !Text
  deriving (Eq, Ord)

instance Show Formula where
  show = T.unpack . prettyFormula

-- | Pretty-print a formula with Unicode connectives and minimal parentheses.
-- The result parses back to the same formula.
prettyFormula :: Formula -> Text
prettyFormula = prettyAt 0

-- | A pretty-printed formula in quotes, for use in messages.
quoteFormula :: Formula -> Text
quoteFormula f = "'" <> prettyFormula f <> "'"

-- | Pretty-print in a context that requires at least the given precedence:
-- 1 for @→@, 2 for @∨@, 3 for @∧@ and 4 for @¬@.
prettyAt :: Int -> Formula -> Text
prettyAt context = \case
  Top -> "⊤"
  Bottom -> "⊥"
  Var name -> name
  Implies a Bottom -> "¬" <> prettyAt 4 a
  Implies a b -> infixAt 1 (prettyAt 2 a <> " → " <> prettyAt 1 b)
  Or a b -> infixAt 2 (prettyAt 2 a <> " ∨ " <> prettyAt 3 b)
  And a b -> infixAt 3 (prettyAt 3 a <> " ∧ " <> prettyAt 4 b)
  where
    infixAt :: Int -> Text -> Text
    infixAt precedence body
      | precedence < context = "(" <> body <> ")"
      | otherwise = body
