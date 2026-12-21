-- | Generators and helpers shared by the tests.
module Support (ArbFormula (..), ArbTactic (..), mustParse) where

import Data.Text (Text)
import Racc.Logic.Formula (Formula (..))
import Racc.Logic.Tactic (Name, Tactic (..))
import Test.Tasty.HUnit (assertFailure)
import Test.Tasty.QuickCheck (Arbitrary (..), Arbitrary1 (..), Gen, elements, oneof, sized)

newtype ArbFormula = ArbFormula Formula
  deriving (Eq, Show)

instance Arbitrary ArbFormula where
  arbitrary = ArbFormula <$> sized genFormula

genFormula :: Int -> Gen Formula
genFormula n
  | n <= 0 =
      oneof
        [ pure Top,
          pure Bottom,
          Var <$> elements ["a", "b", "c", "P", "Q1", "foo_bar", "x'"]
        ]
  | otherwise =
      let half = n `div` 2
       in oneof
            [ genFormula 0,
              And <$> genFormula half <*> genFormula half,
              Or <$> genFormula half <*> genFormula half,
              Implies <$> genFormula half <*> genFormula half
            ]

newtype ArbTactic = ArbTactic Tactic
  deriving (Eq, Show)

instance Arbitrary ArbTactic where
  arbitrary =
    ArbTactic
      <$> oneof
        [ Intro <$> liftArbitrary name,
          Exact <$> name,
          Apply <$> name,
          Destruct <$> name <*> liftArbitrary ((,) <$> name <*> name),
          Have <$> liftArbitrary name <*> sized genFormula,
          elements [Assumption, Split, LeftSide, RightSide, Trivial, Exfalso]
        ]

name :: Gen Name
name = elements ["h", "h1", "x'", "split", "_y"]

mustParse :: (Show e) => (Text -> Either e a) -> Text -> IO a
mustParse parser source =
  either (assertFailure . (("Cannot parse " <> show source <> ": ") <>) . show) pure (parser source)
