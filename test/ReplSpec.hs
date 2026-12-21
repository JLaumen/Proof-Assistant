module ReplSpec (replTests) where

import Data.Text (Text)
import Data.Text qualified as T
import Racc.Repl (Repl, Step (..), handleLine, initialRepl, screen, welcome)
import Racc.Style (Style (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

replTests :: TestTree
replTests =
  testGroup
    "Prompt"
    [ testCase "formulas are aligned, whatever the length of the names" $ do
        (repl, _) <- enter ["a /\\ b -> c -> b", "intro h", "intro long"]
        screen Plain repl @?= T.unlines goalLines,
      testCase "an error on the screen leaves the goal visible" $ do
        (repl, _) <- enter ["a /\\ b -> c -> b", "intro h", "intro long", "split"]
        screen Plain repl
          @?= T.unlines (goalLines <> ["error: The goal 'b' is not a conjunction (∧).", ""]),
      testCase "an error in a transcript does not repeat the goal" $ do
        (_, output) <- enter ["a", "split"]
        output @?= "\nerror: The goal 'a' is not a conjunction (∧).\n\n",
      testCase "the screen shows only the result after a proof" $ do
        (repl, _) <- enter ["True", "trivial"]
        screen Plain repl
          @?= T.unlines
            ["Proof completed!", "Theorem: ⊢ ⊤", "Script:  trivial", "", welcome, ""],
      testCase "a blank line keeps the last message on the screen" $ do
        (proved, _) <- enter ["True", "trivial"]
        (blank, output) <- enter ["True", "trivial", "", " "]
        screen Plain blank @?= screen Plain proved
        output @?= ""
    ]
  where
    goalLines =
      [ "Goal (1 of 1)",
        "  h    : a ∧ b",
        "  long : c",
        "       ⊢ b",
        ""
      ]

-- | The state after entering some lines, and what the last one printed.
enter :: [Text] -> IO (Repl, Text)
enter = go initialRepl ""
  where
    go repl output = \case
      [] -> pure (repl, output)
      line : rest -> follow line rest (handleLine Plain line repl)
    follow line rest = \case
      Continue next output -> go next output rest
      Exit _ -> assertFailure (show line <> " ended the session")
