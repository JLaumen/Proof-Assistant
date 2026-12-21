module ReplSpec (replTests) where

import Data.Text (Text)
import Data.Text qualified as T
import Racc.Repl (Animation (..), Repl, Step (..), handleLine, initialRepl, pace, screen, welcome)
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
        output @?= "",
      testCase "auto shows each goal with the steps that lead to it" $ do
        (repl, _) <- enter ["b -> a \\/ b -> a"]
        case handleLine Plain "auto" repl of
          Await _ _ (Animation _ frames _) _ ->
            map T.lines (drop 2 frames)
              @?= [ [ "Searching: goal 3 of 3  ✗ dead end",
                      "intro h1 ; intro h2",
                      "",
                      "  h1 : b",
                      "  h2 : a ∨ b",
                      "     ⊢ a"
                    ]
                  ]
          _ -> assertFailure "Expected an animation",
      testCase "auto says so when there is no proof" $ do
        (_, output) <- enter ["a \\/ ~a", "auto"]
        output @?= "\nerror: This goal has no constructive proof.\n\n",
      testCase "auto says so when it takes too long, and keeps the goal" $ do
        (repl, _) <- enter ["a -> a"]
        case handleLine Plain "auto" repl of
          Await _ _ _ (Continue next output) -> do
            output @?= "\nerror: auto gave up after 5 seconds.\n\n"
            screen Plain next
              @?= T.unlines
                [ "Goal (1 of 1)",
                  "   ⊢ a → a",
                  "",
                  "error: auto gave up after 5 seconds.",
                  ""
                ]
          _ -> assertFailure "Expected a time limit",
      testCase "auto shows its steps and the next goal when other goals remain" $ do
        (_, output) <- enter ["(a -> a) /\\ b", "split", "auto"]
        output
          @?= T.unlines
            ["", "Solved by: intro h1 ; exact h1", "", "Goal (1 of 1)", "   ⊢ b", ""],
      testCase "short animations are slow, and long ones skip frames" $ do
        pace [1 .. 10 :: Int] @?= (250, [1 .. 10])
        pace [1 .. 100 :: Int] @?= (100, [1 .. 100])
        let (delay, shown) = pace [1 .. 10000 :: Int]
        (delay, length shown) @?= (40, 250)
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
      Await _ _ (Animation _ _ next) _ -> follow line rest next
      Exit _ -> assertFailure (show line <> " ended the session")
