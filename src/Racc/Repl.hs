-- | The interactive loop as a pure function from input lines to output.
module Racc.Repl
  ( Repl,
    initialRepl,
    prompt,
    Step (..),
    handleLine,
    handleEnd,
  )
where

import Data.Text (Text)
import Data.Text qualified as T
import Racc.Diagnostic (Diagnostic, renderDiagnostic)
import Racc.Logic.Formula (prettyFormula)
import Racc.Logic.Kernel (Theorem, conclusion)
import Racc.Logic.Proof
  ( Outcome (..),
    Proof,
    currentGoal,
    openGoalCount,
    renderProofError,
    start,
    step,
    undo,
  )
import Racc.Logic.Tactic (Goal (..))
import Racc.Style (Style, accent, bold, failure, success)
import Racc.Syntax.Command
  ( Meta (..),
    ProofCommand (..),
    TopCommand (..),
    metaNames,
    parseProofCommand,
    parseTopCommand,
    proofCommandHelp,
  )

data Repl
  = Idle
  | Proving !Proof

initialRepl :: Repl
initialRepl = Idle

prompt :: Repl -> Text
prompt = \case
  Idle -> "racc> "
  Proving _ -> "proof> "

-- | What to print, and whether to go on.
data Step
  = Continue !Repl !Text
  | Exit !Text

handleLine :: Style -> Text -> Repl -> Step
handleLine style line repl = case repl of
  Idle
    | blank -> Continue Idle ""
    | otherwise -> either rejected runTop (parseTopCommand line)
  Proving proof
    | blank -> showProof style proof
    | otherwise ->
        either rejected (runProof style source proof) (parseProofCommand line)
  where
    source = T.strip line
    blank = T.null source

    rejected :: Diagnostic -> Step
    rejected = Continue repl . block . renderDiagnostic style line

    runTop :: TopCommand -> Step
    runTop = \case
      Prove formula -> showProof style (start formula)
      TopMeta Help -> Continue Idle (block formulaHelp)
      TopMeta Quit -> Exit "Goodbye!\n"

-- | What to print when the input ends.
handleEnd :: Repl -> Text
handleEnd = \case
  Idle -> "\nGoodbye!\n"
  Proving _ -> "\nProof aborted.\nGoodbye!\n"

runProof :: Style -> Text -> Proof -> ProofCommand -> Step
runProof style source proof = \case
  Run tactic -> case step source tactic proof of
    Left err -> failed (renderProofError err)
    Right (Open next) -> showProof style next
    Right (Proved theorem steps) -> Continue Idle (block (renderProved style theorem steps))
  Undo -> maybe (failed "There is no step to undo.") (showProof style) (undo proof)
  ProofMeta Help -> Continue (Proving proof) (block proofHelp)
  ProofMeta Quit -> Continue Idle (block "Proof aborted.")
  where
    failed message =
      Continue (Proving proof) (block (failure style "error:" <> " " <> message))

showProof :: Style -> Proof -> Step
showProof style proof = Continue (Proving proof) (block (renderProof style proof))

renderProof :: Style -> Proof -> Text
renderProof style proof =
  T.intercalate "\n" ([header] <> map hypothesis hypotheses <> [turnstile])
  where
    Goal hypotheses goal = currentGoal proof
    header = bold style "Goal" <> " (1 of " <> T.pack (show (openGoalCount proof)) <> ")"
    width = foldl' max 0 (map (T.length . fst) hypotheses)
    hypothesis (name, f) =
      "  " <> accent style (T.justifyLeft width ' ' name) <> " : " <> prettyFormula f
    turnstile = "  " <> accent style "⊢" <> " " <> prettyFormula goal

renderProved :: Style -> Theorem -> [Text] -> Text
renderProved style theorem steps =
  T.intercalate
    "\n"
    [ success style "Proof completed!",
      "Theorem: ⊢ " <> prettyFormula (conclusion theorem),
      "Script:  " <> T.intercalate " ; " steps
    ]

-- | Set output apart from the surrounding prompts.
block :: Text -> Text
block text = "\n" <> text <> "\n\n"

formulaHelp :: Text
formulaHelp =
  T.intercalate
    "\n"
    [ "Enter a formula to prove it. From tightest to loosest binding:",
      table
        [ ("~a", "¬a      negation, short for a -> False"),
          ("a /\\ b", "a ∧ b   conjunction, left-associative"),
          ("a \\/ b", "a ∨ b   disjunction, left-associative"),
          ("a -> b", "a → b   implication, right-associative"),
          ("a <-> b", "a ↔ b   bi-implication, short for (a -> b) /\\ (b -> a)")
        ],
      "Atoms are True (⊤), False (⊥), names such as a, P or x1, and (a).",
      "",
      metaHelp "exit"
    ]

proofHelp :: Text
proofHelp =
  T.intercalate
    "\n"
    [ "Tactics apply to the current goal. Parts in [brackets] are optional.",
      table proofCommandHelp,
      "",
      metaHelp "abort the current proof"
    ]

metaHelp :: Text -> Text
metaHelp quit = table [row Help "show this message", row Quit quit]
  where
    row command summary =
      let (full, short) = metaNames command in (full <> ", " <> short, summary)

table :: [(Text, Text)] -> Text
table rows = T.intercalate "\n" [entry left right | (left, right) <- rows]
  where
    width = foldl' max 0 (map (T.length . fst) rows)
    entry left right = "  " <> T.justifyLeft width ' ' left <> "   " <> right
