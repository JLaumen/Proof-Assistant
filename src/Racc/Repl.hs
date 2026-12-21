-- | The interactive loop as a pure function from input lines to output.
module Racc.Repl
  ( Repl,
    initialRepl,
    prompt,
    Step (..),
    Animation (..),
    handleLine,
    handleEnd,
    pace,
    screen,
    welcome,
  )
where

import Data.Foldable (toList)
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
    stepAll,
    undo,
  )
import Racc.Logic.Search (Frame (..), Verdict (..), search)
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
    renderTactic,
  )

-- | What is going on, and the last message about it.
data Repl = Repl !Mode !(Maybe Text)

data Mode
  = Idle
  | Proving !Proof

initialRepl :: Repl
initialRepl = Repl Idle Nothing

prompt :: Repl -> Text
prompt (Repl mode _) = case mode of
  Idle -> "racc> "
  Proving _ -> "proof> "

data Step
  = -- | The new state, and what to print if the output scrolls by.
    Continue !Repl !Text
  | -- | Something that can take long: the number of seconds to wait for it, a screen
    -- to show meanwhile, the result, and what to do if it is not ready in time.
    Await !Int !Text Animation !Step
  | -- | The last words.
    Exit !Text

-- | Screens to show for a number of milliseconds each, and what to do afterwards.
data Animation = Animation !Int ![Text] !Step

handleLine :: Style -> Text -> Repl -> Step
handleLine style line repl@(Repl mode _)
  | T.null source = Continue repl (transcript (goalOf style mode))
  | otherwise = case mode of
      Idle -> either rejected runTop (parseTopCommand line)
      Proving proof ->
        either rejected (runProof style source proof) (parseProofCommand line)
  where
    source = T.strip line

    rejected :: Diagnostic -> Step
    rejected = stay mode . renderDiagnostic style line

    runTop :: TopCommand -> Step
    runTop = \case
      Prove formula -> moveTo style (Proving (start formula)) Nothing
      TopMeta Help -> stay Idle formulaHelp
      TopMeta Quit -> Exit "Goodbye!\n"

-- | What to print when the input ends.
handleEnd :: Repl -> Text
handleEnd (Repl mode _) = case mode of
  Idle -> "\nGoodbye!\n"
  Proving _ -> "\nProof aborted.\nGoodbye!\n"

runProof :: Style -> Text -> Proof -> ProofCommand -> Step
runProof style source proof = \case
  Run tactic -> advance Nothing (step source tactic proof)
  Auto ->
    let (frames, verdict) = search searchLimit (currentGoal proof)
        (delay, shown) = pace (zip [1 ..] frames)
        result = case verdict of
          Unprovable -> failed "This goal has no constructive proof."
          GaveUp -> gaveUp searchLimit "goals"
          Found tactics ->
            let steps = [(renderTactic tactic, tactic) | tactic <- tactics]
             in advance
                  (Just ("Solved by: " <> joinSteps (map fst steps)))
                  (stepAll steps proof)
     in Await
          searchSeconds
          (screen style (Repl mode (Just "Searching for a proof...")))
          (Animation delay (map (renderFrame style (length frames)) shown) result)
          (gaveUp searchSeconds "seconds")
  Undo -> case undo proof of
    Nothing -> failed "There is no step to undo."
    Just earlier -> moveTo style (Proving earlier) Nothing
  ProofMeta Help -> stay mode proofHelp
  ProofMeta Quit -> moveTo style Idle (Just "Proof aborted.")
  where
    mode = Proving proof
    advance message = \case
      Left err -> failed (renderProofError err)
      Right (Open next) -> moveTo style (Proving next) message
      Right (Proved theorem steps) ->
        moveTo style Idle (Just (renderProved style theorem steps))
    failed message = stay mode (failure style "error:" <> " " <> message)
    gaveUp limit unit =
      failed ("auto gave up after " <> T.pack (show limit) <> " " <> unit <> ".")

-- | Show a message about a situation that stays the same.
stay :: Mode -> Text -> Step
stay mode message = Continue (Repl mode (Just message)) (transcript [message])

-- | Go to a new situation, with a message if there is more to say about it.
moveTo :: Style -> Mode -> Maybe Text -> Step
moveTo style mode message =
  Continue (Repl mode message) (transcript (toList message <> goalOf style mode))

-- | Paragraphs that are set off from the prompts around them.
transcript :: [Text] -> Text
transcript = \case
  [] -> ""
  paragraphs -> "\n" <> foldMap (<> "\n\n") paragraphs

-- | Output for an empty screen: everything that is relevant now, with the message
-- next to the prompt that it is about.
screen :: Style -> Repl -> Text
screen style (Repl mode message) = foldMap (<> "\n\n") $ case mode of
  Idle -> toList message <> [welcome]
  Proving _ -> goalOf style mode <> toList message

goalOf :: Style -> Mode -> [Text]
goalOf style = \case
  Idle -> []
  Proving proof -> [renderProof style proof]

welcome :: Text
welcome = "Enter a formula to prove it, ':help' for help, or ':quit' to exit."

renderProof :: Style -> Proof -> Text
renderProof style proof = header <> "\n" <> renderGoal style (currentGoal proof)
  where
    header = bold style "Goal" <> " (1 of " <> T.pack (show (openGoalCount proof)) <> ")"

-- | The formulas are aligned, with the turnstile below the colons.
renderGoal :: Style -> Goal -> Text
renderGoal style (Goal hypotheses target) =
  T.intercalate "\n" (map hypothesis hypotheses <> [turnstile])
  where
    width = foldl' max 0 (map (T.length . fst) hypotheses)
    hypothesis (name, f) =
      "  " <> accent style (T.justifyLeft width ' ' name) <> " : " <> prettyFormula f
    turnstile =
      "  " <> T.replicate width " " <> " " <> accent style "⊢" <> " " <> prettyFormula target

-- | How many goals @auto@ looks at before it gives up.
searchLimit :: Int
searchLimit = 10000

-- | How long @auto@ may take. Looking at a single goal can already take long if it
-- is very large.
searchSeconds :: Int
searchSeconds = 5

-- | The time to show each frame in milliseconds, and the frames to show. Long
-- animations go faster and then skip frames, so that they last about ten seconds.
pace :: [a] -> (Int, [a])
pace frames = (delay, everyNth frames)
  where
    duration = 10000
    shortest = 40
    most = duration `div` shortest
    count = length frames
    delay = max shortest (min 250 (duration `div` max 1 count))
    stride = (count + most - 1) `div` most
    everyNth = \case
      [] -> []
      frame : rest -> frame : everyNth (drop (stride - 1) rest)

-- | One moment of a search, given the total number of goals and which one this is.
renderFrame :: Style -> Int -> (Int, Frame) -> Text
renderFrame style total (number, Frame goal steps deadEnd) =
  T.intercalate
    "\n"
    [ header <> (if deadEnd then "  " <> failure style "✗ dead end" else ""),
      latest 72 (map renderTactic steps),
      "",
      renderGoal style goal
    ]
  where
    header =
      bold style "Searching:"
        <> " goal "
        <> T.pack (show number)
        <> " of "
        <> T.pack (show total)

-- | As many of the latest steps as fit in the given width, but at least one. The
-- steps are given latest first.
latest :: Int -> [Text] -> Text
latest width = go []
  where
    go shown = \case
      [] -> joinSteps shown
      previous : earlier
        | null shown || T.length (joinSteps ("…" : previous : shown)) <= width ->
            go (previous : shown) earlier
        | otherwise -> joinSteps ("…" : shown)

joinSteps :: [Text] -> Text
joinSteps = T.intercalate " ; "

renderProved :: Style -> Theorem -> [Text] -> Text
renderProved style theorem steps =
  T.intercalate
    "\n"
    [ success style "Proof completed!",
      "Theorem: ⊢ " <> prettyFormula (conclusion theorem),
      "Script:  " <> joinSteps steps
    ]

formulaHelp :: Text
formulaHelp =
  help
    "Enter a formula to prove it. From tightest to loosest binding:"
    [ ("~a", "¬a      negation, short for a -> False"),
      ("a /\\ b", "a ∧ b   conjunction, left-associative"),
      ("a \\/ b", "a ∨ b   disjunction, left-associative"),
      ("a -> b", "a → b   implication, right-associative"),
      ("a <-> b", "a ↔ b   bi-implication, short for (a -> b) /\\ (b -> a)")
    ]
    ["Atoms are True (⊤), False (⊥), names such as a, P or x1, and (a)."]
    "exit"

proofHelp :: Text
proofHelp =
  help
    "Tactics apply to the current goal. Parts in [brackets] are optional."
    proofCommandHelp
    []
    "abort the current proof"

-- | An introduction, a table, notes, and the commands that work everywhere, given
-- what quitting does. The columns of both tables line up.
help :: Text -> [(Text, Text)] -> [Text] -> Text -> Text
help introduction rows notes quit =
  T.intercalate "\n" $
    [introduction] <> map entry rows <> notes <> [""] <> map entry metaRows
  where
    metaRows = [metaRow Help "show this message", metaRow Quit quit]
    metaRow command summary =
      let (full, short) = metaNames command in (full <> ", " <> short, summary)
    width = foldl' max 0 (map (T.length . fst) (rows <> metaRows))
    entry (left, right) = "  " <> T.justifyLeft width ' ' left <> "   " <> right
