module ParserSpec (parserTests) where

import Data.List ((!?))
import Data.Text (Text)
import Data.Text qualified as T
import Racc.Diagnostic (Diagnostic (..), Span (..), renderDiagnostic)
import Racc.Logic.Formula (Formula (..), prettyFormula)
import Racc.Logic.Tactic (Tactic (..))
import Racc.Style (Style (..))
import Racc.Syntax.Command
  ( Meta (..),
    ProofCommand (..),
    TopCommand (..),
    parseProofCommand,
    parseTopCommand,
  )
import Racc.Syntax.Parser (parseFormula)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (Arbitrary (..), Gen, elements, oneof, sized, testProperty)

parserTests :: TestTree
parserTests =
  testGroup
    "Parser & Diagnostics"
    [ formulaSuccessTests,
      formulaErrorTests,
      commandParserTests,
      diagnosticRenderTests,
      propertyTests
    ]

formulaSuccessTests :: TestTree
formulaSuccessTests =
  testGroup
    "Formula parsing"
    [ testCase "single and multi-character identifiers" $ do
        parseFormula "a" @?= Right (Var "a")
        parseFormula "P_1'" @?= Right (Var "P_1'")
        parseFormula "foo -> bar1" @?= Right (Implies (Var "foo") (Var "bar1")),
      testCase "constants in ASCII and Unicode" $ do
        parseFormula "True" @?= Right Top
        parseFormula "⊤" @?= Right Top
        parseFormula "False" @?= Right Bottom
        parseFormula "⊥" @?= Right Bottom,
      testCase "implication is right-associative" $
        parseFormula "a -> b -> c"
          @?= Right (Implies (Var "a") (Implies (Var "b") (Var "c"))),
      testCase "conjunction and disjunction are left-associative" $ do
        parseFormula "a /\\ b /\\ c"
          @?= Right (And (And (Var "a") (Var "b")) (Var "c"))
        parseFormula "a \\/ b \\/ c"
          @?= Right (Or (Or (Var "a") (Var "b")) (Var "c")),
      testCase "operator precedence (~ > /\\ > \\/ > -> > <->)" $ do
        parseFormula "~a /\\ b"
          @?= Right (And (Implies (Var "a") Bottom) (Var "b"))
        parseFormula "a \\/ b /\\ c"
          @?= Right (Or (Var "a") (And (Var "b") (Var "c")))
        parseFormula "a /\\ b -> c \\/ d"
          @?= Right (Implies (And (Var "a") (Var "b")) (Or (Var "c") (Var "d")))
        parseFormula "a -> b <-> b -> a"
          @?= Right
            ( And
                (Implies (Implies (Var "a") (Var "b")) (Implies (Var "b") (Var "a")))
                (Implies (Implies (Var "b") (Var "a")) (Implies (Var "a") (Var "b")))
            ),
      testCase "double negation and Unicode connectives" $ do
        parseFormula "~~a"
          @?= Right (Implies (Implies (Var "a") Bottom) Bottom)
        parseFormula "¬a ∧ b ∨ c → d"
          @?= parseFormula "~a /\\ b \\/ c -> d",
      testCase "minimal parentheses pretty-printing" $ do
        prettyFormula (Implies (Var "a") (Implies (Var "b") (Var "c")))
          @?= "a → b → c"
        prettyFormula (Implies (Implies (Var "a") (Var "b")) (Var "c"))
          @?= "(a → b) → c"
        prettyFormula (Or (And (Var "a") (Var "b")) (Var "c"))
          @?= "a ∧ b ∨ c"
        prettyFormula (And (Or (Var "a") (Var "b")) (Var "c"))
          @?= "(a ∨ b) ∧ c",
      testCase "implications of falsehood are printed as negations" $ do
        prettyFormula (Implies (And (Var "a") (Var "b")) Bottom) @?= "¬(a ∧ b)"
        prettyFormula (Implies (Implies (Var "a") Bottom) Bottom) @?= "¬¬a"
        prettyFormula (And (Var "a") (Implies (Var "b") Bottom)) @?= "a ∧ ¬b"
    ]

formulaErrorTests :: TestTree
formulaErrorTests =
  testGroup
    "Formula error diagnostics"
    [ testCase "empty input" $
        expectDiagContains "Expected a formula" (parseFormula "   "),
      testCase "unclosed parenthesis points at opening paren" $ do
        diag <- expectDiagnostic (parseFormula "(a -> b")
        diagSpan diag @?= Span 0 1
        assertBool "mentions unclosed" ("Unclosed parenthesis" `T.isInfixOf` diagMessage diag),
      testCase "empty parentheses" $
        expectDiagContains "Empty parentheses" (parseFormula "()"),
      testCase "unmatched closing parenthesis" $
        expectDiagContains "Unmatched closing parenthesis" (parseFormula "a -> b)"),
      testCase "non-associative bi-implication" $
        expectDiagContains "non-associative" (parseFormula "a <-> b <-> c"),
      testCase "missing right-hand operand" $
        expectDiagContains "Expected a formula after '->'" (parseFormula "a ->"),
      testCase "missing left-hand operand" $
        expectDiagContains "Expected a formula before '/\\'" (parseFormula "/\\ b"),
      testCase "adjacent formulas without connective" $
        expectDiagContains "after formula" (parseFormula "a b"),
      testCase "foreign operator hints" $ do
        expectHintContains "/\\" (parseFormula "a && b")
        expectHintContains "\\/" (parseFormula "a || b")
        expectHintContains "~" (parseFormula "!a")
        expectHintContains "->" (parseFormula "a => b")
        expectHintContains "<->" (parseFormula "a <=> b")
        expectHintContains "<->" (parseFormula "a == b"),
      testCase "incomplete operator errors" $ do
        expectDiagContains "Incomplete conjunction" (parseFormula "a / b")
        expectDiagContains "Incomplete disjunction" (parseFormula "a \\ b")
        expectDiagContains "Incomplete implication" (parseFormula "a - b")
        expectDiagContains "Incomplete bi-implication" (parseFormula "a <- b"),
      testCase "name starting with a digit" $
        expectDiagContains "Invalid name '1a'" (parseFormula "1a -> a")
    ]

commandParserTests :: TestTree
commandParserTests =
  testGroup
    "Command parsing"
    [ testCase "all valid proof commands" $ do
        parseProofCommand "intro" @?= Right (Run (Intro Nothing))
        parseProofCommand "intro h" @?= Right (Run (Intro (Just "h")))
        parseProofCommand "exact h" @?= Right (Run (Exact "h"))
        parseProofCommand "assumption" @?= Right (Run Assumption)
        parseProofCommand "apply h" @?= Right (Run (Apply "h"))
        parseProofCommand "split" @?= Right (Run Split)
        parseProofCommand "left" @?= Right (Run LeftSide)
        parseProofCommand "right" @?= Right (Run RightSide)
        parseProofCommand "destruct h" @?= Right (Run (Destruct "h" Nothing))
        parseProofCommand "destruct h x y" @?= Right (Run (Destruct "h" (Just ("x", "y"))))
        parseProofCommand "trivial" @?= Right (Run Trivial)
        parseProofCommand "exfalso" @?= Right (Run Exfalso)
        parseProofCommand "have a -> b"
          @?= Right (Run (Have Nothing (Implies (Var "a") (Var "b"))))
        parseProofCommand "  undo  " @?= Right Undo
        parseProofCommand ":help" @?= Right (ProofMeta Help)
        parseProofCommand ":h" @?= Right (ProofMeta Help)
        parseProofCommand ":quit" @?= Right (ProofMeta Quit)
        parseProofCommand ":q" @?= Right (ProofMeta Quit),
      testCase "have distinguishes a label from a formula" $ do
        parseProofCommand "have h : a" @?= Right (Run (Have (Just "h") (Var "a")))
        parseProofCommand "have h:a" @?= Right (Run (Have (Just "h") (Var "a")))
        parseProofCommand "have h" @?= Right (Run (Have Nothing (Var "h")))
        expectDiagContains "Expected a formula" (parseProofCommand "have")
        expectDiagContains "Expected a formula" (parseProofCommand "have h :"),
      testCase "tactic names are matched as whole words" $ do
        expectHintContains "Did you mean 'have'?" (parseProofCommand "havee")
        expectDiagContains "Unknown tactic 'applyfoo'" (parseProofCommand "applyfoo"),
      testCase "typo and case suggestions" $ do
        expectHintContains "Did you mean 'intro'?" (parseProofCommand "inro")
        expectHintContains "Did you mean 'split'?" (parseProofCommand "Split")
        expectHintContains "Did you mean 'apply'?" (parseProofCommand "aply h")
        expectHintContains "Did you mean ':help'?" (parseProofCommand "help")
        expectHintContains "Did you mean ':quit'?" (parseProofCommand "quit")
        expectHintContains "Did you mean ':help'?" (parseProofCommand ":hlp")
        expectHintContains "Type ':help'" (parseProofCommand "x"),
      testCase "top-level colon commands and variable parity" $ do
        parseTopCommand ":help" @?= Right (TopMeta Help)
        parseTopCommand ":h" @?= Right (TopMeta Help)
        parseTopCommand ":quit" @?= Right (TopMeta Quit)
        parseTopCommand ":q" @?= Right (TopMeta Quit)
        parseTopCommand "help" @?= Right (Prove (Var "help"))
        parseTopCommand "quit" @?= Right (Prove (Var "quit"))
        parseTopCommand "q" @?= Right (Prove (Var "q"))
        expectHintContains "Did you mean ':quit'?" (parseTopCommand ":qut")
        expectDiagContains "Unexpected extra argument" (parseTopCommand ":q extra")
        expectDiagContains "Expected a command after ':'" (parseTopCommand ":"),
      testCase "arguments are validated" $ do
        expectDiagContains "Unexpected extra argument 'a'" (parseProofCommand "split a")
        expectDiagContains "Unexpected extra argument 'b'" (parseProofCommand "intro a b")
        expectDiagContains "Unexpected extra argument 'b'" (parseProofCommand "apply a b")
        expectDiagContains "Expected a hypothesis name" (parseProofCommand "apply")
        expectDiagContains "Expected a hypothesis name" (parseProofCommand "exact True")
        expectDiagContains "Expected a hypothesis name" (parseProofCommand "destruct h x")
        expectHintContains "Usage: destruct h [x y]" (parseProofCommand "destruct"),
      testCase "formula argument error preserves full-line span" $ do
        diag <- expectDiagnostic (parseProofCommand "have (a -> b")
        diagSpan diag @?= Span 5 6
    ]

diagnosticRenderTests :: TestTree
diagnosticRenderTests =
  testGroup
    "Diagnostic rendering"
    [ testCase "plain rendering contains caret and hint without ANSI codes" $ do
        diag <- expectDiagnostic (parseFormula "(a -> b")
        let rendered = renderDiagnostic Plain "(a -> b" diag
        assertBool "has caret" ("^" `T.isInfixOf` rendered)
        assertBool "has hint" ("= hint:" `T.isInfixOf` rendered)
        T.lines rendered !? 2 @?= Just "  | ^ this '(' is never closed"
        assertBool "no ANSI escape" (not ("\ESC" `T.isInfixOf` rendered))
    ]

propertyTests :: TestTree
propertyTests =
  testGroup
    "QuickCheck properties"
    [ testProperty "Unicode pretty-print round-trips through parseFormula" $
        \(ArbFormula f) -> parseFormula (prettyFormula f) == Right f,
      testProperty "ASCII pretty-print round-trips through parseFormula" $
        \(ArbFormula f) -> parseFormula (toAscii (prettyFormula f)) == Right f,
      testProperty "parsers are total on arbitrary strings" $
        \s ->
          let txt = T.pack s
           in total (parseFormula txt)
                && total (parseTopCommand txt)
                && total (parseProofCommand txt)
    ]
  where
    total :: (Show a) => Either Diagnostic a -> Bool
    total result = foldr seq True (show result)

toAscii :: Text -> Text
toAscii = T.concatMap $ \case
  '∧' -> "/\\"
  '∨' -> "\\/"
  '→' -> "->"
  '¬' -> "~"
  '⊤' -> "True"
  '⊥' -> "False"
  c -> T.singleton c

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

expectDiagnostic :: (Show a) => Either Diagnostic a -> IO Diagnostic
expectDiagnostic = either pure (assertFailure . ("Expected a diagnostic, got " <>) . show)

expectDiagContains, expectHintContains :: (Show a) => Text -> Either Diagnostic a -> IO ()
expectDiagContains = expectContains diagMessage
expectHintContains = expectContains diagHint

expectContains :: (Show a) => (Diagnostic -> Text) -> Text -> Either Diagnostic a -> IO ()
expectContains field needle result = do
  text <- field <$> expectDiagnostic result
  assertBool ("Expected " <> show needle <> " in " <> show text) (needle `T.isInfixOf` text)
