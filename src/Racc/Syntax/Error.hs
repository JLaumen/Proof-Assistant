-- | Every way in which input can be malformed, and how that is explained.
module Racc.Syntax.Error
  ( SyntaxError (..),
    failAt,
  )
where

import Data.Char (isPrint)
import Data.List (unsnoc)
import Data.Text (Text)
import Data.Text qualified as T
import Racc.Diagnostic (Diagnostic (..), Span)
import Racc.Syntax.Token
  ( Connective,
    Token (..),
    connectiveName,
    connectiveSpellings,
    describeToken,
  )

data SyntaxError
  = UnexpectedCharacter !Char
  | IncompleteOperator !Connective !Text
  | ForeignOperator !Connective !Text
  | NameStartsWithDigit !Text
  | ExpectedFormula !Token
  | -- | The connective, and what was found instead of its right operand.
    MissingRightOperand !Token !Token
  | MissingLeftOperand !Token
  | ChainedBiImplication
  | EmptyParentheses
  | UnclosedParenthesis
  | ExpectedClosingParenthesis !Token
  | UnmatchedClosingParenthesis
  | TrailingInput !Token
  | ExpectedTactic !Token
  | -- | The unknown word, and the closest known one.
    UnknownTactic !Text !(Maybe Text)
  | -- | The available commands, and what was found instead.
    ExpectedCommand ![Text] !Token
  | -- | The available commands, the unknown one, and the closest known one.
    UnknownCommand ![Text] !Text !(Maybe Text)
  | -- | How to use the command, and what was found instead of a name.
    ExpectedName !Text !Token
  | ExtraArgument !Text !Token
  deriving (Eq, Show)

failAt :: Span -> SyntaxError -> Either Diagnostic a
failAt at = Left . explain at

explain :: Span -> SyntaxError -> Diagnostic
explain at = \case
  UnexpectedCharacter c ->
    diagnostic
      ("Unexpected character " <> quoteChar c)
      "invalid character"
      ( "Connectives are "
          <> enumerate [quote ascii | (ascii, _) <- spellings]
          <> " (or "
          <> enumerate (map snd spellings)
          <> ")."
      )
  IncompleteOperator connective text ->
    diagnostic
      ("Incomplete " <> connectiveName connective <> " operator '" <> text <> "'")
      "unfinished connective"
      (useInstead connective)
  ForeignOperator connective text ->
    diagnostic
      ("Unexpected operator '" <> text <> "'")
      "not a connective"
      (useInstead connective)
  NameStartsWithDigit text ->
    diagnostic
      ("Invalid name '" <> text <> "'")
      "starts with a digit"
      "Names start with a letter or '_', e.g. 'p1'."
  ExpectedFormula found ->
    diagnostic
      ("Expected a formula, found " <> describeToken found)
      "expected a formula"
      "A formula is a name, 'True', 'False', or built with connectives, e.g. 'a -> b'."
  MissingRightOperand operator found ->
    diagnostic
      ("Expected a formula after '" <> tokText operator <> "', found " <> describeToken found)
      "missing operand"
      ("Add a formula after '" <> tokText operator <> "'.")
  MissingLeftOperand operator ->
    diagnostic
      ("Expected a formula before '" <> tokText operator <> "'")
      "missing left-hand operand"
      ("Write a formula on both sides, e.g. 'a " <> tokText operator <> " b'.")
  ChainedBiImplication ->
    diagnostic
      "Bi-implication is non-associative"
      "cannot be chained"
      "Add parentheses, e.g. '(a <-> b) <-> c'."
  EmptyParentheses ->
    diagnostic
      "Empty parentheses"
      "expected a formula inside"
      "Put a formula between the parentheses, e.g. '(a -> b)'."
  UnclosedParenthesis ->
    diagnostic
      "Unclosed parenthesis"
      "this '(' is never closed"
      "Add a matching ')'."
  ExpectedClosingParenthesis found ->
    diagnostic
      ("Expected ')', found " <> describeToken found)
      "expected ')'"
      "Did you forget a connective or a ')'?"
  UnmatchedClosingParenthesis ->
    diagnostic
      "Unmatched closing parenthesis"
      "no matching '('"
      "Remove this ')' or add a '(' before it."
  TrailingInput found ->
    diagnostic
      ("Unexpected " <> describeToken found <> " after formula")
      "expected a connective"
      "Did you forget a connective such as '/\\', '\\/' or '->'?"
  ExpectedTactic found ->
    diagnostic
      ("Expected a tactic, found " <> describeToken found)
      "expected a tactic"
      listTactics
  UnknownTactic name suggestion ->
    diagnostic
      ("Unknown tactic '" <> name <> "'")
      "not a tactic"
      (maybe listTactics didYouMean suggestion)
  ExpectedCommand commands found ->
    diagnostic
      ("Expected a command after ':', found " <> describeToken found)
      "incomplete command"
      (list commands)
  UnknownCommand commands name suggestion ->
    diagnostic
      ("Unknown command '" <> name <> "'")
      "not a command"
      (maybe (list commands) didYouMean suggestion)
  ExpectedName usage found ->
    diagnostic
      ("Expected a hypothesis name, found " <> describeToken found)
      "expected a name"
      ("Usage: " <> usage)
  ExtraArgument usage found ->
    diagnostic
      ("Unexpected extra argument " <> describeToken found)
      "expected end of input"
      ("Usage: " <> usage)
  where
    diagnostic = Diagnostic at
    useInstead connective =
      let (ascii, unicode) = connectiveSpellings connective
       in "Use "
            <> quote ascii
            <> " or "
            <> quote unicode
            <> " for "
            <> connectiveName connective
            <> "."
    didYouMean suggestion = "Did you mean '" <> suggestion <> "'?"
    listTactics = "Type ':help' to list all tactics."
    list commands = "The commands are " <> enumerate commands <> "."
    spellings = map connectiveSpellings [minBound ..]
    quote text = "'" <> text <> "'"
    quoteChar c
      | isPrint c = "'" <> T.singleton c <> "'"
      | otherwise = T.pack (show c)

-- | Join items as in "a, b and c".
enumerate :: [Text] -> Text
enumerate items = case unsnoc items of
  Just (before@(_ : _), final) -> T.intercalate ", " before <> " and " <> final
  _ -> T.concat items
