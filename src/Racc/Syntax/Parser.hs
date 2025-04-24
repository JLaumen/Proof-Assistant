-- | The parser type and the formula grammar.
module Racc.Syntax.Parser
  ( Parser,
    runParser,
    peek,
    peekSecond,
    advance,
    reject,
    completeFormula,
    parseFormula,
  )
where

import Control.Monad (ap, when)
import Data.Text (Text)
import Racc.Diagnostic (Diagnostic, Span, mergeSpan)
import Racc.Logic.Formula (Formula (..))
import Racc.Syntax.Error (SyntaxError (..), failAt)
import Racc.Syntax.Lexer (Stream (..), tokenize)
import Racc.Syntax.Token (Connective (..), Token (..), TokenKind (..))

-- | A predictive parser: it consumes tokens and stops at the first error.
newtype Parser a = Parser (Stream -> Either Diagnostic (a, Stream))
  deriving (Functor)

instance Applicative Parser where
  pure x = Parser (\stream -> Right (x, stream))
  (<*>) = ap

instance Monad Parser where
  Parser p >>= f = Parser $ \stream -> do
    (x, stream') <- p stream
    let Parser q = f x
    q stream'

-- | Run a parser on a line of input. The parser itself decides whether to check
-- for trailing tokens.
runParser :: Parser a -> Text -> Either Diagnostic a
runParser (Parser p) input = fst <$> (tokenize input >>= p)

peek :: Parser Token
peek = Parser (\stream@(token :> _) -> Right (token, stream))

peekSecond :: Parser Token
peekSecond = Parser (\stream@(_ :> token :> _) -> Right (token, stream))

advance :: Parser ()
advance = Parser (\(_ :> rest) -> Right ((), rest))

reject :: Span -> SyntaxError -> Parser a
reject at err = Parser (const (failAt at err))

parseFormula :: Text -> Either Diagnostic Formula
parseFormula = runParser completeFormula

-- | A formula that extends to the end of the input.
completeFormula :: Parser Formula
completeFormula = do
  formula <- expression 0
  token <- peek
  case tokKind token of
    TokEnd -> pure formula
    TokRParen -> reject (tokSpan token) UnmatchedClosingParenthesis
    _ -> reject (tokSpan token) (TrailingInput token)

-- | Precedence climbing: parse a formula whose infix connectives all bind at
-- least as tightly as the given power.
expression :: Int -> Parser Formula
expression minPower = operand >>= climb
  where
    climb :: Formula -> Parser Formula
    climb lhs = do
      token <- peek
      case tokKind token of
        TokConnective connective
          | Just (Infix associativity power combine) <- infixOf connective,
            power >= minPower -> do
              rhs <- rightOperand token $ case associativity of
                RightAssociative -> power
                _ -> power + 1
              when (associativity == NonAssociative) $ rejectNext (tokKind token)
              climb (combine lhs rhs)
        _ -> pure lhs

    rejectNext :: TokenKind -> Parser ()
    rejectNext kind = do
      token <- peek
      when (tokKind token == kind) $ reject (tokSpan token) ChainedBiImplication

-- | Consume a connective and parse the formula to its right.
rightOperand :: Token -> Int -> Parser Formula
rightOperand operator minPower = do
  advance
  token <- peek
  when (tokKind token `elem` [TokEnd, TokRParen]) $
    reject (tokSpan token) (MissingRightOperand operator token)
  expression minPower

operand :: Parser Formula
operand = do
  token <- peek
  case tokKind token of
    TokWord name -> Var name <$ advance
    TokTrue -> Top <$ advance
    TokFalse -> Bottom <$ advance
    TokConnective Negation -> (`Implies` Bottom) <$> rightOperand token negationPower
    TokConnective _ -> reject (tokSpan token) (MissingLeftOperand token)
    TokLParen -> advance *> parenthesized (tokSpan token)
    TokRParen -> reject (tokSpan token) UnmatchedClosingParenthesis
    TokColon -> reject (tokSpan token) (ExpectedFormula token)
    TokEnd -> reject (tokSpan token) (ExpectedFormula token)

-- | The rest of a group, given the span of its opening parenthesis.
parenthesized :: Span -> Parser Formula
parenthesized open = do
  first <- peek
  when (tokKind first == TokRParen) $
    reject (mergeSpan open (tokSpan first)) EmptyParentheses
  when (tokKind first == TokEnd) $ reject open UnclosedParenthesis
  formula <- expression 0
  close <- peek
  case tokKind close of
    TokRParen -> formula <$ advance
    TokEnd -> reject open UnclosedParenthesis
    _ -> reject (tokSpan close) (ExpectedClosingParenthesis close)

data Associativity
  = LeftAssociative
  | RightAssociative
  | NonAssociative
  deriving (Eq)

-- | Associativity, binding power and formula constructor.
data Infix = Infix !Associativity !Int !(Formula -> Formula -> Formula)

infixOf :: Connective -> Maybe Infix
infixOf = \case
  BiImplication -> Just (Infix NonAssociative 10 (\a b -> And (Implies a b) (Implies b a)))
  Implication -> Just (Infix RightAssociative 20 Implies)
  Disjunction -> Just (Infix LeftAssociative 30 Or)
  Conjunction -> Just (Infix LeftAssociative 40 And)
  Negation -> Nothing

-- | Negation binds more tightly than every infix connective.
negationPower :: Int
negationPower = 50
